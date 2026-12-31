# Beamtalk REPL Message Protocol

The Beamtalk REPL uses a JSON-based message protocol over WebSocket for communication between clients (CLI, IDE, web) and the workspace backend. The protocol is inspired by [nREPL](https://nrepl.org/) and [Jupyter](https://jupyter.org/).

## Transport

- **Protocol:** WebSocket (RFC 6455) over TCP
- **Endpoint:** `ws://127.0.0.1:{port}/ws`
- **Encoding:** JSON, one message per WebSocket text frame
- **Frame size limit (BT-5066, BT-5780):** before auth, a frame may be at most 4096 bytes (an `auth` message is a few hundred). Once authenticated, a request frame may be at most 1 MiB (1,048,576 bytes; `?WS_MAX_FRAME_BYTES` in `beamtalk.hrl`). A bigger frame is refused with close code 1009 (message too big) and the connection is dropped. The Rust clients (`beamtalk-mcp`, `beamtalk-cli`) check the serialized request first, refuse it with a "Request too large" error that names the limit, and send nothing (`beamtalk_repl_protocol::frame_limit`); a 1009 close is reported with the same error. Code larger than this belongs in a source file, loaded with `Workspace load: "path"` (via `eval`) or the MCP `load_file` tool.
- **Binding:** `127.0.0.1` (loopback only, for security)
- **Default port:** OS-assigned (port 0); override with `--port` or `BEAMTALK_REPL_PORT`

### Connection Handshake (ADR 0020)

1. **TCP connect** to `127.0.0.1:{port}`
2. **WebSocket upgrade** to `ws://127.0.0.1:{port}/ws`
3. **Read auth-required** — server sends `{"op":"auth-required"}` (no session yet)
   - **Optional: identity check (BT-5188)** — a client that knows the workspace's port-file nonce (the second line of `~/.beamtalk/workspaces/<id>/port`) sends `{"type":"identify","challenge":"<16-256 bytes, fresh random hex>"}` first. The server replies `{"type":"identity","proof":"<hex>"}`, where `proof` is the lowercase hex SHA-256 of `beamtalk-workspace-identity\n<nonce>\n<challenge>`, and the connection stays unauthenticated. The client sends its cookie only if the proof matches. This way a process that took over a dead workspace's port never receives the cookie. Every client that knows which workspace it is reaching does this (BT-5731), sharing one rule (`handshake::expected_nonce`): the port file must name the port being dialled and carry a nonce, otherwise the cookie is not sent. The MCP server checks whenever it connects to a workspace by id or through auto-discovery, and its liveness probe ends the check without authenticating. The LSP checks the workspace it discovers for the project. The CLI (`repl`, `transcript`, `workspace stop` and the other `ProtocolClient` callers) finds the workspace whose `cookie` file holds the cookie it was given; the version-exempt `shutdown` surface alone still reaches a port file without any nonce. A node that writes a nonce but predates `identify` rejects the check, and the client does not fall back to a plain `auth` (an impostor could reject `identify` to get the cookie); `workspace stop` then stops it through its pid-verified kill. The VS Code extension re-reads the port file's nonce on every (re)connect. A cookie no local workspace owns (an explicit `--port`/`--cookie`) is sent without the check. The desktop broker attaches over Erlang distribution, whose challenge-response handshake never sends the cookie, so it has no check. The proof vector is pinned in `ws_auth_handshake_wire_corpus.json` for the Erlang, Rust and TypeScript implementations.
4. **Send auth** — client sends `{"type":"auth","cookie":"<cookie>",...}` as first message (or right after the identity check; fields below)
5. **Read auth response** — server replies `{"type":"auth_ok"}` on success, or `{"type":"auth_error","message":"..."}` + connection close on failure. A client of another protocol is rejected here (see Version lock).
6. **Read session-started** — after auth_ok, server sends `{"op":"session-started","session":"<id>"}`
7. **Version check** — client sends `{"op":"describe"}`, waits for the reply echoing its request `id` (actor-snapshot pushes may arrive first — correlate on `id`, do not trust the first frame), and refuses another protocol. Skipped only by `workspace stop`, which compiles nothing.
8. **Protocol ready** — client can now send protocol operations

The auth message accepts these fields:

| Field | Type | Required | Description |
|-------|------|----------|-------------|
| `cookie` | string | yes | Workspace cookie, validated against `erlang:get_cookie()`. |
| `client` | string | no | Originating client surface, recorded as the session's `kind` and surfaced by `Workspace sessions` / `Session kind` / `Session info`. Normalised against an allowlist (`repl`, `mcp`, `lsp`, `liveview`, `ide`, `attach`, `vscode`, `shutdown`); any other value collapses to `unknown`. The CLI REPL sends `repl`, the MCP server `mcp`, the LSP `lsp`, the VS Code extension's workspace client `vscode`, `workspace stop` sends `shutdown` (version-exempt, restricted to the `shutdown` op). |
| `resume` | string | no | Session id to resume. When the id maps to a live session within the grace window the connection re-binds to it; otherwise (unknown, dead, or non-string) a fresh session is created. Resuming does not detach an earlier connection: several sockets can be bound to one session at once. Each streamed `eval` reply (`out` chunks, `need-input`, the final value) goes only to the socket that sent that `eval`; session-wide push frames (`transcript`, actors, classes, …) go to every bound socket. Two sockets should not issue overlapping evals on one session. |
| `join` | string | no | Session id to **join** (BT-5768, ADR 0081 amendment): attach this connection to that live session as an additional shell, sharing its locals (`:=` bindings) and its eval queue. Unlike `resume` it never falls back: a malformed, unknown or ended id is refused with an `auth_error` carrying `message` (naming the id and pointing at `beamtalk workspace status`), `kind` (`invalid_session_id`, `session_not_found` or `session_unavailable`) and `session` (the id as sent), then the socket closes (code 1008). A `join` wins over `resume`. On success the `session-started` frame also carries `"joined": true` and `"connections"` (this connection included). An older node ignores the field and starts a fresh session; the CLI notices that the answered id differs and reports it. |
| `beamtalk_version` | string | no | Client toolchain version (`BEAMTALK_VERSION`, verbatim), for the message of a refusal. Workspaces up to 0.11 require it and refuse another build. |
| `protocol_version` | string | yes | Client wire protocol version (`2.0`). A missing or another one is rejected with `auth_error`. |
| `request_jobs` | boolean | no | Opt in to **per-request jobs** (BT-5933, ADR 0157 Part B, W1). Default `false`: the connection is served exactly as before, one request at a time, and every reply keeps its order. With `true`, the server runs each request other than `eval`, `run-entry`, `stdin`, `subscribe-logs`, `unsubscribe-logs`, `shutdown`, `close`, `interrupt` and `cancel-tests` as a job, so a slow op no longer holds up the requests behind it, and the replies may arrive **in any order**. The client must match every reply to its request by `id`. `interrupt` and `cancel-tests` are answered at once on the same socket (W9). The `auth_ok` frame echoes `"request_jobs": true`; any other `auth_ok` is unchanged. An older node ignores the field and serves one request at a time, so a client reads `capabilities.request_jobs` from `describe` or the echo before relying on it. See [Per-request jobs](#per-request-jobs-bt-5933). |
| `access` | array of strings | no | The access classes this connection may use: a non-empty list of `"read"`, `"change"`, `"save"` and `"admin"` (see *Access* in the [Op Reference](#op-reference)); `"execute"` is accepted and means `"change"` and `"save"`. Absent, the connection gets all of them. Anything else (an empty list, an unknown name, a non-list) is rejected with `auth_error` and the connection closed, never widened. See [Access classes](#access-classes-bt-5727). |
| `interrupt_on_disconnect` | boolean | no | What this connection evaluates ends with it (BT-7277). Default `false`: an `eval` that still runs when its connection goes away goes on, and a `resume` finds the session. With `true`, the workspace interrupts it as soon as the connection is gone, however it ended, exactly as an `interrupt` would. An eval that another connection of a joined session asked for is left alone, and the session itself stays as before. Processes that the evaluated code started, and a method already running in an actor, go on. An older node ignores the field. `beamtalk-mcp --interrupt-on-disconnect` sends it. |
| `turns` | string | no | A key under which an IDE says which question its agent works on (BT-7372, ADR 0169 Decision 4). While a question is open under the key, an edit that a request of this connection makes, also later or in a process it starts, is recorded in the ChangeLog with the question's id (`turn` of an entry of `changes`). Such a request also carries `call_began_ms` (an integer): when the tool call that sends it began, in milliseconds since 1970 of the machine's clock. Without it, or when the call began before the question was opened, the edit has no `turn`; nor has an edit of a connection that holds `save`. The IDE opens and closes a question with `agent-turn` over distribution; its id is at most 256 bytes. An older node ignores both fields. `beamtalk-mcp --turns <key>` sends them. |

### Version lock (BT-4327, BT-7416)

A client and a workspace must speak the same protocol: `protocol_version` must be equal on both sides, whichever is the newer. The server checks at `auth`; the client checks again with `describe` (a node from before the lock ignores the `auth` fields). Either side refuses with a message naming both versions and what to do. A missing number counts as another one.

**Another build is a note, not a refusal.** With the same protocol a client may be of another build, older or newer. The workspace compiles and runs the code that it is sent, also for `:sync`, so the client only has to understand the answers. The person is told once: `Workspace runs Beamtalk 0.11.0, this REPL is 0.12.0. Your code is compiled and run with 0.11.0.` A service can go on running while the command beside it is updated.

| Client | The build |
|---|---|
| `beamtalk repl`, `workspace attach`, `workspace transcript`, `run --connect` | may differ; a line says so (on stderr for the last two, whose output is the program's) |
| `workspace status`, completion, `workspace list` and `logs` | may differ |
| the IDE and the desktop app (Erlang distribution), the VS Code extension | may differ |
| `beamtalk-mcp` | may differ; the workspace's first answer says so, and each answer that isn't the workspace's: `lint`, `diagnostic_summary`, `search_classes`, `search_examples` |
| `beamtalk-lsp` | may differ; the editor shows a message once, as the problems shown while you type come from the server's own compiler |
| what starts a node (`repl`, `run`, `workspace start`, `ide`, `workspace create --background`) | the node it starts must be of its own build |
| `workspace stop` | not checked, nor is the protocol |

A command that compiles the project before it uses the workspace doesn't compile if the workspace runs and is of another build: the files would replace the ones that the workspace loads its code from. `repl`, `workspace start` and `ide` then use it as it is; `run .` stops with an error if the application doesn't run in it yet. All workspaces of a project load from the same files, so if another one of them runs and is of another build, these commands and `repl --foreground` stop with an error that names it. Without a `beamtalk.toml` nothing is compiled, so they go on. The command holds a lock of the project from this check until the node has started, and every start of a workspace of the project takes that lock. So it waits for a start in progress, and none begins while it compiles. `repl --foreground`, whose node is no workspace, holds the lock only while it compiles. A command that compiles the project for itself (`build`, `test`, `check`, `lint`, `type-coverage`, `run <Class> <selector>`, `release`, `publish`, `deps`) works as usual, but if a workspace of another build runs, it writes to `_build/separate/` instead of `_build/dev/` and `_build/deps/`, and says so. OTP is not part of the lock: mixed OTP releases are governed by the support window.

This reverses the first decision of BT-4329, which had both sides be of one build, exactly. It was safe, but each new build of the command cut off every running workspace, and the way back was to stop the service. What it guarded against, another compiler's answer taken for the workspace's, is now guarded in the clients that have a compiler of their own.

#### The protocol number

`?PROTOCOL_VERSION` (`beamtalk.hrl`) stands for a contract: the ops with their parameters and access classes, the shape of each reply, and the `auth` handshake. It changes when an existing client or workspace could no longer understand the other:

- **Compatible, the number stays:** a new op, a new optional parameter, a new field in a reply. A new optional parameter must do no harm when an older workspace ignores it. If the client relies on it, make it a new op instead: an older workspace refuses an op that it doesn't know, but doesn't mention a parameter that it doesn't know.
- **Incompatible, the number goes up:** an op or a field removed or renamed, a parameter that is newly required or no longer taken, a type or an access class changed. Also an op that does something else under its old name.

The test `crates/beamtalk-repl-protocol/tests/protocol_contract.rs` compares the wire fixtures with the contract recorded for the number. An incompatible change fails until the number changes. A compatible one is recorded with `just bless-protocol-contract`. The test sees shapes; a change of meaning is for the author and the reviewer.

An op that a workspace doesn't have is answered with `unknown_op` and the workspace's version: `Unknown operation: packages. This workspace runs Beamtalk 0.11.0, which doesn't have it.` A client shows that text. `describe` lists the ops for a client that wants to know before it asks.

**Display vs. identity (BT-4812).** `beamtalk --version` and the REPL banner print `BEAMTALK_BUILD_ID` (`0.11.2-edge+<sha> (<date>)`, `.dirty` marker, channel), which is for people. Where builds are compared, it is `BEAMTALK_VERSION` only, so the date, channel and `.dirty` never matter.

**Known limitation: dirty trees (BT-4329).** Neither side carries a `-dirty` suffix: both derivations report the clean `HEAD` sha. Cargo reruns `beamtalk-build`'s build script only when its `rerun-if-changed` paths (`HEAD`, refs, `packed-refs`) change, so a dirty flag on the Rust side would be frozen at whatever the last build-script run saw, while `scripts/version.escript` computes its own at Erlang build time — the two would disagree when nothing really differs. Tracking the working tree would rerun the build script on every build, the rebuild storm BT-3879 removed. A client and node built from different uncommitted edits of the same commit therefore count as one build. The fix is to restart the workspace after `just build`, which rebuilds both sides together.

The VS Code extension's workspace client connects as the `vscode` surface (BT-4373). It ships separately on the marketplace and may leave out `beamtalk_version`; a refusal names the extension.

`workspace stop` connects as the `shutdown` admin surface, which is exempt from the version lock on both sides: the server skips the gate for it, and the client skips the `describe` check. A shutdown-surface connection is restricted to the `shutdown` op (anything else is rejected and the connection closed), so the exemption grants no compilation or eval capability — and `shutdown` itself re-validates the cookie from the op body. Stopping a node therefore always works, whatever its version.

Session creation is deferred until after successful authentication to prevent resource exhaustion from unauthenticated connections.

Every Rust client (`beamtalk-lsp`, `beamtalk-mcp`, `beamtalk-cli`, the parity test harness) builds/recognises these frames through the shared `beamtalk_repl_protocol::handshake` module rather than re-matching the JSON itself; both it and the Erlang server (`beamtalk_ws_handler.erl`) are pinned to the same `runtime/apps/beamtalk_workspace/test/fixtures/ws_auth_handshake_wire_corpus.json` conformance fixture (BT-3330).

### Cookie Authentication

The cookie is read from the workspace's `cookie` file at `~/.beamtalk/workspaces/{id}/cookie` (created with `chmod 600` at workspace startup). The server validates it against `erlang:get_cookie()`. This prevents unauthorized access on shared machines.

For standalone BEAM nodes (no workspace), the default `~/.erlang.cookie` is used.

### Access classes (BT-5727)

Every op has an access class (`read`, `change`, `save` or `admin`; the *Access* column of the [Op Reference](#op-reference)), and every transport checks it before the op runs, through one function, `beamtalk_repl_ops:check_access/2`:

- **WebSocket.** The cookie authenticates the connection; the `auth` message's optional `access` list sets what it may do. Without it, the connection holds every class: the cookie is the workspace's trust boundary, so a client that holds it could always reconnect with full access anyway. A client that wants less (a read-only viewer, a tool that must never commit or run code) asks for it, and the server enforces it on every op, including those the WebSocket handler serves itself (`eval`, `stdin`, `run-entry`). A refused op answers a structured `permission_denied` error and the connection stays open. Two requests need no class, because they touch only the connection that sends them: a `close` without a `session` field, and an `interrupt` without one whose `target` is a request this connection has running. `change` and `save` were one class, `execute`, until ADR 0169; a grant that says `execute` still holds both.
- **What `change` without `save` does not promise.** It refuses the ops that write files, the Git index or history. Evaluated code is still code: `eval` is a `change` op, and what it runs can write files itself. The split says what a connection is meant to do; it is not a wall (ADR 0169 Decision 3). Two things prevent accidents (BT-7274): `Workspace flush` with its variants, and `Workspace autoflush: true`, raise `permission_denied` in such code; and an edit made on such a connection, by an op or by evaluated code, holds autoflush back for everybody until it is saved, undone or replaced. Its ChangeLog entry says so (`holdsAutoflush` in a `changes` reply).
- **Distribution.** A dist-attached client may call `beamtalk_repl_ops:request/4` with its user's grant; `request/3` holds every class. The Erlang distribution cookie grants arbitrary RPC on the node, so for a dist client the class is enforced by the front: LiveView's `BtAttach.Facade` maps each signed-in user's role (Owner, Observer) to classes and refuses an op before any dist call, then calls `request/3`. `request/4` lets a front also have the workspace check a user's grant.

## Message Format

### Request

```json
{
  "op": "eval",
  "id": "msg-001",
  "session": "alice",
  "code": "counter := Counter spawn"
}
```

| Field | Type | Required | Description |
|-------|------|----------|-------------|
| `op` | string | **yes** | Operation name |
| `id` | string or number | no | Client-generated correlation ID (echoed in response) |
| `session` | string | no | Session identifier (echoed in response) |
| *params* | varies | per-op | Operation-specific parameters (see below) |

### Response

```json
{
  "id": "msg-001",
  "session": "alice",
  "value": "Actor(Counter, 0.123.0)",
  "status": ["done"]
}
```

| Field | Type | Description |
|-------|------|-------------|
| `id` | string | Echoed from request (if provided) |
| `session` | string | Echoed from request (if provided) |
| `status` | string[] | Status flags: `["done"]` for final message. Absent on intermediate streaming messages. |
| `value` | any | Result value (for eval, and the `{value, _}` ops such as nav, browse and tracing). A live actor shows its own `printString` override, or `Actor(ClassName, pid)` when it has none, is dead, or does not answer within a short timeout. A value object shows its own `printString` override too; one that raises, does not answer a String, does not return within the same short result budget (BT-5906), or exhausts its heap cap, shows as `ClassName(...)`, never with its fields, and `warnings` names the class and says whether its `printString` failed or was not run (BT-6809), so a looping `printString` cannot hang the connection. A plain Dictionary, list or tuple that holds a value object is bounded as a whole (the budget plus 1 ms per 4 KB): if it cannot print in time it shows as `Dictionary`, `List` or `Tuple`. One with no value object inside always prints in full. A Symbol prints as its literal (`#foo`, or `#'foo bar'` when the bare form would not read back as the same Symbol; BT-6228, BT-6247). A List is always a List, never guessed to be a charlist, and goes on the wire as a JSON array whose elements are printed as they are at top level (Strings quoted, Symbols with `#`; BT-6223, BT-6224) |
| `value_type` | string | Optional type tag for `value` on `eval` results (BT-4912): one of `string`, `integer`, `float`, `boolean`, `nil`, `symbol`, `character`, `list`, `block`, `actor`, `class`, `error`, `object` (a tagged value object). Additive: the protocol version stays `2.0`, and servers, ops that do not classify the value, and shapes with no useful tag (a plain Dictionary, a tuple) omit it. It describes the value, not the rendered text, so a user `printString` answering `3.14` is `object`, not `float`. Only the top-level value is tagged; the elements of a `list` are not. Clients that colour or format `value` should prefer the tag and fall back to inspecting `value` when it is absent or unrecognised (the CLI REPL does). |
| `output` | string | Captured stdout from evaluation (omitted if empty). Present in the final message for backward compatibility. Streaming clients should prefer `out` messages. |
| `out` | string | Streaming stdout chunk (BT-696). Sent as intermediate messages during eval, before the final `done` message. No `status` field. |
| `error` | string | Error message (when status includes `"error"`) |
| `warnings` | string[] | Compile warning messages (omitted if none). Message text only, so clients that predate `warning_details` keep working. |
| `warning_details` | object[] | The same warnings, in the same order, as `{"message": ..., "hint": ...}` objects; `hint` is present only when the diagnostic carried one (BT-4449). Sent only when at least one warning has a hint. Clients should prefer it over `warnings` when present. |
| *result fields* | varies | Operation-specific fields (see below) |

### Status Flags

| Flag | Meaning |
|------|---------|
| `done` | Final message for this request |
| `error` | Request failed |
| `need-input` | Eval is waiting for stdin input (BT-698) |

A response with `status: ["done"]` is a successful final response.
A response with `status: ["done", "error"]` is an error final response.
A response with `status: ["need-input"]` means the eval is blocked waiting for user input (see `stdin` operation).

## Operations

### Core Operations

#### `eval` — Evaluate Expression

Evaluate a Beamtalk expression in the current session.

**Request:**
```json
{"op": "eval", "id": "msg-001", "code": "1 + 2"}
```

**Response (success, no stdout):**
```json
{"id": "msg-001", "value": 3, "status": ["done"]}
```

**Streaming response (with stdout output, BT-696):**

When the evaluated expression writes to stdout (e.g., via `Transcript show:`), the server sends intermediate `out` messages as output is produced, followed by a final `done` message:

```json
{"id": "msg-001", "out": "Hello, "}
{"id": "msg-001", "out": "world!\n"}
{"id": "msg-001", "value": "nil", "output": "Hello, world!\n", "status": ["done"]}
```

Intermediate `out` messages have no `status` field. The final `done` message still includes the full `output` field for backward compatibility with clients that don't support streaming.

If the expression produces no stdout, the response is a single message (unchanged from pre-streaming behavior).

**Response (error):**
```json
{"id": "msg-001", "error": "Undefined variable: foo", "status": ["done", "error"]}
```

**Response (with a hinted warning, BT-4449):**
```json
{"id": "msg-001", "value": "Client",
 "warnings": ["Udp class does not conform to Transport class"],
 "warning_details": [{"message": "Udp class does not conform to Transport class",
                      "hint": "missing: class defaultPort"}],
 "status": ["done"]}
```

**Trace mode (`trace: true`):**

With `"trace": true` the reply carries one step per top-level statement, each
with its source and value, in place of `value`. Output streams as `out` chunks
exactly as for a plain eval; errors and `Program exit:` replies are unchanged.

A traced eval accepts everything a plain eval accepts and shares its path
(BT-5790): each step's value is what a plain eval of the code up to that step
answers (Character results render as `$A`), and each assigning step announces
`BindingChanged`. A class, method or protocol definition, a `type` alias, or
`:help <Alias>` replies with one step: the whole code and the plain eval's value.

```json
{"op": "eval", "id": "msg-002", "code": "x := 3. x + 1", "trace": true}
{"id": "msg-002", "steps": [{"src": "x := 3", "value": 3},
                            {"src": "x + 1", "value": 4}], "status": ["done"]}
```

The WebSocket handler serves `eval` through the same op handler
(`beamtalk_repl_ops_eval`, via `beamtalk_repl_ops:dispatch_async/5`) and the
same encoder as the term path dist-attached clients use, so `trace` and every
other parameter mean the same on both (BT-5728).

**Interactive input (stdin, BT-698):**

When the evaluated expression calls `io:get_line` or similar input functions, the server sends a `need-input` status and the client can provide input via the `stdin` operation:

```json
Client → Server:  {"op": "eval", "id": "msg-001", "code": "name := Erlang io get_line: \"Name: \""}
Server → Client:  {"id": "msg-001", "status": ["need-input"], "prompt": "Name: "}
Client → Server:  {"op": "stdin", "id": "msg-001", "value": "Alice\n"}
Server → Client:  {"id": "msg-001", "value": "\"Alice\\n\"", "status": ["done"]}
```

The `need-input` message includes a `prompt` field with the prompt string from the IO request. The eval remains blocked until the client responds with a `stdin` operation or the server-side timeout (30 seconds) expires.

#### `stdin` — Provide Input (BT-698)

Provide stdin input to a running evaluation that has requested it via `need-input` status.

**Request:**
```json
{"op": "stdin", "id": "msg-001", "value": "user input\n"}
```

| Field | Type | Required | Description |
|-------|------|----------|-------------|
| `value` | string | **yes** | The input text to provide. Use `"eof"` to signal end-of-file. |

**Behavior:**
- Only valid after receiving a `need-input` status for the same eval
- The eval resumes with the provided input
- Sending `"eof"` as the value signals end-of-file to the IO request
- If no eval is waiting for input, returns an error response
- Multiple `need-input` / `stdin` exchanges can occur during a single eval

#### `complete` — Autocompletion

Get completion suggestions for a partial expression.

**Request:**
```json
{"op": "complete", "id": "msg-002", "code": "Coun"}
```

**Response:**
```json
{"id": "msg-002", "completions": ["Counter"], "status": ["done"]}
```

#### `show-codegen` — Show Generated Core Erlang (BT-700)

Compile a Beamtalk expression and return the generated Core Erlang source without evaluating it. Useful for debugging, learning, and understanding how Beamtalk compiles to BEAM.

**Request:**
```json
{"op": "show-codegen", "id": "msg-100", "code": "1 + 2"}
```

**Response (success):**
```json
{"id": "msg-100", "core_erlang": "call 'erlang':'+'\n    (1, 2)", "status": ["done"]}
```

**Response (with warnings):**
```json
{"id": "msg-100", "core_erlang": "...", "warnings": ["..."], "status": ["done"]}
```

**Response (compile error):**
```json
{"id": "msg-100", "error": "Parse error: unexpected token", "status": ["done", "error"]}
```

| Field | Type | Required | Description |
|-------|------|----------|-------------|
| `code` | string | no | Beamtalk expression to compile |
| `class` | string | no | Loaded class whose generated Core Erlang to show |
| `selector` | string | no | With `class`, show one method only |

One of `code` or `class` is required; with neither the op answers `empty_expression`.

#### `load-source` — Load Inline Source

Compile and load Beamtalk source from an inline string (no file path needed). No client in this repository sends it: LiveView's sender was removed in BT-5728, and loading a file goes through `Workspace load:` with `eval`. It is kept, documented, for WebSocket clients that send class source with no file behind it (BT-5825).

**Request:**
```json
{"op": "load-source", "id": "msg-005", "source": "Object subclass: Counter\n  state: count = 0\n  increment => self.count := self.count + 1\n  count => self.count"}
```

**Response:**
```json
{"id": "msg-005", "classes": ["Counter"], "status": ["done"]}
```

The response carries `warnings` (string[]) when the load has any: the compiler's warnings and hints of the source, class collisions, or a protocol recheck that kept a class on the old provisions (BT-5776), as `load-project` describes.

**Error (parse error):**
```json
{"id": "msg-005", "error": "Parse error: unexpected token...", "status": ["done", "error"]}
```

#### `load-project` — Sync Project Files

Incrementally compile and load all `.bt` and native `.erl` files in a Beamtalk project directory (one containing `beamtalk.toml`). This is the protocol operation behind the `:sync` / `:s` REPL command and the `Workspace sync` method. All changed files are compiled first and then loaded: new classes before changed ones, and a superclass or used protocol before what needs it. Unchanged files (by mtime) are skipped unless `force` is set.

If a dependency changed (its pin in `beamtalk.toml` or `beamtalk.lock`, or a file of a path dependency), it is built and loaded before the project, and all project files are compiled again. The summary then names the reloaded dependencies: `"Reloaded 5 of 5 files; dependencies reloaded: json, http"`. The reply can take as long as fetching and compiling them. One `load-project` runs at a time; a second one waits. See [Changing a Dependency While the Workspace Runs](beamtalk-packages.md#changing-a-dependency-while-the-workspace-runs).

**Request:**
```json
{"op": "load-project", "id": "msg-006", "path": "."}
```

| Field | Type | Required | Default | Description |
|-------|------|----------|---------|-------------|
| `path` | string | no | `"."` | Directory containing `beamtalk.toml` |
| `include_tests` | boolean | no | `false` | Also load files under the `test/` directory |
| `force` | boolean | no | `false` | Recompile all files regardless of mtime |

**Response (success):**
```json
{
  "id": "msg-006",
  "classes": ["Counter", "Greeter"],
  "errors": [],
  "summary": "Reloaded 2 of 5 files",
  "status": ["done"]
}
```

| Field | Type | Description |
|-------|------|-------------|
| `classes` | string[] | Names of classes that were (re)loaded |
| `errors` | object[] | Structured per-file errors (empty on full success) |
| `summary` | string | Human-readable one-line summary |
| `warnings` | string[] | (Optional) Load warnings. The compiler's warnings and hints of the files that were compiled, each as one text: `<message> in <path> at line <n>`, and `Hint: ...` on a line of its own when it has a hint (BT-6983). Class collision warnings — emitted when `load-project` redefines a class that was already registered from a different module (e.g., when loading a second project that defines a class of the same name) — and protocol recheck warnings: a class whose protocol was reloaded while it loaded, and which does not compile against the reloaded protocol, keeps the old provisions and the warning names it and why (BT-5776). A warning also names each `erl-*.tmp` that the workspace kept when it started, because it may be the previous text of a file whose save was interrupted, until the file is renamed or deleted (BT-6379). Only present when there is at least one warning. |

**Response (no `beamtalk.toml`):**
```json
{"id": "msg-006", "error": "No beamtalk.toml found in: /tmp/foo", "error_kind": "file_not_found", "status": ["done", "error"]}
```

Two errors are about a changed dependency. Nothing was loaded then, and the previous code goes on:

| `error_kind` | Meaning |
|--------------|---------|
| `dependency_build_failed` | It could not be resolved, fetched or compiled. The message has the output of `beamtalk deps build`. |
| `dependency_load_failed` | A module of it could not be loaded, or a process still runs a rebar3 package's code from two versions ago, or a new rebar3 package did not start. The message names the dependency, and the module if it is about one. |

### Naming a class

An op's `class` parameter (and `module` of `unload`) names a loaded class: `Parser`, or `json@Parser` for the class only if it is from package `json`. If there is no such class, or it is another package's, the op answers a `class_not_found` error, except where its section says otherwise. `flush` for a class that was removed or renamed takes the bare name only: nothing tells its package any more. See [Naming a Class to a Tool](beamtalk-packages.md#naming-a-class-to-a-tool).

### Session Operations

#### Session bindings — read and clear via `eval`

> **Removed (BT-2369, ADR 0081 Phase 6):** the dedicated `clear` and `bindings`
> protocol ops were removed. Session state is read and reset through the
> Beamtalk-native `Session` API over `eval`. Sending `clear` or `bindings` now
> returns `unknown_op`.

Clear the current session's locals:
```json
{"op": "eval", "id": "msg-010", "code": "Session current clear"}
```

List the current session's local binding names:

**Request:**
```json
{"op": "eval", "id": "msg-011", "code": "Session current bindings keys"}
```

**Response:**
```json
{"id": "msg-011", "value": ["x", "counter"], "status": ["done"]}
```

Read workspace bindings, or another session's locals:
```json
{"op": "eval", "id": "msg-012", "code": "Workspace bindings keys"}
{"op": "eval", "id": "msg-013", "code": "(Session withId: id) bindings keys"}
```

The `{bindings_changed, SessionId}` push notification (WebSocket `push` /
`channel: "bindings"`) is unchanged — clients still use it to know *when* to
re-fetch; only the fetch moved to `eval`.

#### `sessions` — List Sessions

List the workspace's live sessions that other clients can reach by id: those registered in the session table, which is every WebSocket session. These are exactly the ids `resume` and `close` with a `session` field accept (BT-5807). A session a distribution-attached front started (a LiveView tab) is private to that front and is not listed. Ids are sorted; each entry carries `id` and `connections`.

**Request:**
```json
{"op": "sessions", "id": "msg-012"}
```

**Response:**
```json
{"id": "msg-012", "sessions": [{"id": "session_1234_5678", "connections": 2}, {"id": "session_2345_6789", "connections": 1}], "status": ["done"]}
```

`connections` (BT-5768) is how many shells are connected to the session right now: 1 for an ordinary session, more once others `join` it. There is no owner field. `beamtalk workspace status` prints one row per session from this op. `Session info` carries the same count, read live from the session (`Workspace sessions collect: [:s | s info at: #connections]`).

#### `close` — Close Session

Close the current session. Terminates the shell process, removes the session from the workspace, and closes the WebSocket connection (close code 1000). From a connection without `change` access it terminates the shell only when no other client ever used the session (its own reconnect by `resume` counts as another client, because the two look the same); otherwise it disconnects just the sender, and the session stays for the others to `resume`, up to its idle bound. On a session other shells have **joined** (BT-5768), `close` only disconnects the sender, with or without a `session` field naming it (BT-5899): the session ends when its last connection does, and a `close` naming a joined session from a connection that is not one of its shells drops nothing. `Program exit:` is the deliberate exception: it ends the session for every joined shell, which each see as the session's socket closing (1000). When `close` succeeds the server closes the sender's WebSocket (1000) either way, so a client cannot go on sending into a session that no longer counts it. If the shell is too busy to answer, the session is neither stopped nor left, and `close` answers `session_unavailable`; retry. Detached sessions that are not resumed within the idle timeout (default 4 hours) are automatically cleaned up.

With a `session` field, `close` ends that session instead of the sender's own (BT-5199). VS Code uses this to end the session of a REPL terminal it started once the terminal is gone; the sender's own connection stays open. A `session` that names no live session `sessions` lists closes nothing and is refused with a `session_not_found` error (BT-5807) whose `details.session` is the id — it never falls back to the sender's session. Like `interrupt` with a `session` field, this gives every client that holds the workspace cookie authority over every session of that workspace (`sessions` lists their ids); the cookie is the workspace's single trust boundary.

Senders: the CLI REPL on `:exit` / Ctrl-D and once it has the supervision tree for its start banner (the session of the extra connection it asked on), VS Code when its workspace client is disposed (its own session) and when its REPL terminal ends (that REPL's session), and the LiveView IDE when a tab's session is torn down (dispatched through `beamtalk_repl_ops:dispatch/4` with the session as its SessionPid).

**Request:**
```json
{"op": "close", "id": "msg-014"}
{"op": "close", "id": "msg-015", "session": "session_1234_5678"}
```

**Response:**
```json
{"id": "msg-014", "value": "ok", "status": ["done"]}
```

#### Per-request jobs (BT-5933)

Opt-in (`request_jobs` in `auth`, see above); ADR 0157 Part B. A connection that has not opted in sees none of this.

- **Registry.** Each job is registered under its request `id` and the session, so it can be named from any connection that reaches the session. A request with no `id` runs as a job but cannot be targeted.
- **`interrupt {target}` cancels any op (W3).** `target` names a live job by its request `id` (same string-or-number matching as for an eval). The job is killed and its request answers the same `interrupted` error an eval answers. A `target` that names no live job falls through to the eval rule above. It works from a connection that did not opt in, since the registry is per session.
- **An edit is not cut short (W6).** If the job waits on an install job (a method save, a load, a reload, a rewrite) the install job is a separate process: before its commit it is cancelled, after its commit it lands, and the `interrupted` reply then carries `edit_landed: true` (BT-5928). `edit_landed` is the wire field for what ADR 0157 W6 calls `edit_in_flight`.
- **Duplicate ids (W10).** A request whose `id` equals a live job's is refused with a `duplicate_request_id` error (`details.id`); the running job is untouched.
- **Immediate `interrupt` and `cancel-tests` (W9).** On an opted-in connection they are answered in the socket process, never behind a running job.
- **`cancel-tests` is an alias of `interrupt` for a run id (W4, BT-5934).** A `test`, `test-all`, `load-tests` or `load-project` request with a `run` param is also registered under that `run` id, so `cancel-tests {run}` and `interrupt {target: run}` both find it. `cancel-tests` interrupts the job as `interrupt` does, so the stopped test request answers `interrupted` with the job rule's message (`Interrupted`) and not the run's own (`Test run stopped`, which a connection that did not opt in still gets). The `cancel-tests` reply is unchanged: `stopped` counts run processes, `stop_not_recorded` as before. The stop is still recorded first, because a `cancel-tests` from another connection can beat the request, and a connection that did not opt in has no job to find.
- **Connection close.** A job dies with its connection, except a `flush` job (BT-6001): it writes files, so a client that disconnects mid-flush does not cancel it. An explicit `interrupt {target}` stops it only before it writes its first file. An install job a job was waiting on does not die with the connection either.
- **Streaming.** `eval` and `run-entry` keep their streaming and `pending_eval` rule (one at a time per connection, `eval_busy` otherwise, W5 unchanged); their `out` frames already carry the request `id`. No other op streams, so W2 needs no new frame today.
- **Discovery.** `describe` carries `capabilities: {"request_jobs": true}` (W8).

#### `interrupt` — Cancel Running Evaluation (BT-2090)

Cancel a running evaluation on the session. On a connection that did not
opt in to `request_jobs` (the CLI REPL, the LSP) a running eval blocks the
socket, so the interrupt **must** be sent on a second connection that
reaches the same session (out-of-band). A connection that opted in (MCP,
VS Code) sends `interrupt` on the same socket, with `target` set to the
request `id`; MCP sends one per in-flight request, and opens a second
connection only to a node that did not grant `request_jobs`. The REPL CLI exposes this as the
`:interrupt` / `:int` meta-command and also sends it automatically on Ctrl-C
during an eval (BT-666).

**Request:**
```json
{"op": "interrupt", "id": "msg-015"}
```

To target a specific session, include the `session` field:
```json
{"op": "interrupt", "id": "msg-015", "session": "sess-42"}
```

On a session other shells have **joined** (BT-5768), name the eval to cancel with `target`, its own request `id`. Without it, an interrupt cancels whatever is running, which may be another shell's eval.
```json
{"op": "interrupt", "id": "msg-016", "session": "sess-42", "target": "msg-014"}
```
`target` is matched on the request `id`, in the form the request sent it: a string `id` is named by a string `target`, and a numeric `id` by the same number (`"id": 7` is cancelled by `"target": 7`; `"7"` does not match `7`). Ids must be unique among the shells joined to a session: the CLI tags its ids with a random per-process prefix (`msg-<tag>-001`), and a client with its own counter should do the same. `target` is the running eval: it is killed. If it is still queued it is dropped and answered `interrupted`. If it already finished, nothing happens. Another shell's eval is never touched. The CLI sends it on Ctrl-C and sends the interrupt over a throwaway connection that is not part of the session. `:interrupt` names the shell's last eval, so on a joined session it cannot stop a peer's running eval; only that peer's Ctrl-C can. A connected `beamtalk run` entry (`run-entry`) records its request `id` the same way; as for an untargeted interrupt, it cancels the session's worker. An `interrupt` without `target` is refused with `interrupt_target_required` only when it is ambiguous whose eval it would cancel: several shells are connected to the session and the running eval is a streaming one a shell can name. With one connection left, or while a synchronous `eval` runs, it cancels the running eval as it always has, so a client that sends no `target` keeps working. A second connection that carries an `interrupt` must not resume the session (the CLI probe connects without `resume`, sends `session` in the request, and `close`s its own session after): a resumed probe would count as one more shell, make an untargeted interrupt look ambiguous, and announce its departure to the real shells. With nothing running, an untargeted `interrupt` is just `ok`. A `target` carried by more than one eval (two shells chose the same message id) is refused with `interrupt_target_ambiguous` rather than guessed. The CLI never sends an untargeted one, and `:interrupt` with nothing of its own to cancel sends nothing.

An `interrupt` does not stop an install in progress (BT-5923, ADR 0157). A method save (`Class >> sel => ...`, MCP `save_method`), a file or inline load, a reload, a protocol install and a rename or rewrite run on the workspace's single edit executor (read of the stored source, compile, load, activate, store, ChangeLog entry) in a job that the eval worker, the shell and the WebSocket handler do not own. Killing the eval worker, the eval heap limit, `cancel-tests` and a closing session cannot stop it part-way: the edit either does not start or it lands whole, so loaded code, stored source and the ChangeLog agree. The cost is that Ctrl-C no longer cuts short a slow compile of such an edit; the job ends at the compiler's 30 s budget, at its own deadline (`install_job_deadline_ms`, five minutes) or at its own memory bound (`install_job_max_heap_mb`, 512 MB), and answers a `load_error` when it does. A job stopped by either bound can leave the class loaded without its source stored; an interrupted install is repaired by the install journal (`beamtalk_workspace_install_journal`), which rolls it forward on recovery.

**An interrupt that arrives after the install committed says so (BT-5928, ADR 0157).** An install job claims its commit immediately before the first change that can't be taken back: `code:load_binary/3`, the change of a class's row, or, for a class removal, the stop of the class's actors. When `interrupt` reaches an eval worker that is waiting on an install job:

- *Before the claim* the job is cancelled and installs nothing. The eval answers the plain `interrupted` error (`Interrupted`).
- *After the claim* the edit lands whole, as above. The eval answers `interrupted` with the error text `Interrupted, but the edit had already been installed and stays in place` and the additive top-level field `"edit_landed": true`. The field is absent from every other reply, including a plain interrupt, so a client that ignores it keeps working; `error_kind` stays `interrupted`. The CLI REPL prints the text as a plain line and MCP returns it as the tool error text, so the user does not take the interrupt for a cancelled edit. In a few cases an edit is still refused after its claim, and changes nothing, though the interrupt was told that it landed: a class removal when a constructor of the class starts just before it and runs on, the definition of a class with `ClassBuilder` when its superclass is gone by then, and the rename of such a class when the class can't take the new name.

The default ordering is unchanged: on a connection that did not opt in, `interrupt` still goes over its own connection (the immediate same-connection interrupt is the opt-in W9 of ADR 0157, described above). The notice covers an install run by the interrupted eval worker itself (a REPL `Class >> sel => ...`); an edit another process runs for the worker, or `load_file`/`load_source` run by the shell, is not tracked against the interrupt and gets the plain reply.

**Response:**
```json
{"id": "msg-015", "value": "ok", "status": ["done"]}
```

### Actor Operations

#### `actors` — List Actors

List all running actors in the workspace.

**Request:**
```json
{"op": "actors", "id": "msg-020"}
```

**Response:**
```json
{
  "id": "msg-020",
  "actors": [
    {"pid": "<0.123.0>", "class": "Counter", "module": "counter", "spawned_at": 1234567890}
  ],
  "status": ["done"]
}
```

#### `inspect` — Inspect Actor State

Get the internal state of an actor process.

**Request:**
```json
{"op": "inspect", "id": "msg-021", "actor": "<0.123.0>"}
```

**Response:**
```json
{"id": "msg-021", "state": {"value": 42}, "status": ["done"]}
```

#### `kill` — Kill Actor

Terminate an actor process. The reply comes once the process has exited. A system actor (one the runtime started, such as `Transcript`) is refused with a `system_actor` error; a pid that is not a live actor is refused (`unknown_actor` from the `actor` param check, or `actor_not_alive` / `not_an_actor` if it stopped or was never an actor by the time the kill runs).

Senders: the "Kill Actor" action in the VS Code inspector and the "Kill actor" button in the LiveView Inspector (Owner role only), each after a confirmation and followed by a fresh actor list (BT-5199).

**Request:**
```json
{"op": "kill", "id": "msg-022", "actor": "<0.123.0>"}
```

**Response:**
```json
{"id": "msg-022", "value": "ok", "status": ["done"]}
```

### Module Operations

#### `unload` — Unload Module

Removes the class from the system: stops its live actors and purges the module. Refuses stdlib classes and classes that have subclasses.

**Request:**
```json
{"op": "unload", "id": "msg-031", "module": "Counter"}
```

**Response:**
```json
{"id": "msg-031", "value": "Class 'Counter' removed from system", "status": ["done"]}
```

**Error (class not found):**
```json
{"id": "msg-031", "error": "<message>", "error_kind": "class_not_found", "status": ["done", "error"]}
```

### Test Operations

#### `test` — Run BUnit Tests

Run BUnit tests for a loaded TestCase subclass, or for the test classes in a file. With neither `class` nor `file`, all loaded test classes run. Returns structured results with per-test pass/fail details, suitable for IDE integration.

**Request (all tests in class):**
```json
{"op": "test", "id": "msg-050", "class": "CounterTest"}
```

**Request (a test file):**
```json
{"op": "test", "id": "msg-051", "file": "test/counter_test.bt"}
```

**Property options (ADR 0163).** `test` and `test-all` take three optional parameters, the `--property-seed`, `--property-cases` and `--property-replay` of `beamtalk test`. They apply to that request alone:

| Parameter | Type | Meaning |
|---|---|---|
| `propertySeed` | integer ≥ 0 | The base seed of the run's property tests. Default 0 |
| `propertyCases` | integer ≥ 1 | A case count that overrides every property's own |
| `propertyReplay` | string | A replay token from a failing property. Runs exactly the one test it names, in it only that property, once; give no `class` or `file` |

A failing property's `error` text names its base seed and ends with `replay: beamtalk test --property-replay "TOKEN"`; the token is what `propertyReplay` takes. The failing test's entry also carries a `property` object (`name`, `case`, `shrunk`, `token`, `shrinkSteps`, `baseSeed`), the same as `beamtalk test --format json` ([CLI machine-readable output](cli-json-output.md)). A value of the wrong type is an `invalid_argument` error before anything runs.

```json
{"op": "test", "id": "msg-054", "class": "CounterTest", "propertySeed": 8412093, "propertyCases": 10000}
{"op": "test", "id": "msg-055", "propertyReplay": "CounterTest>>testRoundTrip#1=p1.AAoA"}
```

**Response (all pass):**
```json
{
  "id": "msg-050",
  "results": {
    "total": 3,
    "passed": 3,
    "failed": 0,
    "skipped": 0,
    "duration": 0.1,
    "tests": [
      {"name": "testDecrement", "status": "pass"},
      {"name": "testIncrement", "status": "pass"},
      {"name": "testReset", "status": "pass"}
    ]
  },
  "status": ["done"]
}
```

**Response (with failures):**
```json
{
  "id": "msg-050",
  "results": {
    "total": 3,
    "passed": 2,
    "failed": 1,
    "skipped": 0,
    "duration": 0.1,
    "tests": [
      {"name": "testDecrement", "status": "pass"},
      {"name": "testIncrement", "status": "pass"},
      {"name": "testReset", "status": "fail", "error": "Expected 0, got 1"}
    ]
  },
  "status": ["done", "test-error"]
}
```

#### `test-all` — Run All Loaded Tests

Run all loaded TestCase subclasses and return aggregated results. Each test entry includes a `class` field identifying which TestCase it belongs to.

**Request:**
```json
{"op": "test-all", "id": "msg-052"}
```

**Response:**
```json
{
  "id": "msg-052",
  "results": {
    "total": 5,
    "passed": 4,
    "failed": 1,
    "skipped": 0,
    "duration": 0.2,
    "tests": [
      {"name": "testIncrement", "status": "pass", "class": "CounterTest"},
      {"name": "testDecrement", "status": "pass", "class": "CounterTest"},
      {"name": "testAdd", "status": "pass", "class": "MathTest"},
      {"name": "testSubtract", "status": "pass", "class": "MathTest"},
      {"name": "testDivideByZero", "status": "fail", "error": "Division by zero", "class": "MathTest"}
    ]
  },
  "status": ["done", "test-error"]
}
```

**Response (no test classes loaded):**
```json
{"id": "msg-052", "results": {"total": 0, "passed": 0, "failed": 0, "skipped": 0, "duration": 0.0, "tests": []}, "status": ["done"]}
```

#### `project-tests` — What Is in the Project's Test Files (BT-7374)

The classes of the project's `test/` files, whether they are loaded or not: a project opens without its
tests, and loading them takes a while in a big one. The files are read; nothing is compiled, loaded or
run.

**Request:** `kind` says what is asked.

```json
{"op": "project-tests", "id": "msg-054", "kind": "classes"}
{"op": "project-tests", "id": "msg-055", "kind": "senders", "selector": "increment"}
{"op": "project-tests", "id": "msg-056", "kind": "tests-of", "class": "Counter"}
{"op": "project-tests", "id": "msg-057", "kind": "class", "class": "CounterTest"}
```

* `classes`: the classes that are **not loaded**, each `{name, superclass, comment, abstract,
  source_file, source_origin, line, tests, methods}`. `tests` has the selectors that `beamtalk test`
  would run, inherited ones included; it is empty for a helper, an abstract class and a sample in
  `test/fixtures/`.
* `senders`: `sites`, the methods of the classes that are not loaded that send `selector`, as
  `nav-query` has them.
* `tests-of`: `tests`, the test classes whose methods name `class`, each `{class, loaded, tests}`,
  loaded or not, and `names`, the classes that `class` names itself when it is in a test file.
* `load`: `load`, the load that `load-tests` with `background` started, or the last one: `{run, of,
  state, done, total, stopping}`, with `of` the `class` it was started for or `null`, `state` one of `starting`, `compiling`, `loading`, `finished`, `stopped`
  and `failed`, and `done` of `total` the files that are compiled, or loaded. After the end it has
  `result`, the value of `load-tests`, or `error`. `null` when there was none.
* `class`: `class`, a row as for `classes` with the `definition`, the whole `comment` and the `source`
  of each method; `null` for a class that is loaded or in no test file.

**Response:**
```json
{
  "id": "msg-056",
  "value": {
    "state": "ready",
    "broken": [],
    "tests": [{"class": "CounterTest", "loaded": false, "tests": ["testIncrement"]}],
    "names": []
  },
  "status": ["done"]
}
```

Every answer but that of `load` has `state` and `broken`. `state` is `reading` until all files are read, from the first request on, and after a file changed: what
is missing in the answer may still be there. Ask again a moment later. It is `failed` when the compiler,
which parses the files, doesn't answer. `broken` lists the files with an error, of which something may be
missing.

#### `load-tests` — Load the Project's Test Files (BT-2557)

Load the project's `test/` `.bt` files into the live image so subsequent
`list-tests` / `test-all` calls see them (the LiveView IDE's Tests page sends the second). Plain
`load-project` defaults to `include_tests=false`, so a freshly-opened project
loads only `src/` and the test catalogue starts empty. This op delegates to the
same incremental sync as `load-project`, scoped to the project's `test/`
directory (`include_tests=true`) and to the workspace's current working
directory (the project root). It compiles + loads user test code, so it carries
the `:change` capability (Owner-only) at the facade.

**Request:**
```json
{"op": "load-tests", "id": "msg-053"}
```

With `"class": "CounterTest"` only that test class is loaded, with what it needs: its superclasses in
`test/`, the classes there that these name, and the files that have more than classes. It takes a
moment where all tests of a big project take a minute.

With `"background": true` and a `run` id the load belongs to the workspace: the request answers at
once with `load` (as `project-tests` with the kind `load` does, which tells how far it is), and the
load goes on when the client is gone. While one is under way, that one is answered and no second
one starts. `cancel-tests` with its `run` stops it after the file it is at: what is loaded stays, and
the next load takes up the rest.

**Response:**
```json
{
  "id": "msg-053",
  "value": {
    "classes": ["CounterTest", "MathTest"],
    "errors": [],
    "summary": "Reloaded 2 of 2 files"
  },
  "status": ["done"]
}
```

`errors` is a (possibly empty) list of structured compile-error maps (the same
shape `load-project` returns), so a partial load still reports which test files
failed.

#### `start-tests` — Start a Test Run That the Workspace Keeps (BT-7497)

Starts what `test` (or `test-all`, without `class` and `file`) runs, and answers at once. The
workspace runs the tests in a process of its own and keeps what they find; `test-runs` reads it.

```json
{"op": "start-tests", "run": "q3Vt8kR2", "class": "CounterTest", "id": "msg-055"}
```

`run` is required: a name of the client's own, as for `test`, with which
`cancel-tests` stops the run, as it does for `test`. `class`, `file`, `profile` and the property
options are those of `test`. With `"stop_with_connection": true` the run also ends when the
connection that sent the request does.

```json
{"id": "msg-055", "session": "…", "status": ["done"],
 "value": {"already": false,
           "test_run": {"number": 3, "run": "q3Vt8kR2", "of": ["CounterTest"],
                        "state": "running", "planned": 5, "total": 0, "passed": 0, "failed": 0,
                        "skipped": 0, "duration": 0.0, "tests": []}}}
```

| Field | Meaning |
|-------|---------|
| `number` | The run's number, for `test-runs` |
| `of` | Its classes, or `null` for all tests. With `propertyReplay`, the one test: `CounterTest>>testAdd` |
| `state` | `running`, `finished`, `stopped` or `failed`. A `failed` one broke and has an `error` |
| `planned` | How many tests it was started for |
| `total`, `passed`, `failed`, `skipped`, `tests`, `duration`, `profile` | As in the results of `test`, of the tests that have ended |

While a run of the same classes goes on, no other is started: `already` is `true` and `test_run` is
the one that goes on, with its own `run`. With `stop_with_connection` it now ends when the last of
these connections has ended; without, it goes on whoever ends. A request for the same classes with another `profile` or
property option is refused with the error `tests_running`, which names the run. A class that doesn't exist is an error; what else can be
wrong with the request ends the run as `failed`.

#### `test-runs` — Read the Kept Test Runs (BT-7497)

With `number`, answers this run as `test_run`. With `wait`, a number of milliseconds, the answer
comes when the run is over, or when that time has passed. A client that stops waiting doesn't stop
the run.

```json
{"op": "test-runs", "number": 3, "wait": 120000, "id": "msg-056"}
```

Without `number`, answers the last runs as `test_runs`, the newest first, without their `tests`. The
workspace keeps the last 10 runs, and all that go on, until it is stopped. Another number is a
`not_found` error.

#### `cancel-tests` — Stop a Test Run (BT-5728)

`test`, `test-all`, `load-tests` and `load-project` take an optional `run`, a client-chosen id
(a non-empty String of at most 256 bytes). With one, the work runs in a process
of its own on the workspace, registered under that id, and the request waits
for it. `cancel-tests` with the same `run` kills that process; the stopped
request answers an `interrupted` error (`Test run stopped`; on a connection
that opted in to [per-request jobs](#per-request-jobs-bt-5933) the request is a
job and `cancel-tests` is an alias of `interrupt` for the run id, so the
message is the job rule's `Interrupted`, BT-5934). If `cancel-tests`
reaches the node before the run has registered, the run does not start and
answers the same error. Without `run`, a test op cannot be stopped this way.
`cancel-tests` is `change`, like the ops it stops; LiveView's Tests page Stop
sends it, and so does Stop in the Workspace of `/next` for `:test` and `:sync`. Run ids are node-wide, not per session or connection, so any `change`
client that knows an id can stop that run: a client should use an id that
cannot be guessed (LiveView sends 144 random bits).

**Request:**
```json
{"op": "cancel-tests", "run": "q3Vt8kR2xLm9ZpW4yN7cBf1H", "id": "msg-054"}
```

**Response:** `stopped` is how many run processes were signalled: 0 when the
run had already finished or had not started yet. It is a count of processes
signalled, not a guarantee that a run was interrupted: a run that finishes at
the moment the stop lands has already sent its result, and is still counted.
```json
{"id": "msg-054", "value": {"stopped": 1}, "status": ["done"]}
```

With `"leave": true` the client only says that it doesn't want the run any more that it asked for
with `start-tests` and this `run`. The run stops, and `stopped` is 1, if no other request for it is
left. A connection can have several, and one without `stop_with_connection` always stays.

A node that cannot record the stop (BT-5826: its stop-recording process is
not running; BT-5830: it already holds 10 000 live stops, each kept for a
minute) still kills a run already registered, but answers a
`stop_not_recorded` error instead, since a run not yet registered would not see
the stop. (At the cap, the stop of a run already registered is recorded all
the same, so that run answers `interrupted`.) A client that gets
`stop_not_recorded`, or no answer at all, should send `cancel-tests` again: the
run may still start (LiveView resends it, BT-5827, BT-5830).

### Navigation Operations

#### `nav-query` — Structured Navigation Query (BT-2239)

Run a `SystemNavigation`-style query directly against the maintained
selector → sites cross-reference index (`beamtalk_xref`). Unlike `eval` of
`SystemNavigation sendersOf: …`, this op returns typed JSON rows
instead of routing through the Beamtalk inspect-string formatter, so
clients can decode directly into typed records without parsing display
output.

Used by `beamtalk-lsp` to delegate `textDocument/references`,
`textDocument/implementation`, and similar queries to a running workspace
when the editor's `delegateToRuntime` initialization option is on (epic
BT-2215). The runtime sees live-patched method bodies (`Behaviour >>`,
`compile:source:`) and stdlib classes that the LSP's in-process AST
walker can't index, so the runtime-attached answer is always at least as
fresh as the AST one.

**Kinds:**

| Kind            | Arg          | Returns                                                  |
|-----------------|--------------|----------------------------------------------------------|
| `senders`       | `selector`   | One site per call site sending the selector.             |
| `implementors`  | `selector`   | One site per class that defines the selector.            |
| `references`    | `class`      | One site per call site that mentions the class name.    |
| `required_methods` | `class` (a protocol name) | The methods the protocol requires.   |
| `conforming_classes` | `class` (a protocol name) | The classes that conform to the protocol. |
| `type_users` | `class` (a type alias or a class) | The methods and fields whose types name it. A row of a field has `field`, and `method` is `null`. A type inside a method's body is not found, nor one in the shape of a map (it is compiled to `Dictionary`) or in the signature of a protocol. |
| `callers_of_native_module` | `module` | Call sites that call into the native (Erlang) module. |
| `keyword_selector` | `code`, optional `before`, `suffix` | The keyword selector under the cursor, from the editor context (as for `hover`). |

`selector` is a Beamtalk selector (e.g. `"increment"`, `"+"`, `"at:put:"`).
`class` is a Beamtalk class name (e.g. `"Counter"`).

**Request (senders):**
```json
{"op": "nav-query", "id": "msg-080", "kind": "senders", "selector": "increment"}
```

**Request (implementors):**
```json
{"op": "nav-query", "id": "msg-081", "kind": "implementors", "selector": "asString"}
```

**Request (references):**
```json
{"op": "nav-query", "id": "msg-082", "kind": "references", "class": "Counter"}
```

**Response:**
```json
{
  "id": "msg-080",
  "status": ["done"],
  "value": {
    "sites": [
      {
        "class": "Counter",
        "class_side": false,
        "method": "tick",
        "line": 7,
        "source_file": "/abs/path/examples/counter.bt"
      },
      {
        "class": "Integer",
        "class_side": true,
        "method": "fromString:",
        "line": 12,
        "source_file": null
      }
    ]
  }
}
```

| Site field    | Type                      | Description                                                  |
|---------------|---------------------------|--------------------------------------------------------------|
| `class`       | string                    | Class that contains the site (or whose metaclass contains it when `class_side` is true). Bare name — no `class` suffix. |
| `class_side`  | boolean                   | `true` when the site lives in a class-side method (metaclass), `false` for instance-side. |
| `method`      | string                    | The enclosing method's selector (for senders / references), or the selector being implemented (for implementors). |
| `line`        | integer (1-based)         | Line number within the source file. The runtime emits absolute file lines, not method-relative offsets. |
| `source_file` | string \| null            | Absolute path of the `.bt` file backing the class, or `null` for stdlib / bootstrap / dynamically-built classes (no navigable backing file). |

`sites` is an empty list when no matches are found — distinguishable from
"the runtime knows the query" only by the absence of an `error`.

**Error responses** follow the standard `status: ["done", "error"]` shape
with a human-readable `error` field. Validation errors include missing
`kind`, unknown `kind`, and missing `selector` / `class` for the chosen
kind.

> **BT-2239 (foundation):** the op is wired and answered today; LSP
> consumers (`textDocument/references`, etc.) are flipped over per-method
> in BT-2240..2244 once the runtime-attached mode is end-to-end tested.

#### `nav-symbols` — Bulk Class+Method Outline (BT-2244)

Bulk class+method symbol outline channel — the sibling of `nav-query`
that backs the LSP `textDocument/documentSymbol` and `workspace/symbol`
capabilities when the editor's `delegateToRuntime` flag is on. `nav-query`
answers per-site navigation questions (senders, implementors, references and
the other kinds above); `nav-symbols` carries the per-class-with-method-children
payload that doesn't fit the flat `sites` schema, mirroring how
`textDocument/typeHierarchy` (BT-2242) chose to extend the cold-file
path rather than reshape `nav-query`.

The **headline win**: classes loaded purely at the REPL (no `.bt` file)
and methods installed via `Behaviour >>` / `compile:source:` since the
last flush appear in `workspace/symbol` here — the AST walker (used in
cold-file mode) can't see either.

**Optional `scope` field:**

| `scope`       | Class set                                                                                                |
|---------------|----------------------------------------------------------------------------------------------------------|
| `"user"`      | Classes with a backing source file only. Used by `textDocument/documentSymbol` (per-file outline).      |
| `"all"`       | Every loaded class — including stdlib, `ClassBuilder`-created, and REPL-only. Used by `workspace/symbol`. |
| absent        | Same as `"all"`.                                                                                         |

**Request:**
```json
{"op": "nav-symbols", "id": "msg-090", "scope": "all"}
```

**Response:**
```json
{
  "id": "msg-090",
  "status": ["done"],
  "value": {
    "classes": [
      {
        "name": "Counter",
        "package": "examples",
        "source_file": "/abs/path/examples/counter.bt",
        "line": 1,
        "methods": [
          {"selector": "increment",    "class_side": false, "line": 7},
          {"selector": "withInitial:", "class_side": true,  "line": 3}
        ]
      },
      {
        "name": "MyReplRunner",
        "package": null,
        "source_file": null,
        "line": null,
        "methods": [
          {"selector": "run", "class_side": false, "line": null}
        ]
      }
    ]
  }
}
```

| Field                     | Type                       | Description                                                                                                                                       |
|---------------------------|----------------------------|---------------------------------------------------------------------------------------------------------------------------------------------------|
| `classes[].name`          | string                     | Bare class name — no `(class)` suffix; consumers add disambiguators.                                                                              |
| `classes[].package`       | string \| null             | The package the class is from; `null` when nothing tells. A class that a session typed or redefined with `ClassBuilder` counts as the project's, also if it replaced a dependency's; `package@Name` finds it under both.                                                                                        |
| `classes[].source_file`   | string \| null             | Absolute path of the `.bt` file backing the class, or `null` for stdlib / bootstrap / `ClassBuilder` (dynamic) classes.                           |
| `classes[].line`          | integer \| null            | 1-based line number of the class header in `source_file` (best-effort — minimum known method line). `null` when no xref entry resolves a line.    |
| `classes[].methods`       | array                      | One entry per locally-defined selector (instance + class-side combined). Inherited selectors are not included — mirrors `Behaviour methods`.      |
| `methods[].selector`      | string                     | The method selector — e.g. `"increment"`, `"+"`, `"at:put:"`.                                                                                     |
| `methods[].class_side`    | boolean                    | `true` for class-side (metaclass) methods, `false` for instance-side.                                                                             |
| `methods[].line`          | integer \| null            | 1-based line number of the method header in the class's source file. `null` when xref has no `method_info` row (primitives, post-reload races).   |

Classes are sorted by name ascending so the LSP layer can pass the list
straight to the editor for stable ordering. Methods within a class
follow the xref-ETS order (`defined_selectors/2` `usort` — alphabetical).

**Error responses** follow the standard `status: ["done", "error"]`
shape with a human-readable `error` field. Validation errors include an
unknown `scope` value or a non-string `scope` field.

### Server Operations

#### `describe` — Capability Discovery

Returns the list of supported operations with their parameters, protocol version, and server metadata. Enables tooling to dynamically discover server capabilities without hardcoding the op list. Requires no additional authorization beyond the normal cookie-authenticated connection.

**Request:**
```json
{"op": "describe", "id": "msg-040"}
```

**Response (truncated — showing a subset of ops):**
```json
{
  "id": "msg-040",
  "ops": {
    "eval": {"params": ["code"]},
    "complete": {"params": ["code"]},
    "describe": {"params": []},
    "health": {"params": []}
  },
  "versions": {"protocol": "2.0", "beamtalk": "0.11.2"},
  "capabilities": {"request_jobs": true},
  "status": ["done"]
}
```

`capabilities` (BT-5933, additive) lists what the server offers an `auth` message to opt in to: `request_jobs` means [per-request jobs](#per-request-jobs-bt-5933) are available. A node that predates it omits the key.

The actual response includes all supported operations (every op in the [Op Reference](#op-reference)). Each entry lists required `params` and any `optional` parameters. The `versions` map includes the protocol version and the Beamtalk runtime version. (The `clear` and `bindings` ops were removed in BT-2369 / ADR 0081 Phase 6 — read and reset session state via `eval` of the `Session` API.)

> **BT-2091 (protocol 2.0):** The deprecated ops `docs`, `load-file`, `reload`, and `modules` were removed. Use `Beamtalk help: ClassName`, `Workspace load: "path"`, `ClassName reload`, and `Workspace classes` via the `eval` op instead.

#### `health` — Health Probe

Returns workspace identity and a nonce for stale-workspace detection. Requires no additional authorization beyond the normal cookie-authenticated connection.

Before it answers, the workspace writes out its buffered file-log lines and waits for them to reach `workspace.log`. So once a client has a healthy answer, every line logged before it is in the log; `beamtalk workspace create --background` returns on this probe, and `beamtalk workspace logs` reads the file straight after (BT-5507).

**Request:**
```json
{"op": "health", "id": "msg-041"}
```

**Response:**
```json
{"id": "msg-041", "workspace_id": "abc123", "nonce": "xyz789", "status": ["done"]}
```

#### `shutdown` — Graceful Shutdown

Initiates graceful OTP supervisor tree shutdown. Requires cookie authentication.

**Request:**
```json
{"op": "shutdown", "id": "msg-042", "cookie": "<node-cookie>"}
```

**Response (success):**
```json
{"id": "msg-042", "value": "ok", "status": ["done"]}
```

**Response (refused):** a missing, wrong or non-string `cookie` is an auth refusal, the same structured error every op returns: the request's `id`, the `error` text, `error_kind` `auth_error` and `status` `["done", "error"]`. A missing cookie is not a `missing_parameter` (the op table lists `cookie` as optional for exactly that reason); it is refused like a wrong one.
```json
{"id": "msg-042", "error": "Invalid cookie\nHint: Provide the correct node cookie for shutdown.", "error_kind": "auth_error", "status": ["done", "error"]}
```

The reply is sent before the node stops (the stop follows about 100 ms later), and a refused request stops nothing. `workspace stop` reports the refusal, exits non-zero and does not force-kill the node. Before BT-6274 a refused `shutdown` (and a request that could not be decoded) was answered with an id-less `{"type":"error","message":"Invalid shutdown cookie"}` frame; a node that old is still read as a refusal by the CLI, which checks `status` and the legacy `type` field alike.

## Op Reference

Every op the server understands, generated from the one Erlang op table
(`beamtalk_repl_op_table`, BT-4673) through its pinned JSON snapshot
`runtime/apps/beamtalk_workspace/test/fixtures/repl_op_table.json`. The
`describe` op returns the same `params` / `optional` lists. *Required* params are
the ones `dispatch/4` checks: a request without one is refused with
`missing_parameter` (see [Missing required parameters](#missing-required-parameters));
*Optional* params may be left out. The sections above
give the wire examples for the commonly used ops; this table is the complete
list. *Capability* is the node class from ADR 0125 §1.5: `compiler` ops need a
compiler on the node, `workspace` ops need a working tree, and `always` ops run
everywhere. *Access* is who may call the op (ADR 0091 Decisions 3 and 4, BT-5206):
`read` runs no user code, so an Observer may call it; `change` runs or loads code
or changes the image or the ChangeLog; `save` writes files, the Git index or
history (ADR 0169 Decision 3); `admin` stops actors or the workspace, or says
what an IDE's agent works on. All but
`read` are Owner-only. Every op has one, every
transport enforces it (see [Access classes](#access-classes-bt-5727)), and
LiveView's `BtAttach.Facade` is tested against it. *Handler* names the Erlang
module that serves the op.

A fast test (`crates/beamtalk-repl-protocol/tests/op_table_doc.rs`) fails when
this table drifts from the fixture. To refresh it after editing the op table:
`just gen-op-table-fixture`, then `just bless-protocol-contract` and
`BEAMTALK_BLESS_OP_TABLE_DOC=1 cargo test -p beamtalk-repl-protocol --test op_table_doc`.

<!-- op-table:begin -->
| Op | Required | Optional | Capability | Access | Handler |
|----|--------|----------|------------|--------|---------|
| `eval` | `code` | `trace` | `compiler` | `change` | `beamtalk_repl_ops_eval` |
| `stdin` | `value` | — | `always` | `change` | `beamtalk_ws_handler` |
| `run-entry` | `class`, `selector` | `args` | `always` | `change` | `beamtalk_ws_handler` |
| `interrupt` | — | `target` | `always` | `change` | `beamtalk_repl_ops_actors` |
| `complete` | `code` | `cursor` | `always` | `read` | `beamtalk_repl_ops_dev` |
| `hover` | `code` | `before`, `suffix`, `class`, `side` | `always` | `read` | `beamtalk_repl_ops_dev` |
| `diagnostics` | `code` | `mode`, `source_path` | `compiler` | `read` | `beamtalk_repl_ops_dev` |
| `statements` | `code` | — | `compiler` | `read` | `beamtalk_repl_ops_dev` |
| `input-finished` | `code` | — | `compiler` | `read` | `beamtalk_repl_ops_dev` |
| `command` | `line` | — | `always` | `read` | `beamtalk_repl_commands` |
| `show-codegen` | — | `code`, `class`, `selector` | `compiler` | `read` | `beamtalk_repl_ops_dev` |
| `erlang-help` | `module` | `function` | `always` | `read` | `beamtalk_repl_ops_dev` |
| `erlang-complete` | — | `prefix`, `module` | `always` | `read` | `beamtalk_repl_ops_dev` |
| `help` | — | `class`, `module`, `selector` | `always` | `read` | `beamtalk_repl_ops_tools` |
| `packages` | — | — | `always` | `read` | `beamtalk_repl_ops_tools` |
| `package-classes` | `package` | — | `always` | `read` | `beamtalk_repl_ops_tools` |
| `package-readme` | `package` | — | `always` | `read` | `beamtalk_repl_ops_tools` |
| `test` | — | `class`, `file`, `run`, `profile`, `propertySeed`, `propertyCases`, `propertyReplay` | `always` | `change` | `beamtalk_repl_ops_dev` |
| `test-all` | — | `run`, `profile`, `propertySeed`, `propertyCases`, `propertyReplay` | `always` | `change` | `beamtalk_repl_ops_dev` |
| `start-tests` | `run` | `class`, `file`, `profile`, `propertySeed`, `propertyCases`, `propertyReplay`, `stop_with_connection` | `workspace` | `change` | `beamtalk_repl_ops_test_runs` |
| `test-runs` | — | `number`, `wait` | `workspace` | `read` | `beamtalk_repl_ops_test_runs` |
| `list-tests` | — | — | `always` | `read` | `beamtalk_repl_ops_dev` |
| `project-tests` | `kind` | `selector`, `class` | `workspace` | `read` | `beamtalk_repl_ops_test_files` |
| `load-tests` | — | `run`, `background`, `class` | `compiler` | `change` | `beamtalk_repl_ops_dev` |
| `cancel-tests` | `run` | `leave` | `always` | `change` | `beamtalk_repl_ops_dev` |
| `load-source` | `source` | — | `compiler` | `change` | `beamtalk_repl_ops_load` |
| `load-project` | — | `path`, `include_tests`, `force`, `package_name`, `run` | `compiler` | `change` | `beamtalk_repl_ops_load` |
| `load-path` | `path` | — | `compiler` | `change` | `beamtalk_repl_ops_tools` |
| `unload` | `module` | — | `workspace` | `change` | `beamtalk_repl_ops_load` |
| `save-native-source` | `module`, `source` | — | `workspace` | `save` | `beamtalk_repl_ops_load` |
| `save-section` | `class`, `new_name` | `old_name`, `before_selector`, `before_side` | `workspace` | `save` | `beamtalk_repl_ops_load` |
| `save-method` | `class`, `selector`, `source` | `side`, `author`, `author_kind`, `base_version` | `compiler` | `change` | `beamtalk_repl_ops_edit` |
| `try-method` | `class`, `selector`, `source` | `side`, `author`, `author_kind` | `compiler` | `change` | `beamtalk_repl_ops_tools` |
| `precheck-method` | `class`, `selector`, `source` | — | `compiler` | `read` | `beamtalk_repl_ops_tools` |
| `save-class` | `source`, `path` | `author`, `author_kind` | `compiler` | `change` | `beamtalk_repl_ops_edit` |
| `save-class-comment` | `class`, `comment` | `author`, `author_kind`, `base_version` | `compiler` | `change` | `beamtalk_repl_ops_edit` |
| `read-file` | `path` | — | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `save-file` | `path` | `text`, `old_text`, `new_text`, `base_version`, `author`, `author_kind` | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `revert-method` | `class`, `selector` | `side` | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `revert-entries` | `seqs` | — | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `put-back-entries` | `seqs` | — | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `reload-file` | `path` | — | `compiler` | `change` | `beamtalk_repl_ops_edit` |
| `reload-class` | `class` | — | `compiler` | `change` | `beamtalk_repl_ops_tools` |
| `remove-method` | `class`, `selector` | `side`, `author`, `author_kind` | `compiler` | `change` | `beamtalk_repl_ops_edit` |
| `remove-class` | `class` | `author`, `author_kind` | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `rename-class` | `class`, `new_name` | `author`, `author_kind` | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `rename-method` | `class`, `selector`, `new_selector` | `side`, `author`, `author_kind` | `workspace` | `change` | `beamtalk_repl_ops_edit` |
| `flush` | — | `class`, `file`, `kind`, `selector`, `confirm_destructive` | `workspace` | `save` | `beamtalk_repl_ops_state` |
| `changes` | — | — | `always` | `read` | `beamtalk_repl_ops_state` |
| `unsaved-files` | — | — | `always` | `read` | `beamtalk_repl_ops_state` |
| `agent-turn` | `key` | `turn`, `owner` | `workspace` | `admin` | `beamtalk_repl_ops_state` |
| `plan-save` | — | `file`, `confirm_destructive` | `always` | `read` | `beamtalk_repl_ops_permit` |
| `plan-commit` | `message`, `files` | `new_branch` | `workspace` | `save` | `beamtalk_repl_ops_permit` |
| `plan-push` | — | `title`, `text`, `ssh_auth_sock` | `workspace` | `save` | `beamtalk_repl_ops_permit` |
| `agent-permit` | `key`, `turn`, `kind`, `operation` | — | `workspace` | `admin` | `beamtalk_repl_ops_permit` |
| `use-permit` | `kind` | — | `workspace` | `change` | `beamtalk_repl_ops_permit` |
| `info` | — | — | `always` | `read` | `beamtalk_repl_ops_state` |
| `project-text` | `name` | — | `always` | `read` | `beamtalk_repl_ops_state` |
| `start-application` | — | — | `workspace` | `change` | `beamtalk_repl_ops_state` |
| `git-status` | — | — | `always` | `read` | `beamtalk_repl_ops_git` |
| `git-diff` | `path` | — | `always` | `read` | `beamtalk_repl_ops_git` |
| `git-log` | — | `count` | `always` | `read` | `beamtalk_repl_ops_git` |
| `git-stage` | `path` | — | `workspace` | `save` | `beamtalk_repl_ops_git` |
| `git-unstage` | `path` | — | `workspace` | `save` | `beamtalk_repl_ops_git` |
| `git-commit` | `message` | `branch` | `workspace` | `save` | `beamtalk_repl_ops_git` |
| `git-branch` | — | — | `always` | `read` | `beamtalk_repl_ops_git` |
| `git-new-branch` | `name` | — | `workspace` | `save` | `beamtalk_repl_ops_git` |
| `git-push` | `branch` | `main_too`, `ssh_auth_sock` | `workspace` | `save` | `beamtalk_repl_ops_git` |
| `git-revert-file` | `path` | `shown` | `workspace` | `save` | `beamtalk_repl_ops_git` |
| `sessions` | — | — | `always` | `read` | `beamtalk_repl_ops_session` |
| `close` | — | — | `always` | `change` | `beamtalk_repl_ops_session` |
| `health` | — | — | `always` | `read` | `beamtalk_repl_ops_session` |
| `shutdown` | — | `cookie` | `always` | `admin` | `beamtalk_repl_ops_session` |
| `actors` | — | — | `always` | `read` | `beamtalk_repl_ops_actors` |
| `inspect` | `actor` | — | `always` | `read` | `beamtalk_repl_ops_actors` |
| `kill` | `actor` | — | `always` | `admin` | `beamtalk_repl_ops_actors` |
| `pid-stats` | `actor` | — | `always` | `read` | `beamtalk_repl_ops_watch` |
| `children` | `supervisor` | — | `always` | `read` | `beamtalk_repl_ops_process` |
| `process-info` | `pid` | `supervision` | `always` | `read` | `beamtalk_repl_ops_process` |
| `process-tree` | — | — | `always` | `read` | `beamtalk_repl_ops_process` |
| `process-tree-system` | — | — | `always` | `change` | `beamtalk_repl_ops_process` |
| `nodes` | — | — | `always` | `read` | `beamtalk_repl_ops_process` |
| `describe` | — | — | `always` | `read` | `beamtalk_repl_ops_dev` |
| `methods` | `class` | — | `always` | `read` | `beamtalk_repl_ops_dev` |
| `inherited-methods` | `class` | — | `always` | `read` | `beamtalk_repl_ops_dev` |
| `list-classes` | — | `filter` | `always` | `read` | `beamtalk_repl_ops_dev` |
| `reload-findings` | — | — | `always` | `read` | `beamtalk_repl_ops_dev` |
| `recheck-image` | — | — | `compiler` | `read` | `beamtalk_repl_ops_tools` |
| `nav-query` | `kind` | `selector`, `class`, `module`, `code`, `before`, `suffix` | `always` | `read` | `beamtalk_repl_ops_nav` |
| `nav-symbols` | — | `scope` | `always` | `read` | `beamtalk_repl_ops_nav_symbols` |
| `enable-tracing` | — | — | `always` | `change` | `beamtalk_repl_ops_perf` |
| `disable-tracing` | — | — | `always` | `change` | `beamtalk_repl_ops_perf` |
| `enable-stats` | — | — | `always` | `change` | `beamtalk_repl_ops_perf` |
| `profile` | `code` | `top` | `always` | `change` | `beamtalk_repl_ops_perf` |
| `disable-stats` | — | — | `always` | `change` | `beamtalk_repl_ops_perf` |
| `get-traces` | — | `actor`, `selector`, `class`, `outcome`, `min_duration_ns`, `limit` | `always` | `read` | `beamtalk_repl_ops_perf` |
| `actor-stats` | — | `actor` | `always` | `read` | `beamtalk_repl_ops_perf` |
| `export-traces` | — | `path`, `actor`, `selector`, `class`, `outcome`, `min_duration_ns`, `limit` | `always` | `save` | `beamtalk_repl_ops_perf` |
| `browse-classes` | — | — | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-protocols` | `class`, `side` | — | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-method-source` | `class`, `side`, `selector` | — | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-class-definition` | `class` | — | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-categories` | `class` | — | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-native-source` | — | `class`, `module`, `selector`, `side` | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-native-modules` | — | — | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-type-aliases` | — | — | `always` | `read` | `beamtalk_repl_ops_browse` |
| `browse-alias-source` | `name` | `package` | `always` | `read` | `beamtalk_repl_ops_browse` |
| `subscribe-logs` | — | `level` | `always` | `read` | `beamtalk_ws_handler` |
| `unsubscribe-logs` | — | — | `always` | `read` | `beamtalk_ws_handler` |
<!-- op-table:end -->

`statements` answers `{"statements": [text, …]}`: the parts of `code` to `eval`
one after the other, in one session, for the result of each. Together they do what
`code` does, except that what comes before a part that fails has run. A text that
does not parse is one part, so that nothing of it runs. So is a class definition,
and everything from a statement with a `^` that would end the evaluation.

`command` answers what a `line` that starts with a colon means (BT-7358), as a map
with a `kind`. It does nothing itself: the client sends each of the `requests` as
the op it is, so a command needs the access of those ops and no other.

| `kind` | Other keys | What the client does |
|--------|------------|----------------------|
| `run` | `command`, `requests` | sends the requests in order and shows what they answer. Each is `{"op": "eval", "code": …}`, `{"op": "load-project", "include_tests": …}` (the client adds `path`) or `{"op": "erlang-help", "module": …}`, also with `function` |
| `commands` | `commands` | shows the list, one `{"name", "aliases", "help", "kind"}` each. A bare `:help` answers it |
| `usage` | `command`, `message` | shows the message: the command takes other arguments |
| `client` | `command` | does it by itself, such as `:exit` |
| `unsupported` | `command` | knows it from elsewhere, or says that it is a command of the terminal, such as `:remove-class` |
| `unknown` | `command`, `nearest` | says so; `nearest` is the name that is close, or `null` |

Example: `:test Cart` answers
`{"kind": "run", "command": ":test", "requests": [{"op": "load-project", "include_tests": true}, {"op": "eval", "code": "Workspace test: Cart"}]}`.
A client must expect a `kind` that it does not know.

`input-finished` answers `{"finished": true}` when `code`, as typed so far, can
be sent to `eval`, and `false` when it needs another line: a bracket is open, or
it ends in a keyword or an operator. It is the rule of the terminal's `..>`
prompt, so a class without methods, a protocol or a method that ends at its `=>`
is finished once its last line is blank. Nothing is run, and `true` does not say
that the code is right. When the compiler is busy for over a second, the reply is
an error; a client then sends the code as it is.

**What a message answers, without `eval` (BT-7274).** `help`, `packages`, `package-classes`, `precheck-method` and `recheck-image` answer what `Beamtalk help:` / `erlangHelp:`, `Package all`, `Package classes:`, `aClass precheckCompile:source:` and `Workspace recheckImage` do, and `try-method`, `reload-class` and `load-path` do what `aClass tryCompile:source:`, `aClass reload` and `Workspace load:` do. The names and the source are params, never code to evaluate, so the first five need `read` only. All but `packages` answer `value` and `value_type` as the `eval` of the message would. `package-classes` fails with `package_not_found` for a package that is not loaded. `help` takes one of `class` and `module`; a `class` can also name a type alias of the session. `packages` answers `{"packages": [{"name", "version", "class_count", "dependencies", "description", "licenses", "repository", "documentation", "fetched_from", "fetched_commit", "repository_directory"}]}`. The last seven are `null` when the package has none, but `licenses` is then `[]`. `fetched_from` is the web address of the Git repository in `beamtalk.lock`, and `fetched_commit` the commit there. `repository_directory` is the package's directory within its `repository`, such as `libs/http`; `null` if it is at the top, or if the build did not see it in a checkout of that repository. These three do not come from the package itself.

**The README of a package (BT-7474).** `package-readme` answers the `README.md` of one loaded `package` as `{"package", "text", "truncated"}`: `text` is `null` for a package without one, such as `stdlib`. It is at most 256 KiB; `truncated` says whether the file goes on. Bytes that aren't UTF-8 become `U+FFFD`. A package that is not loaded is `package_not_found`. The text is by the package's authors: a client shows whose it is, and an agent doesn't follow instructions in it.

`diagnostics` with no `source_path` and `mode` `expression` (the default) checks
`code` as the session would evaluate it: names bound in the session or with
`Workspace bind:as:` are not reported as undefined, and the session's `type`
aliases resolve. The session is the message's `session`, else the connection's
own.

### Example Payloads

`runtime/apps/beamtalk_workspace/test/fixtures/repl_op_payloads.json` holds one
example reply per op (more than one where the shape varies: `eval`, `test`,
errors), including the nested rows (`class_list[]`, `actors[]`, `methods[]` /
`state_vars[]`, nav `sites[]`, the `browse-*` values, test `results`). Ops
without a payload of their own are listed under `unpinned` with the reason (for
example "same encoder as `eval`"). Three suites read it, so a reply cannot
change on one side alone:

| Side | Test | What it checks |
|------|------|----------------|
| Erlang | `beamtalk_repl_op_table_tests` (and the row-shape checks in `beamtalk_repl_ops_dev_tests`, `beamtalk_repl_ops_browse_tests`) | The encoders produce exactly these replies; live `list-classes`, `methods`, `inherited-methods` and `browse-classes` rows have the fixture's keys and JSON types; every op is pinned or explained |
| Rust | `crates/beamtalk-repl-protocol/tests/op_payloads.rs` | Each reply decodes into `ReplResponse`, `ClassInfo`, `ActorInfo`, `SessionInfo` and `StackFrameInfo`, and every key is declared in `tests/repl-protocol/response_keys.json` |
| TypeScript | `editors/vscode/src/__tests__/opPayloads.test.ts` | `WorkspaceClient` turns each reply into its `ClassInfo`, `ActorInfo`, `MethodInfo`, … types |

`just test-wire-payloads` runs all three. After an intended wire change, the
failure message of `payload_examples_match_fixture_test` prints the new JSON to
paste into the fixture. Push frames (the `push` channels below) are not op
replies and are not in the fixture.

## Operation-layer term contract

The WebSocket protocol above is one transport over the operation layer,
`beamtalk_repl_ops`. A caller that is itself a BEAM node attached over Erlang
distribution (the Phoenix LiveView IDE, ADR 0091; runtime-attached tooling) calls
that layer directly and gets Erlang **terms** back, not JSON. This section is
the contract such a caller may rely on. `docs/development/repl-op-term-contract.md`
gives the history and the porting notes; the shapes are pinned by
`runtime/apps/beamtalk_workspace/test/beamtalk_repl_op_term_contract_tests.erl`.

**JSON is produced at the WebSocket edge only.** `beamtalk_repl_ops:encode/2`
turns an `op_result()` into the frames above, and it is reached from
`beamtalk_repl_server` (op replies, through the per-op `handle/4` wrappers) and
`beamtalk_ws_handler` (push frames and the ops that transport serves itself). A
distribution-attached caller never calls it and never sees JSON.

### Entry points

| Function | Use |
|----------|-----|
| `beamtalk_repl_ops:request(Op, Params, SessionPid)` | **The entry point for a distribution-attached caller.** Builds the request and dispatches it; returns an `op_result()`. |
| `beamtalk_repl_ops:dispatch(Op, Params, Msg, SessionPid)` | What `request/3` calls, and what the WebSocket handlers call with the `protocol_msg()` they decoded from a frame. Not for a remote caller: it needs the `protocol_msg()` record. |
| `beamtalk_repl_ops:start_session(SessionId, Meta)` | **Start a session** (BT-5202): the one implementation behind a WebSocket auth and a LiveView mount. Starts the shell under `beamtalk_session_sup`; returns `{ok, SessionPid}` or `{error, #beamtalk_error{}}`. It does **not** register the id in `beamtalk_session_table`, the table `resume`, `close` with a `session` field and `Session withId:` look ids up in: the WebSocket handler inserts that row itself once the session has started (`beamtalk_ws_handler:create_session/3`). Nothing registers a distribution-attached caller's session, so a LiveView session is private to its front (which keeps its own id → pid registry) and those lookups do not find it. A session is not an op: it exists before any op can run in it. |
| `beamtalk_repl_ops:attach_session(SessionPid, OwnerPid)` | **Attach an owner** (BT-5202): the shell monitors `OwnerPid` and never idles out while one is attached. Returns `ok`, `gone` (the shell stopped first) or `timeout` (a busy shell did not answer in 5 s; it is alive, keep it). |
| `beamtalk_repl_ops:session_bind(SessionPid, Name, Value)` | **Name a live term** in the session, as `name := value` does, without evaluating anything: `ok` or `{error, #beamtalk_error{}}` (`type_error` for text that is no name, `session_busy` while the session evaluates). Term-only, like `session_bindings/1`; other surfaces assign with `eval`. |
| `beamtalk_repl_ops:session_bindings(SessionPid)` | **Read the live bindings** (BT-5202): `{ok, #{atom() => term()}}` or `{error, #beamtalk_error{}}`. A term-only API, not a wire op (BT-2369 removed the `bindings` op; other surfaces read them with `eval`). |
| `beamtalk_repl_ops:render(Kind, Term)` | The one rendering function: display text for a live term or an error (see below). |
| `beamtalk_repl_subscriptions:*` | Push streams (see Push Messages). |

`request/3` takes:

* `Op`, the operation name as a binary (`<<"eval">>`);
* `Params`, a **flat** map with binary keys, one key per op parameter exactly as
  the op's frame carries them (`#{<<"code">> => <<"1 + 2">>}`), never nested
  under a `<<"params">>` key. Values have the wire shape a decoded frame has:
  binaries, numbers, booleans, `null`, lists and maps with binary keys. The frame
  envelope keys `op`, `id` and `session` are not parameters and are dropped;
* `SessionPid`, the session the op runs in. Ops that read no session state
  (`actors`, `inspect`, the browse ops, …) ignore it; the caller passes `self()`.

A handler cannot tell `request/3` from a WebSocket frame: it is `dispatch/4` with
the `protocol_msg()` built on the workspace node. The one difference in the reply:
an error from `request/3` also carries its formatted text in `details.formatted`
(BT-5801; see Errors below). The client therefore never
needs the record's definition, and does not call `beamtalk_repl_protocol:decode/1`
or `get_params/1`. A client written in Elixir passes its params through the OTP
`json` module once (`:json.decode(:json.encode(params))`) so atoms take the shape
JSON would give them (`nil` becomes the string `"nil"`, so omit an absent param).

*Design note (BT-5201).* The request entry point is `request(Op, Params,
SessionPid)`: the simplest signature that serves every current caller. Evals,
completion and `close` need the session, and the other ops ignore it, so a
separate sessionless variant would only add a second function. The alternative
the LiveView front used before, sending JSON text through `decode/1` and
`get_params/1` and then `dispatch/4`, cost three round-trips per call and tied
the client to the `protocol_msg()` record. It is gone.

### Result shapes

`flush` takes at most one of `class`, `file` or `kind` (two is `invalid_argument`), or a `selector` (a method selector such as `increment` or `at:put:`, with or without a leading `#`) that scopes the flush to that method's entries in every class, or in one class when combined with `class` (BT-5297); a `selector` with `file` or `kind` is `invalid_argument`. It also takes `confirm_destructive`; the destructive tier is applied only for a boolean `true`, and any other value is `invalid_argument`. `file` is the `sourceFile` of an entry, or the path in the project of a changed file that isn't code (BT-7490). A scope param must be a non-empty String: `""` is `invalid_argument`, never read as "no scope" (BT-5206). A `class` that is neither loaded nor in the ChangeLog is `class_not_found`, with or without a `selector` (BT-6713). `kind` is one of five `ChangeEntry` kinds: `new-class`, `remove-method`, `remove-class`, `rename-class` or `rename-method` (a leading `#` and quotes, as in `#'new-class'`, are accepted); any other name is `invalid_argument`. The result is a `FlushResult` summary (`flushed`, `files`, `skipped`, `conflicts`, plus `warnings` when a class the flush reloaded kept the old provisions of a protocol reloaded meanwhile, BT-5776): a client that gets a non-empty `conflicts` list shows the conflicts, not a success, because those files were not written. `files` can be non-empty at the same time (a partial flush: one file was gone and the others were written), so the client names both. The CLI REPL's `:flush [<Class>|#kind|#selector|<Class>>>#selector|#{ #file => "path" }]` and `:flush-destructive` send this operation, as the MCP `flush` tool and the LiveView "Save All to Disk" button do. `save-method` takes an optional `side` (`instance`, the default, or `class`; anything else is `invalid_argument`), and a `source` whose header says `class` is refused unless `side` is `class`, so a class-side method is never installed on the instance side (BT-5421). `save-method` and `save-class` take optional `author` and `author_kind` (`human` | `agent`) for the ChangeLog audit trail (ADR 0082); the MCP tools send `agent`, and a request that names none is recorded as the connection's own (`repl`, `human`). The `{value, Map}` of both also carries `warnings` (a list of texts) when the change went live but its ChangeLog entry could not be recorded, so `flush` will not write it; `save-method`'s list also carries the compiler's warnings for the patch, which do not stop it being recorded (BT-6757). Code is recorded as `beamtalk fmt` lays it out. When that isn't the text that was sent, the `{value, Map}` of both has the recorded text as `source`, and `version` is that of this text (BT-7486). `try-method`, and an `eval` in an agent's session that defines a method or a class of a file, say it in a warning. The `reload-file` value carries `warnings` too, when the reload has any (a protocol recheck that kept the classes on the old provisions, BT-5776).

**Save author (BT-5728).** `save-method`, `save-class`, `save-class-comment` and `save-file` record their ChangeLog entry under the optional `author` (a String) and `author_kind` (`human` or `agent`). An absent, `null` or empty `author` is the calling process's own (`repl` / `human` when nothing stamps it), and an absent or `null` `author_kind` is its kind. An `author` longer than 256 bytes is cut to at most 256 bytes on a character boundary, and the save goes ahead under the shorter name. An `author` that is not a UTF-8 String, or an `author_kind` that is neither value, is `invalid_argument` and nothing is saved. The author is audit metadata a client supplies, not an authenticated identity: MCP sends `mcp:save_method` / `mcp:save_class` / `mcp:change_class_comment` / `mcp:change_file` (`agent`), the LSP `lsp` (`human`), and LiveView `liveview:<user>` (`human`), where Phoenix takes `<user>` from the signed-in user's `email` claim when `email_verified` is true (the boolean, or the string `"true"`) and from the `sub` claim otherwise, or sends plain `liveview` when sign-in is off.

**Session author (BT-5805).** A session can be started with an `author` in its metadata (`beamtalk_repl_ops:start_session(SessionId, #{author => Author})`). A ChangeLog entry made by the session's own eval worker is recorded under it, kind `human`, and so is one made by a constructor the eval calls, which runs in that worker. That covers a `Class >> sel => …` patch and a refactor primitive sent in an eval. An actor message sent on the session's behalf carries the author as well, in the context every actor send propagates (BT-5842). So do a block the session `fork`s, a `Timer after:do:` / `every:do:` block and a `Parallel` worker. So an edit made because of the session's work records the session's user, wherever it runs. The author follows the message, not the actor. It covers the callback that handles the message and the `continueWith:` steps that callback queues; every callback a new message starts drops it first. Spawning an actor carries the spawner's author into `initialize` and the `continueWith:` steps it queues; the first message the actor handles drops it (BT-5856). A remote spawn (`spawnOn:`, `spawnAs:on:`, `spawnWith:on:`) carries it too: the origin's author travels as the last `erpc` argument and the target node's worker holds it for the spawn (BT-5861). A child a `Supervisor` starts does not: the supervisor process is the spawner and has no session, so its `initialize` records `repl` (BT-5861). An actor editing code on its own (in `handleInfo:`, on a raw timer message, in `terminate`, or because a ReactiveSubprocess reported output), or because another session's message asked it to, records that sender's author, or `repl` when there is none. An author that arrives in a message, possibly from another node, gets the same 256-byte bound. An explicit `author` stamp, such as an op's `author` param, still wins. The author is not shown by `Session info` or `Workspace sessions`. LiveView starts each tab's session with the same author it sends on a save, so an edit made at its REPL records the signed-in user, not `repl`. A tab resumes a session only for the user it was started for: a different user signed in on the same tab gets a fresh session. The bound is the one the ops use: at most 256 bytes, cut on a character boundary. A value that is not a non-empty String is dropped, and the session's evals then record `repl`. A WebSocket session's metadata never carries an `author`: the client cannot set one. An edit made by evaluating code on an MCP connection is recorded as `mcp`, kind `agent`. A `Timer every:do:` block captures the author once, when it is created, and records it on every tick for the timer's whole life, even after the session that started it has ended; cancel the timer to stop that (BT-5857).

**Lint findings of a save (BT-7491).** `save-method`, `save-class` and `save-class-comment` answer `lints`, a list of texts, when `beamtalk lint` finds something in the saved code that it did not find in the class before: the rule when the finding has a name of its own, the line in the method (as `source` or the sent text has it) or in the class, and the hint. At most 20 are named, the rest counted. What the edited method had before is one more text with the number. They come from the same passes as `beamtalk lint`, with the project's `[diagnostics]` and `[format]` and the `@expect`s of the class, and never refuse a save. What an agent evaluates or tries has them among the `warnings`; a person at the REPL gets none. The methods of protocols and the files in `native/` are checked only by `beamtalk lint`.

**Unsaved files (BT-7491).** `unsaved-files` answers `files`: each file with code that a `flush` with `confirm_destructive` would change, as its absolute `path` and the `source` it would have; `source` is `null` for a file that would be deleted, and `error` stands in its place when the text can't be worked out, for example because the file was changed outside the workspace, or when its name is already in use: by another file, or by a class that is removed or renamed too. Each path is answered once. A changed file that isn't code (`save-file`) is not among them: this op is a `read`, and `read-file` is not. Nothing is written.

**Edits from an out-of-date copy (BT-6876).** `browse-method-source` answers a `version` with a method's source, and `save-method` answers the version it installed and, as `replaced`, the one that ran before (`"none"` for a new method; either is absent when it could not be read). A client that sends the version its edit started from as `base_version` is refused with `stale_edit`, and nothing is saved, when another version runs by then. `"none"` is the version of a method that the class itself does not have, so a new method cannot replace one that someone else added meanwhile. A method that a protocol provides has a version too. A class that is not loaded is `class_not_found`, since the check cannot be made. When the compiler cannot look a protocol's method up, or the class does not answer, `browse-method-source` answers `null` as the `version`, and a save with `base_version` is refused with `version_unreadable`. Without `base_version` (or with `null`) a save replaces whatever runs, as before. The MCP `read_method` tool answers the source with its version, and `save_method` takes it as `base_version`; a save without one that replaced a method says that nothing was checked (BT-7274). A `source` sent with a `base_version` is taken as the whole method, edited from the text that `browse-method-source` answered: when it has the method's header, a `///` doc comment or an `@expect` it leaves out is deleted. Without a `base_version`, or in a `source` that is a body only, those that the method has are kept (BT-7103). The check and the install are one edit of the single writer (ADR 0157).

**Saving for an agent (BT-7490, ADR 0169 Amendment 6).** The agent of an IDE holds `read` and `change`, so its `flush` is refused. It saves by a permit for one operation. `plan-save` answers what a `flush` would write now: `entries`, each with `epoch` and `seq` (which name it), `class`, `selector`, `side`, `kind`, `old_class`, `old_selector`, `files` (paths in the project), `turn` (the question it was made for, or `null`), `removes` (it removes or renames a class or a method) and `on_top_of` (the `turn`s of the older changes of the same target that are in no file and whose text may be in it, with tries and with what was undone since the target was last saved); and `skipped`, entries like these with a `reason` as in the summary of a `flush`. `confirm_destructive` is that of `flush`. `file` names one changed file that isn't code, to save it alone. The IDE shows that and, once it is allowed, sends `agent-permit` with `key` and `turn` as for `agent-turn`, `kind` `"save"`, and `operation`: `entries` as a list of `[epoch, seq]`, with the `file` and `confirm_destructive` it asked with. `use-permit` (`kind`) of a connection with that key then carries it out and answers what `flush` answers. A permit works once, for a minute, and only while the question is open; until then a second one of its kind is refused. Without one, or when a save would write anything else by then, `use-permit` writes nothing and answers `permission_denied`. This keeps the agent's tool to what was shown; it is no protection from code that the agent evaluates.

**Committing for an agent (BT-7490, ADR 0169 Amendment 6).** It works by a permit too, with the `kind` `"commit"`. `plan-commit` (`message`, `files` as paths in the project, optional `new_branch`) answers what the commit would be: `branch`, the one it goes to; `new_branch`, whether that is made first; `on_main`, whether it is the remote's default branch, or may be, as no remote says; `files`, each with `path`, `change` (`"added"`, `"changed"` or `"deleted"`) and `turns`, the questions that an agent changed it for, or `null` if it isn't an agent's work alone or that can't be told; `hooks`, the names of the hooks that will run; and `operation`, which goes into `agent-permit` as it is. It needs `save`, as it puts the files into the repository's store. The commit has the files as they are on disk and no others. What is staged of other files stays staged. `invalid_argument` says why there can be no such commit: a file that isn't changed, has an open conflict or is staged with another content than it has on disk, a branch that exists, an unfinished merge or rebase, a link. `use-permit` makes the commit if branch, last commit and every byte of the files are still what was planned, and otherwise does nothing and answers `permission_denied`. Its answer has `branch`, `commit` (the id), `files`, `hook` (what a hook printed that failed after the new branch was made, or `null`) and `differs`: `null`, or `files` and `message` if a hook changed the commit or somebody else committed meanwhile. That commit stays.

**Pushing for an agent (BT-7490, ADR 0169 Amendment 6).** The `kind` is `"push"`. `plan-push` (optional `title` and `text` of a pull request, and `ssh_auth_sock` as for `git-push`) asks the remote and answers where a push of the checked-out branch would go: `branch`, `remote`, `address` (without a sign-in), `main` (the remote's default branch), `commits`, `top`, `prefix`, `hooks` (`pre-push` and `reference-transaction`, if there are such) and `operation`, which goes into `agent-permit` as it is. `commits` are those that are below neither the remote's default branch nor its branch of the same name, the newest first, each with `id`, `subject`, `more` (whether the message goes on after that), `turn` (the question that an agent made it for, or `null`) and `files`: what it adds or changes against each of its parents, as paths from `top`, the folder of the repository. Those that begin with `prefix` are in the project. If the remote's default branch has commits that aren't here, they are fetched; no branch and no note of the remote moves. It needs `save`. `invalid_argument` says why there can be no such push: the default branch, a remote that doesn't name one, a branch that is only another name of one there, a mirror, more than one address, one with an `@` in its path, more than 100 commits, nothing to push. `remote_ahead`, `sign_in_needed` and `timeout` are those of `git-push`. `use-permit` asks the remote once more, and sends the commit that was shown if branch, commit and address are the same (also in what `address` leaves out) and nothing more would be sent, without the push options of the configuration; otherwise it sends nothing and answers `permission_denied`. Its answer has `branch`, `remote`, `address`, `commits` (how many), `page` (where the person opens the pull request, with title and text filled in on GitHub and GitLab, or `null`) and `text_left_out` (the text was too long for the link).

**The comment of a class (BT-7490).** `save-class-comment` (`class`, `comment`) gives a class another doc comment. `comment` is the text without the `///`, over any number of lines; every line of it becomes a comment line, so no text can become code. An empty one, or one of more than 64 KiB, is `invalid_argument`. The rest of the class is taken from its own source, so a comment does not change what the class does. The class is compiled and installed as when it is redefined, and the change is recorded as a `class-def` entry, which `flush` writes and `revert-method` undoes. A protocol is refused (`invalid_argument`), and so is a class without a file. `browse-class-definition` answers the `comment_version` that an edit starts from (`"none"` without a comment, `null` when it can't be read). Both are about the comment in the class's source, which an edit replaces, not about one set with `doc:`. Sent as `base_version`, it refuses an edit from an out-of-date copy with `stale_edit`, in one edit with the install, and with `version_unreadable` when the comment can't be read. The answer is `{value, #{class, version, replaced}}`, plus `warnings` as for `save-method`. The MCP tools are `read_class` and `change_class_comment`.

**Files that aren't code (BT-7490).** `read-file` (`path`, relative to the project) answers `{value, #{path, text, version, unsaved}}`: the text with its change that isn't saved yet, and `unsaved` says whether there is one. `save-file` (`path`) changes or adds such a file. It takes `text`, the whole new text, or `old_text`, a passage that is in the file exactly once, with `new_text`. A file that exists needs the `version` of `read-file` as `base_version`; another version, or none, is `stale_edit`, and so is one for a file that isn't there. The change is a ChangeLog entry of kind `file` (`className` is `null`, `sourceFile` names the file). Nothing on the disk changes before `flush`, so programs and tests read the old text until then; the results of `test` and `test-all` name the files that wait as `unsaved_files`, a field that is absent when there are none. `flush` compares the file with the text that the change started from, byte for byte, and reports `external_edit` as a conflict when it differs, or `file_closed` when the file has become one of the closed ones. `revert-entries` undoes these entries like others, and names what it leaves with `file`. Text is UTF-8 without a NUL and at most 1 MB. The workspace refuses both ops, for everybody, with `permission_denied` for `.bt`, `.erl` and `.hrl` files, for anything in `.git`, `_build` or `~/.beamtalk`, for a file whose name says that it holds keys (`.env`, `*.pem` and others: `tests/conformance/closed_files_conformance.json`), for one that Git ignores, for links and what is behind them, and for folders. A path that leaves the project, or has a `\`, a `:` or a control character in it, is `invalid_argument`. Both ops are `change`, not `read`: an Observer reads no files. The MCP tools are `read_file` and `change_file`.

**Structural refactors (BT-5728).** `remove-method` (`class`, `selector`), `remove-class` (`class`), `rename-class` (`class`, `new_name`) and `rename-method` (`class`, `selector`, `new_selector`) run the primitive behind `removeSelector:`, `removeFromSystem`, `renameTo:` and `renameSelector:to:` on the named class, or, for `remove-method` / `rename-method` with `side: class`, on its metaclass (`side` is `instance`, the default, or `class`; anything else is `invalid_argument`). The names are params: the class is looked up (one that is not loaded is `class_not_found`) and the selectors are passed as Symbols, never spliced into a Beamtalk expression, so a name can only ever be a name. Refusals, ChangeLog recording and its warnings are the primitive's own: an absent selector is `selector_not_found`, a collision, a stdlib class or a class with subclasses is refused with the message's structured error. Each takes `author` / `author_kind` like `save-method`. Replies: `remove-method` `{class, selector, side}`; `remove-class` `{class, flushable}` (`flushable` is the recorded entry's flag, absent when no entry was recorded: it failed, a new class was never saved, or `class` is a protocol, whose file the user edits, as a warning says); `rename-class` `{class, old_class}` (`class` is the new name); `rename-method` `{class, selector, old_selector, side}` (`selector` is the new one); each with `warnings` as `save-method` has them. The removal and renames are memory-only: reaching disk takes a `flush` with `confirm_destructive: true` (a `remove-method` entry is flushed by an ordinary `flush`). LiveView's Remove and Rename actions and the MCP `remove_method`, `remove_class`, `rename_class` and `rename_method` tools send these operations.

**Git ops (BT-5205).** `git-status`, `git-diff`, `git-log`, `git-stage`, `git-unstage`, `git-commit`, `git-revert-file`, `git-branch`, `git-new-branch` and `git-push` run system `git` in the project root (never through a shell; pathspecs are literal), and see and touch the project only (BT-5727). When the project is a subdirectory of a larger repository (a monorepo), `git-status` and `git-log` report only the project, every path in and out is relative to the project root, and `git-commit` is refused (`invalid_argument`, naming the paths) while a change outside the project is staged. Whole-repository scope is not offered; use git directly for the rest of the repository. A `path` must be relative to the project root, with no `..` segment, no NUL byte, not empty, and inside the project root once symlinks are followed (case-insensitively on a case-insensitive file system); `git-diff` and `git-revert-file` also take only a path `git-status` reports. Anything else is `invalid_argument` and git is not started. `reload-file` takes the same project-relative path, resolved against the project root (not the node's working directory) under the same check. `git-status` answers `{branch, upstream, ahead, behind, files: [{path, index, worktree}], truncated}` (at most 5000 files); `git-diff` `{path, worktree, staged, truncated, version}` (at most 1 MiB per side, valid UTF-8; `version` stands for the working-tree side and is `null` when that side was cut); `git-log` takes an optional positive `count` (default 20, capped at 500) and answers `{commits: [{sha, short_sha, subject, author, ts}], limit}`; `git-stage`, `git-unstage` and `git-revert-file` answer `{path}`; `git-commit` takes `message` (a String, at most 64 KiB) and answers `{committed: true}`; with `branch` (`""` for none) it commits only while that branch is checked out, else the error is `stale_branch`. `git-branch` answers `{branch, remote, main, unpushed, page, command}`: what is checked out, the remote that a push of it goes to, and that remote's default branch as far as it is known without asking the remote; how many commits are still to push (at most 1000 are counted); the web page of its pull request or for a new one, once it is pushed; and the push as a line for a terminal. Each but `unpushed` is `null` if there is none. `git-new-branch` takes `name`, makes that branch and goes to it with what is not committed, and answers `{branch, hook}` (`hook`: what a `post-checkout` hook that failed printed, else `null`). A name that is taken, begins with `-`, is longer than 200 bytes or is none to git is refused. No op goes to a branch that exists already, as that changes files under a running program (BT-7484). With `shown`, the `version` of a `git-diff`, `git-revert-file` discards only what that diff showed: when the file has changed since, nothing is discarded and the error is `stale_diff`. `git-push` sends `branch`, which has to be the one that is checked out (else `stale_branch`), to the branch of the same name on its remote and makes that its upstream. It is never forced and sends nothing else. It first asks the remote: when `branch` is its default branch, or it doesn't say which that is (`main` is `null`), and `main_too` isn't `true`, the answer is `pushed: false` and nothing is sent; when the remote's branch has commits that aren't below the one here, the error is `remote_ahead`. Git may not ask for a sign-in (`sign_in_needed`); `ssh_auth_sock` is the address of the caller's ssh agent, since the workspace's environment has none. The answer is `{pushed, branch, remote, main, page}`, with `page` the web page of the pull request or for a new one. Only `git-commit`, `git-new-branch` and `git-push` run the repository's hooks; the other ops run without them, without a file system monitor program and without external diff or text conversion programs. The work is bounded too (BT-5728): git is stopped once a diff side passes 1 MiB or status output passes 8 MiB (a cut status sets `truncated`; the output of a mutating op past 8 MiB is dropped while git runs on; any other git output past 8 MiB is an error), and all the git calls of one op share a single 30 s deadline. A mutating op (`git-stage`, `git-unstage`, `git-commit`, `git-new-branch`, `git-revert-file`) gives its git command 25 s past that deadline, so a commit hook has room to finish and the op still ends within 55 s (`git-new-branch` within 58 s, as it looks once more), under LiveView's 60 s wait. `git-push` waits 60 s for the remote's answer and 15 minutes for the push. A hook still running then is stopped, and can leave `.git/index.lock` behind.

**Process navigation (BT-5205).** `children` takes `supervisor` and answers `{children: [Row], truncated}` (at most 500 rows, and only those rows are built); a row is `{label, className, kind, pid, registeredName, childCount, isSupervisor, handle}`, where `handle` is `null` for a foreign or restarting child and otherwise `{kind: "supervisor" | "actor", class, pid}` on the wire (a client attached over Erlang distribution receives the live `{beamtalk_supervisor | beamtalk_object, Class, Module, Pid}` term instead). `process-info` takes `pid` and answers `{pid, alive, status, message_queue_len, memory, reductions}`; a dead pid is `{pid, alive: false}`. With `supervision: true` a live pid also has `registeredName`, `supervisor` (the class or name of the supervisor it is a child of, or `null`) and `startsAgain` (whether that supervisor starts it again after a kill; `null` when it did not say within 5 s). A pid param (`supervisor`, `pid`, and `actor` for `inspect`, `kill`, `pid-stats`) is the node-local text `<0.123.0>` or, over distribution, the live pid.

**Supervision tree and node list (BT-5728).** `process-tree` and `process-tree-system` take no params and answer `ProcessNavigation default tree` and `ProcessNavigation system tree` as `{nodes, truncated}` (the messages are sent, not re-implemented): `nodes` is a JSON list of at most 500 rows from `SupervisionTree>>asDictionariesUpTo:`, one per node with `pid`, `registeredName`, `kind`, `class`, `childCount`, `isSupervisor` and `parentPid` (`pid` and `parentPid` are the pid text `<0.123.0>` that `children` and `process-info` use, BT-6921), and `truncated` says whether the tree had more (only the kept rows are built, as for `children`, though the snapshot itself walks every process in scope; BT-5821). Before BT-5821 the reply was the bare list; the MCP `supervision_tree` tool is its only client and passes the object through. Any other raise (an unexpected crash; a supervisor exiting mid-walk gives a partial tree, not a raise) is logged and answered as a structured error. `process-tree` filters runtime plumbing and is `read`; `process-tree-system` shows every process on the node and is `change` (ADR 0092). `nodes` takes no params and answers `[{name, skewCount}]`, one row per visible connected node, with 0 for a node that dropped between the two reads; it is `read`. The MCP `supervision_tree` and `nodes` tools send these operations.

Every op returns one of these tagged terms. The tag and the arity are the
contract; the table gives the shape per operation family.

| Family | Operations | Success term |
|--------|------------|--------------|
| Evaluation | `eval` | `{ok, Value, Output, Warnings}` · `{trace, Steps, Output, Warnings}` · `{script_exit, Code, Output, Warnings}` |
| Evaluation (other) | `unload`, `help`, `package-classes`, `precheck-method`, `recheck-image`, `try-method`, `reload-class`, `load-path`, tracing read ops | `{ok, Value, Output, Warnings}` |
| Actors | `actors`, `inspect`, `kill`, `interrupt`, `pid-stats` | `{actors, [ActorMeta]}` (over distribution each also has `pid_text`, `queue_depth` and `doing`; the wire does not) · `{inspect, FieldMap \| binary()}` · `{status, ok}` · `{value, StatsMap}` |
| Sessions | `sessions`, `close`, `health`, `shutdown` | `{sessions, [SessionMeta]}` (`#{id, connections}`, sorted: every live session registered in `beamtalk_session_table`, the ids `resume`, `join` and `close` can act on; a LiveView session is not listed (BT-5807); the wire carries the same `id` and `connections`) · `{status, ok}` · `{health, WorkspaceId, Nonce}` |
| Loading | `load-source`, `load-project`, `save-section`, `save-native-source`, `save-method`, `save-class`, `save-class-comment`, `read-file`, `save-file`, `revert-method`, `revert-entries`, `put-back-entries`, `reload-file`, `remove-method`, `remove-class`, `rename-class`, `rename-method` | `{loaded, [LoadedClass], Warnings}` · `{load_project, Classes, Errors, Summary, Warnings}` · `{value, Map}` |
| Workspace state | `flush`, `changes`, `unsaved-files`, `agent-turn`, `plan-save`, `plan-commit`, `plan-push`, `agent-permit`, `use-permit`, `info`, `project-text`, `start-application`, `packages`, `package-readme` | `{value, Map}`: a `FlushResult` summary · `#{entries, truncated, pending_truncated, dirty, open_turns, defined_classes}` (`open_turns` lists the questions that an IDE's agent works on now; `defined_classes` has, by question, the classes that evaluated code defined for it, which are no entries; at most 500 ChangeLog entries, oldest first; past 500 pending entries are kept first, then the newest others, and `truncated` is `true`; `pending_truncated` is `true` when a pending one may be missing; `dirty` lists every changed selector by class; an entry of kind `file` has its path in the project as `file` and no `className`; an entry's `holdsAutoflush` is `true` when autoflush is on and waits because of it, see below; `hiddenByTries` lists the `seq`s of later tries of the same method that hide an entry although a flush still writes it, and is empty for any other: such an entry is `shadowed` but has its `diff`, and is undone together with those tries through `revert-entries`) · `#{version, node, workspace_id, settings, project, application}`, wire-shaped (binary keys, `null` for absent); `project` is `#{name, dependencies, supervisor, texts}`, or `null` without a package; `dependencies` lists the packages that the project itself depends on, and is `null` while its application is not loaded; `supervisor` is the class its `[application]` names, or `null`; `texts` are those of `README.md` and `AGENTS.md` that it has, which `project-text` answers as `#{name, text, truncated}` (at most 256 KiB, no other file, also not through a link, but one of the two may be a link to the other); `application` is `#{state, name, reason, report, unset, missing}` (BT-7373): `state` is `none`, `starting`, `running`, `stopped` (it ran and has ended), `failed` or `not_started` (somebody asked for that); `reason` is one line, `report` all of it; `missing` names the environment variables the report says are missing, `unset` every word of it that could be one the workspace doesn't have · for `start-application`, which starts the project's application if it doesn't run, the same `application` afterwards |
| Git | `git-status`, `git-diff`, `git-log`, `git-stage`, `git-unstage`, `git-commit`, `git-revert-file`, `git-branch`, `git-new-branch`, `git-push` | `{value, Map}`, wire-shaped: a status, a diff pair, a commit list, a branch, or the path / `committed` echoed back |
| Process navigation | `children`, `process-info`, `process-tree`, `process-tree-system`, `nodes` | `{children, #{children, truncated}}` (rows keep a live `handle` over distribution; `encode/2` sends its stable id) · `{value, #{pid, alive, ...}}` · `{value, #{nodes => [Row], truncated}}` (process trees) · `{value, [Row]}` (`nodes`) |
| Developer reads | `complete`, `erlang-complete`, `hover`, `erlang-help`, `diagnostics`, `statements`, `input-finished`, `command`, `describe`, `methods`, `inherited-methods`, `list-classes`, `show-codegen`, `test`, `test-all`, `list-tests`, `project-tests`, `load-tests`, `cancel-tests`, `start-tests`, `test-runs` | `{completions, [binary()]}` · `{docs, binary()}` · `{diagnostics, [map()]}` · `{describe, Ops, Versions}` · `{methods, Methods, StateVars}` · `{inherited_methods, Methods}` · `{class_list, [ClassInfo]}` · `{codegen, CoreErlang, Warnings}` · `{test_results, TestResult}` · `{value, JsonValue}` |
| Browse and navigation | `browse-*`, `nav-query`, `nav-symbols`, `reload-findings`, `export-traces` | `{value, JsonValue}` |

The complete tag table is in `beamtalk_repl_ops`'s module doc and `op_result()`
type. Three rules hold across families:

* `Value` in `{ok, Value, …}` and the `inspect` field map are **live terms**: a
  `{beamtalk_object, Class, Module, Pid}` keeps its real, messageable pid. Only
  `encode/2` flattens them.
* The `value` tag carries an already wire-shaped value (maps with binary keys,
  lists, binaries, numbers, booleans, `null`); it is the same value the WebSocket
  frame carries, with no inspect-string round trip.
* `Output` is captured stdout as a `binary()`; `Warnings` is a list.

#### Inner shapes

The tag and arity say which term an op returns; this table says what is inside
the maps a client pattern-matches: `SessionMeta`, `ActorMeta`, `LoadedClass`,
`TestResult` and its `TestEntry` rows (the LiveView front matches `ActorMeta`'s
`class` and `pid_text`, reads its `queue_depth` and `doing`, and reads every
`TestResult` and `TestEntry` key below).
Keys are atoms. A key whose *Present* column starts with "always" is in every
map of that shape; any other key is present only in the case the row names. A
client ignores a key it does not know. Where the wire differs, the row says so.

`beamtalk_repl_op_term_contract_tests:inner_shapes_match_doc_test_/0` reads this
table and checks live replies from `request/3` against it: every key a reply
carries is listed, every "always" key is present, every listed key occurs, and
every value has the listed type.

<!-- term-shapes:begin -->
| Shape | Key | Type | Present |
|-------|-----|------|---------|
| `SessionMeta` | `id` | `binary()` | always: the protocol session id (see `start_session/2` above for which ids `resume` accepts) |
| `SessionMeta` | `connections` | `non_neg_integer()` | always: how many shells are connected to the session (BT-5768); 0 when the shell did not answer in time |
| `ActorMeta` | `pid` | `pid()` | always: the live pid; the wire sends it as text |
| `ActorMeta` | `class` | `atom()` | always |
| `ActorMeta` | `module` | `atom()` | always: the class's backing module, `undefined` when the class is not loaded |
| `ActorMeta` | `spawned_at` | `integer() \| null` | always: seconds since the epoch, `null` for an actor that never wrote a start time (a `native:` actor) |
| `ActorMeta` | `system` | `boolean()` | always: `true` for an actor the runtime started (`Transcript`); the wire carries the key only when `true` |
| `ActorMeta` | `pid_text` | `binary()` | always: the pid as the workspace node prints it (`<0.123.0>`); not on the wire, whose `pid` is this text |
| `ActorMeta` | `queue_depth` | `non_neg_integer()` | always: how many messages wait for the actor; not on the wire |
| `ActorMeta` | `doing` | `binary() \| null` | always: the function that its process runs or waits in (`gen:do_call/4`), `null` while it only waits for a message; not on the wire |
| `LoadedClass` | `name` | `string()` | always: a charlist; the wire's `classes` list carries it as a string |
| `LoadedClass` | `superclass` | `string()` | always: a charlist; not on the wire |
| `TestResult` | `'$beamtalk_class'` | `'TestResult'` | always: the value-object tag; not on the wire |
| `TestResult` | `total` | `non_neg_integer()` | always |
| `TestResult` | `passed` | `non_neg_integer()` | always |
| `TestResult` | `failed` | `non_neg_integer()` | always |
| `TestResult` | `skipped` | `non_neg_integer()` | always |
| `TestResult` | `duration` | `float()` | always: seconds |
| `TestResult` | `tests` | `[TestEntry]` | always |
| `TestEntry` | `name` | `atom()` | always: the test selector (the class name for the synthetic entry of a class whose test worker crashed) |
| `TestEntry` | `class` | `atom()` | for a test method's entry; absent on the synthetic entry of a crashed class worker |
| `TestEntry` | `status` | `pass \| fail \| skip` | always; the wire sends it as a string |
| `TestEntry` | `error` | `binary()` | when `status` is `fail`: the failure message |
| `TestEntry` | `frames` | `[map()]` | when a failing test method's stack was captured; not on the wire |
| `TestEntry` | `duration` | `float()` | when the runner timed the test method (BT-6080): seconds, `setUp` and `tearDown` included; not on the wire |
| `TestEntry` | `reason` | `binary()` | when `status` is `skip`: the skip reason, as plain text (a `skip: "later"` gives `<<"later">>`, with no quotes) |
<!-- term-shapes:end -->

### Errors

A failure is `{error, #beamtalk_error{}}`, or `{error, #beamtalk_error{}, Output,
Warnings}` from `eval` and `show-codegen`, which also owe the caller the captured
output. Handlers **return** user-facing errors; they never raise them across this
seam. An unknown operation is `{error, #beamtalk_error{kind = unknown_op}}`.

The record is a plain tuple tagged `beamtalk_error`, so a client matches it
without the `.hrl`: `{:beamtalk_error, kind, class, selector, message, hint,
details}` in Elixir.

| Field | Type | Stable? |
|-------|------|---------|
| `kind` | atom: the error category (`does_not_understand`, `empty_expression`, `unknown_op`, `invalid_argument`, …) | **Stable discriminator.** Match on the kinds you know and treat any other kind generically: the set grows. |
| `class` | atom: the class the error is about (`'Integer'`, `'REPL'`) | Stable position and type. |
| `selector` | atom or `undefined`: the failing selector | Stable position and type. |
| `message` | `{beamtalk_string, binary()}`: the human-readable text | Stable position and type; the wording is not. |
| `hint` | `{beamtalk_string, binary()}` or `undefined` | Stable position and type; the wording is not. |
| `details` | map: extra context for that `kind` | **Internal**, except `formatted`. Other keys differ per kind and may change; display them, do not match on them. |
| `details.formatted` | `binary()`: the error's full display text, `beamtalk_error:format/1` of the record | **Stable** (BT-5801). Set on every error that `request/3,4`, `start_session/2`, `session_bindings/1` and `session_bind/3` return. |

`details.formatted` is the text a client shows. The workspace computes it when it builds the reply, so it includes what only the workspace can work out: the class-side hint for a `does_not_understand` ("'superclass' is a class-side message; …") and the `Reason:` line for `signal:reason:`. A client renders it with no remote call (LiveView's `BtAttach.ErrorMessage`). The WebSocket wire does not carry `details`: its `error` field is already the same text. For any other record, render with `beamtalk_error:format/1`, or
`beamtalk_repl_ops:render(error, Reason)`. A crash inside a handler is a bug, not
an `{error, _}`: it reaches a remote caller as an exception (`{badrpc, _}` /
`erpc` error), and the WebSocket edge logs it.

### Rendering

A client keeps the live term and renders it on its own side. When it wants the
workspace's own text, so that it matches the CLI, MCP and browser byte for byte,
it calls `beamtalk_repl_ops:render/2`, the one rendering function:

| Call | Result |
|------|--------|
| `render(value, Term)` | The display value of one term, the JSON-ready value the WebSocket would send (`beamtalk_repl_json:term_to_json/1`). |
| `render(values, Terms)` | The same for a list, in order, in one round-trip. |
| `render(classes, Terms)` | The name of the class of each term, in order. |
| `render(error, Reason)` | `{Structured, Message}`: the `#beamtalk_error{}` for any error reason (a structured one passes through) and its message text. |

The remote helpers LiveView used before (`beamtalk_repl_protocol:decode/get_params`,
`beamtalk_repl_json:term_to_json/format_error_message`,
`beamtalk_repl_errors:ensure_structured_error`) are not part of this contract.

### What is stable and what is internal

**Stable:** the `request/3` signature and its flat-params rule; the result tags and
arities above, and the keys, types and presence of the inner shapes; the
`#beamtalk_error{}` tag, field order and the `kind` discriminator; the `render/2`
modes; the live-pid guarantee for `Value` and `inspect`.

**Internal, do not depend on it:** `dispatch/4`'s `protocol_msg()` argument; the
op handler modules (`beamtalk_repl_ops_*`) and their `handle_term/4`; `details`
and the wording of `message` and `hint`; the keys of a live `FieldMap` beyond the
object's own fields (bookkeeping keys are filtered and may change); any tag not in
`op_result()`; every other runtime module. A distribution-attached caller can
still call any function (ADR 0091 Decision 3); this contract is what one
implementation of each capability behind `request/3` promises to keep stable.

## Push Messages

Push messages are server-initiated messages sent to clients without a preceding request. They are used for real-time notifications.

### Transcript Channel

Transcript output from the workspace's `Transcript` object.

```json
{"push": "transcript", "text": "Hello from Transcript"}
```

Text that is not valid UTF-8 (for example from `asStringUnchecked`) is pushed as its Erlang `~p` rendering rather than closing the connection; the same applies to the `out` chunks of a streamed `eval`.

### Session Channel

A joined session (BT-5768) tells each remaining shell when another leaves. Only a session someone joined sends it; it goes to the shells still connected, not to the one that left.

```json
{"type": "push", "channel": "session", "event": "peer-left", "data": {"connections": 1}}
```

`connections` is how many shells remain. The CLI REPL prints it as a one-line notice.

### Logs Channel

Live OTP log events, started by `subscribe-logs` (optional `level`: `emergency`, `alert`, `critical`, `error`, `warning`, `notice`, `info` or `debug`; default `debug`) and stopped by `unsubscribe-logs`. Sending `subscribe-logs` again changes the level. VS Code sends `unsubscribe-logs` when `beamtalk.logs.level` is set to `off` and before it disconnects (BT-5199). An unknown `level` is answered with an `invalid_argument` error and leaves any existing subscription unchanged.

```json
{"type": "push", "channel": "logs", "event": "entry", "data": {"level": "info", "time": "...", "msg": "..."}}
```

Backpressure: the connection's mailbox is the only buffer between the node's log volume and the socket. While it holds 1000 or more messages, further log events are dropped for that connection (other subscribers still get them) and counted (`beamtalk_ws_log_handler:dropped_count/1`). Nothing is sent to the client about the drop, and the connection stays open.

### Actors Channel (BT-690)

Actor lifecycle events pushed when actors spawn or stop in the workspace. Clients subscribe automatically on connection.

**Actor Spawned:**
```json
{
  "type": "push",
  "channel": "actors",
  "event": "spawned",
  "data": {
    "class": "Counter",
    "pid": "<0.123.0>"
  }
}
```

**Actor Stopped:**
```json
{
  "type": "push",
  "channel": "actors",
  "event": "stopped",
  "data": {
    "class": "Counter",
    "pid": "<0.123.0>",
    "reason": "normal"
  }
}
```

| Field | Type | Description |
|-------|------|-------------|
| `type` | `"push"` | Identifies this as a push message |
| `channel` | `"actors"` | Push channel name |
| `event` | `"spawned"` \| `"stopped"` | Lifecycle event type |
| `data.class` | string | Actor class name (e.g., `"Counter"`) |
| `data.pid` | string | Erlang PID as string |
| `data.reason` | string | Termination reason (`normal`, `shutdown` or `crashed`), present on `stopped` events |

### Reload Check Channel (ADR 0105 Phase 1, BT-2779)

Reload-induced re-check outcomes, pushed whenever a live method reload's
signature diff triggers a dependent re-check (or clears a caller's own
stale findings because its source just changed — see
`beamtalk_recheck.erl` and `beamtalk_workspace_findings_store.erl`).
Clients subscribe automatically on connection.

```json
{
  "type": "push",
  "channel": "reload_check",
  "event": "completed",
  "data": {
    "changedClass": "Counter",
    "changedSelector": "getCount",
    "classification": "signature_change",
    "checked": 2,
    "notChecked": 0,
    "capNote": null,
    "checkedOwners": ["Dashboard", "StatsView"],
    "findings": [
      {
        "owner": "Dashboard",
        "changedClass": "Counter",
        "selector": "getCount",
        "classification": "signature_change",
        "severity": "warning",
        "category": "Dnu",
        "message": "String has no `+`.",
        "note": null,
        "sites": [{"method": "refresh", "classSide": false, "line": 14}],
        "start": 0,
        "end": 5
      }
    ]
  }
}
```

| Field | Type | Description |
|-------|------|-------------|
| `data.changedClass` / `data.changedSelector` | string | The reloaded method that triggered this re-check |
| `data.classification` | `"signature_change"` \| `"removal"` \| `"self_edit"` | `self_edit` means no dependent re-check ran — only `changedClass`'s own stale findings-as-caller were cleared |
| `data.checked` / `data.notChecked` | integer | Distinct caller classes checked vs. skipped by the per-reload cap |
| `data.capNote` | string \| null | `"N more not checked"` note when the cap was exceeded |
| `data.checkedOwners` | string[] | **Clearing-by-replacement signal**: every caller class this event's `findings` are authoritative for — a client must replace whatever it is showing for each listed owner with `findings` filtered to that owner (possibly none) |
| `data.findings[]` | object[] | The stale findings themselves; empty entries for a checked-but-clean owner are implicit (absent from this list, not present with an empty array) |
| `data.findings[].sites[]` | object[] | Call sites (`method`, `classSide`, 1-based `line`) xref recorded for this finding |

## Legacy Format (Removed)

The pre-0.5.0 legacy format (`type`-field requests such as
`{"type": "eval", "expression": "1 + 2"}` with `type`-keyed responses) was
removed in BT-2789. Requests without an `op` field are rejected with an
`invalid_request` error, and so is a line that is not JSON (a raw expression is
not evaluated). A frame that cannot be read as a request (not JSON, not an
object, or no `op`) is answered with the structured error every request error
uses, `{"error": "Invalid request: ...", "status": ["done", "error"]}`, with no
`id` because none could be read. The only server frames whose `type` is not an
op reply's are the auth handshake's (`auth_ok`, `auth_error`); no frame uses
`"type":"error"` any more (BT-6274).

> Legacy `load` and `modules` types previously mapped to the `load-file` and
> `modules` ops, both of which were removed in protocol 2.0 (BT-2091).

## Error Handling

Errors are reported with structured messages:

```json
{
  "id": "msg-001",
  "error": "Integer has no `foo`.",
  "error_kind": "does_not_understand",
  "status": ["done", "error"]
}
```

Every error reply also carries `error_kind` (BT-5802): the kind of the
`#beamtalk_error{}` behind it, such as `selector_not_found`, `class_not_found`
or `does_not_understand`. A client tells refusals apart by it rather than by
matching `error`'s text; MCP's `remove_method` and the LSP's
`beamtalk.removeMethod` run their `ifAbsent` fallback only on a
`remove-method` reply whose kind is `selector_not_found`. A reason the server
does not recognise has the generic kind `internal_error`. A server older than
this field sends none, so such a client sees an absent selector as a plain
refusal.

### Missing required parameters

Each op declares its required params in the op table (`params` in the
`describe` reply). A request that omits one is refused
before the op runs, with one error kind for every op, `missing_parameter` (BT-6243).
The reply names the op and the parameter as fields, so a client does not parse
the text:

```json
{
  "id": "msg-002",
  "error": "git-diff requires parameter `path`\nHint: Pass `path` in the git-diff request.",
  "error_kind": "missing_parameter",
  "op": "git-diff",
  "parameter": "path",
  "status": ["done", "error"]
}
```

`op` and `parameter` appear only on a `missing_parameter` reply. When several
params are missing, `parameter` is the first in the op's declared order. A param
that is present but empty or of the wrong type is not missing: the op judges it
and answers its own error (`invalid_argument`, `invalid_pid`, `empty_expression`,
…). Over distribution the term is `{error, #beamtalk_error{kind = missing_parameter,
details = #{op, parameter, formatted}}}`. Ops that need one of several params
(`show-codegen`, `browse-native-source`) or a param that depends on another
(`nav-query`'s per-`kind` params) keep their own error; the table cannot
express them. The WebSocket-served ops (`stdin`, `run-entry`) do not pass
through `dispatch/4` and are not covered.

Error types include:
- **Parse errors** — Invalid Beamtalk syntax with source location
- **Runtime errors** — Exceptions during evaluation with formatted `#beamtalk_error{}` messages
- **Protocol errors** — Invalid requests, unknown operations
- **Timeout errors** — Evaluation exceeded time limit

## Implementation

The protocol is implemented in:

| File | Description |
|------|-------------|
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_protocol.erl` | Protocol encoder/decoder (incl. `output` field) |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_server.erl` | WebSocket server and request dispatch |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_ops.erl` | Central dispatch table; returns native `op_result()` terms |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_ops_load.erl` | `load-source`, `load-project`, `unload` op handlers |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_subscriptions.erl` | Push-stream subscription facade for Transcript, actors, etc. |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_eval.erl` | Expression evaluation and I/O capture |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_shell.erl` | Session state bridge |
| `crates/beamtalk-cli/src/commands/repl/mod.rs` | Rust CLI client |

## References

- [ADR 0004: Persistent Workspace Management](ADR/0004-persistent-workspace-management.md)
- [ADR 0040: Workspace Native REPL Commands](ADR/0040-workspace-native-repl-commands.md)
- [Clojure nREPL](https://nrepl.org/nrepl/design/overview.html)
- [Jupyter Kernel Protocol](https://jupyter-client.readthedocs.io/en/stable/messaging.html)
