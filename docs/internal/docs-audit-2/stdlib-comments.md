# Docs audit 2: stdlib `///` comment prose (BT-6324)

Part of the docs accuracy audit, part 2 (epic BT-6166). This file lists what
the `///` doc-comment prose of the less central `stdlib/src/*.bt` files says
that the code does not do.

## Scope

The first audit (BT-6171, PR #6437) covered the central classes. I took its
coverage to be the 38 `.bt` files that PR edited, plus the 19 core value and
collection classes it read without needing an edit: `array`, `bag`, `block`,
`boolean`, `character`, `collection`, `comparable`, `dictionary`,
`enumerable`, `false`, `float`, `integer`, `interval`, `number`, `set`,
`stream`, `true`, `undefined_object`, `value`. That is 57 of the 132 files in
`stdlib/src`. The audit report for BT-6171 lives in Linear, which I could not
read, so this split is inferred from the merged PR.

**Files read (75):** `actor_spawned`, `actor_stopped`, `atomic_counter`,
`beamerror`, `beamtalk`, `binding_changed`, `bitstring`, `change_entry`,
`class_loaded`, `class_removed`, `compiled_method`, `console`, `digest`,
`duration`, `ets`, `ets_tid`, `exit_error`, `file_handle`, `flush_completed`,
`inspector`, `inspector_field`, `instantiation_error`, `io_device`,
`json_mappable`, `json_mapping`, `json_representable`, `logger`, `node`,
`node_down`, `node_shape_skew`, `node_up`, `node_version_skew`,
`object_state_changed`, `os`, `package`, `parallel`, `persistent_term`, `pid`,
`port`, `printable`, `process_dictionary`, `process_navigation`, `program`,
`queue`, `random`, `reactive_subprocess`, `reference`, `regex`, `reply_to`,
`retry_policy`, `runtime_error`, `selector_audit`, `server`, `stack_frame`,
`subprocess`, `subscription_node`, `supervision_child_added`,
`supervision_child_crashed`, `supervision_child_name_held`,
`supervision_spec`, `supervisor_child`, `system`, `system_announcer`,
`telemetry`, `test_runner`, `throw_error`, `time`, `timeout_proxy`, `tls`,
`tracing`, `tracing_profile`, `transcript_stream`, `type_error`, `uuid`,
`zlib_stream` (all `.bt` in `stdlib/src`).

**Not read:** the 57 files of the first audit (listed above, plus the 38 in
PR #6437). In the files read, I checked the claims against the method body,
the backing Erlang module in `runtime/apps/*/src`, and, where a claim was
cheap to run, `beamtalk repl --ephemeral`. I did not run anything that needs a
second node, a TLS peer, a subprocess or a real trust store (`Node connect`,
`ProcessNavigation on:`, `Subprocess`/`ReactiveSubprocess`, `Tls`). For those
I read the code only. The long internal-helper comments in
`selector_audit.bt` (below `unusedSelectors`) and `retry_policy.bt` were read
against their bodies, not run. Examples behind a `btskip` were read, not run.

Line numbers are those on `origin/main` before this change.

## Findings

### WRONG

1. **`type_error.bt:10`**: the example `[1 + "a"] on: TypeError do: [...]`
   does not catch anything. `1 + "a"` raises `RuntimeError` (`String does not
   understand 'plusFromNumber:'`, the ADR 0116 reflected hook), so the error
   escapes the handler. Checked in the REPL: `[1 + "a"] on: Error do: [:e | e
   class]` answers `RuntimeError`; `["abc" ++ 3] on: TypeError do: [...]` is
   caught. Replacement: `["abc" ++ 3] on: TypeError do: [:e | e message]`.
   **Fixed.**
2. **`object_state_changed.bt:23`**: the example joins strings with `,`, which
   is not a binary operator in expressions (`String>>,` says so itself;
   `"a" , "b"` fails to parse). Replacement: `e actorClass asString ++ "
   changed " ++ e changedSlots printString`. **Fixed.**
3. **`ets.bt:315`** (`at:update:`): the example `old , #(2)` does not parse,
   for the same reason. Replacement: `old ++ #(2)` (`List>>++`). **Fixed.**
4. **`system_announcer.bt:20`**: the class example sends `e actorClass name`.
   `actorClass` is a Symbol, and `#Counter name` raises `Symbol does not
   understand 'name'`. Replacement: `e actorClass asString`, as the
   `ActorSpawned` example does. **Fixed.**
5. **`inspector_field.bt:34`** (`label`): the sample labels `"[0]"` and
   `"#key →"` are wrong. Element indexes are 1-based and keys have no `#`:
   `((Inspector on: #(10, 20)) fields first) label` answers `"[1]"`, and on
   `#{#key => 1}` it answers `"key →"` (`beamtalk_inspector:element_field/2`,
   `association_field/2`). Replacement: `` `"x"`, `"[1]"`, `"key →"` ``.
   **Fixed.**
6. **`supervision_spec.bt:37` and `:40`** (class example): the expected values
   `SupervisionSpec(id: nil, actorClass: DatabasePool, restart: #temporary,
   args: nil)` and `SupervisionSpec(id: #primary, actorClass: DatabasePool,
   ...)` are not what `printString` renders. It renders the class, then `id:`
   and `name:` when set, then `restart:`, all via `displayString`:
   `Counter supervisionSpec` prints `SupervisionSpec(Counter, restart:
   temporary)`, and with `withId: #primary`, `SupervisionSpec(Counter, id:
   primary, restart: temporary)`. Replacement: `SupervisionSpec(DatabasePool,
   restart: temporary)` and `SupervisionSpec(DatabasePool, id: primary,
   restart: temporary)`. **Fixed** (the example stays under its existing
   `btskip`, as `DatabasePool` is not defined).
7. **`supervision_spec.bt:178-179`** (`printString`): the example
   `SupervisionSpec id: #primary actorClass: Counter restart: #permanent args:
   nil shutdown: 5000` raises `does_not_understand`. The generated keyword
   constructor takes all eight fields
   (`id:actorClass:restart:args:shutdown:classMethod:name:scope:`). The
   expected text `"SupervisionSpec(Counter, id: #primary, restart:
   #permanent)"` also has `#` signs that `displayString` drops. Replacement:
   `(Counter supervisionSpec withId: #primary withRestart: #permanent)
   printString   // => "SupervisionSpec(Counter, id: primary, restart:
   permanent)"`. It now runs in `just test-stdlib-docs` (the `Counter`
   fixture), so the file's `#unasserted` budget in
   `scripts/ci/stdlib-doc-skip-budget.txt` drops from 4 to 3. **Fixed.**
8. **`test_runner.bt:7`**: "Unlike `TestCase runAll` (which prints a
   formatted string)". `TestCase class>>runAll` answers a `String`
   (`-> String`, `beamtalk_test_case:runAll/1`); it prints nothing.
   Replacement: "(which answers a formatted String)". **Fixed.**

### STALE

9. **`flush_completed.bt:8-9`**: "alongside the legacy `beamtalk_flush_events`
   broadcast". That broadcast was retired. `beamtalk_workspace_flush.erl`
   (`complete_flush/5`) says the `FlushCompleted` announcement "is now the sole
   flush-completion push source". Replacement: "It is the only
   flush-completion push: the legacy `beamtalk_flush_events` broadcast was
   retired." **Fixed.**
10. **`inspector.bt:26-33`**: "v1 covers `#value` ... and `#actor` ...
    (`#collection`/`#foreign` and value `evaluate:` are later phases, ADR 0095
    §6–§7.)". All of these are implemented: the same file documents `kind`
    answering `#collection` and `#foreign`, `page:`, and `evaluate:`
    (`(Inspector on: #(1, 2, 3)) kind` answers `#collection`). Replacement:
    lists the four kinds and says `evaluate:` runs on `#value` and
    `#collection` cursors only. **Fixed.**
11. **`selector_audit.bt:45-47`** (`unimplementedSelectors`): "The defined set
    is the indexed `defined_selectors_bt` rows ..., unioned with the
    documented `runtimeProvidedSelectors`." Since BT-6196 the body also adds
    `protocolRequiredSelectors` (`withProtocolDefined`). Replacement adds
    "every selector a registered protocol requires
    (`protocolRequiredSelectors`, BT-6196)". **Fixed.** (The claim further down
    that the audit "comes back clean on the stock stdlib" holds:
    `SelectorAudit unimplementedSelectors` answers `#()`.)
12. **`tracing.bt:164`** and **`tracing.bt:234`**: the empty list is written
    `[]`, the Erlang form. In Beamtalk it is `#()` (`Tracing traces` answers
    `#()`), the notation the first audit standardised. Replacement: `#()`.
    **Fixed.**
13. **`test_runner.bt:33`**: "Classes declaring `serial => true`". There is no
    such declaration form. A test class opts in by overriding the class-side
    `serial` (`class serial -> Boolean => true`, `test_case.bt`).
    Replacement: "Classes whose class-side `serial` answers `true`".
    **Fixed.**
14. **`compiled_method.bt:58`**: the second annotation `// once uses:
    Comparable is flattened`. Flattening has happened:
    `(DateTime >> #between:and:) origin` answers `#Comparable`. Replacement:
    the annotation is dropped. **Fixed.**

### CONTRADICTION

15. **`selector_audit.bt:82`, `:364`, `:384`**: these name the DNU hook as
    `doesNotUnderstand:`. The same file (lines 68-69, 555) and the code
    (`handlesDnu := aScope methods includes: #doesNotUnderstand:args:`) say
    the selector is `doesNotUnderstand:args:`, and line 555 says the
    Smalltalk `doesNotUnderstand:` is not it. Replacement:
    `doesNotUnderstand:args:` in all three. **Fixed.**
16. **`selector_audit.bt:578`** (`runtimeCalledSelectors`): "`equals:` — sent
    by `beamtalk_equality` from `includes:` / `=`". Line 555 of the same
    comment says "Beamtalk has no ... `=` selectors". `beamtalk_equality.erl`
    lists the senders as `Collection>>includes:`, `List>>indexOf:` and
    `TestCase>>assert:equals:`. Replacement: "from `includes:`, `indexOf:` and
    `assert:equals:`". **Fixed.**
17. **`uuid.bt:14`**: "the inherited `=`/`hash` from Value". There is no `=`
    selector; equality is `=:=`, lowered straight to the Erlang BIF (ADR 0002,
    as the comment block at `uuid.bt:129-136` explains). Replacement: "so `=:=`
    and the inherited `hash` from Value already do the right thing".
    **Fixed.**
18. **`file_handle.bt:20`**: "Every operation returns a `Result`". `isOpen`
    answers a `Boolean`, and `lines` answers a `Stream` and raises (its own
    comment says "Unlike the rest of the handle protocol this answers a Stream
    rather than a `Result`"). Replacement names the two exceptions.
    **Fixed.**
19. **`logger.bt:22`**: the class example uses `Logger warn:metadata:`, which
    the same file calls a "Deprecated alias of `warning:metadata:`".
    Replacement: `Logger warning: "retrying" metadata: #{"attempt" => 3}`.
    **Fixed.**

### LINK

20. **`subprocess.bt:34`**: `@see System (for simple one-shot commands via
    osCmd:)`. `System` has no `osCmd:`, and no stdlib class defines it. The
    one-shot shell command is `OS run:` / `OS run:timeout:` (`os.bt`).
    Replacement: `@see OS (for simple one-shot commands via run:)`.
    **Fixed.**

## Product bugs

None found. Every mismatch above is in the comment; the behaviour it was
checked against looks intended.

## Checked and correct (selection)

These claims looked suspect but hold. They are listed so the next audit does
not redo them.

- `ets.bt`: "Any process may delete a named (public) table". On OTP 28 a
  non-owner `ets:delete/1` on a public table succeeds.
- `ets.bt`: `Dictionary at:` on a missing key raises `#key_error`.
- `queue.bt`: `size` is O(n). It is `queue:len/1`, which OTP documents as
  O(n).
- `parallel.bt`: `Parallel any: #()` raises `#type_error`.
- `regex.bt`: an unknown option raises `regex_error` rather than answering a
  `Result error:`.
- `random.bt`: a seeded instance answers the same `next` on every call (a
  value holding a seed snapshot), as documented.
- `beamtalk.bt`: `Beamtalk releaseInfo` answers `#{#release => nil}` outside a
  release; `classNamed:` answers `nil` for an unknown name.
- `exit_error.bt`, `throw_error.bt`, `beamerror.bt`, `runtime_error.bt`,
  `instantiation_error.bt`: each example catches the class it names.
- `system.bt`: `osPlatform` answers `linux`/`darwin`/`win32`
  (`beamtalk_system:platform_name/1`).
- `os.bt`: 30 s default timeout and 10 MB stdout cap (`beamtalk_os.erl`).
- `selector_audit.bt`: `SelectorAudit unimplementedSelectors` answers `#()` on
  the stock stdlib.
