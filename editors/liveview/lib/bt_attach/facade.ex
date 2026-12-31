# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Facade do
  @moduledoc """
  Curated op facade — the **only** path from a LiveView event to a workspace
  `:rpc` call (ADR 0091 Decision 3).

  Phoenix exposes a **finite, named vocabulary** of operations to the browser
  and invokes only those on the workspace. It never proxies an arbitrary
  `{module, function, args}` triple from the browser into `:rpc.call/4` — a
  request for an op outside the catalog is rejected (`{:error, :forbidden_op}`)
  with **no** dist call. This is the substrate per-op RBAC hangs off (BT-2421:
  `capability/1` classifies every op as `:read | :change | :save | :admin`) and the
  natural audit point.

  **Honest framing (ADR 0091 Decision 3):** the facade is Phoenix-side
  discipline, not a workspace-enforced wall — once attached, the node *can*
  technically `:rpc` anything. Its value is enabling a least-privilege,
  non-`eval` role (Observer), not sandboxing `eval`.

  Calls return the BT-2399 **live terms** verbatim (`{:ok, value, output,
  warnings} | {:error, reason}` etc.) — JSON only at the WebSocket edge. The
  workspace client is injectable (`:bt_attach, :workspace_client`, default
  `BtAttach.Workspace`) so the dispatch contract is testable without a live node.
  """

  require Logger

  @typedoc "Capability class of an op (RBAC dimension, BT-2421)."
  @type capability :: :read | :change | :save | :admin

  # The authorized op vocabulary and its capability class (ADR 0091 Decision 3/4).
  # `eval`/`save`/`reload` inject or run code (change); `flush`, the mutating git
  # ops and the direct source writes change files, the index or history (save);
  # the read ops trigger no user code; `kill` is admin. Every op here has an
  # `invoke/3` clause: there is no reserved vocabulary (BT-5206 removed
  # `rotate_cookie`, which belongs in the release tooling, not the editor).
  # Each class is checked against the runtime's op table (`@wire_ops` below).
  @ops %{
    eval: :change,
    # BT-5081: stop the eval running in the caller's own session (Stop).
    # Same capability as `eval` — whoever may start code may stop it, and an Observer has nothing running to stop.
    interrupt: :change,
    save: :change,
    # ADR 0082 Phase 5 (BT-2293): new classes and undoing.
    # `new_class` creates a brand-new class from source at a target path
    # (`Workspace newClass:at:`); `revert` undoes one pending in-memory method
    # patch (`Workspace changes revert:`). Both install/run code (compile +
    # ChangeLog mutation), so they are `:change` — Owner-only, like `save`.
    new_class: :change,
    save_class_comment: :change,
    revert: :change,
    revert_entries: :change,
    put_back_entries: :change,
    # BT-5728: the editor's Remove Method / Remove Class / Rename actions, each
    # the structural-refactor wire op of the same name. They change the image
    # and append a ChangeLog entry, so they are `:change` — Owner-only, like
    # `save`.
    remove_method: :change,
    remove_class: :change,
    rename_class: :change,
    rename_method: :change,
    flush: :save,
    # BT-2590: read the workspace `autoflush` setting (ADR 0082 Phase 4) so the
    # page can say whether a save goes to its file at once. Pure settings
    # read — runs no user code — so it is `:read`, safe for the Observer role.
    autoflush: :read,
    # The project's name, for `/next`.
    project: :read,
    # Its `README.md` or `AGENTS.md`, and no other file.
    project_text: :read,
    # What the loaded packages say about themselves, for the page of one in `/next`.
    packages: :read,
    # The `README.md` of one of them.
    package_readme: :read,
    # BT-2598: reload a `.bt` file from disk into the live image after a
    # content-mutating git op (revert) so image == disk (BT-2585). It re-installs
    # code via hot redefinition, so it is `:change` — Owner-only, like `save`.
    reload: :change,
    inspect: :read,
    bindings: :read,
    # Gives a live term a name in the caller's session, as an assignment does.
    name_term: :change,
    # Sends a message to a live term: what `eval` does with a name of it in front (BT-7578).
    send_message: :change,
    # Lends live terms to the agent, by a name that every session knows (BT-7371).
    lend: :change,
    # What the person ran, encrypted by the front, kept in the workspace (BT-7376).
    keep_run: :change,
    kept_runs: :read,
    forget_runs: :change,
    actors: :read,
    # BT-7386: the actors that ended with an error, as text the workspace made. What is
    # declared secret is left out there, so it is an Observer read, like `actors`.
    crashes: :read,
    subscribe_crashes: :read,
    # BT-7572: what runs, for the Inspector: the actors with the supervisors above them, how
    # many messages wait for each, the method it is in and its memory. No value of a field, so
    # it is an Observer read, like `actors`. `running_system` has the runtime's own processes
    # too, and is `:change`: Owner-only, as `process-tree-system` is in the workspace.
    running: :read,
    running_system: :change,
    # BT-5825 (ADR 0092): the default-scope supervision-tree snapshot (runtime plumbing
    # filtered), a read of process structure that runs no user code, scoped like `actors`.
    processes: :read,
    complete: :read,
    # BT-2555: live-image hover docs for the editors. Like `complete`,
    # it triggers no user code (pure reflection over the live class registry +
    # stored doc-comments), so it is `:read` — the Observer role may hover.
    hover: :read,
    # BT-2556: parse-only live diagnostics for the editors. The buffer is
    # parsed + semantically checked for DIAGNOSIS ONLY (no codegen, no install, no
    # eval, no ChangeLog) — pure analysis, no user code — so it is `:read` and the
    # Observer role may see diagnostics.
    diagnostics: :read,
    # BT-7041: what a text is made of, to evaluate it statement by statement. Only
    # parses it.
    statements: :read,
    input_finished: :read,
    # BT-7358: what a `:` line means. It does nothing: what the line asks for is
    # dispatched here again, each op by its own class.
    command: :read,
    erlang_help: :read,
    changes: :read,
    # ADR 0096 (BT-2488): reading the code — four read-only
    # ops. They trigger no user code (pure
    # reflection + xref + stored source text, ADR 0091 Decision 4), so they are
    # safe for the Observer role: an observer can browse classes, protocols,
    # method source, and class definitions without any code-execution power.
    browse_classes: :read,
    browse_protocols: :read,
    browse_method_source: :read,
    browse_class_definition: :read,
    # BT-2578: the native backing-source view. Pure reflection over the facade
    # module's `__beamtalk_meta/0` + the backing module's on-disk `.erl` (read
    # only — no user code), so it is `:read`, safe for the Observer role.
    browse_native_source: :read,
    # BT-2648: the native-modules enumeration + a module-keyed native source
    # view. Same pure reflection as `browse_native_source` (loaded-module
    # enumeration via app env + the backing module's on-disk `.erl`, read only —
    # no user code), so both are `:read`, safe for the Observer role.
    browse_native_modules: :read,
    browse_native_module_source: :read,
    # BT-2903 (ADR 0108 Phase 8): the type aliases.
    # Aliases erase at compile time (no BEAM module, no live process), so this
    # is pure `.app`-env metadata enumeration (BT-2903, `app_file.rs`) — no
    # user code, `:read`, safe for the Observer role, same guarantee as
    # `browse_classes`/`browse_native_modules`.
    browse_type_aliases: :read,
    # BT-3314: the read-only alias source view. Aliases erase at compile time
    # (no BEAM module), so this is pure `.app`-env metadata + an on-disk `.bt`
    # read for project-owned aliases only — stdlib/dependency degrade to the
    # "source not available" empty state (no live path cache for those
    # origins) — no user code, `:read`, safe for the Observer role, same
    # guarantee as `browse_type_aliases`.
    browse_alias_source: :read,
    # BT-3238: the divider-grouped ("// === Name ===") method view — a fresh,
    # server-side read of the class's on-disk source through the shared
    # `source_analysis::method_category` recognizer (the same one the LSP's
    # `documentSymbol` outline uses). Pure source read + parse, no user code,
    # so it is `:read`, safe for the Observer role, scoped like the other
    # browse ops.
    browse_categories: :read,
    # BT-2495: the navigation aids — senders and implementors, and the index of
    # "Go to anything" (`symbols`).
    # Each is a thin `:read` facade over the navigation channel the LSP/MCP
    # already use (ADR 0096): `nav-query` (senders/implementors call sites, backed
    # by the `beamtalk_xref` index) and `nav-symbols` (the class+method outline).
    # They trigger no user code — pure xref + reflection — so they are safe for
    # the Observer role, scoped exactly like the browse ops.
    senders: :read,
    implementors: :read,
    # BT-2639: the classes that conform to a protocol. The same thin `:read` facade
    # over the `nav-query` channel (kind `conforming_classes`, backed by
    # `beamtalk_protocol_registry`). Pure reflection, no user code, so it is safe for
    # the Observer role, scoped exactly like `senders`/`implementors`.
    conforming_classes: :read,
    # Where a type alias is used: the methods and fields whose types name it (BT-7360).
    type_users: :read,
    # BT-2669: the reverse of "go to native source" — the Beamtalk callers of a
    # native module, backing the "Callers" affordance on the native-module
    # viewer. Same thin `:read` facade over the `nav-query` channel (kind
    # `callers_of_native_module`, backed by the `beamtalk_xref` reverse FFI
    # index). Pure xref, no user code, safe for the Observer role.
    callers_of_native_module: :read,
    # BT-4455: go-to-definition's keyword-selector resolver — the same
    # recognizer hover uses, exposed as a `nav-query` kind. Pure
    # text scan, no user code, so `:read` (Observer may navigate).
    keyword_selector: :read,
    symbols: :read,
    subscribe_transcript: :read,
    subscribe_bindings: :read,
    # BT-2598: wired — registers the LiveView pid on the `classes` push stream so
    # a `ClassLoaded`/`ClassRemoved` (any source change, including the disk→image
    # reload after a git revert) pushes a refresh. A subscription runs no user
    # code, so it is `:read`, safe for the Observer role.
    subscribe_classes: :read,
    # ADR 0105 Phase 1 (BT-2779): reload-induced findings. `reload_findings`
    # reads the current live snapshot (the `reload-findings` operation)
    # — pure reflection, no user code — so it is `:read`, safe for the
    # Observer role, scoped exactly like `changes`. `subscribe_reload_check`
    # registers the LiveView pid on the `reload_check` push stream so a
    # `ReloadCheckCompleted` announcement (a re-check ran, or a caller's
    # stale findings were cleared) pushes a refresh, mirroring
    # `subscribe_classes`. A subscription runs no user code, so it is
    # `:read` too.
    reload_findings: :read,
    subscribe_reload_check: :read,
    # ADR 0095 §5 / BT-2489: following an object while its page is open.
    # `subscribe_object`/`unsubscribe_object` arm a per-actor state-change push;
    # `pid_stats` reads live process metrics. All read-only — they trigger no
    # user code (a state-change *signal* plus `process_info` reflection), so they
    # are safe for the Observer role, scoped like `inspect`/`actors`.
    subscribe_object: :read,
    unsubscribe_object: :read,
    pid_stats: :read,
    # What stopping the object would do: its name, its supervisor, and whether that
    # starts it again.
    supervision: :read,
    # BT-7374: what is in the test files, loaded or not. Reads files, runs nothing, so
    # an Observer may see it.
    project_tests: :read,
    # BT-2557: compiles + EVALUATES the tests (mutating the image, just like
    # `eval`), so it is `:change` — Owner-only, the same gate `eval` has.
    run_tests: :change,
    # BT-7497: the runs that the workspace keeps, whoever started them.
    start_tests: :change,
    test_run: :read,
    test_runs: :read,
    subscribe_test_runs: :read,
    # BT-5728: the pane's Stop. Whoever may start a run may stop it, so
    # `:change` like `run_tests`.
    cancel_tests: :change,
    # BT-2557: load the project's test/ files into the live image (compiles +
    # loads user test code, mutating the image), so it is `:change` — Owner-only,
    # the same gate `run_tests`/`eval` use. Puts the tests in an image that has
    # only `src/`.
    load_tests: :change,
    # BT-7358: `:sync` in the Workspace. It compiles and loads the project's code.
    load_project: :change,
    # BT-7373: how the project's application is, and "Try again" when it doesn't run.
    application: :read,
    start_application: :change,
    # ADR 0082 Amendment 1 (BT-2586): the git ops — the post-flush,
    # human-facing VCS surface (disk↔HEAD), distinct from the ChangeLog dirty
    # indicator (memory↔disk). Read ops (`git_status`/`git_diff`/`git_log`/`git_branch`) are
    # pure inspection of the on-disk working tree — they run no user code — so
    # they are `:read`, safe for the Observer role. The mutating ops
    # (`git_stage`/`git_unstage`/`git_commit`/`git_new_branch`/`git_push`/`git_revert_file`) shell out to
    # system `git` to alter the index/working tree/history, so they are
    # `:save` — Owner-only, the same gate `flush` uses.
    git_status: :read,
    git_diff: :read,
    git_log: :read,
    git_branch: :read,
    git_stage: :save,
    git_unstage: :save,
    git_commit: :save,
    git_new_branch: :save,
    git_push: :save,
    git_revert_file: :save,
    kill: :admin
  }

  # The runtime operation each op dispatches, so its capability class can be
  # checked against the one table every surface shares
  # (`beamtalk_repl_op_table`'s `access` column; `facade_parity_test.exs` reads
  # its JSON snapshot). The class of an op that dispatches wire operations must
  # equal the class of each of them. A new op cannot be added to `@ops` without
  # an entry here, and one with an entry cannot differ from the table.
  #
  #   * a list: the wire operations the op sends;
  #   * `:local`: no wire operation, so nothing to check. A push-stream
  #     subscription (the subscription facade), or a term API that is not a wire
  #     op (session bindings, BT-2369).
  #
  # The entries are not taken on trust: `facade_parity_test.exs` derives the
  # same map from the code (each `invoke/3` clause's `client()` calls, followed
  # into `BtAttach.Workspace` down to the op names it sends) and fails when it
  # differs from this one (BT-5728).
  #
  # No op evaluates Beamtalk source built here (BT-5728): the remove/rename
  # actions are wire ops of their own.
  @wire_ops %{
    eval: ["eval"],
    interrupt: ["interrupt"],
    save: ["save-method"],
    new_class: ["save-class"],
    save_class_comment: ["save-class-comment"],
    revert: ["revert-method"],
    revert_entries: ["revert-entries"],
    put_back_entries: ["put-back-entries"],
    remove_method: ["remove-method"],
    remove_class: ["remove-class"],
    rename_class: ["rename-class"],
    rename_method: ["rename-method"],
    flush: ["flush"],
    autoflush: ["info"],
    project: ["info"],
    project_text: ["project-text"],
    packages: ["packages"],
    package_readme: ["package-readme"],
    reload: ["reload-file"],
    inspect: ["inspect", "process-info", "children"],
    bindings: :local,
    name_term: :local,
    send_message: :local,
    lend: :local,
    keep_run: :local,
    kept_runs: :local,
    forget_runs: :local,
    actors: ["actors"],
    crashes: :local,
    running: :local,
    running_system: :local,
    processes: ["process-tree"],
    complete: ["complete"],
    hover: ["hover"],
    diagnostics: ["diagnostics"],
    statements: ["statements"],
    input_finished: ["input-finished"],
    command: ["command"],
    erlang_help: ["erlang-help"],
    changes: ["changes"],
    browse_classes: ["browse-classes"],
    browse_protocols: ["browse-protocols"],
    browse_method_source: ["browse-method-source"],
    browse_class_definition: ["browse-class-definition"],
    browse_native_source: ["browse-native-source"],
    browse_native_modules: ["browse-native-modules"],
    browse_native_module_source: ["browse-native-source"],
    browse_type_aliases: ["browse-type-aliases"],
    browse_alias_source: ["browse-alias-source"],
    browse_categories: ["browse-categories"],
    senders: ["nav-query"],
    implementors: ["nav-query"],
    conforming_classes: ["nav-query"],
    type_users: ["nav-query"],
    callers_of_native_module: ["nav-query"],
    keyword_selector: ["nav-query"],
    symbols: ["nav-symbols"],
    subscribe_transcript: :local,
    subscribe_bindings: :local,
    subscribe_classes: :local,
    subscribe_reload_check: :local,
    subscribe_crashes: :local,
    subscribe_object: :local,
    unsubscribe_object: :local,
    reload_findings: ["reload-findings"],
    pid_stats: ["pid-stats"],
    supervision: ["process-info"],
    project_tests: ["project-tests"],
    run_tests: ["test", "test-all"],
    start_tests: ["start-tests"],
    test_run: ["test-runs"],
    test_runs: ["test-runs"],
    subscribe_test_runs: :local,
    cancel_tests: ["cancel-tests"],
    load_tests: ["load-tests"],
    load_project: ["load-project"],
    application: ["info"],
    start_application: ["start-application"],
    git_status: ["git-status"],
    git_diff: ["git-diff"],
    git_log: ["git-log"],
    git_branch: ["git-branch"],
    git_stage: ["git-stage"],
    git_unstage: ["git-unstage"],
    git_commit: ["git-commit"],
    git_new_branch: ["git-new-branch"],
    git_push: ["git-push"],
    git_revert_file: ["git-revert-file"],
    kill: ["kill"]
  }

  @doc """
  What `op` dispatches in the runtime: the wire operations it sends, or `:local`
  (no wire operation). `nil` for an op outside the vocabulary. See `@wire_ops`.
  """
  @spec wire_ops(atom()) :: [String.t()] | :local | nil
  def wire_ops(op), do: Map.get(@wire_ops, op)

  @doc "The full authorized op vocabulary (catalog keys)."
  @spec ops() :: [atom()]
  def ops, do: Map.keys(@ops)

  @doc "True if `op` is in the authorized vocabulary."
  @spec known?(atom()) :: boolean()
  def known?(op), do: Map.has_key?(@ops, op)

  @doc "The capability class of `op`, or `nil` if unknown."
  @spec capability(atom()) :: capability() | nil
  def capability(op), do: Map.get(@ops, op)

  @doc """
  Dispatch a curated op to the workspace, returning its live-term result.

  Order of checks (all **before** any dist call):

    1. Off-vocabulary op → `{:error, :forbidden_op}` (no dist call).
    2. RBAC per-op authorization (BT-2421), keyed to the op's capability class
       and the role carried in `ctx[:role]`. A denied op → `{:error,
       :unauthorized}`, audited, **no dist call**. When `ctx` carries no role
       (auth disabled — the trusted localhost story) the op is treated as
       Owner-authorized.
    3. Authorized → audited, then invoked on the workspace client.

  `ctx` carries `:role` (RBAC) and `:user` (audit).
  """
  @spec dispatch(atom(), map(), map()) :: term()
  def dispatch(op, params, ctx \\ %{}) do
    role = Map.get(ctx, :role, :owner)
    user = Map.get(ctx, :user)

    cond do
      not known?(op) ->
        Logger.warning("facade rejected off-vocabulary op: #{inspect(op)}",
          domain: [:beamtalk, :liveview]
        )

        {:error, :forbidden_op}

      BtAttach.Rbac.authorize(role, op) != :ok ->
        BtAttach.Rbac.audit(user, op, role, :deny)
        {:error, :unauthorized}

      true ->
        BtAttach.Rbac.audit(user, op, role, :allow)
        invoke(op, params, ctx)
    end
  end

  defp numbers?(seqs), do: match?([_ | _], seqs) and Enum.all?(seqs, &is_integer/1)

  # A test run's optional stop id (BT-5728).
  defp run_id?(run), do: is_nil(run) or (is_binary(run) and run != "")

  # Route each op to the workspace client. Every op in `@ops` has a clause
  # (`facade_parity_test.exs`); the catch-all below answers `:unsupported_op` for
  # an op called with params no clause accepts, rather than silently no-op'ing.
  defp invoke(:eval, %{session_pid: pid, code: code}, _ctx), do: client().eval(pid, code)
  defp invoke(:interrupt, %{session_pid: pid}, _ctx), do: client().interrupt(pid)

  defp invoke(:inspect, %{term: term}, _ctx), do: client().inspect_value(term)
  defp invoke(:bindings, %{session_pid: pid}, _ctx), do: client().list_bindings(pid)

  defp invoke(:name_term, %{session_pid: pid, name: name, term: term}, _ctx),
    do: client().name_term(pid, name, term)

  defp invoke(:send_message, %{session_pid: pid, term: term, message: message}, _ctx),
    do: client().send_message(pid, term, message)

  defp invoke(:lend, %{owner: owner, lent: lent}, _ctx), do: client().lend(owner, lent)

  defp invoke(:keep_run, %{sealed: sealed}, _ctx),
    do: client().keep_run(sealed)

  defp invoke(:kept_runs, _params, _ctx), do: client().kept_runs()
  defp invoke(:forget_runs, _params, _ctx), do: client().forget_runs()

  defp invoke(:changes, %{turns: true}, _ctx), do: client().changes_and_turns()
  defp invoke(:changes, _params, _ctx), do: client().change_history()

  # BT-5199: the Inspector's "Kill actor" action and the actor list, each the
  # wire operation of the same name through `beamtalk_repl_ops`. `kill` is
  # `:admin` (Owner-only); `actors` is an Observer read.
  defp invoke(:kill, %{term: term}, _ctx), do: client().kill_actor(term)
  defp invoke(:actors, %{soon: true}, _ctx), do: client().actors_soon()
  defp invoke(:actors, _params, _ctx), do: client().actors()
  defp invoke(:crashes, _params, _ctx), do: client().crashes()

  # BT-5825 (ADR 0092): the supervision tree (`process-tree`), which tells the Tests
  # page which supervisors run. The Inspector's tree is `running` (BT-7572).
  defp invoke(:processes, _params, _ctx), do: client().supervision_tree()
  defp invoke(:running, _params, _ctx), do: client().running()
  defp invoke(:running_system, _params, _ctx), do: client().running_system()

  # ADR 0105 Phase 1 (BT-2779): current live snapshot of reload-induced
  # findings — the page's first-load
  # counterpart to the `reload_check` push stream (`subscribe_reload_check`
  # below), same relationship `changes` has to `subscribe_classes`.
  defp invoke(:reload_findings, _params, _ctx), do: client().reload_findings()

  # ADR 0096 (BT-2488): the four browse ops. Each returns a
  # `{:value, json_value}` live term (the wire-shaped browse rows) verbatim —
  # JSON only at the WebSocket edge. `side` defaults to `"instance"` (the
  # browser's default toggle); the selector / class params are required by the
  # respective ops and validated workspace-side (a missing class / bad side
  # comes back as a structured `#beamtalk_error{}`).
  defp invoke(:browse_classes, _params, _ctx), do: client().browse_classes()

  defp invoke(:browse_protocols, %{class: class} = params, _ctx) do
    side = Map.get(params, :side, "instance")

    if is_binary(class) and is_binary(side),
      do: client().browse_protocols(class, side),
      else: {:error, :invalid_params}
  end

  defp invoke(:browse_method_source, %{class: class, selector: selector} = params, _ctx) do
    side = Map.get(params, :side, "instance")

    if is_binary(class) and is_binary(side) and is_binary(selector),
      do: client().browse_method_source(class, side, selector),
      else: {:error, :invalid_params}
  end

  defp invoke(:browse_class_definition, %{class: class}, _ctx) do
    if is_binary(class),
      do: client().browse_class_definition(class),
      else: {:error, :invalid_params}
  end

  # BT-3238: the divider-grouped method view for a single class.
  defp invoke(:browse_categories, %{class: class}, _ctx) do
    if is_binary(class),
      do: client().browse_categories(class),
      else: {:error, :invalid_params}
  end

  # BT-2578: the backing Erlang source of a native: class. `selector` is
  # optional — present → also resolve the matching `handle_call` clause; absent
  # → whole-module view. A non-native class comes back as a structured
  # `#beamtalk_error{}` workspace-side.
  defp invoke(:browse_native_source, %{class: class} = params, _ctx) do
    if is_binary(class),
      do:
        client().browse_native_source(
          class,
          Map.get(params, :selector),
          Map.get(params, :side, "instance")
        ),
      else: {:error, :invalid_params}
  end

  # BT-2648: enumerate a loaded package's hand-written native Erlang modules
  # (no params) — the source of the list of native modules.
  defp invoke(:browse_native_modules, _params, _ctx), do: client().browse_native_modules()

  # BT-2903 (ADR 0108 Phase 8): enumerate every loaded package's declared
  # `type` aliases (no params) — the source of the list of them
  # data source.
  defp invoke(:browse_type_aliases, _params, _ctx), do: client().browse_type_aliases()

  # BT-3314: the read-only source view for a declared type alias, keyed by
  # `name` (+ optional `package` to disambiguate a same-named alias from a
  # different package — see `browse_type_aliases`'s no-dedupe note).
  defp invoke(:browse_alias_source, %{name: name} = params, _ctx) do
    if is_binary(name),
      do: client().browse_alias_source(name, Map.get(params, :package)),
      else: {:error, :invalid_params}
  end

  # BT-2648: the read-only native pane keyed by a standalone native `module`
  # (no backing class) — the module surfaced by `browse_native_modules`.
  defp invoke(:browse_native_module_source, %{module: module}, _ctx) do
    if is_binary(module),
      do: client().browse_native_module_source(module),
      else: {:error, :invalid_params}
  end

  # BT-2495: senders and implementors, and the symbol index. Each
  # routes to the matching navigation read on the workspace client (`nav-query` /
  # `nav-symbols`) and returns the live `{:value, _}` term verbatim. The selector
  # param is required by `senders`/`implementors`; `symbols` takes an optional
  # `scope` (`"all"` default). Bad params come back as `:invalid_params` with no
  # dist call, matching the browse ops.
  defp invoke(:senders, %{selector: selector}, _ctx) do
    if is_binary(selector),
      do: client().senders_of(selector),
      else: {:error, :invalid_params}
  end

  # BT-4455: the full keyword selector at a clicked keyword part. `code` /
  # `before` / `suffix` are the hover op's editor context; a bad shape is
  # `:invalid_params` with no dist call.
  defp invoke(:keyword_selector, %{code: code} = params, _ctx) do
    context = %{before: Map.get(params, :before, ""), suffix: Map.get(params, :suffix, "")}

    if is_binary(code) and is_binary(context.before) and is_binary(context.suffix),
      do: client().keyword_selector_at(code, context),
      else: {:error, :invalid_params}
  end

  defp invoke(:implementors, %{selector: selector}, _ctx) do
    if is_binary(selector),
      do: client().implementors_of(selector),
      else: {:error, :invalid_params}
  end

  # BT-2639: `protocol` is the protocol's name; it routes to the matching `nav-query`
  # kind on the workspace client and returns the live `{:value, _}` term verbatim. Bad
  # params come back as `:invalid_params` with no dist call, matching the
  # senders/implementors ops.
  defp invoke(:conforming_classes, %{protocol: protocol}, _ctx) do
    if is_binary(protocol),
      do: client().conforming_classes_of(protocol),
      else: {:error, :invalid_params}
  end

  defp invoke(:type_users, %{name: name}, _ctx) do
    if is_binary(name),
      do: client().type_users_of(name),
      else: {:error, :invalid_params}
  end

  # BT-2669: the native-module "Callers" view. `module` is the native (Erlang)
  # module name; routes to the `callers_of_native_module` nav-query kind and
  # returns the live `{:value, _}` term verbatim. Bad params come back as
  # `:invalid_params` with no dist call, matching the senders/implementors ops.
  defp invoke(:callers_of_native_module, %{module: module}, _ctx) do
    if is_binary(module),
      do: client().callers_of_native_module(module),
      else: {:error, :invalid_params}
  end

  defp invoke(:symbols, params, _ctx) do
    scope = Map.get(params, :scope, "all")

    if is_binary(scope),
      do: client().symbol_index(scope),
      else: {:error, :invalid_params}
  end

  # BT-2544: backend-driven autocomplete for the CodeMirror editors. `code` is
  # the current line up to the caret; the client reuses the REPL `complete` op
  # (receiver-aware, binding-aware) and returns `{:ok, [String.t()]}`. Capability
  # is `:read` (completion runs no user code), so the Observer role completes
  # too. A bad shape is `:invalid_params` with no dist call, matching the nav ops.
  defp invoke(:complete, %{session_pid: pid, code: code} = params, _ctx) do
    if is_pid(pid) and is_binary(code),
      do: client().complete(pid, code, self_is(params)),
      else: {:error, :invalid_params}
  end

  # BT-2555: live-image hover for the CodeMirror editors. `code` is the editor
  # line up to the hovered token; the client resolves it to class/method docs
  # against the live image via the `hover` op and returns `{:ok, String.t()}`
  # (the markdown, "" when nothing resolves). Capability `:read` (no user code),
  # so the Observer role hovers too. A bad shape is `:invalid_params` with no
  # dist call, matching `:complete`. The optional `before`/`suffix` editor
  # context (BT-4343) lets a hovered keyword part resolve its full keyword
  # selector, even for a send split across lines.
  defp invoke(:hover, %{session_pid: pid, code: code} = params, _ctx) do
    context = %{before: Map.get(params, :before, ""), suffix: Map.get(params, :suffix, "")}

    context = Map.merge(context, self_is(params))

    if is_pid(pid) and is_binary(code) and is_binary(context.before) and
         is_binary(context.suffix),
       do: client().hover(pid, code, context),
       else: {:error, :invalid_params}
  end

  # BT-2556: parse-only diagnostics for the CodeMirror editors. `code` is the
  # full editor buffer; the client runs the compiler's side-effect-free
  # `diagnostics` path and returns `{:ok, [diagnostic]}` (each a map with
  # `from`/`to`/`severity`/`message`). Like `:complete`/`:hover` it runs in
  # the session's context, so `session_pid` is required alongside `code`
  # (BT-6877). Capability `:read` (no user code), so the Observer
  # role sees diagnostics too. A non-binary `code` is `:invalid_params` with no
  # dist call, matching `:complete`/`:hover`.
  # `mode` (BT-2569) selects the parse grammar: `"expression"` (default — a
  # top-level script) or `"method"` (a bare method body). Absent → `"expression"`, so the Workspace/REPL editors are
  # unaffected. A non-binary `code` is `:invalid_params` with no dist call.
  defp invoke(:diagnostics, %{session_pid: pid, code: code} = params, _ctx) do
    if is_pid(pid) and is_binary(code) do
      # Normalise `mode` to a known binary at the facade boundary — the shared
      # capability gate for every caller, not just the LiveView. Anything but
      # "method" degrades to the safe default, so a caller that bypasses the
      # LiveView event whitelist can't push a non-binary into
      # `Workspace.diagnostics/2`'s `is_binary(mode)` guard (BT-2569).
      mode = if Map.get(params, :mode) == "method", do: "method", else: "expression"

      client().diagnostics(pid, code, mode)
    else
      {:error, :invalid_params}
    end
  end

  defp invoke(:statements, %{session_pid: pid, code: code}, _ctx)
       when is_pid(pid) and is_binary(code),
       do: client().statements(pid, code)

  defp invoke(:statements, _params, _ctx), do: {:error, :invalid_params}

  defp invoke(:input_finished, %{session_pid: pid, code: code}, _ctx)
       when is_pid(pid) and is_binary(code),
       do: client().input_finished(pid, code)

  defp invoke(:input_finished, _params, _ctx), do: {:error, :invalid_params}

  defp invoke(:command, %{line: line}, _ctx) when is_binary(line), do: client().command(line)
  defp invoke(:command, _params, _ctx), do: {:error, :invalid_params}

  defp invoke(:erlang_help, %{module: module, function: function}, _ctx)
       when is_binary(module) and (is_binary(function) or is_nil(function)),
       do: client().erlang_help(module, function)

  defp invoke(:erlang_help, _params, _ctx), do: {:error, :invalid_params}

  # BT-2557: `run_tests` runs all tests (`class` is nil) or a
  # single class (`class` is a binary). A non-binary, non-nil class is a bad
  # shape → `:invalid_params` with no dist call, matching the browse ops.
  # BT-5728: an optional binary `run` id lets `cancel_tests` stop the run or
  # load; anything else is `:invalid_params`.
  defp invoke(:project_tests, %{kind: kind} = params, _ctx) do
    case {kind, params} do
      {:classes, _} ->
        client().project_tests(%{"kind" => "classes"})

      {:load, _} ->
        client().project_tests(%{"kind" => "load"})

      {:senders, %{selector: selector}} when is_binary(selector) ->
        client().project_tests(%{"kind" => "senders", "selector" => selector})

      {:tests_of, %{class: class}} when is_binary(class) ->
        client().project_tests(%{"kind" => "tests-of", "class" => class})

      {:class, %{class: class}} when is_binary(class) ->
        client().project_tests(%{"kind" => "class", "class" => class})

      _ ->
        {:error, :invalid_params}
    end
  end

  defp invoke(:run_tests, params, _ctx) do
    class = Map.get(params, :class)
    run = Map.get(params, :run)

    if (is_nil(class) or is_binary(class)) and run_id?(run),
      do: client().run_tests(class, run),
      else: {:error, :invalid_params}
  end

  defp invoke(:start_tests, %{run: run, of: of, program: program}, _ctx)
       when is_binary(run) and run != "" and program in ["own", "running"] do
    if is_nil(of) or (is_list(of) and Enum.all?(of, &is_binary/1)),
      do: client().start_tests(run, of, program),
      else: {:error, :invalid_params}
  end

  defp invoke(:start_tests, _params, _ctx), do: {:error, :invalid_params}

  defp invoke(:test_run, %{number: number, wait: wait}, _ctx)
       when is_integer(number) and is_integer(wait) and wait >= 0,
       do: client().test_run(number, wait)

  defp invoke(:test_run, _params, _ctx), do: {:error, :invalid_params}
  defp invoke(:test_runs, _params, _ctx), do: client().test_runs()
  defp invoke(:subscribe_test_runs, %{pid: pid}, _ctx), do: client().subscribe_test_runs(pid)

  # BT-2557: load the project's test/ files into the live image so that they
  # can be run.
  # BT-7374: with `background`, the workspace goes on with it when the page is gone.
  defp invoke(:load_tests, %{background: true} = params, _ctx) do
    run = Map.get(params, :run)
    class = Map.get(params, :class)

    if is_binary(run) and run != "" and (is_nil(class) or is_binary(class)),
      do: client().start_loading_tests(run, class),
      else: {:error, :invalid_params}
  end

  defp invoke(:load_tests, params, _ctx) do
    run = Map.get(params, :run)
    if run_id?(run), do: client().load_tests(run), else: {:error, :invalid_params}
  end

  defp invoke(:load_project, %{session_pid: pid} = params, _ctx) when is_pid(pid) do
    run = Map.get(params, :run)
    if run_id?(run), do: client().load_project(pid, run), else: {:error, :invalid_params}
  end

  defp invoke(:load_project, _params, _ctx), do: {:error, :invalid_params}

  # BT-5728: Stop. The workspace stops the run started with this `run` id.
  defp invoke(:cancel_tests, %{run: run}, _ctx) when is_binary(run) and run != "",
    do: client().cancel_tests(run)

  defp invoke(:cancel_tests, _params, _ctx), do: {:error, :invalid_params}

  # BT-5204: `flush` dispatches the `flush` operation. The optional scope
  # (`:class`, `:file`, `:kind` or `:selector`) and `:confirm_destructive` ride through as the
  # operation's own params; an absent key is not sent. The confirmation rule is
  # the operation's: only a boolean `true` applies the destructive tier.
  defp invoke(:flush, params, _ctx),
    do:
      client().flush(
        Keyword.new(Map.take(params, [:class, :file, :kind, :selector, :confirm_destructive]))
      )

  # BT-2590: the workspace `autoflush` boolean. Returns the flag directly (never a
  # `{:ok, _}` tuple), so the caller can branch on it without unwrapping, or
  # `{:error, _}` when it could not be read.
  defp invoke(:autoflush, _params, _ctx), do: client().autoflush()

  # `nil` when there is no project or the workspace does not say, never an error.
  defp invoke(:project, _params, _ctx), do: client().project()
  defp invoke(:project_text, %{name: name}, _ctx), do: client().project_text(name)

  defp invoke(:application, _params, _ctx), do: client().application()

  defp invoke(:start_application, _params, _ctx), do: client().start_application()
  defp invoke(:packages, _params, _ctx), do: client().packages()

  defp invoke(:package_readme, %{package: package}, _ctx),
    do: client().package_readme(package)

  # `side` is the editor tab's side (BT-5421); a payload without one is the
  # instance side. The ChangeLog author is the signed-in user in `ctx`, never a
  # value from `params` (BT-5728).
  defp invoke(:save, %{class: class, selector: selector, source: source} = params, ctx) do
    side = Map.get(params, :side, "instance")

    client().save_method(
      class,
      selector,
      source,
      side,
      audit_author(ctx),
      Map.get(params, :base_version)
    )
  end

  # ADR 0082 Phase 5 (BT-2293): create a new class from source at a path
  # (`Workspace newClass:at:`). Both args are required binaries; a bad shape is
  # `:invalid_params` with no dist call, matching the browse ops.
  defp invoke(:new_class, %{source: source, path: path}, ctx) do
    if is_binary(source) and is_binary(path),
      do: client().new_class(source, path, audit_author(ctx)),
      else: {:error, :invalid_params}
  end

  # The comment of a class (BT-7490). `base_version` as for `:save`.
  defp invoke(:save_class_comment, %{class: class, comment: comment} = params, ctx) do
    base_version = Map.get(params, :base_version)

    if is_binary(class) and is_binary(comment) and
         (is_nil(base_version) or is_binary(base_version)),
       do: client().save_class_comment(class, comment, base_version, audit_author(ctx)),
       else: {:error, :invalid_params}
  end

  # ADR 0082 Phase 5 (BT-2293): revert one pending in-memory method patch by its
  # `(class, selector)` — the binaries carried by a `Workspace changes` row.
  # `side` (ADR 0112, BT-3187) is the same row's `side` field, threaded through
  # so a same-selector instance-side/class-side pair is not ambiguous; it is
  # optional (absent/nil reproduces the old side-agnostic behavior).
  defp invoke(:revert, %{class: class, selector: selector} = params, _ctx) do
    if is_binary(class) and is_binary(selector),
      do: client().revert(class, selector, Map.get(params, :side)),
      else: {:error, :invalid_params}
  end

  # ADR 0169 Decision 4: undo several unsaved changes in one step, by their `seq`.
  defp invoke(:revert_entries, %{seqs: seqs}, _ctx) do
    if numbers?(seqs), do: client().revert_entries(seqs), else: {:error, :invalid_params}
  end

  # And make them again.
  defp invoke(:put_back_entries, %{seqs: seqs}, _ctx) do
    if numbers?(seqs), do: client().put_back_entries(seqs), else: {:error, :invalid_params}
  end

  # BT-5728: the editor's Remove / Rename actions, recorded in the ChangeLog under
  # the signed-in user (`audit_author/1`), as saves are. The class and selector names
  # travel as params of the matching wire op; nothing is spliced into Beamtalk
  # source. `side` is `"instance"` (the default) or `"class"`; anything else, or
  # a non-binary name, is `:invalid_params` with no dist call.
  defp invoke(:remove_method, %{class: class, selector: selector} = params, ctx) do
    side = Map.get(params, :side, "instance")

    if is_binary(class) and is_binary(selector) and side in ["instance", "class"],
      do: client().remove_method(class, selector, side, audit_author(ctx)),
      else: {:error, :invalid_params}
  end

  defp invoke(:remove_class, %{class: class}, ctx) do
    if is_binary(class),
      do: client().remove_class(class, audit_author(ctx)),
      else: {:error, :invalid_params}
  end

  defp invoke(:rename_class, %{class: class, new_name: new_name}, ctx) do
    if is_binary(class) and is_binary(new_name),
      do: client().rename_class(class, new_name, audit_author(ctx)),
      else: {:error, :invalid_params}
  end

  defp invoke(
         :rename_method,
         %{class: class, selector: selector, new_selector: new_selector} = params,
         ctx
       ) do
    side = Map.get(params, :side, "instance")

    if is_binary(class) and is_binary(selector) and is_binary(new_selector) and
         side in ["instance", "class"],
       do: client().rename_method(class, selector, new_selector, side, audit_author(ctx)),
       else: {:error, :invalid_params}
  end

  # A refactor op missing a required name is a bad request too, not an
  # unsupported op.
  defp invoke(op, _params, _ctx)
       when op in [:remove_method, :remove_class, :rename_class, :rename_method],
       do: {:error, :invalid_params}

  defp invoke(:subscribe_transcript, %{pid: pid}, _ctx), do: client().subscribe_transcript(pid)
  defp invoke(:subscribe_bindings, %{pid: pid}, _ctx), do: client().subscribe_bindings(pid)

  # BT-2598: the class-lifecycle push stream. Registers the LiveView pid on the
  # `classes` stream so a `ClassLoaded`/`ClassRemoved` (including any hot
  # redefinition — an in-memory patch or the disk→image reload after a git
  # revert) pushes a refresh trigger to the page. Read capability (a
  # subscription registration runs no user code), like the other subscribe ops.
  defp invoke(:subscribe_classes, %{pid: pid}, _ctx), do: client().subscribe_classes(pid)

  # ADR 0105 Phase 1 (BT-2779): the reload-induced-findings push stream.
  # Registers the LiveView pid on the `reload_check` stream so a
  # `ReloadCheckCompleted` announcement pushes a refresh, mirroring
  # `subscribe_classes` exactly.
  defp invoke(:subscribe_reload_check, %{pid: pid}, _ctx),
    do: client().subscribe_reload_check(pid)

  defp invoke(:subscribe_crashes, %{pid: pid}, _ctx), do: client().subscribe_crashes(pid)

  # BT-2598: reload a `.bt` file from disk into the live image after a
  # content-mutating git op (revert), so image == disk (BT-2585). `path` is the
  # project-relative path git restored; a bad shape is `:invalid_params` with no
  # dist call, matching the browse ops. `:change` — Owner-only, like `save`.
  defp invoke(:reload, %{path: path}, _ctx) do
    if is_binary(path), do: client().reload_file(path), else: {:error, :invalid_params}
  end

  # ADR 0095 §5 / BT-2489: per-object change tracking. `subscribe_object` watches
  # one inspected actor (`term`) for the LiveView `pid`; `pid_stats` reads its
  # live process metrics. The term is the live `{:beamtalk_object, ...}` handle
  # held in the Inspector pane; non-pid-backed terms come back
  # `{:error, :not_inspectable}` from the client.
  defp invoke(:subscribe_object, %{term: term, pid: pid}, _ctx),
    do: client().subscribe_object_changes(term, pid)

  defp invoke(:unsubscribe_object, %{term: term, pid: pid}, _ctx),
    do: client().unsubscribe_object_changes(term, pid)

  defp invoke(:pid_stats, %{term: term}, _ctx), do: client().pid_stats(term)
  defp invoke(:supervision, %{term: term}, _ctx), do: client().supervision(term)

  # ADR 0082 Amendment 1 (BT-2586): the git ops. Read ops take no
  # session/receiver context — they inspect the on-disk working tree directly.
  # `git_status`/`git_log` need no params; `git_diff` requires a binary `path`.
  defp invoke(:git_status, _params, _ctx), do: client().git_status()

  defp invoke(:git_branch, _params, _ctx), do: client().git_branch()

  defp invoke(:git_diff, %{path: path}, _ctx) do
    if is_binary(path), do: client().git_diff(path), else: {:error, :invalid_params}
  end

  defp invoke(:git_log, params, _ctx) do
    count = Map.get(params, :count, 20)

    if is_integer(count) and count > 0,
      do: client().git_log(count),
      else: {:error, :invalid_params}
  end

  # Mutating git ops (Owner-gated via :save). `path`/`message` are required
  # binaries; a bad shape is `:invalid_params` with no dist call, matching the
  # browse ops.
  defp invoke(:git_stage, %{path: path}, _ctx) do
    if is_binary(path), do: client().git_stage(path), else: {:error, :invalid_params}
  end

  defp invoke(:git_unstage, %{path: path}, _ctx) do
    if is_binary(path), do: client().git_unstage(path), else: {:error, :invalid_params}
  end

  # `branch` is the one the person saw: the commit is refused on another.
  defp invoke(:git_commit, %{message: message, branch: branch}, _ctx) do
    if is_binary(message) and is_binary(branch),
      do: client().git_commit(message, branch),
      else: {:error, :invalid_params}
  end

  defp invoke(:git_new_branch, %{name: name}, _ctx) do
    if is_binary(name), do: client().git_new_branch(name), else: {:error, :invalid_params}
  end

  # A push uses the sign-ins of the person at the workspace's machine, so it is not for a
  # front that others can reach.
  defp invoke(:git_push, %{branch: branch, main_too: main_too}, _ctx) do
    cond do
      BtAttach.Reach.beyond() != nil -> {:error, :push_not_here}
      is_binary(branch) and is_boolean(main_too) -> client().git_push(branch, main_too)
      true -> {:error, :invalid_params}
    end
  end

  # `shown` is the version of the diff that the person was asked about.
  defp invoke(:git_revert_file, %{path: path, shown: shown}, _ctx) do
    if is_binary(path) and is_binary(shown),
      do: client().git_revert_file(path, shown),
      else: {:error, :invalid_params}
  end

  defp invoke(:git_revert_file, %{path: path}, _ctx) do
    if is_binary(path), do: client().git_revert_file(path), else: {:error, :invalid_params}
  end

  defp invoke(op, _params, _ctx), do: {:error, {:unsupported_op, op}}

  defp client, do: Application.get_env(:bt_attach, :workspace_client, BtAttach.Workspace)

  defp audit_author(ctx), do: BtAttach.AuditAuthor.for_user(Map.get(ctx, :user))

  # BT-4463, BT-7578: what `self` is in the text: the class and side of the method that is
  # edited, or of the object that a message goes to. Both or neither.
  defp self_is(%{class: class, side: side}) when is_binary(class) and is_binary(side),
    do: %{class: class, side: side}

  defp self_is(_params), do: %{}
end
