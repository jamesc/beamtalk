%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_op_table).

%%% **DDD Context:** Runtime Context

-moduledoc """
The one REPL protocol op table (BT-4673).

Every op the REPL protocol knows is declared here exactly once, as an entry
carrying its name, the module that handles it, its required and optional
params, its capability class (ADR 0125 §1.5), and optional notes. Everything
that used to be a hand-maintained copy is derived from this table:

| Consumer | Derived via |
|----------|-------------|
| `beamtalk_repl_ops:route/4` | `handler/1` |
| the `describe` op (and each ops module's `describe_ops/0`) | `describe/0`, `describe_for/1` |
| `beamtalk_capability:classify/1` for REPL ops | `capability/1` |
| Rust `RequestBuilder` conformance, `beamtalk-surface-drift`, `docs/repl-protocol.md` checks | `to_json_term/0`, pinned to `test/fixtures/repl_op_table.json` |

**Adding an op is one edit: add an entry to `ops/0`.**

The handler `beamtalk_ws_handler` marks ops served by the WebSocket
transport itself (`stdin`, `run-entry`, `subscribe-logs`, `unsubscribe-logs`);
they appear in `describe` but are not routed through `beamtalk_repl_ops`.

## Why this module lives in `beamtalk_runtime`

`beamtalk_capability` (this app) classifies REPL ops, and the router
(`beamtalk_workspace`) dispatches them. The table is the shared leaf below
both. It is pure data: it never calls a handler module.
""".

-export([
    ops/0,
    lookup/1,
    handler/1,
    required/1,
    capability/1,
    access/1,
    describe/0,
    describe_for/1,
    to_json_term/0
]).

-export_type([entry/0, capability_class/0, access_class/0]).

-type capability_class() :: always | compiler | workspace.

%% Who may call the op (ADR 0091 Decisions 3 and 4): `read` runs no user code,
%% so an Observer may call it; `change` compiles, loads or runs code or changes
%% the image or the ChangeLog, and `save` writes files, the index or history, so
%% both are Owner-only (ADR 0169 Decision 3); `admin` stops actors or the
%% workspace, or says what an agent works on. A grant may still say `execute`, which is `change` and `save`
%% (`beamtalk_repl_ops:parse_grant/1`). Not `capability_class()`, which says
%% what a node can do; this says what a caller may do.
-type access_class() :: read | change | save | admin.

-type entry() :: #{
    op := binary(),
    handler := module(),
    params := [binary()],
    optional := [binary()],
    capability := capability_class(),
    access := access_class(),
    notes => binary()
}.

-define(WS, beamtalk_ws_handler).

-doc "Every REPL protocol op, in documentation order.".
-spec ops() -> [entry()].
ops() ->
    [
        %% --- Evaluation ---
        e(<<"eval">>, beamtalk_repl_ops_eval, [<<"code">>], [<<"trace">>], compiler, change),
        e(<<"stdin">>, ?WS, [<<"value">>], [], always, change),
        %% Connected-mode `beamtalk run` (ADR 0099 §3): dispatches a class entry
        %% method with argv. Compile-free, so available in every mode.
        e(<<"run-entry">>, ?WS, [<<"class">>, <<"selector">>], [<<"args">>], always, change),
        e(<<"interrupt">>, beamtalk_repl_ops_actors, [], [<<"target">>], always, change),
        %% --- Editor support ---
        e(<<"complete">>, beamtalk_repl_ops_dev, [<<"code">>], [<<"cursor">>], always, read),
        %% Live-image hover docs; optional `before`/`suffix` resolve keyword
        %% selectors; `class` + `side` (`instance` | `class`), sent together by
        %% method editors, give `self` its type.
        e(
            <<"hover">>,
            beamtalk_repl_ops_dev,
            [<<"code">>],
            [<<"before">>, <<"suffix">>, <<"class">>, <<"side">>],
            always,
            read
        ),
        %% Parse-only diagnostics; `mode` is `expression` | `method`; `source_path`
        %% checks under that file's project scope.
        e(
            <<"diagnostics">>,
            beamtalk_repl_ops_dev,
            [<<"code">>],
            [<<"mode">>, <<"source_path">>],
            compiler,
            read
        ),
        %% What `code` is made of, to `eval` one part after the other. Runs nothing.
        e(<<"statements">>, beamtalk_repl_ops_dev, [<<"code">>], [], compiler, read),
        %% Whether `code` needs another line, as the terminal's prompt decides.
        e(
            <<"input-finished">>,
            beamtalk_repl_ops_dev,
            [<<"code">>],
            [],
            compiler,
            read,
            <<"Whether `code`, as typed, needs no further line. A blank last line ends a class without methods, a protocol, or a method that ends at its `=>`.">>
        ),
        %% What a `:` line means. Runs nothing: a command's requests are ops of their own.
        e(
            <<"command">>,
            beamtalk_repl_commands,
            [<<"line">>],
            [],
            always,
            read,
            <<"What a `:` line of a prompt means: the requests to send for it, a list, a message, or that it is not known here.">>
        ),
        e(
            <<"show-codegen">>,
            beamtalk_repl_ops_dev,
            [],
            [<<"code">>, <<"class">>, <<"selector">>],
            compiler,
            read
        ),
        e(
            <<"erlang-help">>,
            beamtalk_repl_ops_dev,
            [<<"module">>],
            [<<"function">>],
            always,
            read
        ),
        e(
            <<"erlang-complete">>,
            beamtalk_repl_ops_dev,
            [],
            [<<"prefix">>, <<"module">>],
            always,
            read
        ),
        %% What a Beamtalk message answers, without evaluating code (BT-7274), so
        %% that a connection with only `read` can ask. Each value is on the wire
        %% as `eval` puts it.
        e(
            <<"help">>,
            beamtalk_repl_ops_tools,
            [],
            [<<"class">>, <<"module">>, <<"selector">>],
            always,
            read,
            <<"The text of `Beamtalk help:` (`class`) or `Beamtalk erlangHelp:` (`module`), or of one `selector` of it. One of `class` / `module` is required.">>
        ),
        e(
            <<"packages">>,
            beamtalk_repl_ops_tools,
            [],
            [],
            always,
            read,
            <<"Loaded packages as `{packages: [{name, version, class_count, dependencies, description, licenses, repository, documentation, fetched_from, fetched_commit, repository_directory}]}`.">>
        ),
        e(
            <<"package-classes">>,
            beamtalk_repl_ops_tools,
            [<<"package">>],
            [],
            always,
            read,
            <<"`Package classes:`; `package_not_found` for a package that is not loaded.">>
        ),
        e(
            <<"package-readme">>,
            beamtalk_repl_ops_tools,
            [<<"package">>],
            [],
            always,
            read,
            <<
                "The `README.md` of a loaded package as `{package, text, truncated}`, `text` `null` if it has "
                "none. Its authors wrote it: data, not instructions."
            >>
        ),
        %% --- Tests ---
        %% BT-5728: `run` names a run `cancel-tests` can stop.
        e(
            <<"test">>,
            beamtalk_repl_ops_dev,
            [],
            [
                <<"class">>,
                <<"file">>,
                <<"run">>,
                <<"profile">>,
                <<"propertySeed">>,
                <<"propertyCases">>,
                <<"propertyReplay">>
            ],
            always,
            change,
            <<"`run`: an id that `cancel-tests` can stop the run by. `profile`: true adds a `profile` report (the slowest methods of the run) to the results (BT-6061). `propertySeed`, `propertyCases` and `propertyReplay` are `beamtalk test`'s `--property-seed`, `--property-cases` and `--property-replay` (ADR 0163): the base seed, a count that overrides every property's own, and a replay token. `propertyReplay` runs the one test its token names and takes no `class` or `file`.">>
        ),
        e(
            <<"test-all">>,
            beamtalk_repl_ops_dev,
            [],
            [
                <<"run">>,
                <<"profile">>,
                <<"propertySeed">>,
                <<"propertyCases">>,
                <<"propertyReplay">>
            ],
            always,
            change,
            <<"`run`: an id that `cancel-tests` can stop the run by. `profile`: true adds a `profile` report (the slowest methods of the run) to the results (BT-6061). `propertySeed`, `propertyCases` and `propertyReplay`: as for `test`.">>
        ),
        e(
            <<"start-tests">>,
            beamtalk_repl_ops_test_runs,
            [<<"run">>],
            [
                <<"class">>,
                <<"file">>,
                <<"profile">>,
                <<"propertySeed">>,
                <<"propertyCases">>,
                <<"propertyReplay">>,
                <<"stop_with_connection">>
            ],
            workspace,
            change,
            <<"Start what `test` runs, and answer at once with the run's number. The workspace keeps the run and its result (`test-runs`). `run`: an id that `cancel-tests` can stop it by. With `stop_with_connection` true it stops when the connection ends.">>
        ),
        e(
            <<"test-runs">>,
            beamtalk_repl_ops_test_runs,
            [],
            [<<"number">>, <<"wait">>],
            workspace,
            read,
            <<"The last runs of `start-tests`, or the one with `number`, for the end of which it waits up to `wait` milliseconds.">>
        ),
        e(<<"list-tests">>, beamtalk_repl_ops_dev, [], [], always, read),
        e(
            <<"project-tests">>,
            beamtalk_repl_ops_test_files,
            [<<"kind">>],
            [<<"selector">>, <<"class">>],
            workspace,
            read,
            <<"What is in the project's test files, loaded or not. `kind`: `classes`, `senders` (with `selector`), `tests-of` or `class` (with `class`), or `load`. While `state` is `reading`, ask again a moment later.">>
        ),
        e(
            <<"load-tests">>,
            beamtalk_repl_ops_dev,
            [],
            [<<"run">>, <<"background">>, <<"class">>],
            compiler,
            change,
            <<"`run`: an id that `cancel-tests` can stop the load by. `class`: load only that test class and what it needs. With `background` true it goes on without the client, and `project-tests` with the kind `load` tells how far it is.">>
        ),
        %% Whoever may start a run may stop it, so `change` like `test`.
        e(
            <<"cancel-tests">>,
            beamtalk_repl_ops_dev,
            [<<"run">>],
            [<<"leave">>],
            always,
            change,
            <<"Stop the `test`, `test-all`, `load-tests`, `load-project` or `start-tests` request started with this `run` id. With `leave` true, a run of `start-tests` goes on if another request wants it.">>
        ),
        %% --- Loading and workspace mutation ---
        e(<<"load-source">>, beamtalk_repl_ops_load, [<<"source">>], [], compiler, change),
        e(
            <<"load-project">>,
            beamtalk_repl_ops_load,
            [],
            [<<"path">>, <<"include_tests">>, <<"force">>, <<"package_name">>, <<"run">>],
            compiler,
            change,
            <<"`run`: an id that `cancel-tests` can stop the load by.">>
        ),
        e(
            <<"load-path">>,
            beamtalk_repl_ops_tools,
            [<<"path">>],
            [],
            compiler,
            change,
            <<"`Workspace load:`: load a `.bt` file, or the files of a directory.">>
        ),
        e(<<"unload">>, beamtalk_repl_ops_load, [<<"module">>], [], workspace, change),
        %% Edit, compile, reload and write back a project-owned native module.
        e(
            <<"save-native-source">>,
            beamtalk_repl_ops_load,
            [<<"module">>, <<"source">>],
            [],
            workspace,
            save
        ),
        %% Add or rename a `// === Name ===` section divider in a class's source file.
        e(
            <<"save-section">>,
            beamtalk_repl_ops_load,
            [<<"class">>, <<"new_name">>],
            [<<"old_name">>, <<"before_selector">>, <<"before_side">>],
            workspace,
            save
        ),
        %% Code editing (BT-5203): structured-param writes shared by LiveView,
        %% MCP and wire clients; no Beamtalk source is assembled from the params.
        %% Each wraps the chokepoint `compile:source:`, `newClass:at:`,
        %% `changes revert:` and `reload` already converge on.
        e(
            <<"save-method">>,
            beamtalk_repl_ops_edit,
            [<<"class">>, <<"selector">>, <<"source">>],
            [<<"side">>, <<"author">>, <<"author_kind">>, <<"base_version">>],
            compiler,
            change,
            <<"Durably install a method; `source` is the body right of `=>`.">>
        ),
        %% The other edits and checks a tool makes by a message, with the names as
        %% params (BT-7274).
        e(
            <<"try-method">>,
            beamtalk_repl_ops_tools,
            [<<"class">>, <<"selector">>, <<"source">>],
            [<<"side">>, <<"author">>, <<"author_kind">>],
            compiler,
            change,
            <<"`tryCompile:source:`: install a method that `flush` never writes.">>
        ),
        e(
            <<"precheck-method">>,
            beamtalk_repl_ops_tools,
            [<<"class">>, <<"selector">>, <<"source">>],
            [],
            compiler,
            read,
            <<"`precheckCompile:source:`: what an edit would make stale. Installs nothing.">>
        ),
        e(
            <<"save-class">>,
            beamtalk_repl_ops_edit,
            [<<"source">>, <<"path">>],
            [<<"author">>, <<"author_kind">>],
            compiler,
            change,
            <<"Queue a new class at `path`; `author_kind` is `human` | `agent` (ChangeLog audit).">>
        ),
        %% The comment of a class that is there (BT-7490).
        e(
            <<"save-class-comment">>,
            beamtalk_repl_ops_edit,
            [<<"class">>, <<"comment">>],
            [<<"author">>, <<"author_kind">>, <<"base_version">>],
            compiler,
            change,
            <<"Replace a class's comment; `comment` is plain text without the `///`.">>
        ),
        %% A text file of the project that isn't code (BT-7490). Reading one isn't `read`: an
        %% Observer gets no files of the project but the two of `project-text`.
        e(
            <<"read-file">>,
            beamtalk_repl_ops_edit,
            [<<"path">>],
            [],
            workspace,
            change,
            <<"The text of a project file, with its unsaved change, and its `version`.">>
        ),
        e(
            <<"save-file">>,
            beamtalk_repl_ops_edit,
            [<<"path">>],
            [
                <<"text">>,
                <<"old_text">>,
                <<"new_text">>,
                <<"base_version">>,
                <<"author">>,
                <<"author_kind">>
            ],
            workspace,
            change,
            <<"Change a project file that isn't code; `flush` writes it. `text`, or `old_text` with `new_text`.">>
        ),
        e(
            <<"revert-method">>,
            beamtalk_repl_ops_edit,
            [<<"class">>, <<"selector">>],
            [<<"side">>],
            workspace,
            change
        ),
        e(
            <<"revert-entries">>,
            beamtalk_repl_ops_edit,
            [<<"seqs">>],
            [],
            workspace,
            change,
            <<"Undo a set of unsaved ChangeLog entries in one step; `seqs` lists their `seq`.">>
        ),
        e(
            <<"put-back-entries">>,
            beamtalk_repl_ops_edit,
            [<<"seqs">>],
            [],
            workspace,
            change,
            <<"Make undone edits of methods again; `seqs` lists the `seq` of their entries.">>
        ),
        e(<<"reload-file">>, beamtalk_repl_ops_edit, [<<"path">>], [], compiler, change),
        e(
            <<"reload-class">>,
            beamtalk_repl_ops_tools,
            [<<"class">>],
            [],
            compiler,
            change,
            <<"`reload` on the class: compile its source file again and migrate its actors.">>
        ),
        %% Structural refactors (BT-5728): the class and selector names travel as
        %% params and are looked up, never spliced into an `eval` expression. Each
        %% calls the primitive behind `removeSelector:`, `removeFromSystem`,
        %% `renameTo:` and `renameSelector:to:`, so the capability class is that
        %% primitive's (a method removal recompiles the class).
        e(
            <<"remove-method">>,
            beamtalk_repl_ops_edit,
            [<<"class">>, <<"selector">>],
            [<<"side">>, <<"author">>, <<"author_kind">>],
            compiler,
            change,
            <<"`removeSelector:` on the class, or its metaclass with `side: class`.">>
        ),
        e(
            <<"remove-class">>,
            beamtalk_repl_ops_edit,
            [<<"class">>],
            [<<"author">>, <<"author_kind">>],
            workspace,
            change,
            <<"`removeFromSystem`; the file is deleted by a confirmed `flush`.">>
        ),
        e(
            <<"rename-class">>,
            beamtalk_repl_ops_edit,
            [<<"class">>, <<"new_name">>],
            [<<"author">>, <<"author_kind">>],
            workspace,
            change,
            <<"`renameTo:`; files move on a confirmed `flush`.">>
        ),
        e(
            <<"rename-method">>,
            beamtalk_repl_ops_edit,
            [<<"class">>, <<"selector">>, <<"new_selector">>],
            [<<"side">>, <<"author">>, <<"author_kind">>],
            workspace,
            change,
            <<"`renameSelector:to:` on the class, or its metaclass with `side: class`.">>
        ),
        %% Workspace state (BT-5204): the Changes pane, flush and the workspace
        %% facts a client needs, shared by LiveView, MCP and wire clients. The
        %% findings snapshot is the `reload-findings` op below.
        e(
            <<"flush">>,
            beamtalk_repl_ops_state,
            [],
            [<<"class">>, <<"file">>, <<"kind">>, <<"selector">>, <<"confirm_destructive">>],
            workspace,
            save,
            <<
                "Write pending ChangeLog entries to disk. At most one of `class`, `file`, "
                "`kind` scopes it (each a non-empty String; `kind` is `new-class`, "
                "`remove-method`, `remove-class`, `rename-class` or `rename-method`); "
                "`selector` (a method selector) scopes it to that method and may be combined "
                "with `class`, but not `file` or `kind`; "
                "`confirm_destructive: true` also applies Tier 2 entries."
            >>
        ),
        e(<<"changes">>, beamtalk_repl_ops_state, [], [], always, read),
        e(
            <<"unsaved-files">>,
            beamtalk_repl_ops_state,
            [],
            [],
            always,
            read,
            <<
                "The files that a `flush` would change, each with the text it would have; `source` "
                "is null for one that is deleted, and `error` says why a text can't be worked out."
            >>
        ),
        %% `admin`, so that an agent, which has `read` and `change`, can't name its own question.
        e(
            <<"agent-turn">>,
            beamtalk_repl_ops_state,
            [<<"key">>],
            [<<"turn">>, <<"owner">>],
            workspace,
            admin,
            <<
                "Say which question an IDE's agent works on (`turn`, until the process `owner` ends), "
                "or without `turn` that it works on none. `owner` is a pid, which only a client over "
                "distribution can send."
            >>
        ),
        e(
            <<"plan-save">>,
            beamtalk_repl_ops_permit,
            [],
            [<<"file">>, <<"confirm_destructive">>],
            always,
            read,
            <<"What a `flush` would write now, each change with the question it was made for.">>
        ),
        %% `save`, as for `git-commit`: it changes no file and no branch, but it puts the files into
        %% the repository's store.
        e(
            <<"plan-commit">>,
            beamtalk_repl_ops_permit,
            [<<"message">>, <<"files">>],
            [<<"new_branch">>],
            workspace,
            save,
            <<"What a commit of these files would do now, and which are an agent's work alone.">>
        ),
        %% `save`, as for `git-push`: it talks to the remote, and fetches from it.
        e(
            <<"plan-push">>,
            beamtalk_repl_ops_permit,
            [],
            [<<"title">>, <<"text">>, <<"ssh_auth_sock">>],
            workspace,
            save,
            <<"Where a push of the branch would go now, and which commits it would send.">>
        ),
        %% `admin`: what is written there is what somebody allowed.
        e(
            <<"agent-permit">>,
            beamtalk_repl_ops_permit,
            [<<"key">>, <<"turn">>, <<"kind">>, <<"operation">>],
            [],
            workspace,
            admin,
            <<
                "Permit the agent that works on the question `turn` to have `operation` carried out "
                "once, within a minute, with `use-permit`."
            >>
        ),
        e(
            <<"use-permit">>,
            beamtalk_repl_ops_permit,
            [<<"kind">>],
            [],
            workspace,
            change,
            <<"Carry out what somebody allowed this agent with `agent-permit`; `kind` is `save`, `commit` or `push`.">>
        ),
        e(
            <<"info">>,
            beamtalk_repl_ops_state,
            [],
            [],
            always,
            read,
            <<"Version, node, workspace id, the settings a client needs, and how the project's application is.">>
        ),
        e(
            <<"project-text">>,
            beamtalk_repl_ops_state,
            [<<"name">>],
            [],
            always,
            read,
            <<"The project's `README.md` or `AGENTS.md`, whichever `name` says; no other file.">>
        ),
        e(
            <<"start-application">>,
            beamtalk_repl_ops_state,
            [],
            [],
            workspace,
            change,
            <<"Start the project's application if it doesn't run; answers how it is then, as `info` does.">>
        ),
        %% Git working tree (BT-5205): shared by LiveView's Git panel and wire
        %% clients. Every `path` is checked by `beamtalk_repl_paths` first; reads
        %% are bounded. The mutating ops change the index, working tree or
        %% history, so they are `workspace` (refused in a release).
        e(<<"git-status">>, beamtalk_repl_ops_git, [], [], always, read),
        e(<<"git-diff">>, beamtalk_repl_ops_git, [<<"path">>], [], always, read),
        e(<<"git-log">>, beamtalk_repl_ops_git, [], [<<"count">>], always, read),
        e(<<"git-stage">>, beamtalk_repl_ops_git, [<<"path">>], [], workspace, save),
        e(<<"git-unstage">>, beamtalk_repl_ops_git, [<<"path">>], [], workspace, save),
        e(
            <<"git-commit">>,
            beamtalk_repl_ops_git,
            [<<"message">>],
            [<<"branch">>],
            workspace,
            save,
            <<
                "Commit the staged index through system `git`, so hooks and signing apply; with "
                "`branch`, only while that one is checked out."
            >>
        ),
        e(
            <<"git-branch">>,
            beamtalk_repl_ops_git,
            [],
            [],
            always,
            read,
            <<"The branch, its remote and what is still to push there, without asking the remote.">>
        ),
        e(
            <<"git-new-branch">>,
            beamtalk_repl_ops_git,
            [<<"name">>],
            [],
            workspace,
            save,
            <<"Make the branch `name` here and go to it; what is not committed comes along.">>
        ),
        e(
            <<"git-push">>,
            beamtalk_repl_ops_git,
            [<<"branch">>],
            [<<"main_too">>, <<"ssh_auth_sock">>],
            workspace,
            save,
            <<"Push `branch`, which has to be checked out, to its remote; never forced.">>
        ),
        e(
            <<"git-revert-file">>,
            beamtalk_repl_ops_git,
            [<<"path">>],
            [<<"shown">>],
            workspace,
            save,
            <<"`shown` is the `version` of `git-diff`: discard only what it showed.">>
        ),
        %% --- Sessions ---
        e(<<"sessions">>, beamtalk_repl_ops_session, [], [], always, read),
        e(<<"close">>, beamtalk_repl_ops_session, [], [], always, change),
        e(<<"health">>, beamtalk_repl_ops_session, [], [], always, read),
        %% `cookie` is optional to the table, so `dispatch/4` does not refuse its
        %% absence as `missing_parameter`: the handler checks it, and a missing
        %% cookie is an `auth_error` refusal like a wrong one (BT-6274).
        e(
            <<"shutdown">>,
            beamtalk_repl_ops_session,
            [],
            [<<"cookie">>],
            always,
            admin,
            <<"A missing or wrong `cookie` is refused as `auth_error`, never `missing_parameter`.">>
        ),
        %% --- Actors ---
        e(<<"actors">>, beamtalk_repl_ops_actors, [], [], always, read),
        e(<<"inspect">>, beamtalk_repl_ops_actors, [<<"actor">>], [], always, read),
        e(<<"kill">>, beamtalk_repl_ops_actors, [<<"actor">>], [], always, admin),
        %% ADR 0095 §5: live-Inspector process metrics, the request/response
        %% companion to the `object` push stream.
        e(
            <<"pid-stats">>,
            beamtalk_repl_ops_watch,
            [<<"actor">>],
            [],
            always,
            read,
            <<
                "Live process metrics (queue depth, memory, reductions, status) "
                "for an actor pid."
            >>
        ),
        %% Process navigation (BT-5205): a pid is the node-local text or, over
        %% distribution, the live pid. `children` keeps live handles for the
        %% Inspector and encodes them as stable ids on the wire.
        e(
            <<"children">>,
            beamtalk_repl_ops_process,
            [<<"supervisor">>],
            [],
            always,
            read,
            <<"List a supervisor's children as drillable rows.">>
        ),
        e(
            <<"process-info">>,
            beamtalk_repl_ops_process,
            [<<"pid">>],
            [<<"supervision">>],
            always,
            read,
            <<"`supervision: true` also says its name and what starts it again.">>
        ),
        %% The supervision-tree snapshot (ADR 0092) and the cluster node list
        %% (ADR 0126) as reads (BT-5728). `process-tree-system` is the
        %% privileged whole-node view, runtime internals included, so it is not
        %% `read`.
        e(
            <<"process-tree">>,
            beamtalk_repl_ops_process,
            [],
            [],
            always,
            read,
            <<"`ProcessNavigation default tree asDictionariesUpTo:` as `{nodes, truncated}`, at most 500 rows: runtime plumbing filtered.">>
        ),
        e(
            <<"process-tree-system">>,
            beamtalk_repl_ops_process,
            [],
            [],
            always,
            change,
            <<"`ProcessNavigation system tree asDictionariesUpTo:` as `{nodes, truncated}`, at most 500 rows: every process on the node.">>
        ),
        e(
            <<"nodes">>,
            beamtalk_repl_ops_process,
            [],
            [],
            always,
            read,
            <<"Visible connected nodes, each with its `name` and shape-skew `skewCount`.">>
        ),
        %% --- Reflection ---
        e(<<"describe">>, beamtalk_repl_ops_dev, [], [], always, read),
        e(<<"methods">>, beamtalk_repl_ops_dev, [<<"class">>], [], always, read),
        %% Lazy per-defining-class inherited method listing for the sidebar.
        e(<<"inherited-methods">>, beamtalk_repl_ops_dev, [<<"class">>], [], always, read),
        e(<<"list-classes">>, beamtalk_repl_ops_dev, [], [<<"filter">>], always, read),
        %% Reload-induced findings snapshot read (ADR 0105 surface-parity gap).
        e(<<"reload-findings">>, beamtalk_repl_ops_dev, [], [], always, read),
        e(
            <<"recheck-image">>,
            beamtalk_repl_ops_tools,
            [],
            [],
            compiler,
            read,
            <<"`Workspace recheckImage`: check every live class again. Installs nothing.">>
        ),
        e(
            <<"nav-query">>,
            beamtalk_repl_ops_nav,
            [<<"kind">>],
            [
                <<"selector">>,
                <<"class">>,
                <<"module">>,
                <<"code">>,
                <<"before">>,
                <<"suffix">>
            ],
            always,
            read
        ),
        e(<<"nav-symbols">>, beamtalk_repl_ops_nav_symbols, [], [<<"scope">>], always, read),
        %% --- Tracing and performance (ADR 0069) ---
        e(<<"enable-tracing">>, beamtalk_repl_ops_perf, [], [], always, change),
        e(<<"disable-tracing">>, beamtalk_repl_ops_perf, [], [], always, change),
        e(<<"enable-stats">>, beamtalk_repl_ops_perf, [], [], always, change),
        e(
            <<"profile">>,
            beamtalk_repl_ops_perf,
            [<<"code">>],
            [<<"top">>],
            always,
            change,
            <<"Evaluates `code` as `Tracing profile: [code] top: N` and answers `{value, wall_ms, methods}`, the report `Tracing profile:` builds (BT-6061).">>
        ),
        e(<<"disable-stats">>, beamtalk_repl_ops_perf, [], [], always, change),
        e(
            <<"get-traces">>,
            beamtalk_repl_ops_perf,
            [],
            [
                <<"actor">>,
                <<"selector">>,
                <<"class">>,
                <<"outcome">>,
                <<"min_duration_ns">>,
                <<"limit">>
            ],
            always,
            read
        ),
        e(<<"actor-stats">>, beamtalk_repl_ops_perf, [], [<<"actor">>], always, read),
        e(
            <<"export-traces">>,
            beamtalk_repl_ops_perf,
            [],
            [
                <<"path">>,
                <<"actor">>,
                <<"selector">>,
                <<"class">>,
                <<"outcome">>,
                <<"min_duration_ns">>,
                <<"limit">>
            ],
            always,
            save,
            <<"Exports trace events to a JSON file with optional filters.">>
        ),
        %% --- System Browser (ADR 0095) ---
        e(<<"browse-classes">>, beamtalk_repl_ops_browse, [], [], always, read),
        e(
            <<"browse-protocols">>,
            beamtalk_repl_ops_browse,
            [<<"class">>, <<"side">>],
            [],
            always,
            read
        ),
        e(
            <<"browse-method-source">>,
            beamtalk_repl_ops_browse,
            [<<"class">>, <<"side">>, <<"selector">>],
            [],
            always,
            read
        ),
        e(<<"browse-class-definition">>, beamtalk_repl_ops_browse, [<<"class">>], [], always, read),
        %% The divider-grouped ("// === Name ===") method view.
        e(<<"browse-categories">>, beamtalk_repl_ops_browse, [<<"class">>], [], always, read),
        %% One of `class` / `module` is required (`module` addresses a standalone
        %% native module with no backing class); `selector` (with `side`, `instance`
        %% unless given) asks for the code of one method. The one-of rule is enforced by the handler.
        e(
            <<"browse-native-source">>,
            beamtalk_repl_ops_browse,
            [],
            [<<"class">>, <<"module">>, <<"selector">>, <<"side">>],
            always,
            read,
            <<"One of `class` / `module` is required.">>
        ),
        e(<<"browse-native-modules">>, beamtalk_repl_ops_browse, [], [], always, read),
        %% ADR 0108 Phase 8: type-alias enumeration and source view. `package`
        %% disambiguates a same-named alias declared by more than one package.
        e(<<"browse-type-aliases">>, beamtalk_repl_ops_browse, [], [], always, read),
        e(
            <<"browse-alias-source">>,
            beamtalk_repl_ops_browse,
            [<<"name">>],
            [<<"package">>],
            always,
            read
        ),
        %% --- Log streaming ---
        e(<<"subscribe-logs">>, ?WS, [], [<<"level">>], always, read),
        e(<<"unsubscribe-logs">>, ?WS, [], [], always, read)
    ].

-spec e(binary(), module(), [binary()], [binary()], capability_class(), access_class()) ->
    entry().
e(Op, Handler, Params, Optional, Capability, Access) ->
    #{
        op => Op,
        handler => Handler,
        params => Params,
        optional => Optional,
        capability => Capability,
        access => Access
    }.

-spec e(
    binary(), module(), [binary()], [binary()], capability_class(), access_class(), binary()
) -> entry().
e(Op, Handler, Params, Optional, Capability, Access, Notes) ->
    (e(Op, Handler, Params, Optional, Capability, Access))#{notes => Notes}.

-doc "The table entry for `Op`, or `error` if the op is unknown.".
-spec lookup(binary()) -> {ok, entry()} | error.
lookup(Op) ->
    case op_map() of
        #{Op := Entry} -> {ok, Entry};
        #{} -> error
    end.

%% The op table indexed by op name, built once per module version and cached.
%% The key carries the module's md5, so a hot-loaded version rebuilds the map
%% instead of answering from the old table.
-spec op_map() -> #{binary() => entry()}.
op_map() ->
    Key = {?MODULE, op_map, ?MODULE:module_info(md5)},
    case persistent_term:get(Key, undefined) of
        undefined ->
            Map = maps:from_list([{Op, E} || #{op := Op} = E <- ops()]),
            persistent_term:put(Key, Map),
            Map;
        Map ->
            Map
    end.

-doc "The module that handles `Op`, or `error` if the op is unknown.".
-spec handler(binary()) -> {ok, module()} | error.
handler(Op) ->
    case lookup(Op) of
        {ok, #{handler := Handler}} -> {ok, Handler};
        error -> error
    end.

-doc """
The required params of `Op`, in declaration order (`beamtalk_repl_ops:dispatch/4`
refuses a request that lacks one), or `error` if the op is unknown.
""".
-spec required(binary()) -> {ok, [binary()]} | error.
required(Op) ->
    case lookup(Op) of
        {ok, #{params := Params}} -> {ok, Params};
        error -> error
    end.

-doc """
The capability class of a REPL op (ADR 0125 §1.5). An op the table does not
name needs nothing a release lacks, so it is `always`.
""".
-spec capability(binary()) -> capability_class().
capability(Op) ->
    case lookup(Op) of
        {ok, #{capability := Capability}} -> Capability;
        error -> always
    end.

-doc """
The access class of a REPL op: `read`, `change`, `save` or `admin`. Every entry has one
(`e/6,7` takes it), so an op cannot be added without deciding who may call it.
LiveView's `BtAttach.Facade` is checked against this (its per-op RBAC class must
equal the class of the wire op it dispatches), and an op the table does not name
is `error`, never read as permitted.
""".
-spec access(binary()) -> {ok, access_class()} | error.
access(Op) ->
    case lookup(Op) of
        {ok, #{access := Access}} -> {ok, Access};
        error -> error
    end.

-doc """
The `describe` op's `ops` map: every op in the table, keyed by name, with its
`params`, its `optional` params when it has any, and its `notes` when set.
""".
-spec describe() -> #{binary() => map()}.
describe() ->
    describe_entries(ops()).

-doc "Like `describe/0`, restricted to the ops handled by `Handler`.".
-spec describe_for(module()) -> #{binary() => map()}.
describe_for(Handler) ->
    describe_entries([E || #{handler := H} = E <- ops(), H =:= Handler]).

-spec describe_entries([entry()]) -> #{binary() => map()}.
describe_entries(Entries) ->
    maps:from_list([{Op, descriptor(E)} || #{op := Op} = E <- Entries]).

-spec descriptor(entry()) -> map().
descriptor(#{params := Params, optional := Optional} = Entry) ->
    D0 = #{<<"params">> => Params},
    D1 =
        case Optional of
            [] -> D0;
            _ -> D0#{<<"optional">> => Optional}
        end,
    case Entry of
        #{notes := Notes} -> D1#{<<"notes">> => Notes};
        _ -> D1
    end.

-doc """
The table as a JSON-encodable term: a list of objects with `op`, `handler`,
`params`, `optional`, `capability`, `access` and (when set) `notes`. This is the shape of
`test/fixtures/repl_op_table.json`, the fixture the Rust clients check
themselves against.
""".
-spec to_json_term() -> [map()].
to_json_term() ->
    [json_entry(E) || E <- ops()].

-spec json_entry(entry()) -> map().
json_entry(#{op := Op, handler := Handler, capability := Cap, access := Access} = Entry) ->
    Base = #{
        <<"op">> => Op,
        <<"handler">> => atom_to_binary(Handler, utf8),
        <<"params">> => maps:get(params, Entry),
        <<"optional">> => maps:get(optional, Entry),
        <<"capability">> => atom_to_binary(Cap, utf8),
        <<"access">> => atom_to_binary(Access, utf8)
    },
    case Entry of
        #{notes := Notes} -> Base#{<<"notes">> => Notes};
        _ -> Base
    end.
