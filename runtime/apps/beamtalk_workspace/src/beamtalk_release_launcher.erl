%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_release_launcher).

%%% **DDD Context:** Workspace Context — Release Launcher

-moduledoc """
Erlang-side entry points for `bin/<name>`/`bin/<name>.cmd`'s `eval` and `rpc`
verbs (ADR 0125 §1.7, BT-3573). The shell/`.cmd` launcher scripts do only
process/argument wiring (which `erl` to run, `-pa`/`-sname`/`-extra`); every
verb that dispatches into Beamtalk code calls one function here, so there is
exactly one dispatcher (`beamtalk_repl_eval:dispatch_sync/4`, `release` context) behind both the
WebSocket `run-entry` op and these launcher verbs — never a second one.

* `eval_main/0` runs in `eval`'s throwaway VM: starts the runtime closure
  (`beamtalk_workspace` in release mode, `console` forced off by the launcher's
  `-beamtalk_workspace console false`), dispatches once, and halts with the
  outcome — the separate-VM half of ADR 0125 §1.7's `eval` row.
* `rpc_entry/3` runs *on the already-running foreground node*, dispatched into
  via `rpc:call/5` from `rpc_client_main/0`'s thin client VM. It never halts:
  `Program exit:` inside it is caught and returned as data
  (`{script_exit, Code}`), because §1.7 says it "crashes the dispatching
  session, not the node".
* `rpc_client_main/0`, `ping_client_main/0`, `stop_client_main/0` are the thin
  clients `bin/<name> rpc|ping|stop` boot: a hidden, loopback node that
  resolves the target via `net_adm:ping/1`/`rpc:call/5` and reports through
  its own exit code, never touching the target node's supervision tree except
  through `init:stop/0` (`stop`) or one `run-entry` (`rpc`).
* `tls_preflight_main/0` runs before any distributed node when the operator
  opts in to cross-host clustering with `RELEASE_DISTRIBUTION=tls` (ADR 0126
  amendment D2, BT-5233): it refuses to go on unless the TLS option file makes
  both sides verify their peer, and prints the distribution flags the launcher
  then passes to every node it starts.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% How long the `rpc` client waits for the target node's run-entry. Keep it
%% below the outer wall-clock limit in examples/cluster/scripts/e2e.sh
%% (CLUSTER_E2E_TIMEOUT, default 150 s) so the `{badrpc, timeout}` failure
%% is reported before the outer limit kills the client.
-define(RPC_CALL_TIMEOUT_MS, 120000).

%% How long `rpc_entry/3` waits for a booting node to finish starting its
%% applications before dispatching anyway, and how often it re-checks.
-define(BOOT_WAIT_MS, 60000).
-define(BOOT_POLL_MS, 50).
%% How long `stop` waits for the node's process to exit, unless
%% RELEASE_STOP_TIMEOUT says otherwise. Below systemd's default limit of 90 s
%% for a stop command, so the message naming the pid is still printed.
-define(STOP_TIMEOUT_S, 60).
%% How long `stop` waits for each answer about the target's process.
-define(STOP_QUERY_TIMEOUT_MS, 5000).
%% How long `ping` waits for the target's boot-complete answer.
-define(PING_READY_TIMEOUT_MS, 5000).

%% The flags erlexec handles itself, and so never hands to `init` (the `+`
%% emulator flags are matched by their lead character). Words after one join
%% the flag before it in `init:get_argument/1`, a rule the vm.args reader
%% cannot place exactly, so it refuses (BT-5260). From erlexec's own flag table;
%% flags it passes through (`-sname`, `-name`, `-noshell`, `-epmd` ...) end the
%% words as any other.
-define(ERLEXEC_CONSUMED_FLAGS, [
    "-env",
    "-emu_type",
    "-emu_flavor",
    "-emu_args",
    "-emu_args_exit",
    "-emu_name_exit",
    "-emu_qouted_cmd_exit",
    "-keep_window",
    "-detached",
    "-start_epmd",
    "-no_epmd",
    "-bindir",
    "-root",
    "-configfd",
    "-smpdisable",
    "-make",
    "-compile",
    "-version",
    "-man"
]).

-export([
    eval_main/0,
    rpc_entry/3,
    render_result/1,
    boot_complete/0,
    rpc_client_main/0,
    entry_words/1,
    ping_client_main/0,
    ping_ready/2,
    ping_readiness/2,
    stop_client_main/0,
    stop_timeout_ms/1,
    stop_target/3,
    tls_preflight_main/0,
    tls_preflight/2,
    vm_args_dist_flags/1,
    epmd_address/1
]).

%%% ============================================================================
%%% eval — separate VM, dispatch once, halt with the outcome
%%% ============================================================================

-doc """
`bin/<name> eval "Class selector [args…]"`'s Erlang-side entry point.

Expects `init:get_plain_arguments/0` to be the entry `"Class selector
[args]"`, as words (launcher.sh word-splits it) or as the user's text
(launcher.cmd, BT-5560), after `-extra`; `entry_words/1` makes both
`[Class, Selector | Args]`. The release's workspace boots with
`node_owning = true` (a capability, BT-3634), so `Program exit: N` stops this
throwaway VM gracefully with status `N` (`beamtalk_script_harness:stop_node/1`,
the same contract the escript boot module uses). Starts the runtime closure
and dispatches through the shared synchronous path.
""".
-spec eval_main() -> no_return().
eval_main() ->
    ok = beamtalk_null_stdin:end_input_if_null(),
    %% Stdout is the entry's output.
    ok = beamtalk_logging_config:log_to_stderr(),
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    case entry_words(init:get_plain_arguments()) of
        [ClassBin, SelectorBin | Argv] ->
            application:set_env(
                beamtalk_runtime, program_name, <<"eval">>
            ),
            case application:ensure_all_started(beamtalk_workspace) of
                {ok, _} ->
                    %% `ensure_all_started/1` loads/starts only the runtime
                    %% closure (`beamtalk_runtime`/`beamtalk_stdlib`/
                    %% `beamtalk_workspace`), whose own start already
                    %% activated *their* bt@* classes
                    %% (`beamtalk_workspace_app:activate_release_modules/0`).
                    %% This VM boots with no `-boot` script at all (§1.7:
                    %% eval starts no distribution and not the project's own
                    %% application), so nothing has yet `application:load`ed
                    %% the project's own app (or its ADR 0070 dependency
                    %% closure) the way a real release boot's systools
                    %% script loads every declared app up front, before any
                    %% of them start. `load_apps_on_code_path/0` does that
                    %% load-only step for every `.app` reachable on the
                    %% `-pa`'d code path, then a second activation pass picks
                    %% up the classes that load newly registers.
                    load_apps_on_code_path(),
                    activate_all_loaded_app_modules(),
                    do_eval_main(ClassBin, SelectorBin, Argv);
                {error, Reason} ->
                    ?LOG_ERROR("could not start the runtime: ~p", [Reason], #{
                        domain => [beamtalk, runtime]
                    }),
                    beamtalk_script_harness:halt_unless_stopping(1)
            end;
        _ ->
            io:format(
                standard_error,
                "usage: eval \"ClassName selector [args...]\"~n",
                []
            ),
            erlang:halt(2)
    end.

-doc """
Best-effort `application:load/1` for every `.app` file reachable on the
current code path (`code:get_path/0`, which already includes every `-pa`
the `eval` launcher script passed) that is not already loaded. This is the
`eval` VM's substitute for what a real boot script's `{load, App}`
instructions do for every declared app *before any of them start* — the
project's own app and its ADR 0070 dependency closure are otherwise never
`application:load`ed here at all, since `eval` deliberately starts only the
runtime closure and never the project's own application (ADR 0125 §1.7).
Failures are silently skipped: a `.app` file that fails to load here is the
same "class won't be found, dispatch errors cleanly" outcome as any other
release oddity, not a launcher crash.
""".
-spec load_apps_on_code_path() -> ok.
load_apps_on_code_path() ->
    lists:foreach(
        fun(Dir) ->
            AppFiles = filelib:wildcard(filename:join(Dir, "*.app")),
            lists:foreach(
                fun(AppFile) ->
                    AppName = list_to_atom(filename:basename(AppFile, ".app")),
                    _ = application:load(AppName)
                end,
                AppFiles
            )
        end,
        code:get_path()
    ).

-doc """
Re-run `beamtalk_module_activation:activate_modules/2` over every module
`collect_loaded_app_modules/0` now sees — the same function
`beamtalk_workspace_app:activate_release_modules/0` calls, run again after
[`load_apps_on_code_path/0`] has loaded apps that were not yet loaded (and so
not yet in `collect_loaded_app_modules/0`'s view) at that first call.
Re-activating an already-loaded module is a no-op (`code:ensure_loaded/1` on
a module already current does not re-run its `-on_load` hook), so this is
safe to call unconditionally rather than tracking which modules are new.
""".
-spec activate_all_loaded_app_modules() -> ok.
activate_all_loaded_app_modules() ->
    Modules = beamtalk_module_activation:collect_loaded_app_modules(),
    {ok, _Errors} = beamtalk_module_activation:activate_modules(Modules, #{}),
    ok.

-doc """
The `"Class selector [args…]"` entry as words: every plain argument split on
whitespace, as `launcher.sh` splits its one entry argument. `launcher.sh`
passes the words already split (a no-op here); `launcher.cmd` passes the
user's argument text whole, so cmd.exe never parses it (BT-5560). Splits bytes,
so an argument that is not valid UTF-8 passes through unchanged (BT-6926).
""".
-spec entry_words([string() | {error | incomplete, string(), iodata()}]) -> [binary()].
entry_words(Args) ->
    lists:append([
        binary:split(
            beamtalk_native_text:argument(A),
            [<<" ">>, <<"\t">>, <<"\n">>, <<"\r">>],
            [global, trim_all]
        )
     || A <- Args
    ]).

-spec do_eval_main(binary(), binary(), [binary()]) -> no_return().
do_eval_main(ClassBin, SelectorBin, Argv) ->
    case beamtalk_repl_eval:validate_run_entry(ClassBin, SelectorBin, Argv) of
        {ok, ValidArgv} ->
            case beamtalk_repl_eval:dispatch_sync(ClassBin, SelectorBin, ValidArgv, release) of
                {ok, _Value} ->
                    beamtalk_script_harness:halt_unless_stopping(0);
                {script_exit, Code} ->
                    beamtalk_script_harness:stop_node(Code);
                {error, Err} ->
                    try
                        io:put_chars(
                            standard_error, [beamtalk_error:format_safe(Err, []), $\n]
                        )
                    catch
                        _:_ -> ok
                    end,
                    %% The entry's call chain can fail (e.g. time out) while an
                    %% actor's `Program exit: N` graceful stop is in flight.
                    beamtalk_script_harness:halt_unless_stopping(1)
            end;
        {error, Err} ->
            try
                io:put_chars(standard_error, [beamtalk_error:format_safe(Err, []), $\n])
            catch
                _:_ -> ok
            end,
            erlang:halt(1)
    end.

%%% ============================================================================
%%% rpc — dispatch into the running node over distribution
%%% ============================================================================

-doc """
Runs **on the foreground node**, invoked via `rpc:call/5` from
`rpc_client_main/0`. Validates the run-entry shape, then dispatches through
the same `beamtalk_repl_eval:dispatch_sync/4` `eval_main/0` uses. Never
halts and never lets `Program exit:` propagate out of the `rpc:call` worker
(`dispatch_sync/4` already catches it) — the result is always plain data the
client can print. A success answers the rendered text (`render_result/1`),
rendered here because printing an actor or class needs this node's classes.
""".
-spec rpc_entry(binary(), binary(), [binary()]) ->
    {ok, binary()} | {script_exit, integer()} | {error, #beamtalk_error{} | term()}.
rpc_entry(ClassBin, SelectorBin, Argv) ->
    case dispatch_rpc_entry(ClassBin, SelectorBin, Argv) of
        {ok, Value} -> {ok, render_result(Value)};
        Other -> Other
    end.

-spec dispatch_rpc_entry(binary(), binary(), [binary()]) ->
    {ok, term()} | {script_exit, integer()} | {error, #beamtalk_error{} | term()}.
dispatch_rpc_entry(ClassBin, SelectorBin, Argv) ->
    case beamtalk_repl_eval:validate_run_entry(ClassBin, SelectorBin, Argv) of
        {ok, ValidArgv} ->
            %% BT-5406/BT-5408: a node still booting has not yet activated its
            %% classes, so wait it out rather than answering "Unknown class".
            case await_boot_complete(?BOOT_WAIT_MS) of
                true ->
                    beamtalk_repl_eval:dispatch_sync(ClassBin, SelectorBin, ValidArgv, release);
                false ->
                    {error,
                        beamtalk_repl_errors:make(
                            release_starting,
                            'Program',
                            <<"The release is still starting; its applications have not all started">>,
                            <<"Wait for `ping` to report the node running, then retry.">>
                        )}
            end;
        {error, Err} ->
            {error, Err}
    end.

-doc """
The text `rpc` prints for a result (BT-5377). A Beamtalk value prints the way
the REPL shows it, its print string (`"hello"`, `#active`, `#(1, 2)`,
`Actor(Counter, 0.123.0)`, `Counter`), so the output never exposes the
runtime's internal tuples (`{beamtalk_string,…}`, `{beamtalk_object,…}`). A
plain Erlang map or tuple with no Beamtalk value inside, such as
`Beamtalk releaseInfo`'s map, keeps the Erlang term format (`~tp`). Rendering
never fails the call: the entry has already run, so a raising `printString`
falls back to `~tp`.
""".
-spec render_result(term()) -> binary().
render_result(Value) ->
    try
        render_result_unsafe(Value)
    catch
        _:_ -> term_text(Value)
    end.

-spec render_result_unsafe(term()) -> binary().
render_result_unsafe(Value) ->
    case is_plain_erlang_term(Value) of
        true ->
            term_text(Value);
        false when is_atom(Value); is_list(Value) ->
            %% `#foo` / `true` / `nil`, and `#(…)` for a List (the REPL renders a
            %% List as a JSON array and a printable one as bare text).
            beamtalk_runtime_api:print_string(Value);
        false ->
            %% The REPL's own rendering: honours a value object's `printString`,
            %% with the REPL's timeout fallback for an actor.
            case beamtalk_repl_json:term_to_json(Value) of
                Text when is_binary(Text) -> Text;
                _ -> beamtalk_runtime_api:print_string(Value)
            end
    end.

-spec term_text(term()) -> binary().
term_text(Value) ->
    beamtalk_error:term_text(Value).

%% An untagged map or a tuple holding no Beamtalk value: Erlang data an
%% operator reads in Erlang term format.
-spec is_plain_erlang_term(term()) -> boolean().
is_plain_erlang_term(Value) when is_map(Value); is_tuple(Value) ->
    not contains_beamtalk_value(Value);
is_plain_erlang_term(_) ->
    false.

%% True when `Term` is, or contains, a value whose runtime representation is
%% not what an operator reads as that value: a String, an actor, class or
%% supervisor, a future, an error, a Block, or a tagged value object.
-spec contains_beamtalk_value(term()) -> boolean().
contains_beamtalk_value({beamtalk_string, Bin}) when is_binary(Bin) ->
    true;
contains_beamtalk_value(#beamtalk_object{}) ->
    true;
contains_beamtalk_value(#beamtalk_error{}) ->
    true;
contains_beamtalk_value({beamtalk_supervisor, _, _, _}) ->
    true;
contains_beamtalk_value({beamtalk_future, _}) ->
    true;
contains_beamtalk_value(Fun) when is_function(Fun) ->
    true;
contains_beamtalk_value(Map) when is_map(Map) ->
    beamtalk_runtime_api:tagged_map_class_of(Map) =/= undefined orelse
        lists:any(
            fun({K, V}) -> contains_beamtalk_value(K) orelse contains_beamtalk_value(V) end,
            maps:to_list(Map)
        );
contains_beamtalk_value(Tuple) when is_tuple(Tuple) ->
    lists:any(fun contains_beamtalk_value/1, tuple_to_list(Tuple));
contains_beamtalk_value([H | T]) ->
    %% Not lists:any/2: an improper list's tail is a term too.
    contains_beamtalk_value(H) orelse contains_beamtalk_value(T);
contains_beamtalk_value(_) ->
    false.

-doc """
True once the release boot script has finished (and the node is not shutting down): every application is started,
so the workspace's `activate_release_modules/0` (which runs inside
`beamtalk_workspace`'s own `start/2`) has registered every shipped class,
the project's own among them (BT-5406). `bin/<name> ping` reports the node
running only when this holds. `net_adm:ping/1` alone answers as soon as
distribution is up, which is before any application has started.
""".
-spec boot_complete() -> boolean().
boot_complete() ->
    %% The second element is the status `init` *provides* (set when the boot
    %% script's last instruction has run, i.e. every application is started);
    %% the first is its internal status, which stays `starting` while a `-s`/
    %% `-eval` start function is still running, as under `rebar3 eunit`.
    init_status_ready(init:get_status()).

%% Whether an `init:get_status/0` answer means the boot script has finished
%% and the node is not shutting down. Shared by `boot_complete/0` and by
%% `ping` against an older release that lacks it (`ping_ready/2`).
-spec init_status_ready(term()) -> boolean().
init_status_ready({stopping, _}) -> false;
init_status_ready({_Internal, started}) -> true;
init_status_ready(_) -> false.

%% Poll `boot_complete/0` until it holds or `WaitMs` elapses.
-spec await_boot_complete(non_neg_integer()) -> boolean().
await_boot_complete(WaitMs) when WaitMs =< 0 ->
    boot_complete();
await_boot_complete(WaitMs) ->
    case boot_complete() of
        true ->
            true;
        false ->
            timer:sleep(?BOOT_POLL_MS),
            await_boot_complete(WaitMs - ?BOOT_POLL_MS)
    end.

-doc """
`bin/<name> rpc "Class selector [args…]"`'s thin-client entry point. Expects
`init:get_plain_arguments/0` to be `[NodeStr | Entry]`, `Entry` being the
entry as words (launcher.sh word-splits it) or as the user's text
(launcher.cmd, BT-5560); `entry_words/1` makes both `[Class, Selector |
Args]`. Runs in a hidden, loopback-only node the launcher already started
with `-sname`/`-hidden`/the release cookie; this function only resolves the
target and calls `rpc_entry/3` on it.
""".
-spec rpc_client_main() -> no_return().
rpc_client_main() ->
    %% The entry reads this node's stdin: it runs with this node's group leader.
    ok = beamtalk_null_stdin:end_input_if_null(),
    ok = beamtalk_logging_config:ignore_forwarded_events(),
    case rpc_client_words(init:get_plain_arguments()) of
        [NodeStr, ClassBin, SelectorBin | Argv] ->
            Node = list_to_atom(NodeStr),
            case
                rpc:call(
                    Node, ?MODULE, rpc_entry, [ClassBin, SelectorBin, Argv], ?RPC_CALL_TIMEOUT_MS
                )
            of
                {ok, Text} when is_binary(Text) ->
                    %% Rendered on the target node by `rpc_entry/3` (BT-5377).
                    io:put_chars([Text, $\n]),
                    erlang:halt(0);
                {ok, Value} ->
                    %% A node still running launcher code from before BT-5377
                    %% answers the raw value.
                    io:format("~tp~n", [beamtalk_value_redaction:redact(Value)]),
                    erlang:halt(0);
                {script_exit, Code} ->
                    erlang:halt(Code);
                {error, Err} ->
                    try
                        io:put_chars(
                            standard_error, [beamtalk_error:format_safe(Err, []), $\n]
                        )
                    catch
                        _:_ -> ok
                    end,
                    erlang:halt(1);
                {badrpc, nodedown} ->
                    io:format(
                        standard_error, "~ts is not running (no response from ~p)~n", [
                            NodeStr, Node
                        ]
                    ),
                    erlang:halt(1);
                {badrpc, Reason} ->
                    io:format(standard_error, "rpc failed: ~p~n", [
                        beamtalk_value_redaction:redact(Reason)
                    ]),
                    erlang:halt(1)
            end;
        _ ->
            io:format(
                standard_error,
                "usage: rpc \"ClassName selector [args...]\"~n",
                []
            ),
            erlang:halt(2)
    end.

-doc "`rpc`'s plain arguments: the node name, then the entry's words (`entry_words/1`).".
-spec rpc_client_words([string() | {error | incomplete, string(), iodata()}]) ->
    [string() | binary()].
rpc_client_words([NodeStr | Entry]) -> [NodeStr | entry_words(Entry)];
rpc_client_words([]) -> [].

%%% ============================================================================
%%% ping / stop — liveness and graceful shutdown over distribution
%%% ============================================================================

-doc """
`bin/<name> ping`'s Erlang-side entry point. Expects
`init:get_plain_arguments/0` to be `[NodeStr]`. Exit code reflects the
result — `0` for `pong`, `1` for `pang` (ADR 0125 §1.7), and also `1` while the
node answers distribution but has not finished booting (`boot_complete/0`).
A node on an older release without `boot_complete/0` is judged by its
`init:get_status/0` instead (`ping_ready/2`).
""".
-spec ping_client_main() -> no_return().
ping_client_main() ->
    case init:get_plain_arguments() of
        [NodeStr] ->
            Node = list_to_atom(NodeStr),
            case net_adm:ping(Node) of
                pong ->
                    %% Distribution answers well before the release has
                    %% booted; only report `pong` once its classes are
                    %% registered (BT-5406).
                    Ready = ping_ready(
                        rpc:call(Node, ?MODULE, boot_complete, [], ?PING_READY_TIMEOUT_MS),
                        fun() -> rpc:call(Node, init, get_status, [], ?PING_READY_TIMEOUT_MS) end
                    ),
                    {Code, Device, Message} = ping_readiness(NodeStr, Ready),
                    io:put_chars(Device, Message),
                    erlang:halt(Code);
                pang ->
                    io:format(standard_error, "~ts is not running (pang)~n", [NodeStr]),
                    erlang:halt(1)
            end;
        _ ->
            erlang:halt(2)
    end.

-doc """
A node's readiness for `ping`, from its answer to `boot_complete/0`. A node
on an older release, from before `boot_complete/0` (BT-5406), answers
`undef`; its `init:get_status/0` (via `GetStatus`) is then classified the
way `boot_complete/0` would, so it is not reported running while it is
still booting or shutting down (BT-5744).
""".
-spec ping_ready(term(), fun(() -> term())) -> term().
ping_ready({badrpc, {'EXIT', {undef, [{?MODULE, boot_complete, [], _} | _]}}}, GetStatus) ->
    case GetStatus() of
        {badrpc, _} = Error -> Error;
        Status -> init_status_ready(Status)
    end;
ping_ready(Answer, _GetStatus) ->
    Answer.

-doc """
What `ping` reports for `NodeStr`, a node that answered distribution, given
its answer to `boot_complete/0`: `{ExitCode, Device, Message}`.
""".
-spec ping_readiness(string(), term()) ->
    {0 | 1, standard_io | standard_error, unicode:chardata()}.
ping_readiness(NodeStr, true) ->
    {0, standard_io, io_lib:format("~ts is running (pong)~n", [NodeStr])};
ping_readiness(NodeStr, false) ->
    {1, standard_error,
        io_lib:format(
            "~ts is starting (not ready yet; its applications are still booting)~n", [NodeStr]
        )};
ping_readiness(NodeStr, Other) ->
    %% e.g. `{badrpc, _}`: the node went away between the two calls, or
    %% answered without a readiness check. Say so rather than calling it
    %% "starting".
    {1, standard_error,
        io_lib:format("~ts answered but its boot status is unavailable: ~tp~n", [
            NodeStr, beamtalk_value_redaction:redact(Other)
        ])}.

-doc """
`bin/<name> stop`'s Erlang-side entry point. Expects
`init:get_plain_arguments/0` to be `[NodeStr]`. Calls `init:stop/0` on the
target over distribution — a graceful shutdown that runs the supervision
tree down, unlike `System halt:` (ADR 0099 §3) — and returns once the target's
operating-system process has exited, so its name and ports are free (BT-6907).
Halts with 1 if it is still running after `stop_timeout_ms/1`, or if the node
did not say which process it is.
""".
-spec stop_client_main() -> no_return().
stop_client_main() ->
    case {init:get_plain_arguments(), stop_timeout_ms(os:getenv("RELEASE_STOP_TIMEOUT"))} of
        {[NodeStr], {ok, TimeoutMs}} ->
            Node = list_to_atom(NodeStr),
            case net_adm:ping(Node) of
                pong ->
                    erlang:halt(stop_node(Node, TimeoutMs));
                pang ->
                    io:format(standard_error, "~ts is not running~n", [NodeStr]),
                    erlang:halt(1)
            end;
        {_, {error, Message}} ->
            io:format(standard_error, "error: ~ts~n", [Message]),
            erlang:halt(2);
        _ ->
            erlang:halt(2)
    end.

-spec stop_node(node(), pos_integer()) -> 0 | 1.
stop_node(Node, TimeoutMs) ->
    %% Asked first: a stopping node soon no longer answers.
    Target =
        case rpc:call(Node, os, getpid, [], ?STOP_QUERY_TIMEOUT_MS) of
            PidStr when is_list(PidStr) ->
                Pid = list_to_integer(PidStr),
                stop_target(
                    Pid,
                    beamtalk_os_process:identify(Pid),
                    rpc:call(Node, beamtalk_os_process, identify, [Pid], ?STOP_QUERY_TIMEOUT_MS)
                );
            {badrpc, _} ->
                unknown
        end,
    _ = rpc:call(Node, init, stop, []),
    case Target of
        {OsPid, Identity} ->
            case beamtalk_os_process:await_exit(OsPid, Identity, TimeoutMs) of
                ok ->
                    0;
                timeout ->
                    io:format(
                        standard_error,
                        "error: ~ts was asked to stop, but its process (PID ~b) was not seen to exit "
                        "within ~b s. It may still be shutting down: check it, and end it yourself "
                        "if it is stuck. Set RELEASE_STOP_TIMEOUT to wait longer (in seconds).~n",
                        [Node, OsPid, TimeoutMs div 1000]
                    ),
                    1
            end;
        unknown ->
            io:format(
                standard_error,
                "error: ~ts was asked to stop, but it could not be found out which process it is, "
                "so this did not wait for it to exit. Check that it has stopped.~n",
                [Node]
            ),
            1;
        not_visible ->
            io:format(
                standard_error,
                "note: ~ts was asked to stop, but its process cannot be seen from here, so "
                "this did not wait for it to exit~n",
                [Node]
            ),
            0
    end.

-doc """
How long `stop` waits, from the value of `RELEASE_STOP_TIMEOUT` (whole seconds,
at least 1) or `false` when it is not set.
""".
-spec stop_timeout_ms(string() | false) -> {ok, pos_integer()} | {error, unicode:chardata()}.
stop_timeout_ms(Unset) when Unset =:= false; Unset =:= "" ->
    {ok, ?STOP_TIMEOUT_S * 1000};
stop_timeout_ms(Value) ->
    try list_to_integer(Value) of
        Seconds when Seconds > 0 -> {ok, Seconds * 1000};
        _ -> stop_timeout_error(Value)
    catch
        error:badarg -> stop_timeout_error(Value)
    end.

stop_timeout_error(Value) ->
    {error,
        io_lib:format("RELEASE_STOP_TIMEOUT '~ts' is not a whole number of seconds above 0", [
            Value
        ])}.

-doc """
The process `stop` waits for, given the target node's pid and what this VM and
the target each see under it. `not_visible` when this VM sees none, or another
process: the target then runs in another PID namespace (a sidecar container)
or on another host. A target from before BT-6907 has no such function
(`undef`); what this VM sees is then trusted. `unknown` when a look or the call
failed.
""".
-spec stop_target(pos_integer(), Look, Look | {badrpc, term()}) ->
    {pos_integer(), beamtalk_os_process:identity()} | not_visible | unknown
when
    Look :: beamtalk_os_process:look().
stop_target(_Pid, not_found, _There) -> not_visible;
stop_target(Pid, {running, Identity}, {running, Identity}) -> {Pid, Identity};
stop_target(_Pid, {running, _}, {running, _}) -> not_visible;
stop_target(Pid, {running, Identity}, {badrpc, {'EXIT', {undef, _}}}) -> {Pid, Identity};
stop_target(_Pid, _Here, _There) -> unknown.

%%% ============================================================================
%%% RELEASE_DISTRIBUTION=tls — check the opt-in before any node starts
%%% ============================================================================

-doc """
The `RELEASE_DISTRIBUTION=tls` check `bin/<name>` runs (in a VM with no
distribution, given the release's `vm.args` path as `-beamtalk_vm_args` and
reading only its distribution flags with `vm_args_dist_flags/1`, plus the
`ERL_*FLAGS` variables, so it sees every `-ssl_dist_opt` flag the node will)
before it starts any distributed node (ADR 0126 amendment D2, BT-5233). On success it prints one
`tls-<key>=<value>` line per value the launcher needs and halts with 0;
otherwise it prints each problem with its fix to stderr and halts with 2, so
the launcher refuses to start. See `tls_preflight/2` for what it checks.
""".
-spec tls_preflight_main() -> no_return().
tls_preflight_main() ->
    case vm_args_flags() of
        {ok, VmArgs} ->
            tls_preflight_main(VmArgs);
        {error, Problem} ->
            io:format(
                standard_error,
                "error: RELEASE_DISTRIBUTION=tls is set, but this node cannot start with it:~n"
                "  - ~ts~n",
                [Problem]
            ),
            erlang:halt(2)
    end.

-spec tls_preflight_main(#{atom() => [string()]}) -> no_return().
tls_preflight_main(VmArgs) ->
    Words = fun(Flag) -> init_words(Flag) ++ maps:get(Flag, VmArgs) end,
    Args = #{
        dist_opt_words => Words(ssl_dist_opt),
        extra_optfiles => Words(ssl_dist_optfile),
        extra_proto_dists => Words(proto_dist),
        epmd_listening => fun epmd_listening/2
    },
    case tls_preflight(fun os:getenv/1, Args) of
        {ok, #{proto := Proto, interface := Ip, host := Host, optfile := OptFile} = Result} ->
            %% Notes are for the operator starting the node; a health check's
            %% `ping` every few seconds should not repeat them. The launcher
            %% names its verb with `-beamtalk_launcher_verb`.
            [
                io:format(standard_error, "note: ~ts~n", [Note])
             || init_words(beamtalk_launcher_verb) =:= ["foreground"],
                Note <- maps:get(notes, Result)
            ],
            io:format(
                "tls-proto=~ts~ntls-interface=~w~ntls-epmd=~ts~ntls-host=~ts~ntls-optfile=~ts~n",
                [Proto, Ip, epmd_address(Ip), Host, OptFile]
            ),
            erlang:halt(0);
        {error, Problems} ->
            io:format(
                standard_error,
                "error: RELEASE_DISTRIBUTION=tls is set, but this node cannot start with it:~n",
                []
            ),
            [io:format(standard_error, "  - ~ts~n", [P]) || P <- Problems],
            erlang:halt(2)
    end.

-doc """
The distribution flags in a `vm.args` file's text, and nothing else: the words
after each `-ssl_dist_opt`, `-ssl_dist_optfile` and `-proto_dist` (up to the
next word that starts with `-`, as `init:get_argument/1` would give them), in
file order. Every other flag, including `-name`, `-sname`, `-detached`, `-s`,
`-run` and `-eval`, is ignored: the check VM never loads the file, so none of
them can run, start distribution or silence its output there. Reads erl's
arg-file syntax: whitespace-separated words, `#` comments to the end of the
line, `\\` escapes the next character, and single or double quoted words; `-extra` ends the flags. A `+`
emulator flag ends the words of the flag before it.

What the reader cannot place exactly is reported in `problems` and refused by
the check, never guessed: a nested `-args_file` (the node loads it, the check
cannot), a quote with no closing quote, and a plain word after a `+` flag that
sits inside a distribution flag's words (erlexec removes `+K true` from the
argument list, so such a word would join the distribution flag). A test
compares the words with a real `erl -args_file` VM's.
""".
-spec vm_args_dist_flags(string() | binary()) ->
    #{
        ssl_dist_opt := [string()],
        ssl_dist_optfile := [string()],
        proto_dist := [string()],
        problems := [string()]
    }.
vm_args_dist_flags(Text) ->
    Chars =
        case unicode:characters_to_list(Text) of
            List when is_list(List) -> List;
            %% Not UTF-8 (a Latin-1 comment): erl reads the file bytewise.
            _ -> binary_to_list(iolist_to_binary(Text))
        end,
    Empty = #{ssl_dist_opt => [], ssl_dist_optfile => [], proto_dist => [], problems => []},
    try vm_args_words(Chars, [], []) of
        Words -> vm_args_collect(Words, none, Empty)
    catch
        throw:unbalanced_quote ->
            Empty#{
                problems := [
                    "has a ' or \" quote with no closing quote; the check cannot tell which "
                    "words the node reads after it, so close the quote"
                ]
            }
    end.

vm_args_collect([], _Current, Acc) ->
    Acc;
vm_args_collect(["-extra" | _], _Current, Acc) ->
    Acc;
vm_args_collect(["-ssl_dist_opt" | T], _, Acc) ->
    vm_args_collect(T, ssl_dist_opt, Acc);
vm_args_collect(["-ssl_dist_optfile" | T], _, Acc) ->
    vm_args_collect(T, ssl_dist_optfile, Acc);
vm_args_collect(["-args_file", File | _], _, Acc) ->
    %% The node would load it; this check cannot see inside.
    problem(
        io_lib:format(
            "sets -args_file ~ts: the check cannot read the distribution flags in a "
            "nested argument file; put -ssl_dist_opt, -ssl_dist_optfile and -proto_dist "
            "in the [release] vm-args file itself",
            [File]
        ),
        Acc
    );
vm_args_collect(["-proto_dist" | T], _, Acc) ->
    vm_args_collect(T, proto_dist, Acc);
vm_args_collect([Word = [Lead | _] | T], Flag, Acc) when Lead =:= $+; Lead =:= $- ->
    case Lead =:= $+ orelse lists:member(Word, ?ERLEXEC_CONSUMED_FLAGS) of
        true when Flag =:= none ->
            vm_args_collect(T, Flag, Acc);
        true when is_tuple(Flag) ->
            vm_args_collect(T, Flag, Acc);
        true ->
            %% erlexec takes this flag (and its operands, as in `+K true` or
            %% `-env VAR VALUE`) out of the argument list before `init` reads it, so a
            %% plain word after it joins the distribution flag before it.
            vm_args_collect(T, {after_plus, Flag}, Acc);
        false ->
            vm_args_collect(T, none, Acc)
    end;
vm_args_collect([_ | T], none, Acc) ->
    vm_args_collect(T, none, Acc);
vm_args_collect([_ | _], {after_plus, Flag}, Acc) ->
    problem(
        io_lib:format(
            "has a flag that erlexec handles itself (a + flag, -env, -detached ...) in the "
            "middle of the words of -~ts: the check cannot tell which of the words after it "
            "the node reads as options; move it before the -~ts flag, or after a flag that "
            "is not -ssl_dist_opt, -ssl_dist_optfile or -proto_dist",
            [Flag, Flag]
        ),
        Acc
    );
vm_args_collect([Word | T], Flag, Acc) ->
    vm_args_collect(T, Flag, Acc#{Flag := maps:get(Flag, Acc) ++ [Word]}).

problem(Message, #{problems := Problems} = Acc) ->
    Acc#{problems := Problems ++ [lists:flatten(Message)]}.

%% Split into words as erl's arg-file reader does (checked against `erl`):
%% whitespace separates, `#` starts a comment to the end of the line, `\\`
%% escapes the next character, and a quoted word may hold whitespace.
vm_args_words([], [], Acc) ->
    lists:reverse(Acc);
vm_args_words([], Cur, Acc) ->
    lists:reverse([lists:reverse(Cur) | Acc]);
vm_args_words([C | T], Cur, Acc) when C =:= $\s; C =:= $\t; C =:= $\n; C =:= $\r ->
    vm_args_words(T, [], vm_args_flush(Cur, Acc));
vm_args_words([$# | T], Cur, Acc) ->
    vm_args_words(lists:dropwhile(fun(C) -> C =/= $\n end, T), [], vm_args_flush(Cur, Acc));
vm_args_words([$\\, C | T], Cur, Acc) ->
    vm_args_words(T, [C | Cur], Acc);
vm_args_words([Q | T], Cur, Acc) when Q =:= $"; Q =:= $' ->
    case lists:splitwith(fun(C) -> C =/= Q end, T) of
        {_, []} -> throw(unbalanced_quote);
        {Quoted, [_Closing | Rest]} -> vm_args_words(Rest, lists:reverse(Quoted) ++ Cur, Acc)
    end;
vm_args_words([C | T], Cur, Acc) ->
    vm_args_words(T, [C | Cur], Acc).

vm_args_flush([], Acc) -> Acc;
vm_args_flush(Cur, Acc) -> [lists:reverse(Cur) | Acc].

%% The file `-beamtalk_vm_args` names (the launcher passes the release's
%% `vm.args`), or no flags when it is not given.
vm_args_flags() ->
    case init:get_argument(beamtalk_vm_args) of
        {ok, [[Path | _] | _]} ->
            case file:read_file(Path) of
                {ok, Text} ->
                    case vm_args_dist_flags(Text) of
                        #{problems := [Problem | _]} ->
                            {error, io_lib:format("'~ts' ~ts", [Path, Problem])};
                        Flags ->
                            {ok, Flags}
                    end;
                {error, Reason} ->
                    {error,
                        io_lib:format("cannot read '~ts': ~ts", [Path, file:format_error(Reason)])}
            end;
        _ ->
            {ok, vm_args_dist_flags("")}
    end.

-doc """
Check a `RELEASE_DISTRIBUTION=tls` opt-in, reading the environment with
`GetEnv` (`os:getenv/1`'s contract):

* `RELEASE_HOST` names this host as the other nodes reach it (fully qualified,
  with at least one '.', and a name its certificate names, or an IP address); it becomes the host part of `-name`.
* `RELEASE_DIST_INTERFACE` is one IP address of this host to listen on, parsed
  by the shared rule (`beamtalk_dist_address:parse/1`; a `%zone` is refused,
  since the listener cannot carry one). There is no default, so the node
  listens on every interface (`0.0.0.0`) only if the operator names it. An
  IPv6 address selects `inet6_tls`. If an epmd already runs on this host (on
  loopback) but does not listen on the interface, other hosts could never
  find the node: epmd keeps the address of whatever started it first.
* `RELEASE_SSL_DIST_OPTFILE` is the `-ssl_dist_optfile` file. With the
  `-ssl_dist_opt` words the node will also get (`dist_opt_words`), it must
  pass `beamtalk_dist_tls:check_optfile/2`. A second option file from
  `vm.args` (`extra_optfiles`) is refused, and so is a `-proto_dist` there
  (`extra_proto_dists`): the launcher passes its own first, so OTP would
  ignore it, with only a warning.
* A `RELEASE_HOST` that is an IP address must be the same family (IPv4 or
  IPv6) as the interface, or other nodes could not connect to it.

`Args` carries what the VM supplies: `dist_opt_words`, `extra_optfiles`,
`extra_proto_dists` (optional, default none) and
`epmd_listening(Address, Port) -> boolean()`. Returns every problem at once,
each with its fix.
""".
-spec tls_preflight(fun((string()) -> string() | false), #{
    dist_opt_words := [string()],
    extra_optfiles := [string()],
    extra_proto_dists => [string()],
    epmd_listening := fun((inet:ip_address(), inet:port_number()) -> boolean())
}) ->
    {ok, #{
        proto := string(),
        interface := inet:ip_address(),
        host := string(),
        optfile := string(),
        notes := [string()]
    }}
    | {error, [unicode:chardata(), ...]}.
tls_preflight(
    GetEnv, #{dist_opt_words := Words, extra_optfiles := Extra, epmd_listening := Epmd} = Args
) ->
    Host = tls_host(read_env("RELEASE_HOST", GetEnv)),
    Interface = tls_interface(read_env("RELEASE_DIST_INTERFACE", GetEnv)),
    OptFile = tls_optfile(read_env("RELEASE_SSL_DIST_OPTFILE", GetEnv), Words, Extra),
    EpmdCheck =
        case Interface of
            {ok, {Ip0, _}} -> tls_epmd(Ip0, epmd_port(GetEnv), Epmd);
            {error, _} -> ok
        end,
    ProtoCheck =
        case maps:get(extra_proto_dists, Args, []) of
            [] ->
                ok;
            Protos ->
                {error,
                    io_lib:format(
                        "vm.args (or ERL_FLAGS) also sets -proto_dist ~ts; remove it: "
                        "RELEASE_DISTRIBUTION=tls sets the protocol",
                        [lists:join(" ", Protos)]
                    )}
        end,
    FamilyCheck =
        case {Host, Interface} of
            {{ok, H0}, {ok, {Ip1, _}}} -> tls_family(H0, Ip1);
            _ -> ok
        end,
    Checks = [Host, Interface, OptFile, EpmdCheck, ProtoCheck, FamilyCheck],
    case [Problem || {error, Problem} <- Checks] of
        [] ->
            {ok, H} = Host,
            {ok, {Ip, Notes0}} = Interface,
            Notes = Notes0 ++ [Note || {note, Note} <- [EpmdCheck]],
            {ok, F} = OptFile,
            Proto =
                case tuple_size(Ip) of
                    4 -> "inet_tls";
                    8 -> "inet6_tls"
                end,
            {ok, #{proto => Proto, interface => Ip, host => H, optfile => F, notes => Notes}};
        Problems ->
            {error, Problems}
    end.

%% An IP-literal RELEASE_HOST names the address other nodes dial; it has to be
%% reachable over the protocol family the interface selects.
tls_family(Host, Ip) ->
    case beamtalk_dist_address:parse(Host) of
        {ok, HostIp} when tuple_size(HostIp) =/= tuple_size(Ip) ->
            {error,
                io_lib:format(
                    "RELEASE_HOST ~ts and RELEASE_DIST_INTERFACE ~ts are different IP families; "
                    "the node's distribution runs over one family (inet_tls or inet6_tls), "
                    "so use addresses of the same family",
                    [Host, inet:ntoa(Ip)]
                )};
        _ ->
            ok
    end.

-doc """
The `ERL_EPMD_ADDRESS` for the interface, or `all` for `0.0.0.0` / `::`: the
launchers then leave `ERL_EPMD_ADDRESS` unset, epmd's own default of every
interface. Naming `0.0.0.0` makes a freshly started epmd exit, since it binds
the wildcard and then loopback on the same port.
""".
-spec epmd_address(inet:ip_address()) -> string().
epmd_address(Ip) ->
    case is_wildcard(Ip) of
        true -> "all";
        false -> inet:ntoa(Ip)
    end.

%% The every-interface address (`0.0.0.0` or `::`), the one rule the epmd
%% address and the epmd check share.
is_wildcard(Ip) -> Ip =:= {0, 0, 0, 0} orelse Ip =:= {0, 0, 0, 0, 0, 0, 0, 0}.

init_words(Flag) ->
    case init:get_argument(Flag) of
        {ok, Values} -> lists:append(Values);
        error -> []
    end.

%% Whether something accepts TCP connections at `Address:Port` (epmd's).
epmd_listening(Address, Port) ->
    case gen_tcp:connect(Address, Port, [], 1000) of
        {ok, Socket} ->
            gen_tcp:close(Socket),
            true;
        {error, _} ->
            false
    end.

epmd_port(GetEnv) ->
    case string:to_integer(read_env("ERL_EPMD_PORT", GetEnv)) of
        {Port, ""} when Port > 0, Port < 65536 -> Port;
        _ -> 4369
    end.

%% An epmd already running on loopback but not on the interface keeps its
%% address (it is shared, and binds whatever the first starter gave it), so
%% this node would register where no other host can look it up. Nothing to
%% check for a loopback listener. For every interface (`0.0.0.0`, `::`) a
%% probe cannot tell the cases apart (it always reaches loopback), so a
%% running epmd only earns a note.
tls_epmd(Ip, Port, Epmd) ->
    Wildcard = is_wildcard(Ip),
    case
        beamtalk_dist_address:is_loopback(Ip) orelse not Epmd({127, 0, 0, 1}, Port) orelse
            (not Wildcard andalso Epmd(Ip, Port))
    of
        true ->
            ok;
        false when Wildcard ->
            {note,
                io_lib:format(
                    "an epmd is already running on this host (port ~b) and keeps the address "
                    "it was started with; if a loopback release or a beamtalk REPL started it, "
                    "other hosts cannot find this node (check with `epmd -names` from another "
                    "host, or run `epmd -kill` and start this node first)",
                    [Port]
                )};
        false ->
            {error,
                io_lib:format(
                    "an epmd is already running on this host but does not listen on ~ts "
                    "(port ~b), so other hosts could not find this node; it keeps the address "
                    "of whatever started it first (a loopback release or a beamtalk REPL). "
                    "Stop the nodes using it and run `epmd -kill`, then start this node first",
                    [inet:ntoa(Ip), Port]
                )}
    end.

read_env(Name, GetEnv) ->
    case GetEnv(Name) of
        false -> "";
        Value -> string:trim(Value)
    end.

tls_host("") ->
    {error,
        "RELEASE_HOST is not set: set it to this host's name as the other nodes reach it "
        "(the DNS name its certificate names), e.g. RELEASE_HOST=node1.example.com"};
tls_host(Host) ->
    %% `parse/1` drops a `%zone`, which would then end up in `-name`.
    case not lists:member($%, Host) andalso beamtalk_dist_address:parse(Host) of
        {ok, _} ->
            {ok, Host};
        _ ->
            case valid_host_name(Host) of
                true ->
                    {ok, Host};
                false ->
                    {error,
                        io_lib:format(
                            "RELEASE_HOST '~ts' is not a fully qualified host name "
                            "(with at least one '.') or an IP address "
                            "(letters, digits, '-' and '.' only in a name)",
                            [Host]
                        )}
            end
    end.

%% A legacy IPv4 shorthand (`10.1`, octal `010.0.0.1`, hex `0x7f.1`) is not
%% an IP literal by the shared rule, but the resolver still reads it as one,
%% so it is refused rather than passed to `-name` as a host name.
valid_host_name(Host) ->
    Labels = string:split(Host, ".", all),
    %% `-name` needs a fully qualified host: OTP refuses to connect to a node
    %% whose host has no dot ("Hostname node1 is illegal").
    length(Labels) >= 2 andalso
        element(1, inet:parse_ipv4_address(Host)) =:= error andalso
        length(Host) =< 253 andalso
        lists:all(
            fun(Label) ->
                Label =/= "" andalso length(Label) =< 63 andalso
                    hd(Label) =/= $- andalso lists:last(Label) =/= $- andalso
                    lists:all(fun host_char/1, Label)
            end,
            Labels
        ).

host_char(C) ->
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
        (C >= $0 andalso C =< $9) orelse C =:= $-.

tls_interface("") ->
    {error,
        "RELEASE_DIST_INTERFACE is not set: set it to the IP address of this host "
        "the other nodes connect to, e.g. RELEASE_DIST_INTERFACE=10.0.0.5 "
        "(name 0.0.0.0 to listen on every interface)"};
tls_interface(Value) ->
    case lists:member($%, Value) of
        true ->
            {error,
                io_lib:format(
                    "RELEASE_DIST_INTERFACE '~ts' has a %zone, which the distribution listener "
                    "cannot use; name a global or unique-local address instead",
                    [Value]
                )};
        false ->
            tls_interface_address(Value)
    end.

tls_interface_address(Value) ->
    case beamtalk_dist_address:parse(Value) of
        {ok, Ip} ->
            Notes =
                case beamtalk_dist_address:loopback_dist(Value) of
                    true ->
                        [
                            io_lib:format(
                                "RELEASE_DIST_INTERFACE ~ts is a loopback address: "
                                "other hosts cannot reach this node",
                                [Value]
                            )
                        ];
                    false ->
                        []
                end,
            {ok, {Ip, Notes}};
        error ->
            {error,
                io_lib:format(
                    "RELEASE_DIST_INTERFACE '~ts' is not one IP address "
                    "(a host name or a list is not accepted), e.g. 10.0.0.5 or fd00::5",
                    [Value]
                )}
    end.

tls_optfile("", _Words, _Extra) ->
    {error,
        "RELEASE_SSL_DIST_OPTFILE is not set: set it to the TLS distribution option file "
        "that names this node's certificate, key and CA, and makes both sides verify their "
        "peer (see docs/development/deploying.md, \"Clustering across hosts\")"};
tls_optfile(_Path, _Words, [_ | _] = Extra) ->
    {error,
        io_lib:format(
            "vm.args (or ERL_FLAGS) also sets -ssl_dist_optfile ~ts; remove it and set "
            "RELEASE_SSL_DIST_OPTFILE instead",
            [lists:join(" ", Extra)]
        )};
tls_optfile(Path0, Words, []) ->
    Path = filename:absname(Path0),
    %% The launchers splice the path into `erl`'s command line; `launcher.cmd`
    %% runs under delayed expansion, where `!`, `^` and `%` are not literal.
    %% Non-ASCII is refused too: the check prints the path from a `-noshell`
    %% VM, whose output encoding may be Latin-1.
    case [C || C <- Path, lists:member(C, "\"!^%") orelse C < 32 orelse C > 126] of
        [_ | _] ->
            {error,
                io_lib:format(
                    "RELEASE_SSL_DIST_OPTFILE '~ts' must not contain '\"', '!', '^', '%', "
                    "control or non-ASCII characters",
                    [Path]
                )};
        [] ->
            case beamtalk_dist_tls:check_optfile(Path, Words) of
                ok ->
                    {ok, Path};
                {error, Reason} ->
                    {error, beamtalk_dist_tls:format_error(Reason)}
            end
    end.
