%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_script_harness).

%%% **DDD Context:** Runtime Context — Program Execution

-moduledoc """
Run-mode entry harness — dispatches a script's entry method and maps the
outcome to a POSIX process exit status (ADR 0099 §3).

`beamtalk run ClassName selector [args]` evaluates a one-shot `-eval` that
bootstraps a run-mode workspace and then calls `dispatch/3` here. This module
owns the **implicit exit code** contract:

* the entry method returns normally → the node exits `0`;
* the entry method raises an uncaught error → a readable message is written to
  `standard_error` and the node exits non-zero (`1`).

`Program exit: N` (ADR 0099 §3, amended by BT-3634) throws
`{beamtalk_script_exit, N}` when it unwinds to a harness. This harness catches
it and stops the node *gracefully* with `stop_node/1` (`init:stop(N)`: the
supervision tree runs down, `terminate/2` runs, Logger handlers flush). From an
actor, `Program exit:` itself calls `stop_node/1`. `System halt: N` is the
immediate `halt_node/1`.
""".

-export([
    dispatch/3,
    dispatch/4,
    entry_args/1,
    stop_node/1,
    halt_node/1,
    halt_unless_stopping/1,
    flush_loggers/0,
    write_error/2,
    no_entry_class/1,
    stop_requested/0,
    mark_stop_requested/1,
    request_stop_after_start/1,
    exit_status_in/1
]).
%% Logger filter callback (an external fun, so it survives a code reload).
-export([drop_exit_report/2]).
-ifdef(TEST).
-export([clear_stop_requested/0, declared_not_a_list/3, raw_trace/3]).
-endif.

-define(STOP_KEY, {?MODULE, stop_requested}).
-define(EXIT_FILTER, beamtalk_program_exit).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Construct the declared `List(String)` for a `main:` entry's method arguments (BT-6569).

Program arguments reach a launcher as bare UTF-8 binaries, and a bare binary is
a `Binary`, not a `String` (see `beamtalk_primitive:class_of/1`). Every launcher
that dispatches an entry — `beamtalk run`, an escript, `run-entry` and a
release's `eval`/`rpc` — builds `DispatchArgs` as `[Argv]` for the arity-1
keyword form and `[]` for a unary entry, then passes it through here, so the
wrapping happens once, at the boundary, as `Console readLine` does (BT-6389).

An argument that is not valid UTF-8 cannot be a `String`: it raises
`#beamtalk_error{kind = invalid_argument}` instead of building a mis-tagged one.
Anything that is not `[[binary()]]` is returned unchanged.
""".
-spec entry_args(list()) -> list().
entry_args([Argv]) when is_list(Argv) ->
    [[arg_to_string(A) || A <- Argv]];
entry_args(Args) ->
    Args.

-spec arg_to_string(term()) -> term().
arg_to_string(Bin) when is_binary(Bin) ->
    case beamtalk_primitive:is_utf8(Bin) of
        true ->
            beamtalk_primitive:string_from_binary(Bin);
        false ->
            Err = beamtalk_error:new(
                invalid_argument,
                'Program',
                'main:',
                <<"Program argument is not valid UTF-8, so it cannot be a String">>
            ),
            beamtalk_error:raise(Err)
    end;
arg_to_string(Other) ->
    Other.

-doc """
What is wrong with the declaration of an entry like `class main: path :: String` (BT-7407):
it gets the program's arguments as one List, which the compiler can't know when it compiles
the class. `none` for a List, without a type, and for any class that isn't one of the common built-in ones.
""".
-spec declared_not_a_list(atom(), atom(), list()) -> binary() | none.
declared_not_a_list(ClassName, Selector, [Argv]) when is_list(Argv) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(ClassName),
        {ok, #{class_method_info := #{Selector := #{param_types := [Type]}}}} ?=
            beamtalk_class_metadata:read_meta(Module),
        Class =
            case Type of
                {generic, Base, _} -> Base;
                _ -> Type
            end,
        true ?=
            lists:member(Class, [
                'String',
                'Symbol',
                'Character',
                'Binary',
                'Integer',
                'Float',
                'Number',
                'Boolean',
                'Dictionary',
                'Array',
                'Set',
                'Bag',
                'Tuple',
                'Block'
            ]),
        beamtalk_error:format_text(
            "`~ts` gets a List of Strings, the arguments of the program, but its parameter is "
            "declared ~ts. Declare it as List(String).",
            [Selector, Class]
        )
    else
        _ -> none
    end;
declared_not_a_list(_ClassName, _Selector, _Args) ->
    none.

-doc """
Dispatch the entry method `Selector` of the class `ClassName` and halt with the implicit exit status.

Never returns: a normal return halts `0`, an uncaught error prints to stderr
and halts `1`, and `Program exit: N` stops the node gracefully with status `N`.
""".
-spec dispatch(atom(), atom(), list()) -> no_return().
dispatch(ClassName, Selector, Args) ->
    dispatch(ClassName, Selector, Args, #{}).

-doc """
`dispatch/3` with render options (`beamtalk run --raw-mfa`, ADR 0139 decision 4).

An uncaught error's message is followed by its visible stack frames (display
form), with a `(N frames hidden; --raw-mfa shows all)` line when some are left
out. `#{raw_mfa => true}` lists the complete stack instead, hidden frames
included, each frame as its display name beside its raw `module:function/arity`.
The option is an argument, chosen by the one client that consumes the output;
nothing is written to the application environment.
""".
-spec dispatch(atom(), atom(), list(), map()) -> no_return().
dispatch(ClassName, Selector, Args, Opts) ->
    ok = beamtalk_null_stdin:end_input_if_null(),
    case declared_not_a_list(ClassName, Selector, Args) of
        none -> ok;
        Warning -> write_error("Warning: ~ts~n", [Warning])
    end,
    try beamtalk_class_dispatch:class_send(ClassName, Selector, entry_args(Args)) of
        _Result -> halt_unless_stopping(0)
    catch
        throw:{beamtalk_script_exit, Code} ->
            stop_node(Code);
        _Class:Reason:Stacktrace ->
            %% `beamtalk_error:format_safe/2` handles every shape this can take —
            %% a bare `#beamtalk_error{}`, the wrapped exception map from
            %% `beamtalk_error:raise/1`, and a raw Erlang reason with the real
            %% `#beamtalk_error{}` buried in the stacktrace — so no special-casing
            %% here.
            %%
            %% A closed `standard_error` drops the text, so the contract's
            %% `halt(1)` always runs.
            %%
            %% If a graceful stop is already requested (an actor's `Program exit:`),
            %% this failure is the shutdown taking the entry's call down, not a
            %% crash: do not report it.
            case stop_requested() of
                none ->
                    write_error("~ts~n", [beamtalk_error:format_safe(Reason, Stacktrace)]),
                    %% The raw listing is extra output: written on its own, so
                    %% a failure rendering it can never suppress the error.
                    try
                        write_error("~ts", [raw_trace(Opts, Reason, Stacktrace)])
                    catch
                        _:_ -> ok
                    end;
                {ok, _} ->
                    ok
            end,
            halt_unless_stopping(1)
    end.

-doc """
The stack listing that follows an uncaught error's message: one `  at ` line
per frame. Frames come from the exception itself when it is a wrapped
exception carrying its raise-site stack (`beamtalk_exception_handler:frames/1`),
else from the stack of the catch.

By default only the visible frames (display form, ADR 0139) are listed, with a
`(N frames hidden; --raw-mfa shows all)` line when some were left out and the
caller passed a `raw_mfa` option (it has the switch), as `beamtalk test`
prints. With `raw_mfa => true` the whole stack is listed, hidden frames
included, each beside its raw `module:function/arity`.
""".
-spec raw_trace(map(), term(), list()) -> iodata().
raw_trace(Opts, Reason, Stacktrace) when is_list(Stacktrace) ->
    Frames = trace_frames(Reason, Stacktrace),
    Cwd = beamtalk_stack_frame:render_cwd(),
    case Opts of
        #{raw_mfa := true} ->
            [["  at ", beamtalk_stack_frame:format_frame_raw(F, Cwd), $\n] || F <- Frames];
        _ ->
            Visible = beamtalk_stack_frame:visible_frames(Frames),
            [
                [["  at ", beamtalk_stack_frame:format_frame(F, Cwd), $\n] || F <- Visible],
                hidden_note(Opts, length(Frames) - length(Visible))
            ]
    end.

%% The exception's own frames when it carries a raise-site stack, else the
%% catch stack (a bare Erlang reason has no other).
-spec trace_frames(term(), list()) -> [map()].
trace_frames(Reason, Stacktrace) ->
    beamtalk_stack_frame:wrap(beamtalk_exception_handler:raise_site_stacktrace(Reason, Stacktrace)).

%% The notice names `--raw-mfa`, so it is printed only for a consumer that has the
%% switch: `beamtalk run` passes `raw_mfa` explicitly (true or false). A built
%% escript calls `dispatch/3` without it and gets the frames but no hint.
-spec hidden_note(map(), non_neg_integer()) -> iodata().
hidden_note(#{raw_mfa := _}, N) when N > 0 ->
    ["  ", beamtalk_stack_frame:hidden_note(N), $\n];
hidden_note(_Opts, _N) ->
    [].

-doc """
Stop the node gracefully with exit status `Code` (`Program exit:` where the
program owns the node). The request is recorded synchronously
(`mark_stop_requested/1`) *before* the asynchronous `init:stop/1`, so a harness
on another process (the entry's own call chain) can see it immediately and
defer instead of racing it with an implicit `halt/1`. `init:stop/1` runs the
supervision tree down (`terminate/2`) and flushes Logger handlers, bounded by
the supervisors' shutdown timeouts, so a hanging `terminate/2` delays the exit.
The calling process then blocks until the node dies, so `Program exit:` never
returns.
""".
-spec stop_node(0..255) -> no_return().
stop_node(Code) ->
    mark_stop_requested(Code),
    beamtalk_logging_config:flush_transcript(),
    init:stop(Code),
    receive
    after infinity -> ok
    end.

-doc """
Record, synchronously, that a graceful stop with status `Code` was requested.
Sequential calls keep the first code; this is a check-then-act, not a
compare-and-swap, so concurrent callers may race. Only the flag's presence is
used downstream, so that is harmless.
""".
-spec mark_stop_requested(0..255) -> ok.
mark_stop_requested(Code) ->
    case persistent_term:get(?STOP_KEY, none) of
        none -> persistent_term:put(?STOP_KEY, Code);
        _ -> ok
    end.

-doc """
As `mark_stop_requested/1`, for a `Program exit:` while the program's `[application]`
starts, which throws and so makes the start fail (`beamtalk_supervisor:start_root/2` then
stops the node). The processes that the throw ends report a crash; those reports are
dropped, since the program asked for its end.
""".
-spec request_stop_after_start(0..255) -> ok.
request_stop_after_start(Code) ->
    mark_stop_requested(Code),
    _ = logger:add_primary_filter(?EXIT_FILTER, {fun ?MODULE:drop_exit_report/2, []}),
    ok.

-doc false.
-spec drop_exit_report(logger:log_event(), term()) -> logger:filter_return().
drop_exit_report(#{msg := Msg, meta := Meta}, _) ->
    case exit_status_in([Msg | maps:get(reason, Meta, none)]) of
        {ok, _} -> stop;
        none -> ignore
    end.

-doc """
The status of the `Program exit:` throw inside `Term`, the reason of a failed start,
however deeply the supervisors and the application controller wrapped it.
""".
-spec exit_status_in(term()) -> {ok, 0..255} | none.
exit_status_in({beamtalk_script_exit, N}) when is_integer(N), N >= 0, N =< 255 ->
    {ok, N};
exit_status_in(Term) when is_tuple(Term) ->
    exit_status_in(tuple_to_list(Term));
exit_status_in(Term) when is_map(Term) ->
    exit_status_in(maps:values(Term));
exit_status_in([Head | Tail]) ->
    case exit_status_in(Head) of
        none -> exit_status_in(Tail);
        Found -> Found
    end;
exit_status_in(_) ->
    none.

-doc "The status of a requested graceful stop, or `none`.".
-spec stop_requested() -> {ok, 0..255} | none.
stop_requested() ->
    case persistent_term:get(?STOP_KEY, none) of
        none -> none;
        Code -> {ok, Code}
    end.

-ifdef(TEST).
-doc "Forget a recorded stop request (tests only; a real stop ends the node).".
-spec clear_stop_requested() -> ok.
clear_stop_requested() ->
    _ = persistent_term:erase(?STOP_KEY),
    _ = logger:remove_primary_filter(?EXIT_FILTER),
    ok.
-endif.

-doc """
Halt with the implicit exit status `Code`, unless a graceful stop was already
requested. An actor's `Program exit: N` records the request and calls
`init:stop(N)` from a process off the entry's call chain; the entry may finish
normally or fail as the tree shuts down. Either way it must not override `N` with
an implicit `halt/1`, so it waits for the stop to finish. The synchronous flag
(not `init:get_status/0`, which lags the asynchronous `init:stop/1`) is what
makes this race-free.
""".
-spec halt_unless_stopping(0..255) -> no_return().
halt_unless_stopping(Code) ->
    case stop_requested() of
        {ok, _} ->
            receive
            after infinity -> ok
            end;
        none ->
            halt_node(Code)
    end.

-doc """
Halt the node immediately with `Code` (`System halt:` where the program owns
the node). No `terminate/2` and no OTP shutdown, but Logger handlers are
flushed first (ADR 0129 §5), and `beamtalk_node_halt` waits for queued output.
""".
-spec halt_node(0..255) -> no_return().
halt_node(Code) ->
    flush_loggers(),
    beamtalk_node_halt:halt(Code).

-doc """
Writes formatted text to `standard_error`, for what runs around an entry. A
closed one (its reader has gone) drops the text, so the exit status that
follows is always the caller's (BT-6971).
""".
-spec write_error(io:format(), [term()]) -> ok.
write_error(Format, Args) ->
    %% `io:format/3` is this request, but raises when it fails.
    _ = io:request(standard_error, {put_chars, unicode, io_lib:format(Format, Args)}),
    ok.

-doc """
Ends a `beamtalk run` or an escript whose entry class `Text` isn't there: says so and halts with 1.
""".
-spec no_entry_class(binary()) -> no_return().
no_entry_class(Text) ->
    Error = beamtalk_class_lookup:not_found_error(Text),
    write_error("Error: ~ts~n", [beamtalk_error:format(Error)]),
    halt(1).

-doc """
Best-effort synchronous flush of every Logger handler that can flush: one whose
module exports `filesync/1`, as OTP's handlers and `beamtalk_stderr_handler` do.
""".
-spec flush_loggers() -> ok.
flush_loggers() ->
    lists:foreach(
        fun(#{id := Id, module := Module}) ->
            case erlang:function_exported(Module, filesync, 1) of
                true ->
                    try
                        Module:filesync(Id)
                    catch
                        _:_ -> ok
                    end;
                false ->
                    ok
            end
        end,
        logger:get_handler_config()
    ).
