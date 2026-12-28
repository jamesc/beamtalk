%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_callback_log).

%%% **DDD Context:** Runtime Context

-moduledoc """
The log line for an error in user code that has no caller to raise it to: the
block of a timer, the finalizer of a stream, a test's `tearDown` (BT-7290).

The message says in words what failed and why. The metadata has the error class,
the reason and the stack trace. The fields that a class declares secret are
redacted in the text here, and in the metadata by the logger's primary filter
(`beamtalk_value_redaction:redact_event/1`), as for every other log event.

## A block whose code is gone

The VM keeps two versions of a module. A block (fun) belongs to the version it
was made by, and holding it does not keep that version: a purge ends only the
processes that *run* the old code (`erlang:check_process_code/2` does not count
funs). So a process that waits with a block survives any number of loads, and
only the call of the block fails, with `badfun`, or with `undef` if the class is
no longer loaded at all. `stale_block/2` recognises both.

A process that is *running* the block when its code is purged is killed, which no
`try` sees. Whoever needs to know has to watch the process from another one, as
`beamtalk_timer` does; `is_replaced/1` tells it whether the block was old.

## Repeated errors

`tally/4` counts the errors of one repeating callback by kind and place, and says
which to log: the first, then the 2nd, 4th, 8th and so on. A new error is logged at
once, also after thousands of another one. Only the first 16 different errors are
told apart; later ones share one count.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([warn/5, stale_block/2, is_replaced/1, tally/4]).

-export_type([tally/0]).

%% How many different errors `tally/4` tells apart; the rest are counted together.
-define(MAX_KINDS, 16).

-opaque tally() :: #{term() => pos_integer()}.

-doc """
Log a warning that `What` failed. `Opts`:

- `domain`: the log domain (required)
- `callback`: the block that was run, if it was one. An error about a stale block is
  then told apart: this one, or another that it called
- `advice`: what to do when the code of `callback` is gone, added to the text then
- `failures`: how often this error has happened so far, from `tally/4`
- `meta`: more metadata
""".
-spec warn(unicode:chardata(), error | exit | throw, term(), list(), #{
    domain := [atom()],
    callback => fun(),
    advice => binary(),
    failures => pos_integer(),
    meta => map()
}) -> ok.
warn(What, Class, Reason, Stack, #{domain := Domain} = Opts) ->
    Failures = maps:get(failures, Opts, 1),
    Text = explain(Class, Reason, Stack, Opts),
    Meta = maps:get(meta, Opts, #{}),
    ?LOG_WARNING("~ts failed~ts: ~ts", [What, repeated(Failures), Text], Meta#{
        domain => Domain,
        error_class => Class,
        error => Reason,
        stacktrace => Stack,
        failures => Failures
    }),
    ok.

-spec repeated(pos_integer()) -> iodata().
repeated(1) ->
    [];
repeated(N) ->
    io_lib:format(" (~b times so far, logged again at ~b)", [N, 2 * N]).

-spec explain(error | exit | throw, term(), list(), map()) -> unicode:chardata().
explain(Class, Reason, Stack, Opts) ->
    case Class =:= error andalso stale_block(Reason, Stack) of
        {ok, Fun} ->
            case beamtalk_exception_handler:expired_block(Fun) of
                {ok, Message, Hint} -> [Message, ". ", Hint];
                none -> stale_text(Fun, Opts)
            end;
        _ ->
            case beamtalk_exception_handler:ensure_wrapped(Class, Reason, Stack) of
                #{error := #beamtalk_error{} = Error} -> beamtalk_error:format_safe(Error);
                %% A value that was thrown: a tagged map, but no exception.
                _ -> beamtalk_error:term_text(Reason)
            end
    end.

-spec stale_text(fun(), map()) -> iodata().
stale_text(Fun, #{callback := Fun} = Opts) ->
    [<<"the code of the block">>, why_stale(), sentence(maps:get(advice, Opts, <<>>))];
stale_text(_Other, _Opts) ->
    [
        <<"the code of a block that it called">>,
        why_stale(),
        <<" Make that block again: a new one uses the current code.">>
    ].

-spec why_stale() -> binary().
why_stale() ->
    <<
        " is no longer loaded. Since the block was made, its class was removed, or loaded "
        "again at least twice, and only the last two versions are kept."
    >>.

-spec sentence(binary()) -> iodata().
sentence(<<>>) -> [];
sentence(Text) -> [" ", Text].

-doc """
The block (fun) that an `error` with this reason and stack trace could not call
because its code is no longer loaded, or `none` for any other error.
""".
-spec stale_block(term(), list()) -> {ok, fun()} | none.
stale_block({badfun, Fun}, _Stack) when is_function(Fun) -> made_here(Fun);
stale_block(undef, [{Fun, _Args, _Location} | _]) when is_function(Fun) -> made_here(Fun);
stale_block(_Reason, _Stack) -> none.

%% A fun from another node fails in the same way when this one lacks its module.
-spec made_here(fun()) -> {ok, fun()} | none.
made_here(Fun) ->
    case erlang:fun_info(Fun, pid) of
        {pid, Maker} when is_pid(Maker), node(Maker) =/= node() -> none;
        _ -> {ok, Fun}
    end.

-doc """
Whether `Fun` was made by a version of its module that is not the current one. The
old version may still be loaded, so a call of `Fun` can work.
""".
-spec is_replaced(fun()) -> boolean().
is_replaced(Fun) ->
    case erlang:fun_info(Fun, type) of
        {type, external} ->
            false;
        {type, local} ->
            {module, Module} = erlang:fun_info(Fun, module),
            {new_uniq, Version} = erlang:fun_info(Fun, new_uniq),
            not erlang:module_loaded(Module) orelse Module:module_info(md5) =/= Version
    end.

-doc """
Count an error. Answers how often this one (same kind, raised at the same place)
has happened, and whether to log it: at the 1st, 2nd, 4th, 8th time and so on.
Start with `#{}`.
""".
-spec tally(error | exit | throw, term(), list(), tally() | #{}) ->
    {log | quiet, pos_integer(), tally()}.
tally(Class, Reason, Stack, Tally) ->
    Kind = {Class, reason_kind(Reason), [frame_place(Frame) || Frame <- Stack]},
    Key =
        case is_map_key(Kind, Tally) orelse map_size(Tally) < ?MAX_KINDS of
            true -> Kind;
            false -> other
        end,
    Count = maps:get(Key, Tally, 0) + 1,
    Verdict =
        case Count band (Count - 1) of
            0 -> log;
            _ -> quiet
        end,
    {Verdict, Count, Tally#{Key => Count}}.

%% Without the parts that can differ each time, such as a value in a message.
-spec reason_kind(term()) -> term().
reason_kind(#beamtalk_error{kind = Kind, class = Class, selector = Selector}) ->
    {Kind, Class, Selector};
reason_kind(#{error := #beamtalk_error{} = Error}) ->
    reason_kind(Error);
reason_kind(Reason) when is_atom(Reason) ->
    Reason;
reason_kind(Reason) when is_tuple(Reason), tuple_size(Reason) > 0, is_atom(element(1, Reason)) ->
    element(1, Reason);
reason_kind(_Reason) ->
    other.

-spec frame_place(term()) -> term().
frame_place({Module, Function, Args, Location}) when is_list(Args) ->
    frame_place({Module, Function, length(Args), Location});
frame_place({Module, Function, Arity, Location}) ->
    {Module, Function, Arity, proplists:get_value(line, Location)};
frame_place(_Other) ->
    other.
