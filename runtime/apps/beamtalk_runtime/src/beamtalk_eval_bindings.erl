%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eval_bindings).

%%% **DDD Context:** Object System Context

-moduledoc """
Runs the `eval/1` of a compiled input and checks the bindings it answers
(BT-7162).

The compiled code gets the variables of the session as a map and answers
`{Value, Bindings}`. A compiler bug that mistakes a user's value for that map
would replace every variable with the contents of the value, without an error.
`eval/2` puts a private key with a fresh reference into the map and demands it
back, so such a bug raises instead, and the caller keeps the bindings it had.

The variables also have to be small enough to be copied back to the session
(`beamtalk_eval_limits:check_copies/1`, BT-7178).

The check of the bindings is a last line of defence. It cannot see a single lost write: the map is
the right one there, with an old value in it.
""".

-include("beamtalk.hrl").
-include("beamtalk_sentinel_tags.hrl").

-export([eval/2, eval/3, is_lost/1]).

-doc """
`Module:eval(Bindings)`, with the bindings it answers checked.

Raises an `internal_error` when the answered bindings are not the ones handed
in (with what the input assigned), or when the value, a step of a traced input
or a variable is a bindings map, or a tuple that holds one. Raises a
`resource_limit` error when a copy of them would take up too much memory.
""".
-spec eval(module(), map()) -> {term(), map()}.
eval(Module, Bindings) ->
    eval(Module, Bindings, value).

-doc "`eval/2` of an input that answers one value, or of a traced one: `{Source, Value}` steps.".
-spec eval(module(), map(), value | steps) -> {term(), map()}.
eval(Module, Bindings, Answers) ->
    Ref = make_ref(),
    {Value, Answered} = Module:eval(Bindings#{?BT_REPL_BINDINGS_KEY => Ref}),
    case Answered of
        #{?BT_REPL_BINDINGS_KEY := Ref} ->
            Clean = maps:remove(?BT_REPL_BINDINGS_KEY, Answered),
            case holds_bindings(Value) orelse lists:any(fun holds_bindings/1, maps:values(Clean)) of
                true ->
                    raise_lost();
                false ->
                    ok = check_copies(answers(Answers, Value), Clean, Bindings),
                    {Value, Clean}
            end;
        _ ->
            raise_lost()
    end.

%% Each value alone, so what a session has already never makes it refuse a new variable. The
%% variables that it had were checked before.
-spec check_copies([term()], map(), map()) -> ok.
check_copies(Values, Answered, Bindings) ->
    IsNew = fun(Name, New) ->
        case Bindings of
            #{Name := Old} -> not erts_debug:same(Old, New);
            _ -> true
        end
    end,
    lists:foreach(
        fun beamtalk_eval_limits:check_copies/1,
        Values ++ maps:values(maps:filter(IsNew, Answered))
    ).

-spec answers(value | steps, term()) -> [term()].
answers(value, Value) -> [Value];
answers(steps, Steps) -> [Value || {_Source, Value} <- Steps].

-doc "Whether `Error` is the one `eval/2` raises, bare or wrapped as an exception object.".
-spec is_lost(term()) -> boolean().
is_lost(#beamtalk_error{kind = internal_error, details = #{reason := bindings_lost}}) -> true;
is_lost(#{error := Error}) -> is_lost(Error);
is_lost(_) -> false.

%% A bindings map, or a tuple or the steps of a traced input with one directly
%% inside. Deeper values are not searched, so the check costs one key look-up
%% for each variable.
-spec holds_bindings(term()) -> boolean().
holds_bindings([{Source, Value} | Steps]) when is_binary(Source) ->
    holds_bindings(Value) orelse holds_bindings(Steps);
holds_bindings(Value) when is_tuple(Value) ->
    lists:any(fun is_bindings/1, tuple_to_list(Value));
holds_bindings(Value) ->
    is_bindings(Value).

-spec is_bindings(term()) -> boolean().
is_bindings(#{?BT_REPL_BINDINGS_KEY := _}) -> true;
is_bindings(_) -> false.

-spec raise_lost() -> no_return().
raise_lost() ->
    Error0 = beamtalk_error:new(internal_error, 'REPL'),
    Error1 = beamtalk_error:with_message(
        Error0,
        <<"The compiler mixed up the result of this input with the session's variables. ",
            "The session kept the variables it had before the input.">>
    ),
    Error2 = beamtalk_error:with_hint(
        Error1,
        <<"What the input did elsewhere (files, actors, output) stays done. ",
            "This is a bug in Beamtalk, not in your code: please report the input at ",
            "https://github.com/jamesc/beamtalk/issues">>
    ),
    beamtalk_error:raise(beamtalk_error:with_details(Error2, #{reason => bindings_lost})).
