%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_permit).

%%% **DDD Context:** Workspace Context

-moduledoc """
Op handlers by which a hosted agent saves, once for each time the person allows it (ADR 0169,
Amendment 6): `plan-save`, `agent-permit` and `use-permit`.

The agent's connection holds `read` and `change`. So its `flush` is refused, and code that it
evaluates can't save by one either. When its tool asks, the IDE

1. asks with `plan-save` what a save would write now, and shows that to the person;
2. puts down with `agent-permit` that they allowed just this, which only `admin` may do;
3. lets the tool go on, which sends `use-permit`.

`use-permit` names only the kind. It carries out what the permit says, and nothing if that isn't
what a save would write by now. This is no protection from code that the agent evaluates, which can
do what the person can: it keeps the tool to what was shown.

## `plan-save`

Optional params: `file`, a changed file that isn't code, to save it alone, and
`confirm_destructive`, as for `flush`. The answer is `{value, #{<<"entries">> => [Entry],
<<"skipped">> => [Entry]}}`, where one that is skipped also has a `reason`, as in the summary of a
`flush`. An `Entry` has `epoch` and `seq`, which name it, `class`, `selector`, `side`, `kind`,
`old_class` and `old_selector` as the entries of `changes` do, `files` (what it changes, as paths in
the project), `turn` (the question of an agent that it was made for, or `null`), `removes` (whether
it removes or renames a class or a method) and `on_top_of`: the `turn`s of the older changes
of the same target that are in no file and whose text may be in this one, tries and undone ones too.

## `agent-permit`

`key` and `turn` as for `agent-turn`, `kind` (`save`), and `operation`: `entries`, each
`[Epoch, Seq]`, and `file` and `confirm_destructive` as they were planned. It answers
`{value, #{<<"kind">> => Kind}}`, and an error when the agent doesn't work on that question now, or has a permit of
this kind that it hasn't used.

## `use-permit`

`kind`. For `save` it answers what `flush` answers. `permission_denied` without a permit, or when
something else would be written than what was allowed.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, describe_ops/0]).

-type save() :: #{
    file := binary() | any,
    destructive := boolean(),
    entries := [beamtalk_workspace_flush:entry_id()]
}.

-doc "WebSocket-edge wrapper: encodes the term result to JSON.".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc "Term-returning handler for the ops of this module.".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"plan-save">>, Params, _Msg, _SessionPid) ->
    maybe
        {ok, Destructive} ?= destructive(Params),
        {ok, File} ?= unsaved_file(maps:get(<<"file">>, Params, undefined)),
        #{entries := Entries, skipped := Skipped} =
            beamtalk_workspace_flush:plan(filter(File), Destructive),
        {value, #{
            <<"entries">> => [planned(E, Under) || {E, Under} <- Entries],
            <<"skipped">> => [left_out(S) || S <- Skipped]
        }}
    end;
handle_term(<<"agent-permit">>, Params, _Msg, _SessionPid) ->
    maybe
        {ok, Key} ?= text(<<"key">>, maps:get(<<"key">>, Params, undefined)),
        {ok, Turn} ?= text(<<"turn">>, maps:get(<<"turn">>, Params, undefined)),
        {ok, Kind} ?= kind(Params),
        {ok, Operation} ?= operation(Kind, maps:get(<<"operation">>, Params, undefined)),
        ok ?= beamtalk_workspace_turns:permit(Key, Turn, Kind, Operation),
        {value, #{<<"kind">> => atom_to_binary(Kind)}}
    else
        {error, closed} ->
            {error,
                invalid(
                    <<"agent-permit: the agent doesn't work on this question now">>,
                    <<"Permit something only while the question is open.">>
                )};
        {error, unused} ->
            {error,
                beamtalk_repl_errors:make(
                    permission_denied,
                    'Workspace',
                    <<"Another one of this kind was allowed just now and isn't done yet.">>,
                    <<"Do them one after the other. A permit that isn't used ends after a minute.">>
                )};
        {error, _} = Error ->
            Error
    end;
handle_term(<<"use-permit">>, Params, _Msg, _SessionPid) ->
    maybe
        {ok, Kind} ?= kind(Params),
        {ok, Operation} ?= beamtalk_workspace_turns:use_permit(Kind),
        carry_out(Kind, Operation)
    else
        none ->
            {error,
                refused(
                    <<"Nothing was done: nobody allowed this, or not within the last minute.">>
                )};
        {error, _} = Error ->
            Error
    end.

-spec carry_out(save, save()) -> beamtalk_repl_ops:op_result().
carry_out(save, #{file := File, destructive := Destructive, entries := Entries}) ->
    beamtalk_repl_ops_state:flushed(fun() ->
        case beamtalk_workspace_flush:flush_planned(filter(File), Destructive, Entries) of
            {error, changed} ->
                {error,
                    refused(<<
                        "Nothing was saved: what waits to be saved isn't what was allowed any more."
                    >>)};
            Result ->
                Result
        end
    end).

-spec filter(binary() | any) -> any | {file, binary()}.
filter(any) -> any;
filter(File) -> {file, File}.

-spec planned(beamtalk_workspace_changelog:entry(), [beamtalk_workspace_changelog:entry()]) ->
    #{binary() => term()}.
planned(E, Under) ->
    {Epoch, Seq} = beamtalk_workspace_flush:entry_id(E),
    Kind = beamtalk_workspace_changelog:entry_kind(E),
    IsFile = Kind =:= file,
    beamtalk_repl_wire:project(#{
        <<"epoch">> => Epoch,
        <<"seq">> => Seq,
        <<"class">> =>
            if
                IsFile -> undefined;
                true -> beamtalk_workspace_changelog:entry_class(E)
            end,
        <<"selector">> => beamtalk_workspace_changelog:entry_selector(E),
        <<"side">> => beamtalk_workspace_changelog:entry_side(E),
        <<"kind">> => Kind,
        <<"old_class">> => beamtalk_workspace_changelog:entry_old_class(E),
        <<"old_selector">> => beamtalk_workspace_changelog:entry_old_selector(E),
        <<"files">> => [
            beamtalk_repl_paths:in_project(F)
         || F <- beamtalk_workspace_flush_rename:entry_files(E)
        ],
        <<"turn">> => turn(E),
        <<"removes">> => beamtalk_workspace_kinds:removes(Kind),
        <<"on_top_of">> => [turn(Older) || Older <- Under]
    }).

%% What a save leaves out, as one of its entries, with the reason.
-spec left_out({beamtalk_workspace_changelog:entry(), binary()}) -> #{binary() => term()}.
left_out({E, Reason}) ->
    (planned(E, []))#{<<"reason">> => Reason}.

-spec turn(beamtalk_workspace_changelog:entry()) -> binary() | undefined.
turn(E) ->
    case beamtalk_workspace_changelog:entry_save_mark(E) of
        {no_save, Turn} -> Turn;
        may_save -> undefined
    end.

%% The unsaved file that isn't code with this path in the project, as its entries name it.
-spec unsaved_file(term()) -> {ok, binary() | any} | {error, #beamtalk_error{}}.
unsaved_file(undefined) ->
    {ok, any};
unsaved_file(Path) when is_binary(Path) ->
    case beamtalk_repl_ops_state:waiting_file(Path) of
        {ok, File} ->
            {ok, File};
        none ->
            {error,
                invalid(
                    <<"There is no unsaved change of a file with this path that isn't code">>,
                    <<"Leave out `file` to save everything. Code can't be saved in parts.">>
                )}
    end;
unsaved_file(_Other) ->
    {error, not_a(<<"file">>, <<"a String">>)}.

-spec operation(save, term()) -> {ok, save()} | {error, #beamtalk_error{}}.
operation(save, #{<<"entries">> := Entries} = Operation) when is_list(Entries) ->
    maybe
        {ok, Destructive} ?= destructive(Operation),
        {ok, File} ?= unsaved_file(maps:get(<<"file">>, Operation, undefined)),
        true ?= lists:all(fun is_id/1, Entries),
        {ok, #{
            file => File,
            destructive => Destructive,
            entries => [{Epoch, Seq} || [Epoch, Seq] <- Entries]
        }}
    else
        false -> {error, not_a(<<"entries">>, <<"a list of [epoch, seq]">>)};
        {error, _} = Error -> Error
    end;
operation(save, _Other) ->
    {error, not_a(<<"operation">>, <<"an object with entries">>)}.

-spec is_id(term()) -> boolean().
is_id([Epoch, Seq]) -> is_integer(Epoch) andalso is_integer(Seq);
is_id(_) -> false.

-spec kind(map()) -> {ok, save} | {error, #beamtalk_error{}}.
kind(#{<<"kind">> := <<"save">>}) -> {ok, save};
kind(_Params) -> {error, not_a(<<"kind">>, <<"save">>)}.

-spec destructive(map()) -> {ok, boolean()} | {error, #beamtalk_error{}}.
destructive(Params) ->
    case maps:get(<<"confirm_destructive">>, Params, false) of
        Confirm when is_boolean(Confirm) -> {ok, Confirm};
        _ -> {error, not_a(<<"confirm_destructive">>, <<"true or false">>)}
    end.

-spec text(binary(), term()) -> {ok, binary()} | {error, #beamtalk_error{}}.
text(_Name, Value) when is_binary(Value), Value =/= <<>> -> {ok, Value};
text(Name, _Other) -> {error, not_a(Name, <<"a String that is not empty">>)}.

-spec not_a(binary(), binary()) -> #beamtalk_error{}.
not_a(Name, What) ->
    invalid(<<"`", Name/binary, "` has to be ", What/binary>>, <<"See docs/repl-protocol.md.">>).

-spec invalid(binary(), binary()) -> #beamtalk_error{}.
invalid(Message, Hint) ->
    beamtalk_repl_errors:make(invalid_argument, 'Workspace', Message, Hint).

-spec refused(binary()) -> #beamtalk_error{}.
refused(Message) ->
    beamtalk_repl_errors:make(
        permission_denied, 'Workspace', Message, <<"Call the tool again to ask again.">>
    ).

-doc "The op metadata this handler owns, a projection of `beamtalk_repl_op_table`.".
-spec describe_ops() -> map().
describe_ops() -> beamtalk_repl_op_table:describe_for(?MODULE).
