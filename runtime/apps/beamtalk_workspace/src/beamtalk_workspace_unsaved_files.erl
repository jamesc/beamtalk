%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_unsaved_files).

%%% **DDD Context:** Workspace Context

-moduledoc """
The files as a flush of everything would leave them, without writing any (BT-7491): what
`lint` checks when it is asked for the unsaved edits. Only files with code: a text file of the
project can hold what a client that may only read, or the IDE's agent, is not to see (BT-7490).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([files/0]).

-define(LOG, beamtalk_workspace_changelog).
-define(RENAME, beamtalk_workspace_flush_rename).
-define(RENAMED, beamtalk_workspace_renamed_text).

-type entry() :: beamtalk_workspace_changelog:entry().
-type state() :: {ok, binary()} | deleted | {error, binary()}.

-doc """
Every file with code that a flush would change, new files too: the text it would get, `deleted` for the
file of a removed class and the old one of a renamed class, or why there is no answer. Each
file once: one that two changes want, or that something else has taken, can't be written
(BT-7538).
""".
-spec files() -> [{binary(), state()}].
files() ->
    Pending = ?RENAMED:newest([
        E
     || E <- ?LOG:flushable_pending(), ?LOG:entry_kind(E) =/= file
    ]),
    Files = lists:usort(lists:flatmap(fun touched/1, Pending)),
    States = lists:flatmap(fun(File) -> file(File, Pending) end, Files),
    [{File, only(File, Of, Pending)} || {File, Of} <- maps:to_list(by_file(States))].

-spec by_file([{binary(), state()}]) -> #{binary() => [state()]}.
by_file(States) ->
    maps:groups_from_list(fun({File, _}) -> File end, fun({_, State}) -> State end, States).

-spec only(binary(), [state()], [entry()]) -> state().
only(_File, [State], _Pending) ->
    State;
only(File, [_, _ | _], Pending) ->
    Entries = [E || E <- Pending, lists:member(File, ?RENAME:entry_files(E))],
    {Renames, Edits} = lists:partition(fun ?RENAME:is_rename/1, Entries),
    {Ordinary, _, _} = ?RENAME:split_edits_after_renames(Edits, Renames, Pending),
    case ?RENAME:check_renames(Renames, Ordinary, []) of
        {conflict, [#{detail := Why} | _]} -> {error, Why};
        ok -> {error, <<"More than one pending change is about it.">>}
    end.

%% The files that `Entry` still has to change, by the names they have now.
-spec touched(entry()) -> [binary()].
touched(Entry) ->
    Files =
        case ?RENAME:is_rename(Entry) of
            false ->
                [?LOG:entry_source_file(Entry)];
            true ->
                [F || F <- [?LOG:entry_old_path(Entry)], ?RENAMED:moves(F, Entry)] ++
                    [F || #{source_file := F} <- ?LOG:entry_open_sites(Entry)]
        end,
    [F || F <- Files, is_binary(F)].

-spec file(binary(), [entry()]) -> [{binary(), state()}].
file(File, Pending) ->
    Entries = [E || E <- Pending, lists:member(File, touched(E))],
    case {[E || E <- Entries, ?LOG:entry_kind(E) =:= 'remove-class'], Entries} of
        {[_], [_]} ->
            [{File, deleted}];
        {[_ | _], _} ->
            [{File, {error, <<"Its class is removed and has other pending edits.">>}}];
        {[], _} ->
            changed(File, text(File, Entries), [E || E <- Entries, ?RENAMED:moves(File, E)])
    end.

%% A class that was renamed more than once goes to the last name.
-spec changed(binary(), state(), [entry()]) -> [{binary(), state()}].
changed(File, {ok, _} = Text, [_ | _] = Moves) ->
    [Last | _] = lists:sort(fun(A, B) -> ?LOG:entry_seq(A) >= ?LOG:entry_seq(B) end, Moves),
    case ?RENAME:resolve_new_path(Last) of
        File -> [{File, Text}];
        New -> [{File, deleted}, {New, moved(New, Text, Last)}]
    end;
changed(File, State, _Moves) ->
    [{File, State}].

%% The file of a renamed class under its new name, unless something else is there.
-spec moved(binary(), {ok, binary()}, entry()) -> state().
moved(New, {ok, Text} = State, Rename) ->
    case ?RENAME:check_rename_target_safe(New, Text, Rename) of
        ok -> State;
        {conflict, #{detail := Why}} -> {error, Why}
    end.

-spec text(binary(), [entry()]) -> state().
text(File, Entries) ->
    case lists:any(fun(E) -> ?LOG:entry_kind(E) =:= 'new-class' end, Entries) of
        true ->
            case beamtalk_workspace_flush:check_new_class_target(File, Entries) of
                ok -> text(File);
                {conflict, #{detail := Why}} -> {error, Why}
            end;
        false ->
            text(File)
    end.

-spec text(binary()) -> state().
text(File) ->
    case ?RENAMED:pending_text(File) of
        {ok, Text} -> {ok, beamtalk_workspace_layout:planned_text(File, Text)};
        {conflict, _} -> {error, <<"The file was changed outside the workspace.">>};
        {error, #beamtalk_error{message = Message}} -> {error, Message};
        {error, Reason} -> {error, unicode:characters_to_binary(file:format_error(Reason))}
    end.
