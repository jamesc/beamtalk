%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_unsaved_files).

%%% **DDD Context:** Workspace Context

-moduledoc """
The files as a flush of everything would leave them, without writing any (BT-7491): what
`lint` checks when it is asked for the unsaved edits.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([files/0]).

-define(LOG, beamtalk_workspace_changelog).
-define(RENAMED, beamtalk_workspace_renamed_text).

-type entry() :: beamtalk_workspace_changelog:entry().
-type state() :: {ok, binary()} | deleted | {error, binary()}.

-doc """
Every file that a flush would change, new files too: the text it would get, `deleted` for the
file of a removed class and the old one of a renamed class, or why there is no answer.
""".
-spec files() -> [{binary(), state()}].
files() ->
    Pending = ?RENAMED:newest(?LOG:flushable_pending()),
    Files = lists:usort(lists:flatmap(fun touched/1, Pending)),
    lists:flatmap(fun(File) -> file(File, Pending) end, Files).

%% The files that `Entry` still has to change, by the names they have now.
-spec touched(entry()) -> [binary()].
touched(Entry) ->
    Files =
        case beamtalk_workspace_flush_rename:is_rename(Entry) of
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
            changed(File, text(File), [E || E <- Entries, ?RENAMED:moves(File, E)])
    end.

%% A class that was renamed more than once goes to the last name.
-spec changed(binary(), state(), [entry()]) -> [{binary(), state()}].
changed(File, {ok, _} = Text, [_ | _] = Moves) ->
    [Last | _] = lists:sort(fun(A, B) -> ?LOG:entry_seq(A) >= ?LOG:entry_seq(B) end, Moves),
    case beamtalk_workspace_flush_rename:resolve_new_path(Last) of
        File -> [{File, Text}];
        New -> [{File, deleted}, {New, Text}]
    end;
changed(File, State, _Moves) ->
    [{File, State}].

-spec text(binary()) -> state().
text(File) ->
    case ?RENAMED:pending_text(File) of
        {ok, Text} -> {ok, beamtalk_workspace_layout:planned_text(File, Text)};
        {conflict, _} -> {error, <<"The file was changed outside the workspace.">>};
        {error, #beamtalk_error{message = Message}} -> {error, Message};
        {error, Reason} -> {error, unicode:characters_to_binary(file:format_error(Reason))}
    end.
