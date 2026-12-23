%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_revert_set).

%%% **DDD Context:** Workspace Context

-moduledoc """
Undo of a set of ChangeLog entries in one step (ADR 0169, Decision 4), such as
every edit an agent made. `beamtalk_workspace_revert` undoes one target.

It is not one undo after another. A target goes back to what it was before the
set's *first* edit of it, which keeps an unsaved edit that came before. What
someone else edited after the set did is left alone, with the reason. The entries
that were undone are retired, so the edits left pending are the others.

The whole set is one edit of the single writer (ADR 0157), so nothing changes in
between. Each class is worked out as a whole and loaded once; when that fails it
is left as it was. A set with a saved entry is refused before anything is undone.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([changeLogRevertAll/1, revert_entries/1]).

-export_type([summary/0]).

-define(LOG, beamtalk_workspace_changelog).
-define(REVERT, beamtalk_workspace_revert).
%% The class stays in the module and file it has.
-define(SAME_HOME, {undefined, undefined}).

-type entry() :: beamtalk_workspace_changelog:entry().
-type left() :: #{className := atom(), selector := atom(), reason := binary()}.
%% How many entries were undone, and what was left alone.
-type summary() :: #{reverted := non_neg_integer(), left := [left()]}.
%% The module and the file of a class.
-type home() :: {binary() | undefined, binary() | undefined}.
%% The entries undone, and those left alone with the reason.
-type outcome() :: {[entry()], [{entry(), binary()}]}.

-doc """
Undo the `ChangeEntry` values `Entries`. Called via
`(Erlang beamtalk_workspace_interface_primitives) changeLogRevertAll: entries`
from `ChangeLog>>revertAll:`.
""".
-spec changeLogRevertAll(term()) -> summary().
changeLogRevertAll(Entries) ->
    Result =
        maybe
            {ok, Seqs} ?= entry_seqs(Entries),
            revert_entries(Seqs)
        end,
    case Result of
        {ok, Summary} -> Summary;
        {error, Error} -> beamtalk_error:raise(Error)
    end.

%% Entries of before a restart are left out: their edits are gone already.
-spec entry_seqs(term()) -> {ok, [non_neg_integer()]} | {error, #beamtalk_error{}}.
entry_seqs(Entries) when is_list(Entries) ->
    IsEntry = fun
        (#{?BT_CLASS_TAG_KEY := 'ChangeEntry', seq := Seq}) -> is_integer(Seq);
        (_) -> false
    end,
    case lists:all(IsEntry, Entries) of
        true -> {ok, [Seq || #{seq := Seq} = E <- Entries, not maps:get(priorEpoch, E, false)]};
        false -> {error, not_entries_error()}
    end;
entry_seqs(_Entries) ->
    {error, not_entries_error()}.

-doc "Undo the entries with these sequence numbers.".
-spec revert_entries([non_neg_integer()]) -> {ok, summary()} | {error, #beamtalk_error{}}.
revert_entries(Seqs) ->
    ok = beamtalk_capability:require(
        'changes revert:', 'Workspace', <<"Workspace changes revertAll:">>
    ),
    Classes = lists:usort([?LOG:entry_class(E) || E <- entries_with(Seqs)]),
    beamtalk_repl_loader_support:edit_module_classes(
        Classes, fun() -> revert_in_edit(Seqs) end, fun(Busy) -> {error, Busy} end
    ).

-spec revert_in_edit([non_neg_integer()]) -> {ok, summary()} | {error, #beamtalk_error{}}.
revert_in_edit(Seqs) ->
    Set = [E || E <- entries_with(Seqs), not ?LOG:entry_cancelled(E)],
    case [E || E <- Set, ?LOG:entry_flushed(E)] of
        [] when Set =:= [] ->
            {error, ?REVERT:revert_state_error(<<"revertAll: nothing to undo">>)};
        [] ->
            {Undone, Left} = undo_units(units(Set), {[], []}),
            {ok, #{reverted => length(Undone), left => left(Left)}};
        Saved ->
            {error, saved_error(Saved)}
    end.

-spec entries_with([non_neg_integer()]) -> [entry()].
entries_with(Seqs) ->
    [
        E
     || E <- ?LOG:entries(),
        not ?LOG:entry_is_prior_epoch(E),
        lists:member(?LOG:entry_seq(E), Seqs)
    ].

%% What is undone together: one class, or one rename. Newest first by where each
%% starts, so that a rename is undone after the edits made under the new name and
%% before those made under the old one.
-spec units([entry()]) -> [[entry()]].
units(Set) ->
    {Renames, Edits} = lists:partition(fun is_rename/1, Set),
    PerClass = maps:groups_from_list(fun ?LOG:entry_class/1, Edits),
    Units = [[R] || R <- Renames] ++ [by_seq(Es) || Es <- maps:values(PerClass)],
    lists:sort(fun([A | _], [B | _]) -> ?LOG:entry_seq(A) >= ?LOG:entry_seq(B) end, Units).

-spec undo_units([[entry()]], outcome()) -> outcome().
undo_units(Units, Outcome) ->
    lists:foldl(
        fun(Unit, {Undone, Left}) ->
            {MoreUndone, MoreLeft} = undo_unit(Unit),
            {MoreUndone ++ Undone, MoreLeft ++ Left}
        end,
        Outcome,
        Units
    ).

%% A unit that cannot be undone leaves the others to go on.
-spec undo_unit([entry()]) -> outcome().
undo_unit([First | _] = Unit) ->
    try
        case is_rename(First) of
            true -> undo_rename(First);
            false -> undo_class(?LOG:entry_class(First), Unit)
        end
    catch
        error:#{error := #beamtalk_error{} = Error} -> leave(Unit, message(Error))
    end.

-spec undo_rename(entry()) -> outcome().
undo_rename(Rename) ->
    ClassNameBin = ?LOG:entry_class(Rename),
    case later_than(Rename, ClassNameBin, [Rename]) of
        [] ->
            _ = ?REVERT:revert_rename_entry(ClassNameBin, Rename),
            {[Rename], []};
        [_ | _] ->
            leave([Rename], <<"the class was edited after it">>)
    end.

%% The last creation, removal or redefinition of the class by the set decides: undoing
%% it undoes what the set did to the class afterwards.
-spec undo_class(binary(), [entry()]) -> outcome().
undo_class(ClassNameBin, Unit) ->
    case lists:dropwhile(fun is_method_edit/1, Unit) of
        [] ->
            undo_methods(ClassNameBin, Unit, ?REVERT:live_source(ClassNameBin), ?SAME_HOME, []);
        [Whole | _] = Covered ->
            case later_than(Whole, ClassNameBin, Unit) of
                [] ->
                    Before = Unit -- Covered,
                    undo_whole(?LOG:entry_kind(Whole), ClassNameBin, Before, Covered);
                [_ | _] ->
                    leave(Unit, <<"the class was edited after it">>)
            end
    end.

%% Undo the set's whole-class entry, the first of `Covered`, and the `Before`
%% entries made ahead of it.
-spec undo_whole(atom(), binary(), [entry()], [entry()]) -> outcome().
undo_whole('class-def', ClassNameBin, Before, [Redefinition | _] = Covered) ->
    case ?REVERT:undo_source(Redefinition) of
        {ok, Source, Home} -> undo_methods(ClassNameBin, Before, Source, Home, Covered);
        {error, Error} -> leave(Before ++ Covered, message(Error))
    end;
undo_whole('new-class', ClassNameBin, [], [New | _] = Covered) ->
    case [E || E <- pending(ClassNameBin), ?LOG:entry_seq(E) < ?LOG:entry_seq(New)] of
        [] ->
            _ = ?REVERT:remove_reverted_class(ClassNameBin),
            {Covered, []};
        [_ | _] ->
            leave(Covered, <<"the class has unsaved changes from before it was created">>)
    end;
undo_whole('remove-class', ClassNameBin, Before, [Removal]) ->
    case ?LOG:find_revert_target(ClassNameBin, 'remove-class') of
        {reinstall_class, Source, Removal} ->
            _ = ?REVERT:reinstall_reverted_class(ClassNameBin, Source, Removal),
            {Undone, Left} =
                case Before of
                    [] -> {[], []};
                    _ -> undo_class(ClassNameBin, Before)
                end,
            {[Removal | Undone], Left};
        _ ->
            leave(Before ++ [Removal], message(?REVERT:no_prior_body_error()))
    end;
undo_whole(_Kind, _ClassNameBin, Before, Covered) ->
    leave(Before ++ Covered, <<"the class was removed and created again; undo those one by one">>).

%% Take the method edits `Edits` back in `Source`, load the result as the class's
%% source, in the module and file `Home`, and retire them with `Covered`, which
%% `Source` undoes already.
-spec undo_methods(binary(), [entry()], binary(), home(), [entry()]) -> outcome().
undo_methods(ClassNameBin, Edits, Source, Home, Covered) ->
    PerMethod = maps:groups_from_list(
        fun(E) -> {?LOG:entry_selector(E), ?LOG:entry_side(E)} end, Edits
    ),
    {Target, Undone, Left} = maps:fold(
        fun(_Method, Group, {Acc, AccUndone, AccLeft}) ->
            Es = by_seq(Group),
            case undo_method(ClassNameBin, Es, Acc, Covered) of
                {ok, Next} -> {Next, Es ++ AccUndone, AccLeft};
                {left, Reason} -> {Acc, AccUndone, [{E, Reason} || E <- Es] ++ AccLeft}
            end
        end,
        {Source, Covered, []},
        PerMethod
    ),
    case Undone of
        [] ->
            {[], Left};
        [_ | _] ->
            Restored = beamtalk_repl_loader_methods:restore_class_source(ClassNameBin, fun() ->
                {ok, Target, Home, ok}
            end),
            case Restored of
                {ok, ok} ->
                    ok = retire(ClassNameBin, Undone),
                    {Undone, Left};
                {error, Reason} ->
                    Error = ?REVERT:ensure_revert_error(Reason, ClassNameBin, undefined),
                    {[], [{E, message(Error)} || E <- Undone] ++ Left}
            end
    end.

%% `Source` with one method as it was before the set's first edit of it.
-spec undo_method(binary(), [entry()], binary(), [entry()]) -> {ok, binary()} | {left, binary()}.
undo_method(ClassNameBin, [First | _] = Edits, Source, Covered) ->
    Selector = ?LOG:entry_selector(First),
    Side = ?LOG:entry_side(First),
    Later = [
        E
     || E <- later_than(First, ClassNameBin, Edits ++ Covered),
        not is_method_edit(E) orelse is_edit_of(E, Selector, Side)
    ],
    Result =
        case Later of
            [_ | _] ->
                {left, <<"it was edited after that">>};
            [] ->
                case before(ClassNameBin, First) of
                    absent ->
                        beamtalk_repl_loader_methods:without_method(
                            ClassNameBin, Source, Selector, Side
                        );
                    {ok, Body} ->
                        beamtalk_repl_loader_methods:with_method(
                            ClassNameBin, Source, Selector, Side, Body
                        );
                    unknown ->
                        {left, <<"what it was before that is not known">>}
                end
        end,
    case Result of
        {error, Reason} ->
            {left, message(?REVERT:ensure_revert_error(Reason, ClassNameBin, undefined))};
        _ ->
            Result
    end.

%% The method `First` edits, as it was just before.
-spec before(binary(), entry()) -> {ok, binary()} | absent | unknown.
before(ClassNameBin, First) ->
    Method = {ClassNameBin, ?LOG:entry_selector(First), ?LOG:entry_side(First)},
    method_at(Method, ?LOG:entry_seq(First), fun() ->
        case ?LOG:method_before(First) of
            {ok, Body, _} -> {ok, Body};
            {remove, _} -> absent;
            {error, _} -> unknown
        end
    end).

%% A method as it was ahead of entry `Seq`: as the last unsaved edit before that
%% left it, or else as it was saved, which `Saved` answers.
-spec method_at(
    {binary(), binary(), instance | class},
    non_neg_integer(),
    fun(() -> {ok, binary()} | absent | unknown)
) -> {ok, binary()} | absent | unknown.
method_at({ClassNameBin, Selector, Side}, Seq, Saved) ->
    Earlier = [
        E
     || E <- pending(ClassNameBin),
        ?LOG:entry_seq(E) < Seq,
        not is_method_edit(E) orelse is_edit_of(E, Selector, Side)
    ],
    case lists:reverse(by_seq(Earlier)) of
        [] ->
            Saved();
        [Last | _] ->
            case {?LOG:entry_kind(Last), ?LOG:read_source_body(Last)} of
                {'remove-method', _} ->
                    absent;
                {'rename-class', _} ->
                    method_at_rename(ClassNameBin, Selector, Side, Last);
                {Kind, {ok, Body}} when Kind =:= instance; Kind =:= class ->
                    {ok, Body};
                {Kind, {ok, Source}} when Kind =:= 'class-def'; Kind =:= 'new-class' ->
                    method_in(Source, ClassNameBin, Selector, Side);
                _ ->
                    unknown
            end
    end.

%% A method of a renamed class, as it was under the old name. One that mentions
%% that name was rewritten by the rename, so its text then is not known.
-spec method_at_rename(binary(), binary(), instance | class, entry()) ->
    {ok, binary()} | absent | unknown.
method_at_rename(ClassNameBin, Selector, Side, Rename) ->
    case {?LOG:entry_class(Rename), ?LOG:entry_old_class(Rename)} of
        {ClassNameBin, Old} when is_binary(Old) ->
            Saved = fun() ->
                maybe
                    %% The first site is where the class is defined.
                    [#{source_file := File} | _] ?= ?LOG:entry_sites(Rename),
                    {ok, Source} ?= ?LOG:current_source(File),
                    method_in(Source, Old, Selector, Side)
                else
                    _ -> unknown
                end
            end,
            maybe
                {ok, Body} ?= method_at({Old, Selector, Side}, ?LOG:entry_seq(Rename), Saved),
                nomatch ?= binary:match(Body, Old),
                {ok, Body}
            else
                absent -> absent;
                _ -> unknown
            end;
        _ ->
            unknown
    end.

-spec method_in(binary(), binary(), binary(), instance | class) -> {ok, binary()} | absent.
method_in(Source, ClassNameBin, Selector, Side) ->
    case ?REVERT:method_text(Source, ClassNameBin, Selector, Side) of
        absent -> absent;
        Body -> {ok, Body}
    end.

%% The entries that changed a class since `Entry` was made and are not in `Except`:
%% later edits, saved or not, and earlier ones undone since. A rename elsewhere
%% that rewrote the class is one.
-spec later_than(entry(), binary(), [entry()]) -> [entry()].
later_than(Entry, ClassNameBin, Except) ->
    Known = [?LOG:entry_seq(E) || E <- [Entry | Except]],
    [
        E
     || E <- edits_of(ClassNameBin),
        ?LOG:changed_code_since(E, ?LOG:entry_seq(Entry)),
        not lists:member(?LOG:entry_seq(E), Known)
    ].

-spec pending(binary()) -> [entry()].
pending(ClassNameBin) ->
    [E || E <- edits_of(ClassNameBin), not ?LOG:entry_flushed(E)].

-spec edits_of(binary()) -> [entry()].
edits_of(ClassNameBin) ->
    Files =
        case beamtalk_repl_loader_changelog_entries:class_source_file(ClassNameBin) of
            File when is_binary(File) -> [File];
            _ -> []
        end,
    [
        E
     || E <- ?LOG:entries(),
        not ?LOG:entry_is_prior_epoch(E),
        ?LOG:entry_class(E) =:= ClassNameBin orelse ?REVERT:rewrote(E, ClassNameBin, Files)
    ].

-spec retire(binary(), [entry()]) -> ok.
retire(ClassNameBin, Entries) ->
    _ = ?REVERT:retire_reverted_entries(
        ClassNameBin,
        [?LOG:entry_seq(E) || E <- Entries],
        <<
            " has its earlier source back, but the ChangeLog entries could not be "
            "retired (ChangeLog unreachable), so a flush would write what was undone; "
            "undo them again to retry"
        >>
    ),
    ok.

-spec is_rename(entry()) -> boolean().
is_rename(Entry) ->
    lists:member(?LOG:entry_kind(Entry), ['rename-class', 'rename-method']).

-spec is_method_edit(entry()) -> boolean().
is_method_edit(Entry) ->
    lists:member(?LOG:entry_kind(Entry), [instance, class, 'remove-method']).

-spec is_edit_of(entry(), binary(), instance | class) -> boolean().
is_edit_of(Entry, Selector, Side) ->
    ?LOG:entry_selector(Entry) =:= Selector andalso ?LOG:entry_side(Entry) =:= Side.

-spec by_seq([entry()]) -> [entry()].
by_seq(Entries) ->
    lists:sort(fun(A, B) -> ?LOG:entry_seq(A) =< ?LOG:entry_seq(B) end, Entries).

-spec leave([entry()], binary()) -> outcome().
leave(Entries, Reason) ->
    {[], [{E, Reason} || E <- Entries]}.

%% One item for each target that was left alone, oldest first.
-spec left([{entry(), binary()}]) -> [left()].
left(Left) ->
    Sorted = lists:sort(fun({A, _}, {B, _}) -> ?LOG:entry_seq(A) =< ?LOG:entry_seq(B) end, Left),
    lists:uniq([
        #{
            className => binary_to_atom(?LOG:entry_class(E), utf8),
            selector => selector_symbol(?LOG:entry_selector(E)),
            reason => Reason
        }
     || {E, Reason} <- Sorted
    ]).

-spec selector_symbol(binary() | undefined) -> atom().
selector_symbol(undefined) -> nil;
selector_symbol(Selector) -> binary_to_atom(Selector, utf8).

-spec message(#beamtalk_error{}) -> binary().
message(#beamtalk_error{message = {beamtalk_string, Message}}) -> Message.

-spec saved_error([entry()]) -> #beamtalk_error{}.
saved_error(Saved) ->
    Names = lists:uniq([target(E) || E <- by_seq(Saved)]),
    ?REVERT:revert_state_error(
        iolist_to_binary([
            <<"revertAll: nothing was undone, because some of it is saved already: ">>,
            lists:join(<<", ">>, Names),
            <<". Undo what is saved with Git, and the others one by one">>
        ])
    ).

-spec target(entry()) -> binary().
target(Entry) ->
    case ?LOG:entry_selector(Entry) of
        undefined -> ?LOG:entry_class(Entry);
        Selector -> <<(?LOG:entry_class(Entry))/binary, ">>", Selector/binary>>
    end.

-spec not_entries_error() -> #beamtalk_error{}.
not_entries_error() ->
    ?REVERT:revert_type_error(
        <<
            "revertAll: expects a list of ChangeEntry, such as "
            "`Workspace changes select: [:e | e isAgent]`"
        >>
    ).
