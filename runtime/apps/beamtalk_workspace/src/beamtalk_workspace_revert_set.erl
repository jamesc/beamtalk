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

The whole set is one edit of the single writer (ADR 0157), so no other edit comes
in between. Each class is worked out as a whole and loaded once, or, when renames in
the set touched it, once for each piece between them. A piece that fails is left as
it was; the pieces undone before it stay undone. A set with a saved entry is refused
before anything is undone.

A flush is not an edit and can run meanwhile, so what is saved is looked up again
for each class, and one that was saved by then is left alone.

`put_back_entries/1` is the way back, also for what `beamtalk_workspace_revert:undo_method/3`
undid: the edits of methods that were undone are made again, by the author and for the question
they had. The ChangeLog gets an entry for each, and the undone ones stay undone.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([changeLogRevertAll/1, revert_entries/1, put_back_entries/1, undo_edits/2, undo_removal/3]).

-ifdef(TEST).
-export([undo_unit/1, message/1]).
-endif.

-export_type([summary/0, left/0]).

-define(LOG, beamtalk_workspace_changelog).
-define(REVERT, beamtalk_workspace_revert).
%% The class stays in the module and file it has.
-define(SAME_HOME, {undefined, undefined}).
-define(UNKNOWN, <<"what it was before that is not known">>).

-type entry() :: beamtalk_workspace_changelog:entry().
%% `editedBy` says whose later edit is the reason, when one is.
-type left() :: #{
    className := atom(),
    selector := atom(),
    %% The path of a file in the project, which has no class.
    file => binary(),
    reason := binary(),
    editedBy => human | agent
}.
%% Why an entry was left alone, and for a later edit whose it was, if that is known.
-type reason() :: binary() | {edited, binary(), human | agent | undefined}.
%% How many entries were undone, and what was left alone.
-type summary() :: #{reverted := non_neg_integer(), left := [left()]}.
%% The same with the numbers of the undone entries, for `put_back_entries/1`.
-type result() :: #{reverted := non_neg_integer(), undone := [non_neg_integer()], left := [left()]}.
%% The module and the file of a class.
-type home() :: {binary() | undefined, binary() | undefined}.
%% The entries undone, and those left alone with the reason.
-type outcome() :: {[entry()], [{entry(), reason()}]}.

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
        {ok, Undone} -> maps:remove(undone, Undone);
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
-spec revert_entries([non_neg_integer()]) -> {ok, result()} | {error, #beamtalk_error{}}.
revert_entries(Seqs) ->
    ok = beamtalk_capability:require(
        'changes revert:', 'Workspace', <<"Workspace changes revertAll:">>
    ),
    %% The caller's: resolved outside the job the edit runs in.
    Author = beamtalk_refactor_support:current_author_context(),
    Classes = classes_of(Seqs),
    beamtalk_repl_loader_support:edit_module_classes(
        Classes, fun() -> revert_in_edit(Seqs, Author) end, fun(Busy) -> {error, Busy} end
    ).

-doc """
Make the undone edits of methods with these sequence numbers again, each method as the last
of them left it. `Seqs` are those that the undo answered: more of them could name an edit that
somebody undid by itself, which would be made again too. If the last one was a try, the edit
under it is made again as well, as a save writes that. One that was edited since the undo is
left alone, and so is every other kind of entry.
""".
-spec put_back_entries([non_neg_integer()]) ->
    {ok, #{put_back := non_neg_integer(), left := [left()]}} | {error, #beamtalk_error{}}.
put_back_entries(Seqs) ->
    ok = beamtalk_capability:require(
        'changes revert:', 'Workspace', <<"put back what was undone">>
    ),
    Classes = classes_of(Seqs),
    beamtalk_repl_loader_support:edit_module_classes(
        Classes, fun() -> put_back_in_edit(Seqs) end, fun(Busy) -> {error, Busy} end
    ).

%% The changed file of the project has none.
-spec classes_of([non_neg_integer()]) -> [binary()].
classes_of(Seqs) ->
    lists:usort([?LOG:entry_class(E) || E <- entries_with(Seqs), ?LOG:entry_kind(E) =/= file]).

-spec put_back_in_edit([non_neg_integer()]) ->
    {ok, #{put_back := non_neg_integer(), left := [left()]}} | {error, #beamtalk_error{}}.
put_back_in_edit(Seqs) ->
    UndoneAt = maps:from_list([
        {E, At}
     || E <- entries_with(Seqs), At <- [undone_at(E)], At =/= undefined
    ]),
    Set = by_seq(maps:keys(UndoneAt)),
    {Edits, Others} = lists:partition(fun is_method_edit/1, Set),
    Methods = maps:values(
        maps:groups_from_list(
            fun(E) -> {?LOG:entry_class(E), ?LOG:entry_selector(E), ?LOG:entry_side(E)} end, Edits
        )
    ),
    Results = [{lists:last(Method), put_back_method(Method, UndoneAt)} || Method <- Methods],
    case Set of
        [] ->
            {error, ?REVERT:revert_state_error(<<"There is nothing to put back">>)};
        [_ | _] ->
            NotMethods = [{E, <<"only edits of methods can be put back">>} || E <- Others],
            {ok, #{
                put_back => length([ok || {_, ok} <- Results]),
                left => left(NotMethods ++ [{E, Reason} || {E, {left, Reason}} <- Results])
            }}
    end.

%% The number that the next edit after the undo of `Edit` got, or `undefined` when the edit was
%% not undone. An undone edit is cancelled, or the undo made the text from before again as an edit
%% that followed it. A flush can cancel the undone one later, which is not when it was undone.
-spec undone_at(entry()) -> non_neg_integer() | undefined.
undone_at(Edit) ->
    Cancelled = ?LOG:entry_cancelled_at(Edit),
    case is_method_edit(Edit) andalso next_edit(Edit) of
        false ->
            Cancelled;
        undefined ->
            Cancelled;
        Next ->
            case ?REVERT:is_undo(Next) of
                %% A number is less than an atom.
                true -> min(?LOG:entry_seq(Next) + 1, Cancelled);
                false -> Cancelled
            end
    end.

%% The edit of the same method that followed `Edit` and stands, or was retired together with it:
%% loading the file retires all up to the one that is in the file.
-spec next_edit(entry()) -> entry() | undefined.
next_edit(Edit) ->
    {Seq, ClassNameBin} = {?LOG:entry_seq(Edit), ?LOG:entry_class(Edit)},
    {Selector, Side} = {?LOG:entry_selector(Edit), ?LOG:entry_side(Edit)},
    Later = [
        E
     || E <- ?LOG:entries(),
        ?LOG:entry_seq(E) > Seq,
        ?LOG:entry_class(E) =:= ClassNameBin,
        is_method_edit(E),
        is_edit_of(E, Selector, Side),
        not ?LOG:entry_cancelled(E) orelse
            ?LOG:entry_cancelled_at(E) =:= ?LOG:entry_cancelled_at(Edit)
    ],
    case by_seq(Later) of
        [Next | _] -> Next;
        [] -> undefined
    end.

%% `Edits` are those of one method, oldest first. `UndoneAt` has all that is to be put back, with
%% its `undone_at/1`.
-spec put_back_method([entry(), ...], #{entry() => non_neg_integer()}) -> ok | {left, reason()}.
put_back_method(Edits, UndoneAt) ->
    Last = lists:last(Edits),
    {ClassNameBin, Selector, Side} =
        {?LOG:entry_class(Last), ?LOG:entry_selector(Last), ?LOG:entry_side(Last)},
    Undone = lists:max([maps:get(E, UndoneAt) || E <- Edits]),
    Since = [
        E
     || E <- edits_of(ClassNameBin) -- maps:keys(UndoneAt),
        %% The next edit after the undo has this number.
        ?LOG:changed_code_since(E, Undone - 1) orelse retired_since(E, Last, Undone),
        not was_undone_before(E, Last, Undone),
        not is_part_edit(E) orelse is_edit_of(E, Selector, Side)
    ],
    case Since of
        [_ | _] ->
            {left, edited(<<"it was edited after the undo">>, Last, Since)};
        [] ->
            make_again(to_make_again(Edits), lists:append([with_its_undo(E) || E <- Edits]))
    end.

%% Loading the file retires the edit that is in it, together with `Last` that was undone before.
-spec retired_since(entry(), entry(), non_neg_integer()) -> boolean().
retired_since(Edit, Last, Undone) ->
    Retired = ?LOG:entry_cancelled_at(Edit),
    is_integer(Retired) andalso
        ?LOG:entry_seq(Edit) >= Undone andalso
        ?LOG:entry_cancelled_at(Last) =:= Retired.

%% A later edit than `Last` could only be undone before it, though with nothing edited in between
%% both have the same number.
-spec was_undone_before(entry(), entry(), non_neg_integer()) -> boolean().
was_undone_before(Edit, Last, Undone) ->
    ?LOG:entry_seq(Edit) > ?LOG:entry_seq(Last) andalso ?LOG:entry_cancelled_at(Edit) =:= Undone.

%% The last edit, and before it the one that it hid when it is a try: a save writes that one,
%% and no try.
-spec to_make_again([entry(), ...]) -> [entry(), ...].
to_make_again(Edits) ->
    {Tries, Others} = lists:splitwith(
        fun(E) -> ?LOG:entry_intent(E) =:= ephemeral end, lists:reverse(Edits)
    ),
    lists:sublist(Others, 1) ++ lists:sublist(Tries, 1).

%% The numbers of an edit that still stands in the log and of the edit that undid it. Together
%% they changed nothing.
-spec with_its_undo(entry()) -> [non_neg_integer()].
with_its_undo(Edit) ->
    case ?LOG:entry_cancelled(Edit) orelse next_edit(Edit) of
        true ->
            [];
        Undo ->
            case ?LOG:entry_flushed(Edit) orelse ?LOG:entry_flushed(Undo) of
                true -> [];
                false -> [?LOG:entry_seq(Edit), ?LOG:entry_seq(Undo)]
            end
    end.

%% All are read before the first is installed, so that what can't be read changes nothing. The
%% `Settled` are retired before that: an undo that stood behind the edit would count as an edit
%% that somebody made since, and the edit couldn't be undone with others any more.
-spec make_again([entry(), ...], [non_neg_integer()]) -> ok | {left, reason()}.
make_again(Edits, Settled) ->
    maybe
        {ok, Installs} ?= guarded(fun() -> [{Edit, install_of(Edit)} || Edit <- Edits] end),
        ok ?= ?LOG:retire_entries(Settled),
        install_again(Installs, <<>>)
    else
        {error, #beamtalk_error{} = Error} ->
            {left, message(Error)};
        {error, Reason} ->
            ?LOG_ERROR(
                "What was undone can't be put back: the ChangeLog isn't written",
                #{reason => Reason, domain => [beamtalk, runtime]}
            ),
            {left, <<"the list of changes could not be written">>}
    end.

%% `Done` stands before the reason of what comes after the first.
-spec install_again([{entry(), fun(() -> ok)}], binary()) -> ok | {left, reason()}.
install_again([], _Done) ->
    ok;
install_again([{Edit, Install} | Installs], Done) ->
    %% Marked as the edit was, so that it waits for the same yes and counts for the same
    %% question.
    Mark = ?LOG:entry_save_mark(Edit),
    case guarded(fun() -> beamtalk_refactor_support:with_save_mark(Mark, Install) end) of
        {ok, ok} -> install_again(Installs, <<"the edit is back, but not the try after it: ">>);
        {error, Error} -> {left, <<Done/binary, (message(Error))/binary>>}
    end.

-spec guarded(fun(() -> T)) -> {ok, T} | {error, #beamtalk_error{}}.
guarded(Fun) ->
    try
        {ok, Fun()}
    catch
        error:#{error := #beamtalk_error{} = Error} -> {error, Error}
    end.

%% What makes the edit again. Both this and the function raise a structured error.
-spec install_of(entry()) -> fun(() -> ok).
install_of(Edit) ->
    {ClassNameBin, Selector, Side} =
        {?LOG:entry_class(Edit), ?LOG:entry_selector(Edit), ?LOG:entry_side(Edit)},
    {Author, AuthorKind} = {?LOG:entry_author(Edit), ?LOG:entry_author_kind(Edit)},
    Check = fun
        ({ok, _}) -> ok;
        ({error, Reason}) -> fail(Reason, ClassNameBin)
    end,
    case {?LOG:entry_kind(Edit), ?LOG:read_source_body(Edit)} of
        {'remove-method', _} ->
            fun() ->
                Check(
                    beamtalk_repl_loader_methods:remove_method(
                        ClassNameBin, Selector, Side, {Author, AuthorKind}
                    )
                )
            end;
        {_, {ok, Body}} ->
            Method = ?REVERT:bare_method(ClassNameBin, binary_to_atom(Selector, utf8), Body),
            Intent = ?LOG:entry_intent(Edit),
            fun() ->
                Check(
                    beamtalk_repl_eval:compile_method(
                        ClassNameBin, Selector, {whole, Method}, Intent, Author, AuthorKind, Side
                    )
                )
            end;
        {_, {error, Reason}} ->
            fail(Reason, ClassNameBin)
    end.

-spec fail(term(), binary()) -> no_return().
fail(Reason, ClassNameBin) ->
    beamtalk_error:raise(?REVERT:ensure_revert_error(Reason, ClassNameBin, undefined)).

-doc """
Undo `Edits`, all of one method of the class, for `beamtalk_workspace_revert`, which runs
this in its own edit. What was there before them comes back, with its pending entry.
""".
-spec undo_edits(binary(), [entry(), ...]) -> ok | {error, #beamtalk_error{}}.
undo_edits(ClassNameBin, [Edit | _] = Edits) ->
    case undo_unit(by_seq(Edits)) of
        {_Undone, []} ->
            ok;
        {_Undone, [{_, Reason} | _]} ->
            {error,
                ?REVERT:revert_state_error(
                    iolist_to_binary([
                        <<"revert: cannot undo the change of ">>,
                        ClassNameBin,
                        <<">>">>,
                        ?LOG:entry_selector(Edit),
                        <<": ">>,
                        reason_text(Reason)
                    ])
                )}
    end.

-doc """
Bring the class that `Removal` removed back with `Source`, its source at the removal,
for `beamtalk_workspace_revert`, which runs this in its own edit. The edits that were
pending then stay pending. Raises when the file was edited since.
""".
-spec undo_removal(binary(), binary(), entry()) -> ok.
undo_removal(ClassNameBin, Source, Removal) ->
    {ok, ok} = reinstall(ClassNameBin, Source, ?LOG:entry_source_file(Removal), Removal),
    ok.

-spec revert_in_edit([non_neg_integer()], beamtalk_refactor_support:author()) ->
    {ok, result()} | {error, #beamtalk_error{}}.
revert_in_edit(Seqs, Author) ->
    Set = [E || E <- entries_with(Seqs), not ?LOG:entry_cancelled(E)],
    case [E || E <- Set, ?LOG:entry_flushed(E)] of
        [] when Set =:= [] ->
            {error, ?REVERT:revert_state_error(<<"revertAll: nothing to undo">>)};
        [] ->
            {Undone, Left} = undo_units(units(Set)),
            %% Once all is undone: a rename of the set can be undone after the removal.
            [
                ok = beamtalk_repl_loader_renamed:after_undone_removal(?LOG:entry_class(E), Author)
             || E <- Undone, ?LOG:entry_kind(E) =:= 'remove-class'
            ],
            {ok, #{
                reverted => length(Undone),
                undone => [?LOG:entry_seq(E) || E <- by_seq(Undone)],
                left => left(Left)
            }};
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

%% What is undone together: one rename, or the edits of one class between two renames
%% that touched it. Newest first, so that a rename is undone after the edits made
%% since it and before the earlier ones. What was done to the class as a whole gives
%% a unit its place: a class that got a new superclass goes back before that
%% superclass is removed.
-spec units([entry()]) -> [[entry()]].
units(Set) ->
    {Files, OfClasses} = lists:partition(fun(E) -> ?LOG:entry_kind(E) =:= file end, Set),
    {Renames, Edits} = lists:partition(fun is_rename/1, OfClasses),
    PerClass = maps:groups_from_list(fun ?LOG:entry_class/1, Edits),
    Units =
        [by_seq(Es) || _ := Es <- maps:groups_from_list(fun ?LOG:entry_source_file/1, Files)] ++
            [[R] || R <- Renames] ++
            [
                Unit
             || ClassNameBin := Es <- PerClass,
                Unit <- split_at(renames_of(ClassNameBin, Renames), by_seq(Es))
            ],
    lists:sort(fun(A, B) -> place(A) >= place(B) end, Units).

-spec place([entry()]) -> non_neg_integer().
place([First | _] = Unit) ->
    case lists:dropwhile(fun is_method_edit/1, Unit) of
        [] -> ?LOG:entry_seq(First);
        [Whole | _] -> ?LOG:entry_seq(Whole)
    end.

%% The `Renames` that touched a class, its own or one that rewrote it.
-spec renames_of(binary(), [entry()]) -> [entry()].
renames_of(ClassNameBin, Renames) ->
    Seqs = [?LOG:entry_seq(E) || E <- edits_of(ClassNameBin)],
    [R || R <- Renames, lists:member(?LOG:entry_seq(R), Seqs)].

%% `Edits`, oldest first, in the pieces that `Renames` cut them into.
-spec split_at([entry()], [entry()]) -> [[entry()]].
split_at(Renames, Edits) ->
    Piece = fun(E) ->
        length([R || R <- Renames, ?LOG:entry_seq(R) < ?LOG:entry_seq(E)])
    end,
    maps:values(maps:groups_from_list(Piece, Edits)).

-spec undo_units([[entry()]]) -> outcome().
undo_units(Units) ->
    Step = fun(Unit, Undone) ->
        case undo_unit(Unit) of
            {[], Left} -> {refused, Left};
            {UnitUndone, Left} -> {done, UnitUndone ++ Undone, Left}
        end
    end,
    in_rounds(Step, Units, []).

%% Take `Step` with each of `Items`, and again with what it left of them, for as long as
%% a round gets something done: what is undone can make room for what was left before it,
%% such as a superclass once its subclass has the old one back. Answers what is left.
-spec in_rounds(
    fun(
        ([entry()], State) ->
            {done, State, [{entry(), reason()}]} | {refused, [{entry(), reason()}]}
    ),
    [[entry()]],
    State
) -> {State, [{entry(), reason()}]}.
in_rounds(Step, Items, State) ->
    {NewState, Lefts, AnyDone} = lists:foldl(
        fun(Item, {Acc, AccLefts, AccDone}) ->
            case Step(Item, Acc) of
                {done, Next, Left} -> {Next, [Left | AccLefts], true};
                {refused, Left} -> {Acc, [Left | AccLefts], AccDone}
            end
        end,
        {State, [], false},
        Items
    ),
    case [Left || [_ | _] = Left <- lists:reverse(Lefts)] of
        [_ | _] = Again when AnyDone ->
            in_rounds(Step, [by_seq([E || {E, _Reason} <- Left]) || Left <- Again], NewState);
        Rest ->
            {NewState, lists:append(Rest)}
    end.

%% A unit that cannot be undone leaves the others to go on.
-spec undo_unit([entry()]) -> outcome().
undo_unit([First | _] = Unit) ->
    Now = entries_with([?LOG:entry_seq(E) || E <- Unit]),
    try
        case {lists:any(fun ?LOG:entry_flushed/1, Now), ?LOG:entry_kind(First)} of
            {true, _} ->
                leave(Unit, <<"it was saved meanwhile">>);
            {false, file} ->
                undo_file(Unit);
            {false, Kind} when Kind =:= 'rename-class'; Kind =:= 'rename-method' ->
                undo_rename(First);
            {false, _} ->
                undo_class(?LOG:entry_class(First), Unit)
        end
    catch
        error:#{error := #beamtalk_error{} = Error} -> leave(Unit, message(Error))
    end.

%% The changes that the set made to one file. Nothing of them is live, so without their entries
%% they are gone. A later change has the whole text, with those of the set in it.
-spec undo_file([entry(), ...]) -> outcome().
undo_file([First | _] = Unit) ->
    Later = [
        E
     || E <- beamtalk_workspace_text_files:pending(?LOG:entry_source_file(First)),
        ?LOG:entry_seq(E) > ?LOG:entry_seq(First),
        not lists:member(E, Unit)
    ],
    case Later of
        [] ->
            case ?LOG:retire_entries([?LOG:entry_seq(E) || E <- Unit]) of
                ok -> {Unit, []};
                {error, _} -> leave(Unit, <<"the list of changes could not be written">>)
            end;
        [_ | _] ->
            leave(Unit, edited(<<"the file was changed after it">>, First, Later))
    end.

-spec undo_rename(entry()) -> outcome().
undo_rename(Rename) ->
    ClassNameBin = ?LOG:entry_class(Rename),
    case {?REVERT:check_name_not_taken(Rename, []), later_than(Rename, ClassNameBin, [Rename])} of
        {{error, Error}, _} ->
            leave([Rename], message(Error));
        {ok, []} ->
            _ = ?REVERT:revert_rename_entry(ClassNameBin, Rename),
            {[Rename], []};
        {ok, [_ | _] = Later} ->
            leave([Rename], edited(<<"the class was edited after it">>, Rename, Later))
    end.

%% The first creation, removal or replacement of the class by the set decides: undoing
%% it undoes what the set did to the class afterwards.
-spec undo_class(binary(), [entry()]) -> outcome().
undo_class(ClassNameBin, Unit) ->
    case lists:dropwhile(fun is_part_edit/1, Unit) of
        [] ->
            undo_parts(ClassNameBin, Unit, ?REVERT:live_source(ClassNameBin), ?SAME_HOME, []);
        [Whole | _] = Covered ->
            case later_than(Whole, ClassNameBin, Unit) of
                [] ->
                    Before = Unit -- Covered,
                    undo_whole(?LOG:entry_kind(Whole), ClassNameBin, Before, Covered);
                [_ | _] = Later ->
                    leave(Unit, edited(<<"the class was edited after it">>, Whole, Later))
            end
    end.

%% Undo the set's whole-class entry, the first of `Covered`, and the `Before`
%% entries made ahead of it.
-spec undo_whole(atom(), binary(), [entry()], [entry()]) -> outcome().
undo_whole('class-def', ClassNameBin, Before, Covered) ->
    maybe
        {ok, Source, {_Module, File} = Home} ?=
            ?REVERT:undo_source(?REVERT:replacement_to_undo_from(replacements(Covered))),
        {Target, _, _} = take_back(ClassNameBin, Before, Source, Covered),
        ok ?= ?REVERT:check_not_loaded_since(ClassNameBin, Target, File),
        undo_parts(ClassNameBin, Before, Source, Home, Covered)
    else
        {error, Error} -> leave(Before ++ Covered, message(Error))
    end;
undo_whole('new-class', ClassNameBin, [], [New | _] = Covered) ->
    %% A class is created only while none has its name, so what is still pending from before
    %% is of another class, which was removed. That stays as it is.
    case ?REVERT:check_name_not_taken(New, Covered) of
        ok ->
            _ = ?REVERT:remove_reverted_class(ClassNameBin),
            {Covered, []};
        {error, Error} ->
            leave(Covered, message(Error))
    end;
undo_whole('remove-class', ClassNameBin, Before, [Removal]) ->
    case ?LOG:find_revert_target(ClassNameBin, 'remove-class') of
        {reinstall_class, Source, Removal} ->
            undo_parts(ClassNameBin, Before, Source, ?SAME_HOME, [Removal]);
        _ ->
            leave(Before ++ [Removal], message(?REVERT:no_prior_body_error()))
    end;
undo_whole(_Kind, _ClassNameBin, Before, Covered) ->
    leave(Before ++ Covered, <<"the class was removed and created again; undo those one by one">>).

%% The replacements of the class at the start of `Covered`, up to its removal.
-spec replacements([entry(), ...]) -> [entry(), ...].
replacements([First | Later]) ->
    Same = lists:takewhile(fun(E) -> is_definition(E) orelse is_method_edit(E) end, Later),
    [First | [E || E <- Same, is_definition(E), not is_definition_edit(E)]].

%% Take the edits `Edits` of the class's methods and definition back in `Source`, load
%% the result as the class's source, in the module and file `Home`, and retire them with
%% `Covered`, which `Source` undoes already.
-spec undo_parts(binary(), [entry()], binary(), home(), [entry()]) -> outcome().
undo_parts(ClassNameBin, Edits, Source, Home, Covered) ->
    CompileHome =
        case removal(Covered) of
            none -> Home;
            {ok, Removed} -> {undefined, removed_file(Removed, Home)}
        end,
    Compiles = fun(Text) ->
        beamtalk_repl_loader_methods:check_class_source(ClassNameBin, Text, CompileHome)
    end,
    {Target, UndoneEdits, Left} =
        take_back_compiling(ClassNameBin, Edits, Source, Covered, Compiles),
    case UndoneEdits ++ Covered of
        [] ->
            {[], Left};
        [_ | _] = Undone ->
            Load = fun() ->
                case removal(Covered) of
                    none ->
                        beamtalk_repl_loader_methods:restore_class_source(ClassNameBin, fun() ->
                            {ok, Target, Home, ok}
                        end);
                    {ok, Removal} ->
                        reinstall(ClassNameBin, Target, removed_file(Removal, Home), Removal)
                end
            end,
            Methods = lists:usort([
                {?LOG:entry_selector(E), ?LOG:entry_side(E)}
             || E <- Undone, is_method_edit(E)
            ]),
            Restored = beamtalk_repl_loader_recheck:recheck_restored(ClassNameBin, Methods, Load),
            case Restored of
                {ok, ok} ->
                    ok = retire(ClassNameBin, Undone),
                    {Undone, Left};
                {error, Reason} ->
                    Error = ?REVERT:ensure_revert_error(Reason, ClassNameBin, undefined),
                    {[], [{E, message(Error)} || E <- Undone] ++ Left}
            end
    end.

%% `take_back/4' with a result that compiles, going by `Compiles'. A step on the way to it
%% need not: two methods that use a field the set added go back together with it. When
%% the whole does not compile, the parts go back one by one, as many as can.
-spec take_back_compiling(
    binary(), [entry()], binary(), [entry()], fun((binary()) -> ok | {error, term()})
) -> {binary(), [entry()], [{entry(), reason()}]}.
take_back_compiling(ClassNameBin, Edits, Source, Covered, Compiles) ->
    {Target, Undone, _Left} = All = take_back(ClassNameBin, Edits, Source, Covered),
    case Undone =:= [] orelse Compiles(Target) of
        {error, _} ->
            Step = fun(Part, {Text, PartsUndone}) ->
                case take_back(ClassNameBin, Part, Text, Covered) of
                    {_, [], PartLeft} ->
                        {refused, PartLeft};
                    {Next, Part1, []} ->
                        case Compiles(Next) of
                            ok ->
                                {done, {Next, Part1 ++ PartsUndone}, []};
                            {error, Reason} ->
                                Error = ?REVERT:ensure_revert_error(
                                    Reason, ClassNameBin, undefined
                                ),
                                {_, PartLeft} = leave(Part, message(Error)),
                                {refused, PartLeft}
                        end
                end
            end,
            {{Text, PartsUndone}, Left} =
                in_rounds(Step, maps:values(per_part(Edits)), {Source, []}),
            {Text, PartsUndone, Left};
        _ ->
            All
    end.

%% `Source` without the edits `Edits` of single parts, those taken back, and those that
%% could not be, with the reason. The class's definition is one part, without a selector.
-spec take_back(binary(), [entry()], binary(), [entry()]) ->
    {binary(), [entry()], [{entry(), reason()}]}.
take_back(ClassNameBin, Edits, Source, Covered) ->
    maps:fold(
        fun(_Part, Group, {Acc, AccUndone, AccLeft}) ->
            Es = by_seq(Group),
            case undo_part(ClassNameBin, Es, Acc, Covered) of
                {ok, Next} -> {Next, Es ++ AccUndone, AccLeft};
                {left, Reason} -> {Acc, AccUndone, [{E, Reason} || E <- Es] ++ AccLeft}
            end
        end,
        {Source, [], []},
        per_part(Edits)
    ).

-spec per_part([entry()]) -> #{{binary() | undefined, atom()} => [entry()]}.
per_part(Edits) ->
    maps:groups_from_list(fun(E) -> {?LOG:entry_selector(E), ?LOG:entry_side(E)} end, Edits).

%% The entry that removed the class, if the set's last change of the whole class did.
-spec removal([entry()]) -> {ok, entry()} | none.
removal(Covered) ->
    case lists:dropwhile(fun is_part_edit/1, lists:reverse(Covered)) of
        [Last | _] ->
            case ?LOG:entry_kind(Last) of
                'remove-class' -> {ok, Last};
                _ -> none
            end;
        [] ->
            none
    end.

%% Bring a removed class back with `Source`. Unsaved edits from before the removal
%% are not in its file, so they are no sign that someone else changed it. Taking an
%% edit back moves blank lines, so where the code is the same the file's text counts.
-spec reinstall(binary(), binary(), binary() | undefined, entry()) -> {ok, ok}.
reinstall(ClassNameBin, Source, File, Removal) ->
    Saved = saved_text(ClassNameBin, File, Removal),
    Text = as_in_file(File, Source),
    _ = ?REVERT:reinstall_reverted_class(ClassNameBin, Text, Saved, File, Removal),
    {ok, ok}.

%% What `File` says unless someone edited it. With the pending edits and renames it is then
%% the source at the removal; without them, that source with the edits taken back, which
%% also covers those that no flush can write.
-spec saved_text(binary(), binary() | undefined, entry()) -> binary().
saved_text(ClassNameBin, File, Removal) ->
    maybe
        {ok, OnDisk} ?= read_file(File),
        true ?=
            is_source_with_edits(ClassNameBin, File) orelse
            same_code(ClassNameBin, OnDisk, saved_source(ClassNameBin, Removal)),
        OnDisk
    else
        _ -> saved_source(ClassNameBin, Removal)
    end.

-spec is_source_with_edits(binary(), binary() | undefined) -> boolean().
is_source_with_edits(_ClassNameBin, undefined) ->
    false;
is_source_with_edits(ClassNameBin, File) ->
    case beamtalk_workspace_renamed_text:pending_text(File) of
        {ok, WithEdits} -> same_code(ClassNameBin, WithEdits, source_at_removal(ClassNameBin));
        _ -> false
    end.

%% Whether two texts say the same, but for blank lines and for where the methods of the class
%% stand: one that came back stands at the end, and one that was edited may have left the line
%% it shared with another. Within a method, and in the rest of the file, the order counts.
-spec same_code(binary(), binary(), binary()) -> boolean().
same_code(ClassNameBin, A, B) ->
    code_parts(ClassNameBin, A) =:= code_parts(ClassNameBin, B).

%% The lines outside the class's methods, and the methods sorted by name.
-spec code_parts(binary(), binary()) -> {[binary()], [{atom(), binary(), [binary()]}]}.
code_parts(ClassNameBin, Text) ->
    maybe
        {ok, Categories} ?= beamtalk_compiler:categorize_methods(Text, ClassNameBin),
        Methods = [
            {Side, Selector,
                beamtalk_compiler:resolve_method_span(Text, ClassNameBin, Selector, Side)}
         || #{methods := InCategory} <- Categories,
            #{selector := Selector, side := Side} <- InCategory
        ],
        true ?= lists:all(fun({_, _, Found}) -> element(1, Found) =:= ok end, Methods),
        Spans = lists:usort([
            {Start, End}
         || {_, _, {ok, #{start := Start, 'end' := End}, _}} <- Methods
        ]),
        Rest = lists:foldr(
            fun(Span, Left) -> beamtalk_workspace_span:splice(Left, Span, <<"\n">>) end, Text, Spans
        ),
        {
            code_lines(Rest),
            lists:sort([
                {Side, Selector, method_lines(Method)}
             || {Side, Selector, {ok, _, Method}} <- Methods
            ])
        }
    else
        _ -> {code_lines(Text), []}
    end.

%% Without the period that separates a method from the next one on its line.
-spec method_lines(binary()) -> [binary()].
method_lines(Method) ->
    code_lines(string:trim(string:trim(Method), trailing, ".")).

%% The file of a removed class. One that the set had replaced before had none by then,
%% and gets back the file of its `Home` from before that.
-spec removed_file(entry(), home()) -> binary() | undefined.
removed_file(Removal, {_Module, HomeFile}) ->
    case ?LOG:entry_source_file(Removal) of
        undefined -> HomeFile;
        File -> File
    end.

%% The text of `File` when it differs from `Source` in blank lines only, else `Source`.
-spec as_in_file(binary() | undefined, binary()) -> binary().
as_in_file(File, Source) ->
    case read_file(File) of
        {ok, Text} ->
            case code_lines(Text) =:= code_lines(Source) of
                true -> Text;
                false -> Source
            end;
        {error, _} ->
            Source
    end.

-spec read_file(binary() | undefined) -> {ok, binary()} | {error, term()}.
read_file(undefined) -> {error, no_file};
read_file(Path) -> file:read_file(beamtalk_native_text:to_native(Path)).

-spec code_lines(binary()) -> [binary()].
code_lines(Text) ->
    [Line || Line <- binary:split(Text, <<"\n">>, [global]), string:trim(Line) =/= <<>>].

%% What the file of a removed class says, unless someone edited the file: the source
%% at the removal without the edits that were not saved by then.
-spec saved_source(binary(), entry()) -> binary().
saved_source(ClassNameBin, Removal) ->
    Pending = pending_before(ClassNameBin, ?LOG:entry_seq(Removal)),
    Unsaved = by_seq(?LOG:since_loaded(Pending, ?LOG:had_file(Removal))),
    {Edits, Later} = lists:splitwith(fun is_part_edit/1, Unsaved),
    Source =
        case [?LOG:entry_kind(E) || E <- Later] of
            ['class-def' | _] -> source_before(hd(Later));
            _ -> source_at_removal(ClassNameBin)
        end,
    {Saved, _Undone, _Left} = take_back(ClassNameBin, Edits, Source, [Removal | Later]),
    Saved.

-spec source_before(entry()) -> binary().
source_before(Definition) ->
    case ?REVERT:undo_source(Definition) of
        {ok, Source, _Home} -> Source;
        {error, Error} -> beamtalk_error:raise(Error)
    end.

-spec source_at_removal(binary()) -> binary().
source_at_removal(ClassNameBin) ->
    case ?LOG:find_revert_target(ClassNameBin, 'remove-class') of
        {reinstall_class, Source, _Removal} -> Source;
        _ -> beamtalk_error:raise(?REVERT:no_prior_body_error())
    end.

%% `Source` with one method, or the definition, as it was before the set's first edit of
%% it.
-spec undo_part(binary(), [entry()], binary(), [entry()]) -> {ok, binary()} | {left, reason()}.
undo_part(ClassNameBin, [First | _] = Edits, Source, Covered) ->
    Selector = ?LOG:entry_selector(First),
    Side = ?LOG:entry_side(First),
    Later = [
        E
     || E <- later_than(First, ClassNameBin, Edits ++ Covered),
        not is_part_edit(E) orelse is_edit_of(E, Selector, Side)
    ],
    Result =
        case {Later, ?REVERT:check_name_not_taken(First, Edits ++ Covered)} of
            {[_ | _], _} ->
                %% A save writes no try, but still writes the edit under it.
                IsTry = fun(E) -> ?LOG:entry_intent(E) =:= ephemeral end,
                Newest = lists:last(by_seq(Edits ++ Later)),
                case lists:all(IsTry, Later) andalso lists:member(Newest, Later) of
                    true -> {left, <<"a later try of it runs in its place; undo that first">>};
                    false -> {left, edited(<<"it was edited after that">>, First, Later)}
                end;
            {[], {error, _} = Taken} ->
                Taken;
            {[], ok} ->
                case is_definition_edit(First) of
                    true -> undo_definition(ClassNameBin, Edits, Source);
                    false -> undo_method(ClassNameBin, First, Source)
                end
        end,
    case Result of
        {error, Reason} ->
            {left, message(?REVERT:ensure_revert_error(Reason, ClassNameBin, undefined))};
        _ ->
            Result
    end.

-spec undo_method(binary(), entry(), binary()) ->
    {ok, binary()} | {left, binary()} | {error, term()}.
undo_method(ClassNameBin, First, Source) ->
    Selector = ?LOG:entry_selector(First),
    Side = ?LOG:entry_side(First),
    case before(ClassNameBin, First) of
        absent ->
            beamtalk_repl_loader_methods:without_method(ClassNameBin, Source, Selector, Side);
        {ok, Body} ->
            case
                beamtalk_repl_loader_methods:with_method(
                    ClassNameBin, Source, Selector, Side, Body
                )
            of
                {ok, _} = Ok -> Ok;
                {error, _Reason, Message} -> {error, {compile_error, Message}}
            end;
        unknown ->
            {left, ?UNKNOWN}
    end.

%% `Source` with the class's header, fields and comment as they were before `Edits`, all
%% of the set's changes to them.
-spec undo_definition(binary(), [entry()], binary()) ->
    {ok, binary()} | {left, binary()} | {error, term()}.
undo_definition(ClassNameBin, [First | _], Source) ->
    maybe
        {ok, Installed} ?= ?LOG:read_source_body(First),
        {ok, Earlier} ?= definitions_of(earlier_definitions(ClassNameBin, First)),
        {ok, Previous} ?=
            case Earlier of
                [] -> ?LOG:read_prev_source_body(First);
                [_ | _] -> {ok, lists:last(Earlier)}
            end,
        beamtalk_repl_loader_redefine:put_back(Source, ClassNameBin, Installed, Previous)
    else
        _ -> {left, ?UNKNOWN}
    end.

%% The unsaved changes of the definition ahead of `First`, which going back keeps. An
%% entry that a flush writes records what the file has; any other records what the class
%% had just before, so nothing ahead of it matters. A rename in between makes the earlier
%% text out of date, and then what is answered has no definition to read.
-spec earlier_definitions(binary(), entry()) -> [entry()].
earlier_definitions(ClassNameBin, First) ->
    Pending = pending_before(ClassNameBin, ?LOG:entry_seq(First)),
    Ahead = by_seq(?LOG:since_loaded(Pending, ?LOG:had_file(First))),
    case ?LOG:entry_flushable(First) of
        true -> lists:dropwhile(fun(E) -> not is_definition_edit(E) end, not_methods(Ahead));
        false -> []
    end.

-spec not_methods([entry()]) -> [entry()].
not_methods(Entries) -> [E || E <- Entries, not is_method_edit(E)].

%% The definitions that `Entries` installed; an error when one of them is something else.
-spec definitions_of([entry()]) -> {ok, [binary()]} | {error, term()}.
definitions_of(Entries) ->
    Texts = [
        case is_definition_edit(E) of
            true -> ?LOG:read_source_body(E);
            false -> {error, not_a_definition}
        end
     || E <- Entries
    ],
    case [Error || {error, _} = Error <- Texts] of
        [] -> {ok, [Text || {ok, Text} <- Texts]};
        [Error | _] -> Error
    end.

%% The method `First` edits, as it was just before.
-spec before(binary(), entry()) -> {ok, binary()} | absent | unknown.
before(ClassNameBin, First) ->
    Method = {ClassNameBin, ?LOG:entry_selector(First), ?LOG:entry_side(First)},
    method_at(Method, ?LOG:entry_seq(First), ?LOG:had_file(First), fun() ->
        case ?LOG:method_before(First) of
            {ok, Body, _} -> {ok, Body};
            {remove, _} -> absent;
            {error, _} -> unknown
        end
    end).

%% A method as it was ahead of entry `Seq`: as the last unsaved edit before that
%% left it, or else as it was saved, which `Saved` answers.
%% `HadFile' is whether the class had a file then: what was done to it before its file was
%% loaded is no part of it (BT-7075).
%% Without the `Thing >>' that a method written outside its class body starts with
%% (BT-6940), because it goes into the class body.
-spec method_at(
    {binary(), binary(), instance | class},
    non_neg_integer(),
    boolean() | unknown,
    fun(() -> {ok, binary()} | absent | unknown)
) -> {ok, binary()} | absent | unknown.
method_at(Method, Seq, HadFile, Saved) ->
    maybe
        {ok, Text} ?= recorded_method_at(Method, Seq, HadFile, Saved),
        {ok, Bare} ?= beamtalk_compiler:reshape_method_source(Text, <<>>, undefined),
        {ok, Bare}
    else
        {error, _Reason, _Message} -> unknown;
        AbsentOrUnknown -> AbsentOrUnknown
    end.

-spec recorded_method_at(
    {binary(), binary(), instance | class},
    non_neg_integer(),
    boolean() | unknown,
    fun(() -> {ok, binary()} | absent | unknown)
) -> {ok, binary()} | absent | unknown.
recorded_method_at({ClassNameBin, Selector, Side}, Seq, HadFile, Saved) ->
    {Others, Earlier} = lists:splitwith(
        fun(E) -> is_part_edit(E) andalso not is_edit_of(E, Selector, Side) end,
        ?LOG:since_loaded(pending_before(ClassNameBin, Seq), HadFile)
    ),
    case Earlier of
        [] ->
            Saved();
        [Last | _] ->
            case {?LOG:entry_kind(Last), ?LOG:read_source_body(Last)} of
                {'remove-method', _} ->
                    absent;
                {Rename, _} when Rename =:= 'rename-class'; Rename =:= 'rename-method' ->
                    Known = [
                        Had
                     || E <- lists:reverse(Others), Had <- [?LOG:had_file(E)], Had =/= unknown
                    ],
                    method_at_rename(
                        {ClassNameBin, Selector, Side}, Last, hd(Known ++ [HadFile]), Saved
                    );
                {Kind, {ok, Body}} when Kind =:= instance; Kind =:= class ->
                    {ok, Body};
                {Kind, {ok, Source}} when Kind =:= 'class-def'; Kind =:= 'new-class' ->
                    method_in(Source, ClassNameBin, Selector, Side);
                _ ->
                    unknown
            end
    end.

%% A method as it was ahead of a rename. The rename changed it if it mentions the
%% old name, which makes its text then unknown; otherwise it is the same.
-spec method_at_rename(
    {binary(), binary(), instance | class},
    entry(),
    boolean() | unknown,
    fun(() -> {ok, binary()} | absent | unknown)
) -> {ok, binary()} | absent | unknown.
method_at_rename({_Class, Selector, _Side} = Method, Rename, HadFile, Saved) ->
    maybe
        %% The renamed method had another selector, so it is not `absent'.
        true ?= ?LOG:entry_selector(Rename) =/= Selector,
        {ok, Old, MethodThen, SavedThen} ?= ahead_of_rename(Method, Rename, Saved),
        {ok, Body} ?= method_at(MethodThen, ?LOG:entry_seq(Rename), HadFile, SavedThen),
        false ?= mentions(Body, Old),
        {ok, Body}
    else
        absent -> absent;
        _ -> unknown
    end.

%% The old name, and the method and where its saved text is under that name.
-spec ahead_of_rename(
    {binary(), binary(), instance | class},
    entry(),
    fun(() -> {ok, binary()} | absent | unknown)
) ->
    {ok, binary(), {binary(), binary(), instance | class}, fun(
        () -> {ok, binary()} | absent | unknown
    )}
    | unknown.
ahead_of_rename({ClassNameBin, Selector, Side} = Method, Rename, Saved) ->
    OldSelector = ?LOG:entry_old_selector(Rename),
    case {?LOG:entry_class(Rename), ?LOG:entry_old_class(Rename)} of
        {ClassNameBin, Old} when is_binary(Old) ->
            SavedAsOld = fun() -> saved_before_rename(Rename, Old, Selector, Side) end,
            {ok, Old, {Old, Selector, Side}, SavedAsOld};
        {_OtherClass, Old} when is_binary(Old) ->
            {ok, Old, Method, Saved};
        {_Class, undefined} when is_binary(OldSelector) ->
            {ok, OldSelector, Method, Saved};
        _ ->
            unknown
    end.

-spec saved_before_rename(entry(), binary(), binary(), instance | class) ->
    {ok, binary()} | absent | unknown.
saved_before_rename(Rename, Old, Selector, Side) ->
    maybe
        %% The first site is where the class is defined.
        [#{source_file := File} | _] ?= ?LOG:entry_sites(Rename),
        {ok, Source} ?= ?LOG:current_source(File),
        method_in(Source, Old, Selector, Side)
    else
        _ -> unknown
    end.

%% Whether a method's text can hold a class name or a selector: every part of the
%% name occurs in it. One that only says it in a comment counts too.
-spec mentions(binary(), binary()) -> boolean().
mentions(Text, Name) ->
    lists:all(
        fun(Part) -> binary:match(Text, Part) =/= nomatch end,
        binary:split(Name, <<":">>, [global, trim_all])
    ).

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

%% The pending entries of a class from before entry `Seq`, newest first.
-spec pending_before(binary(), non_neg_integer()) -> [entry()].
pending_before(ClassNameBin, Seq) ->
    lists:reverse(by_seq([E || E <- pending(ClassNameBin), ?LOG:entry_seq(E) < Seq])).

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
        ?LOG:is_of_class(E, ClassNameBin) orelse ?LOG:rewrote(E, ClassNameBin, Files)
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

%% A change of the header and fields that keeps the methods (BT-6973). A `'class-def'`
%% without a file replaced the whole class.
-spec is_definition_edit(entry()) -> boolean().
is_definition_edit(Entry) ->
    is_definition(Entry) andalso is_binary(?LOG:entry_source_file(Entry)).

-spec is_definition(entry()) -> boolean().
is_definition(Entry) ->
    ?LOG:entry_kind(Entry) =:= 'class-def'.

%% An edit of one part of a class, which leaves the others as they are.
-spec is_part_edit(entry()) -> boolean().
is_part_edit(Entry) ->
    is_method_edit(Entry) orelse is_definition_edit(Entry).

-spec is_edit_of(entry(), binary(), instance | class) -> boolean().
is_edit_of(Entry, Selector, Side) ->
    ?LOG:entry_selector(Entry) =:= Selector andalso ?LOG:entry_side(Entry) =:= Side.

-spec by_seq([entry()]) -> [entry()].
by_seq(Entries) ->
    lists:sort(fun(A, B) -> ?LOG:entry_seq(A) =< ?LOG:entry_seq(B) end, Entries).

-spec leave([entry()], reason()) -> outcome().
leave(Entries, Reason) ->
    {[], [{E, Reason} || E <- Entries]}.

%% `Text`, with whose edit the newest of `Later` is. An earlier edit that was undone after
%% `Entry` counts as a later change too, and who undid it is not recorded.
-spec edited(binary(), entry(), [entry(), ...]) -> reason().
edited(Text, Entry, Later) ->
    Newest = lists:last(by_seq(Later)),
    case ?LOG:entry_seq(Newest) > ?LOG:entry_seq(Entry) of
        true -> {edited, Text, ?LOG:entry_author_kind(Newest)};
        false -> {edited, Text, undefined}
    end.

-spec reason_text(reason()) -> binary().
reason_text({edited, Text, _Kind}) -> Text;
reason_text(Text) -> Text.

-spec edited_by(reason()) -> #{editedBy => human | agent}.
edited_by({edited, _Text, Kind}) when Kind =/= undefined -> #{editedBy => Kind};
edited_by(_Reason) -> #{}.

%% One item for each target that was left alone, oldest first.
-spec left([{entry(), reason()}]) -> [left()].
left(Left) ->
    Sorted = lists:sort(fun({A, _}, {B, _}) -> ?LOG:entry_seq(A) =< ?LOG:entry_seq(B) end, Left),
    lists:uniq([
        maps:merge((edited_by(Reason))#{reason => reason_text(Reason)}, target(E))
     || {E, Reason} <- Sorted
    ]).

-spec target(entry()) -> #{className := atom(), selector := atom(), file => binary()}.
target(E) ->
    case ?LOG:entry_kind(E) of
        file ->
            #{className => nil, selector => nil, file => ?LOG:entry_name(E)};
        _ ->
            #{
                className => binary_to_atom(?LOG:entry_class(E), utf8),
                selector => selector_symbol(?LOG:entry_selector(E))
            }
    end.

-spec selector_symbol(binary() | undefined) -> atom().
selector_symbol(undefined) -> nil;
selector_symbol(Selector) -> binary_to_atom(Selector, utf8).

%% What went wrong, with the cause that the error carries besides its message: the
%% reason is the only report of it.
-spec message(#beamtalk_error{}) -> binary().
message(#beamtalk_error{message = {beamtalk_string, Message}, details = #{reason := Reason}}) ->
    #beamtalk_error{message = {beamtalk_string, Cause}} =
        beamtalk_repl_errors:ensure_structured_error(Reason),
    <<Message/binary, ": ", Cause/binary>>;
message(#beamtalk_error{message = {beamtalk_string, Message}}) ->
    Message.

-spec saved_error([entry()]) -> #beamtalk_error{}.
saved_error(Saved) ->
    Names = lists:uniq([?LOG:entry_name(E) || E <- by_seq(Saved)]),
    ?REVERT:revert_state_error(
        iolist_to_binary([
            <<"revertAll: nothing was undone, because some of it is saved already: ">>,
            lists:join(<<", ">>, Names),
            <<". Undo what is saved with Git, and the others one by one">>
        ])
    ).

-spec not_entries_error() -> #beamtalk_error{}.
not_entries_error() ->
    ?REVERT:revert_type_error(
        <<
            "revertAll: expects a list of ChangeEntry, such as "
            "`Workspace changes select: [:e | e isAgent]`"
        >>
    ).
