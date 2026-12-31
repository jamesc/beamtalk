%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_rename).

%%% **DDD Context:** Workspace Context

-moduledoc """
Rename-class / move-class and rename-method preparation for flush (ADR 0114):
the Phase A file-collision checks, new-path derivation (`resolve_new_path/1`),
and the staging of renamed/moved files and multi-site rewrites. Moved verbatim
out of `beamtalk_workspace_flush` (BT-4907); the orchestrator calls the
`check_*` and `phase_a_*` entry points, this module calls the splice/site-unit
engine in `beamtalk_workspace_flush_sites`.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_workspace_flush.hrl").

-export([
    check_rename_target_safe/3,
    check_renames/3,
    entry_files/1,
    is_rename/1,
    phase_a_renames/2,
    rename_expected_files_map/1,
    resolve_new_path/1,
    split_edits_after_renames/3,
    split_waiting_renames/2,
    written_files/2,
    moved_files/2
]).

%%% ----------------------------------------------------------------------------
%%% Class rename (Tier 2) — multi-file staged move (ADR 0114)
%%% ----------------------------------------------------------------------------

-doc """
Whether the renames of a flush can be written, before anything is staged:
`Renames` are those of this flush, `Ordinary` its edits that no pending rename holds
back (`split_edits_after_renames/2`), and `LeftOut` the pending entries that a filter
left out.

Renames and the edits made after them are written together, in the order they were
made. These stop the whole flush:

  - An edit or method rename made *before* a rename, or one that the rename does not
    concern, in a file the rename writes. It has to be flushed first, also when a
    filter left it out: its recorded place in the file would be gone.
  - An edit made after a class rename, in the file the rename moves, that a filter left
    out: it would point at a file that is gone (BT-6963). A later rename may stay behind:
    it gets the new path (`moved_files/2`).
  - Two class renames that touch the same file, or one while an earlier one that touches the
    same file is left out: that one would not find the file. The first made goes first.
""".
-spec check_renames([term()], [term()], [term()]) -> ok | {conflict, [map()]}.
check_renames([], _Ordinary, _LeftOut) ->
    ok;
check_renames(Renames, Ordinary, LeftOut) ->
    {LeftRenames, LeftEdits} = lists:partition(fun is_rename/1, LeftOut),
    Classes = [R || R <- Renames, is_class_rename(R)],
    Pending = Renames ++ LeftRenames,
    WayOut = fun(Kind, Entries) ->
        case {Kind, holders([E || E <- Entries, is_rename(E)], Pending)} of
            {flush_first, [Holder | _]} -> holder_first(Holder);
            _ -> way_out(Kind, Entries, Renames, waiting(LeftEdits, Pending))
        end
    end,
    Conflicts =
        lists:append([
            first_conflicts(
                R,
                [
                    E
                 || E <- Ordinary ++ LeftEdits,
                    not lists:member(R, beamtalk_workspace_renamed_text:renames_before(E, Pending))
                ],
                [
                    E
                 || E <- LeftEdits,
                    lists:member(R, beamtalk_workspace_renamed_text:renames_before(E, Pending))
                ],
                WayOut
            )
         || R <- Renames
        ]) ++
            lists:append([
                first_conflicts(
                    R,
                    [M || M <- Pending, not is_class_rename(M), seq(M) < seq(R)],
                    [],
                    WayOut
                )
             || R <- Classes
            ]) ++
            rename_entry_rename_collisions(Classes) ++
            left_out_classes(Classes, [R || R <- LeftRenames, is_class_rename(R)]),
    case Conflicts of
        [] -> ok;
        _ -> {conflict, Conflicts}
    end.

-type way_out() :: fun((flush_first | flush_together, [term()]) -> binary()).

-spec seq(term()) -> non_neg_integer().
seq(Entry) ->
    beamtalk_workspace_changelog:entry_seq(Entry).

-doc "Whether `Entry` renames a class or a method.".
-spec is_rename(term()) -> boolean().
is_rename(Entry) ->
    beamtalk_workspace_kinds:rename(beamtalk_workspace_changelog:entry_kind(Entry)) =/= none.

-spec is_class_rename(term()) -> boolean().
is_class_rename(Entry) ->
    beamtalk_workspace_kinds:rename(beamtalk_workspace_changelog:entry_kind(Entry)) =:= class.

%% The conflict of `Rename` with the entries of `First` that have to be flushed before
%% it, and the one with those of `Later` that cannot stay behind.
-spec first_conflicts(term(), [term()], [term()], way_out()) -> [map()].
first_conflicts(Rename, First, Later, WayOut) ->
    Files = rename_entry_all_files(Rename),
    Moved = [F || F <- Files, beamtalk_workspace_renamed_text:moves(F, Rename)],
    [
        conflict_with(File, Kind, Rename, Entries, WayOut)
     || {Kind, Among, Candidates} <- [{flush_first, Files, First}, {flush_together, Moved, Later}],
        {File, Entries} <- [first_shared(Among, Candidates)],
        Entries =/= []
    ].

%% The first of `Files` that some of `Entries` are in, and all entries in any of them.
-spec first_shared([binary()], [term()]) -> {binary() | undefined, [term()]}.
first_shared(Files, Entries) ->
    Shared = [{F, E} || F <- Files, E <- Entries, lists:member(F, entry_files(E))],
    case Shared of
        [] -> {undefined, []};
        [{File, _} | _] -> {File, lists:uniq([E || {_, E} <- Shared])}
    end.

-doc """
The files that `Entry` still has to change on disk: the one it was recorded for, or for
a rename every file with something it rewrote.
""".
-spec entry_files(term()) -> [binary()].
entry_files(Entry) ->
    case is_rename(Entry) of
        true -> rename_entry_all_files(Entry);
        false -> [F || F <- [beamtalk_workspace_changelog:entry_source_file(Entry)], is_binary(F)]
    end.

-spec conflict_with(binary(), flush_first | flush_together, term(), [term()], way_out()) -> map().
conflict_with(File, Kind, Rename, Entries, WayOut) ->
    Reason =
        case Kind of
            flush_together ->
                <<"rename_without_later_edits">>;
            flush_first ->
                case is_class_rename(Rename) andalso not lists:any(fun is_rename/1, Entries) of
                    true -> <<"mixed_rename_and_ordinary_edit">>;
                    false -> <<"mixed_rename_method_and_pending_edit">>
                end
        end,
    beamtalk_workspace_flush_support:conflict_map(
        File,
        Reason,
        [Rename | Entries],
        iolist_to_binary([
            <<"Nothing was written. The rename of ">>,
            rename_names(Rename),
            <<" changes a file that has other pending work: ">>,
            lists:join(<<", ">>, lists:uniq([entry_name(E) || E <- Entries])),
            <<". ">>,
            WayOut(Kind, Entries)
        ])
    ).

%% The edits of `Edits` that were made after pending renames, with these renames. `Workspace flush`
%% does not write them.
-spec waiting([term()], [term()]) -> [{term(), [term()]}].
waiting(Edits, Pending) ->
    [
        {E, Renames}
     || E <- Edits,
        [_ | _] = Renames <- [beamtalk_workspace_renamed_text:renames_before(E, Pending)]
    ].

%% The class renames that these method renames wait for, when they are not flushed together: the
%% first made first.
-spec holders([term()], [term()]) -> [term()].
holders(MethodRenames, Pending) ->
    lists:sort(
        fun(A, B) -> seq(A) =< seq(B) end,
        lists:usort([
            C
         || M <- MethodRenames,
            C <- Pending,
            is_class_rename(C),
            seq(C) < seq(M),
            rename_entry_all_files(C) -- rename_entry_all_files(M) =/= rename_entry_all_files(C)
        ])
    ).

%% A method rename that has to go first waits for the class rename `Holder`, which can be written
%% alone.
-spec holder_first(term()) -> binary().
holder_first(Holder) ->
    iolist_to_binary([
        "That was made after the rename of ",
        rename_names(Holder),
        ", so write that one first: ",
        flush_command(Holder)
    ]).

%% The command that writes the class rename `Rename` alone.
-spec flush_command(term()) -> iodata().
flush_command(Rename) ->
    [
        "`Workspace flush: #",
        beamtalk_workspace_changelog:current_class(Rename),
        " confirmDestructive: true`"
    ].

%% What to do about a conflict with `Entries`, in a flush of `Renames`. `Waiting` are the edits left
%% out that wait for a rename. Every way out writes something or avoids the conflict, so that
%% following them ends.
-spec way_out(flush_first | flush_together, [term()], [term()], [{term(), [term()]}]) -> binary().
way_out(flush_together, _Entries, _Renames, _Waiting) ->
    <<
        "That was made after the rename, so write both with "
        "`Workspace flushIncludingDestructive`"
    >>;
way_out(flush_first, Entries, Renames, Waiting) ->
    Kinds = [beamtalk_workspace_changelog:entry_kind(E) || E <- Entries],
    AllWait = Entries -- [E || {E, _} <- Waiting] =:= [],
    case {lists:member('remove-class', Kinds), lists:member('rename-method', Kinds), AllWait} of
        {false, false, true} ->
            Together = kinds_together(Entries, Renames, Waiting),
            iolist_to_binary([
                "That was made after another rename that is not written yet, so write it with the "
                "renames: `Workspace changes flushKinds: #(",
                lists:join(", ", [["#'", atom_to_binary(K), "'"] || K <- Together]),
                ") confirmDestructive: true`"
            ]);
        {true, _, _} ->
            <<"Undo the removal of the class, flush the rename, then remove the class again">>;
        {false, true, _} ->
            <<
                "Flush that first, a method rename with "
                "`Workspace flush: #'rename-method' confirmDestructive: true`, then this rename"
            >>;
        {false, false, false} ->
            <<"Flush that first with `Workspace flush`, then the rename">>
    end.

%% The kinds of a flush that writes the edits `Entries` with the renames they wait for and with
%% `Renames`. The other edits that wait for no more than these belong to it, or the next flush could
%% name one of them. Not one that waits for another kind of rename too: that can need these first.
-spec kinds_together([term()], [term()], [{term(), [term()]}]) -> [atom()].
kinds_together(Entries, Renames, Waiting) ->
    Kinds = fun(Es) -> lists:usort([beamtalk_workspace_changelog:entry_kind(E) || E <- Es]) end,
    Written = Kinds(
        Renames ++ lists:append([After || {E, After} <- Waiting, lists:member(E, Entries)])
    ),
    Edits = [E || {E, After} <- Waiting, Kinds(After) -- Written =:= []],
    lists:usort(Written ++ Kinds(Edits)).

-spec entry_name(term()) -> iodata().
entry_name(Entry) ->
    Class = beamtalk_workspace_changelog:entry_class(Entry),
    case {is_rename(Entry), beamtalk_workspace_changelog:entry_selector(Entry)} of
        {true, _} -> [<<"the rename of ">>, rename_names(Entry)];
        {false, undefined} -> Class;
        {false, Selector} -> [Class, <<">>">>, Selector]
    end.

-spec rename_names(term()) -> iodata().
rename_names(Rename) ->
    {Old, New} =
        case is_class_rename(Rename) of
            true ->
                {
                    beamtalk_workspace_changelog:entry_old_class(Rename),
                    beamtalk_workspace_changelog:entry_class(Rename)
                };
            false ->
                {
                    beamtalk_workspace_changelog:entry_old_selector(Rename),
                    beamtalk_workspace_changelog:entry_selector(Rename)
                }
        end,
    [display_name(Old), <<" to ">>, display_name(New)].

-spec display_name(binary() | undefined) -> binary().
display_name(undefined) -> <<"?">>;
display_name(Name) when is_binary(Name) -> Name.

%% Class renames that a filter left out and that would not find their file after this flush: the
%% same class renamed twice, or one made before a rename that changes the same file.
-spec left_out_classes([term()], [term()]) -> [map()].
left_out_classes(Classes, LeftOut) ->
    [
        rename_pair_conflict(File, First, Second)
     || R <- Classes,
        L <- LeftOut,
        [First, Second] <- [lists:sort(fun(A, B) -> seq(A) =< seq(B) end, [R, L])],
        {File, [_ | _]} <- [
            case same_class_rename_chain(First, Second) of
                true -> {beamtalk_workspace_changelog:entry_old_path(First), [L]};
                false -> first_shared(rename_entry_all_files(R), [L || L =:= First])
            end
        ]
    ].

-doc """
Two class renames of one flush whose files intersect: one rename's `.tmp` could
silently clobber the other's.

Compares each entry's FULL touched-file set (`rename_entry_all_files/1` —
`old_path` included, not just write-targets) against the other's, on BOTH
sides — a first fix here compared write-targets to write-targets only and
missed the more dangerous shape review round 2 found: entry A's `new_path`
equal to entry B's `old_path`. Since Phase B's `move` commit unlinks
`old_path` only AFTER its own `new_path.tmp` rename succeeds, whichever of
A/B commits second would delete the file the OTHER just wrote there —
silently destroying a renamed class's content while both entries report as
cleanly flushed. Using the full set on both sides catches this (and the
symmetric case, B's `new_path` equal to A's `old_path`) in one check.

Known, accepted limitation: since `old_path` is only ever refreshed
by a recompile (`maybe_reload_renamed_class_source/1`, itself only triggered
by a flush COMMIT), renaming the SAME class twice before ever flushing
(`Foo renameTo: #Bar` then, with no flush in between, `Bar renameTo: #Baz`)
produces two entries that both compute `old_path = foo.bt` — genuinely
sharing a file, so this guard correctly refuses the whole batch as a
collision rather than the two-hop rename it actually is. Safe (clean abort,
no data loss, both entries stay pending); collapsing the chain into an
effective single-hop rename was deliberately rejected as too much
atomicity risk for a UX nicety (a deliberate design decision). What this function DOES
do for that shape is report it accurately: `same_class_rename_chain/2`
recognises when a colliding pair is entirely attributable to one entry's
`old_class` tracing back to the other's `class` (a genuine rename chain,
not two unrelated classes) and `rename_pair_conflict/3` emits a distinct
`same_class_rename_chain_needs_flush` reason/message for it instead of the
generic `mixed_rename_and_rename_edit`, which would otherwise wrongly imply
an unrelated-class collision.

Checked pairwise, each unordered pair exactly once (`Rest` only ever holds
entries *after* `Entry` in list order), one conflict per entry.
""".
-spec rename_entry_rename_collisions([term()]) -> [map()].
rename_entry_rename_collisions([]) ->
    [];
rename_entry_rename_collisions([Entry | Rest]) ->
    Files = sets:from_list(rename_entry_all_files(Entry), [{version, 2}]),
    case rename_entry_rename_collision_with(Entry, Files, Rest) of
        {true, Conflict} -> [Conflict | rename_entry_rename_collisions(Rest)];
        false -> rename_entry_rename_collisions(Rest)
    end.

-spec rename_entry_rename_collision_with(term(), sets:set(binary()), [term()]) ->
    {true, map()} | false.
rename_entry_rename_collision_with(_Entry, _Files, []) ->
    false;
rename_entry_rename_collision_with(Entry, Files, [Other | Rest]) ->
    OtherFiles = sets:from_list(rename_entry_all_files(Other), [{version, 2}]),
    case sets:to_list(sets:intersection(Files, OtherFiles)) of
        [] ->
            rename_entry_rename_collision_with(Entry, Files, Rest);
        [Collided | _] ->
            {true, rename_pair_conflict(Collided, Entry, Other)}
    end.

-doc """
Builds the conflict map for one colliding rename-vs-rename pair.
Distinguishes two shapes that both surface as a file collision here:

* A genuine same-class rename CHAIN — `Other` picks up where `Entry` left
  off (pair order from `rename_entry_rename_collisions/1` is chronological,
  `Entry` always before `Other` — see `same_class_rename_chain/2`'s own doc
  for why only that one direction is safe to check), detected via
  `same_class_rename_chain/2`. Reported as `same_class_rename_chain_needs_
  flush` with a message naming the actual two/three-class chain and asking
  for a flush between renames — NOT the generic wording below, which would
  wrongly imply two unrelated classes collided.
* A genuine cross-class collision (e.g. `derive_new_path/3` coincidence, or
  the `new_path`-equals-other's-`old_path` shape) — reported as
  `mixed_rename_and_rename_edit`, unchanged from before this fix.
""".
-spec rename_pair_conflict(binary(), term(), term()) -> map().
rename_pair_conflict(Collided, Entry, Other) ->
    case same_class_rename_chain(Entry, Other) of
        true ->
            beamtalk_workspace_flush_support:conflict_map(
                Collided,
                <<"same_class_rename_chain_needs_flush">>,
                [Entry, Other],
                iolist_to_binary([
                    <<"Cannot flush two renames of the same class (">>,
                    beamtalk_workspace_changelog:entry_old_class(Entry),
                    <<" -> ">>,
                    beamtalk_workspace_changelog:entry_class(Entry),
                    <<" and ">>,
                    beamtalk_workspace_changelog:entry_old_class(Other),
                    <<" -> ">>,
                    beamtalk_workspace_changelog:entry_class(Other),
                    <<
                        ") in the same operation; the class was renamed more "
                        "than once before flushing. Undo the later rename, flush, "
                        "then rename the class again"
                    >>
                ])
            );
        false ->
            beamtalk_workspace_flush_support:conflict_map(
                Collided,
                <<"mixed_rename_and_rename_edit">>,
                [Entry, Other],
                iolist_to_binary([
                    <<"The later of two class renames can't be written before the first (">>,
                    beamtalk_workspace_changelog:entry_old_class(Entry),
                    <<" -> ">>,
                    beamtalk_workspace_changelog:entry_class(Entry),
                    <<" and ">>,
                    beamtalk_workspace_changelog:entry_old_class(Other),
                    <<" -> ">>,
                    beamtalk_workspace_changelog:entry_class(Other),
                    <<") or together with it, since both change the same file. Write the first: ">>,
                    flush_command(Entry)
                ])
            )
    end.

-doc """
True when `Entry` and `Other`'s file collision is entirely attributable to
them being the SAME underlying class renamed twice before any intervening
flush — `Other`'s `old_class` traces back to `Entry`'s `class` —
rather than two genuinely unrelated classes.

Checked in ONE direction only, deliberately: pair order out of
`rename_entry_rename_collisions/1` is chronological (`Entry` always before
`Other` in append/seq order), and class names are unique in the live
registry, so `Other`'s `old_class` can only equal `Entry`'s `class` by
actually being the same class instance `Entry` just renamed — there is no
independent class that could coincidentally share that name at that
moment. The REVERSE direction (`Entry`'s `old_class` equal to `Other`'s
`class`) is NOT safe to also check, despite looking symmetric: `Entry`'s
rename vacates its old name, and a later, wholly UNRELATED class can
legitimately be renamed to reuse that now-free name (e.g. `Foo renameTo:
#Bar` frees `Foo`, then some unrelated `X renameTo: #Foo` legitimately
reclaims it) — if `X`'s derived `new_path` happens to collide with
`Entry`'s vacated `old_path`, that IS a genuine cross-class collision
(`X`'s incoming file vs. `Entry`'s outgoing one) needing the generic
`mixed_rename_and_rename_edit` reason, not this one. Checking the reverse
direction would misreport that real collision as a same-class chain.

`entry_old_class/1` is `binary() | undefined` (a rename entry always sets
it in practice, but the type allows `undefined`); guarding against
`undefined` avoids matching two entries that coincidentally both lack it.
""".
-spec same_class_rename_chain(term(), term()) -> boolean().
same_class_rename_chain(Entry, Other) ->
    EntryClass = beamtalk_workspace_changelog:entry_class(Entry),
    OtherOldClass = beamtalk_workspace_changelog:entry_old_class(Other),
    OtherOldClass =/= undefined andalso EntryClass =:= OtherOldClass.

%% Every file the rename still has to touch: a file it moves under both names.
-spec rename_entry_all_files(term()) -> [binary()].
rename_entry_all_files(Entry) ->
    lists:usort(files_now(Entry) ++ [resolve_new_path(Entry) || _ <- moved_file(Entry)]).

%% The file of the renamed class, until a flush has moved it.
-spec moved_file(term()) -> [binary()].
moved_file(Entry) ->
    [
        F
     || F <- [beamtalk_workspace_changelog:entry_old_path(Entry)],
        F =/= undefined,
        beamtalk_workspace_renamed_text:moves(F, Entry)
    ].

-doc """
Resolve `Entry`'s post-rename path, deriving one when the entry itself did
not record `new_path` (ADR 0114 § ChangeLog schema documents `new_path` as
"basename derived from new_class, same directory as old_path" as a RULE, not
necessarily something the writer must have already computed — today's only
producer, `classRenameTo/2`, always logs `new_path => undefined`, per its own
`old_path => ..., new_path => undefined` ChangeLog spec). Preserves whichever
of the project's two established file-naming conventions `old_path` itself
used (`beamtalk_repl_loader`'s own `newClass:at:` basename check accepts
either an exact `Counter.bt` match or a `to_snake_case/1` `greeter.bt`
match) rather than forcing one style on the renamed file.
""".
-spec resolve_new_path(term()) -> binary() | undefined.
resolve_new_path(Entry) ->
    case beamtalk_workspace_changelog:entry_new_path(Entry) of
        undefined ->
            derive_new_path(
                beamtalk_workspace_changelog:entry_old_path(Entry),
                beamtalk_workspace_changelog:entry_old_class(Entry),
                beamtalk_workspace_changelog:entry_class(Entry)
            );
        Path ->
            Path
    end.

-spec derive_new_path(binary() | undefined, binary() | undefined, binary()) ->
    binary() | undefined.
derive_new_path(undefined, _OldClassBin, _NewClassBin) ->
    undefined;
derive_new_path(OldPath, OldClassBin, NewClassBin) ->
    % NOTE: `raw_dirname/1`, not `filename:dirname/1` — the stdlib version
    % always returns a `/`-only path, even when given a `\`-delimited
    % Windows path (`filename:dirname("C:\\proj\\src\\Counter.bt")` comes
    % back as `"C:/proj/src"`, per its own implementation and doc example).
    % That silently desyncs Dir from the un-normalized paths used everywhere
    % else (the original `beamtalk_source` attribute, ChangeLog
    % `old_path`/`new_path` strings), breaking `sourceFile` equality checks
    % on Windows whenever `old_path` was backslash-delimited.
    Dir = raw_dirname(beamtalk_native_text:to_native(OldPath)),
    % NOTE: `raw_basename/2`, not `filename:basename/2` — the stdlib version
    % only recognizes `\` as a separator when `os:type/0` reports `win32`,
    % so it silently fails to split a `\`-delimited path apart on any other
    % host (harmless when this code actually runs on Windows, since it then
    % sees real backslashes and os:type() to match, but it makes the same
    % path-splitting logic behave differently depending on which host runs
    % it — including in tests, which is why the two now share raw_dirname/1
    % and raw_basename/2's OS-independent notion of "separator" instead).
    OldBase = raw_basename(beamtalk_native_text:to_native(OldPath), ".bt"),
    NewStem =
        case OldClassBin =/= undefined andalso list_to_binary(OldBase) =:= OldClassBin of
            true -> binary_to_list(NewClassBin);
            false -> beamtalk_repl_loader_support:to_snake_case(binary_to_list(NewClassBin))
        end,
    % NOTE: deliberately not filename:join/2 — on win32 it lower-cases a
    % leading drive letter (e.g. "C:" -> "c:") while raw_dirname/1 above
    % does not, so the two would disagree on the drive-letter case and
    % desync from the un-normalized paths used elsewhere (the original
    % `beamtalk_source` attribute, and ChangeLog `old_path`/`new_path`
    % strings), breaking `sourceFile` equality checks on Windows.
    NewPath =
        case Dir of
            "." ->
                NewStem ++ ".bt";
            _ ->
                case lists:suffix("/", Dir) of
                    true -> Dir ++ NewStem ++ ".bt";
                    false -> Dir ++ "/" ++ NewStem ++ ".bt"
                end
        end,
    beamtalk_native_text:from_native(NewPath).

-doc """
Like `filename:dirname/1`, but treats BOTH `/` and `\\` as path separators
regardless of host OS, and never normalizes the separator it finds — the
returned prefix is a byte-for-byte slice of `Path` up to (excluding) the
last separator character. `filename:dirname/1` always rewrites the result
to use `/` (see `derive_new_path/3`'s note above), which loses whichever
separator convention `Path` actually used.

Not OS-gated (unlike `filename:dirname/1`, which only recognizes `\\` when
`os:type/0` reports `win32`): the paths this function is applied to already
mix conventions on a single host (a project root in native OS form, with
`/`-joined suffixes appended by callers), so both separators must always be
recognized everywhere this runs, not just on Windows.
""".
-spec raw_dirname(string()) -> string().
raw_dirname(Path) ->
    case last_separator_pos(Path, 1, 0) of
        0 -> ".";
        1 -> string:slice(Path, 0, 1);
        Pos -> string:slice(Path, 0, Pos - 1)
    end.

-spec last_separator_pos(string(), pos_integer(), non_neg_integer()) -> non_neg_integer().
last_separator_pos([], _Idx, Last) ->
    Last;
last_separator_pos([C | Rest], Idx, _Last) when C =:= $/; C =:= $\\ ->
    last_separator_pos(Rest, Idx + 1, Idx);
last_separator_pos([_ | Rest], Idx, Last) ->
    last_separator_pos(Rest, Idx + 1, Last).

-doc """
Like `filename:basename/2`, but recognizes BOTH `/` and `\\` as path
separators regardless of host OS — see `raw_dirname/1`'s doc for why this
module needs that independence. `Ext` is stripped from the end of the
final path component when present, exactly like `filename:basename/2`'s
own `Ext` argument.
""".
-spec raw_basename(string(), string()) -> string().
raw_basename(Path, Ext) ->
    Base =
        case last_separator_pos(Path, 1, 0) of
            0 -> Path;
            Pos -> string:slice(Path, Pos)
        end,
    strip_suffix(Base, Ext).

-spec strip_suffix(string(), string()) -> string().
strip_suffix(Str, Suffix) ->
    case lists:suffix(Suffix, Str) of
        true -> lists:sublist(Str, length(Str) - length(Suffix));
        false -> Str
    end.

-doc """
Per-entry expected file set: every file that must appear in a Phase B
commit for a rename to be considered fully flushed
(`multi_site_entry_fully_committed/3`). Keyed by `seq` since `#prepared{}`
records carry the raw `entry()`, not a convenient lookup key.
""".
-spec rename_expected_files_map([term()]) -> #{non_neg_integer() => sets:set(binary())}.
rename_expected_files_map(Renames) ->
    Moves = moves(Renames),
    maps:from_list([
        {seq(R), sets:from_list([maps:get(F, Moves, F) || F <- files_now(R)], [{version, 2}])}
     || R <- Renames
    ]).

%% Where the files that `Renames` move go, by their old path.
-spec moves([term()]) -> #{binary() => binary()}.
moves(Renames) ->
    maps:from_list([{F, resolve_new_path(R)} || R <- Renames, F <- moved_file(R)]).

%% The files the rename still has to write, under the names they have now.
-spec files_now(term()) -> [binary()].
files_now(Rename) ->
    lists:usort(
        moved_file(Rename) ++
            [
                F
             || #{source_file := F} <- beamtalk_workspace_changelog:entry_open_sites(Rename),
                F =/= undefined
            ]
    ).

-doc """
The files that each rename among `Entries` no longer has to write, now that `Files`
are written (`beamtalk_workspace_changelog:mark_flushed/2`). A moved file is named by
its old path, as in the sites.
""".
-spec written_files([term()], [binary()]) -> #{non_neg_integer() => [binary()]}.
written_files(Entries, Files) ->
    Renames = [E || E <- Entries, is_rename(E)],
    Moves = moves(Renames),
    maps:from_list([
        {seq(R), [F || F <- files_now(R), lists:member(maps:get(F, Moves, F), Files)]}
     || R <- Renames
    ]).

-doc """
The file that each class rename among `Entries` has moved, now that `Files` are written: its old
and its new path (`beamtalk_workspace_changelog:mark_flushed/3`).
""".
-spec moved_files([term()], [binary()]) -> #{non_neg_integer() => {binary(), binary()}}.
moved_files(Entries, Files) ->
    maps:from_list([
        {seq(R), {F, New}}
     || R <- Entries,
        is_class_rename(R),
        F <- moved_file(R),
        New <- [resolve_new_path(R)],
        lists:member(New, Files)
    ]).

-doc """
Phase A for the renames of this flush (ADR 0114), with `Edits`, the edits made after
them (BT-6910, BT-6963).

Each file gets the renames' CONFIRMED `sites` (never `candidate_sites`) and the
edits in the order they were made (`beamtalk_workspace_renamed_text:
apply_entries/3`): a second rename and an edit both apply to what the first rename
left. The file of a renamed class is written under its new path; every other file in
place. Moved files go first. Aborts with cleanup on the first conflict or hard error,
like `phase_a_loop/3` does for ordinary groups.

When writing stops halfway, the ChangeLog records which files are done
(`written_files/2`), so the next flush goes on with the others.
""".
-spec phase_a_renames([term()], [term()]) ->
    {ok, [#prepared{}]} | {error, #beamtalk_error{}} | {conflict, [map()]}.
phase_a_renames(Renames, Edits) ->
    Moved = [{F, R} || R <- Renames, F <- moved_file(R)],
    InPlace =
        lists:usort(lists:flatmap(fun files_now/1, Renames)) -- lists:usort([F || {F, _} <- Moved]),
    EntriesOf = fun(File) ->
        beamtalk_workspace_renamed_text:renames_in(File, Renames) ++
            [E || E <- Edits, beamtalk_workspace_changelog:entry_source_file(E) =:= File]
    end,
    Tasks =
        [fun() -> prepare_rename_move(R, F, EntriesOf(F)) end || {F, R} <- Moved] ++
            [fun() -> prepare_rewritten_file(F, EntriesOf(F)) end || F <- InPlace],
    phase_a_renames_loop(Tasks, [], []).

phase_a_renames_loop([], Prepared, []) ->
    {ok, lists:reverse(Prepared)};
phase_a_renames_loop([], Prepared, Conflicts) ->
    beamtalk_workspace_flush_support:cleanup_tmps(Prepared),
    {conflict, lists:reverse(Conflicts)};
phase_a_renames_loop([Prepare | Rest], Prepared, Conflicts) ->
    case Prepare() of
        {ok, Rec} ->
            phase_a_renames_loop(Rest, [Rec | Prepared], Conflicts);
        {conflict, C} ->
            phase_a_renames_loop(Rest, Prepared, [C | Conflicts]);
        {error, _} = Err ->
            beamtalk_workspace_flush_support:cleanup_tmps(Prepared),
            Err
    end.

-doc """
Stage the move of a renamed class's file: apply `Entries`, the rename among them, to
`OldPath`'s current content and stage the result for the new path.

Three outcomes, matching the moduledoc's "Atomicity (class rename)" table:
`OldPath` exists (the ordinary case); `OldPath` is
gone but the new path already carries every unit's expected new text (a prior
attempt's move already completed — `op = move_noop`, no I/O); or neither
resolves (a hard, unrecoverable conflict).
""".
-spec prepare_rename_move(term(), binary(), [term()]) ->
    {ok, #prepared{}} | {conflict, map()} | {error, #beamtalk_error{}}.
prepare_rename_move(Rename, OldPath, Entries) ->
    NewPath = resolve_new_path(Rename),
    case file:read_file(beamtalk_native_text:to_native(OldPath)) of
        {ok, OldBody} ->
            maybe
                {ok, Edited} ?=
                    beamtalk_workspace_renamed_text:apply_entries(OldPath, OldBody, Entries),
                NewBody = beamtalk_workspace_layout:file_text(NewPath, OldBody, Edited, Entries),
                ok ?= check_rename_target_safe(NewPath, NewBody, Rename),
                {ok, Tmp} ?=
                    beamtalk_workspace_flush_support:stage(NewPath, OldBody, NewBody, Entries),
                {ok, #prepared{
                    file = NewPath,
                    old_file = OldPath,
                    tmp = Tmp,
                    entries = Entries,
                    pre_existing = true,
                    op = move
                }}
            end;
        {error, enoent} ->
            resolve_missing_rename_source(Rename, OldPath, NewPath, Entries);
        {error, Reason} ->
            beamtalk_workspace_flush_support:wrap_io_error({error, Reason}, OldPath)
    end.

-doc """
Refuse to stage a move over an unrelated pre-existing file at `NewPath`
(review round 4 on PR #3526): `old_path` still existing here means Phase B
has not yet renamed `<new_path>.tmp` into place for THIS attempt, so
`NewPath` already existing can only mean one of two things — an earlier
attempt's own Phase B rename already succeeded but its subsequent unlink of
`old_path` failed (the documented "unlink itself fails" recovery case,
`commit/1`'s `op = move` doc), in which case `NewPath` already holds
EXACTLY `NewFileBody`; or an unrelated file that happens to already occupy
the derived target path, which this rename must never silently overwrite —
mirrors `prepare_new_class/3`'s `target_exists` guard for the identical
reason (`'new-class'` already refuses this; a rename creating a file at a
brand-new path is not fundamentally different).

Byte-for-byte equality against the ALREADY-COMPUTED `NewFileBody` (not just
"a file exists") is what tells the two cases apart without a false
positive on the legitimate resume — content merely existing doesn't mean
this is ours.
""".
-spec check_rename_target_safe(binary(), binary(), term()) -> ok | {conflict, map()}.
check_rename_target_safe(NewPath, NewFileBody, Entry) ->
    AbsNewPath = beamtalk_native_text:to_native(NewPath),
    case file:read_file(AbsNewPath) of
        {ok, NewFileBody} ->
            ok;
        {error, enoent} ->
            ok;
        _NotAlreadyOurs ->
            {conflict,
                beamtalk_workspace_flush_support:conflict_map(
                    NewPath,
                    <<"rename_target_exists">>,
                    [Entry],
                    iolist_to_binary([
                        <<"Cannot rename to ">>,
                        NewPath,
                        <<
                            "; a file already exists at that path with "
                            "different content; move or remove it first, "
                            "then re-flush the rename"
                        >>
                    ])
                )}
    end.

%% See moduledoc's "Atomicity (class rename)" — `old_path` gone disambiguates
%% into "already fully moved" (op = move_noop) vs. an unresolvable conflict.
-spec resolve_missing_rename_source(
    term(), binary(), binary() | undefined, [term()]
) ->
    {ok, #prepared{}} | {conflict, map()} | {error, #beamtalk_error{}}.
resolve_missing_rename_source(Entry, OldPath, undefined, _Entries) ->
    {conflict,
        beamtalk_workspace_flush_support:conflict_map(
            OldPath,
            <<"rename_target_unresolvable">>,
            [Entry],
            <<
                "Could not determine the renamed class's target path (new_path was not "
                "recorded and could not be derived); the rename cannot be flushed"
            >>
        )};
resolve_missing_rename_source(Entry, OldPath, NewPath, Entries) ->
    Units = [
        {S, Entry}
     || #{source_file := F} = S <- beamtalk_workspace_changelog:entry_open_sites(Entry),
        F =:= OldPath
    ],
    %% With edits in the same file it cannot be told whether those were written.
    Alone = Entries =:= [Entry],
    case file:read_file(beamtalk_native_text:to_native(NewPath)) of
        {ok, NewBody} ->
            case
                Alone andalso
                    (beamtalk_workspace_flush_sites:all_units_already_applied(NewBody, Units) orelse
                        is_live_text(Entry, NewPath, NewBody))
            of
                true ->
                    {ok, #prepared{
                        file = NewPath,
                        old_file = undefined,
                        tmp = undefined,
                        entries = [Entry],
                        pre_existing = false,
                        op = move_noop
                    }};
                false ->
                    {conflict,
                        beamtalk_workspace_flush_support:conflict_map(
                            OldPath,
                            <<"rename_target_mismatch">>,
                            [Entry],
                            iolist_to_binary([
                                <<"Neither ">>,
                                OldPath,
                                <<" (old path) exists, nor does ">>,
                                NewPath,
                                <<
                                    " (new path) already carry the expected renamed text; "
                                    "the rename cannot be resumed automatically. Re-issue "
                                    "the rename or resolve the target manually."
                                >>
                            ])
                        )}
            end;
        {error, enoent} ->
            {conflict,
                beamtalk_workspace_flush_support:conflict_map(
                    OldPath,
                    <<"source_missing">>,
                    [Entry],
                    iolist_to_binary([
                        <<"Neither the old path (">>,
                        OldPath,
                        <<") nor the new path (">>,
                        NewPath,
                        <<
                            ") exists; the rename cannot be completed automatically. "
                            "Something external deleted both."
                        >>
                    ])
                )};
        {error, Reason} ->
            beamtalk_workspace_flush_support:wrap_io_error({error, Reason}, NewPath)
    end.

%% The layout of a flush can move a name, so that it isn't where the lengths of the names before
%% it say (BT-7515). Then the file is written if it is the renamed class as it runs, laid out.
-spec is_live_text(term(), binary(), binary()) -> boolean().
is_live_text(Rename, File, Body) ->
    Class = beamtalk_workspace_changelog:entry_class(Rename),
    beamtalk_workspace_layout:live_text(Class, File) =:= {ok, Body}.

%% Stage `File` with `Entries` applied.
-spec prepare_rewritten_file(binary(), [term()]) ->
    {ok, #prepared{}} | {conflict, map()} | {error, #beamtalk_error{}}.
prepare_rewritten_file(File, Entries) ->
    case file:read_file(beamtalk_native_text:to_native(File)) of
        {ok, Disk} ->
            maybe
                {ok, Edited} ?=
                    beamtalk_workspace_renamed_text:apply_entries(File, Disk, Entries),
                NewBody = beamtalk_workspace_layout:file_text(File, Disk, Edited, Entries),
                {ok, Tmp} ?= beamtalk_workspace_flush_support:stage(File, Disk, NewBody, Entries),
                {ok, #prepared{file = File, tmp = Tmp, entries = Entries, pre_existing = true}}
            end;
        {error, Reason} ->
            {conflict,
                beamtalk_workspace_flush_support:conflict_map(
                    File,
                    <<"source_file_unreadable">>,
                    Entries,
                    iolist_to_binary([
                        <<"Could not read source file: ">>, atom_to_binary(Reason, utf8)
                    ])
                )}
    end.

%%% ----------------------------------------------------------------------------
%%% Work that waits for a rename
%%% ----------------------------------------------------------------------------

-doc """
Split the renames of a flush into those to write now and those that have to wait: a
method rename made after a class rename that touches the same file and is not part of
this flush (BT-6963). `Pending` is everything that is pending.
""".
-spec split_waiting_renames([term()], [term()]) -> {[term()], [{term(), binary()}]}.
split_waiting_renames(Renames, Pending) ->
    Now = [seq(R) || R <- Renames],
    Held = [
        {R, waiting_reason(C)}
     || R <- Renames,
        not is_class_rename(R),
        [C | _] <- [
            [
                C
             || C <- Pending,
                is_class_rename(C),
                seq(C) < seq(R),
                not lists:member(seq(C), Now),
                Files <- [rename_entry_all_files(C)],
                lists:any(fun(F) -> lists:member(F, Files) end, rename_entry_all_files(R))
            ]
        ]
    ],
    {[R || R <- Renames, not lists:keymember(R, 1, Held)], Held}.

-doc """
Split the ordinary entries of a flush by the renames they were made after
(BT-6910, BT-6963). Returns

  - the edits that no pending rename holds back,
  - the edits to write together with the renames in `NowRenames`,
  - the edits that have to wait, each with the reason: a rename they were made
    after is still pending and not part of this flush.

`Pending` is everything that is pending.
""".
-spec split_edits_after_renames([term()], [term()], [term()]) ->
    {[term()], [term()], [{term(), binary()}]}.
split_edits_after_renames(Entries, NowRenames, Pending) ->
    Now = [seq(R) || R <- NowRenames],
    {Ordinary, WithRenames, Waiting} = lists:foldl(
        fun(E, {Ord, With, Wait}) ->
            Renames = beamtalk_workspace_renamed_text:renames_before(E, Pending),
            NotNow = [R || R <- Renames, not lists:member(seq(R), Now)],
            case {Renames, NotNow} of
                {[], []} -> {[E | Ord], With, Wait};
                {_, []} -> {Ord, [E | With], Wait};
                {_, [R | _]} -> {Ord, With, [{E, waiting_reason(R)} | Wait]}
            end
        end,
        {[], [], []},
        Entries
    ),
    {lists:reverse(Ordinary), lists:reverse(WithRenames), lists:reverse(Waiting)}.

-spec waiting_reason(term()) -> binary().
waiting_reason(Rename) ->
    Names = [<<"made after the rename of ">>, rename_names(Rename)],
    iolist_to_binary(
        case beamtalk_workspace_changelog:entry_not_flushable_reason(Rename) of
            undefined ->
                [
                    Names,
                    <<
                        ", which is not written yet; `Workspace flushIncludingDestructive` "
                        "writes both"
                    >>
                ];
            Why ->
                [Names, <<", which cannot be written (">>, Why, <<")">>]
        end
    ).
