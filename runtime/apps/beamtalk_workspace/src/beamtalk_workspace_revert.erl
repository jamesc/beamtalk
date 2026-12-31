%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_revert).

%%% **DDD Context:** Workspace Context

-moduledoc """
ChangeLog revert machinery (ADR 0082 Phase 4; `remove-method`/`remove-class`
extension ADR 0113; side-aware `revert_method/3` ADR 0112).

Split out of `beamtalk_workspace_interface_primitives`, which keeps thin
delegates for the FFI-reached entry points (`changeLogRevert/1`,
`revert_method/2,3`). Everything else here is internal to reverting a
`ChangeEntry`: target extraction, the modify/add/remove-class revert paths, the
external-drift check and the structured revert errors.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([changeLogRevert/1, revert_method/2, revert_method/3, undo_method/3]).
%% The parts `beamtalk_workspace_revert_set` puts together.
-export([
    remove_reverted_class/1,
    reinstall_reverted_class/5,
    revert_rename_entry/2,
    retire_reverted_entries/3,
    undo_source/1,
    replacement_to_undo_from/1,
    is_undo/1,
    check_not_loaded_since/3,
    check_name_not_taken/2,
    live_source/1,
    method_text/4,
    no_prior_body_error/0,
    bare_method/3,
    revert_state_error/1,
    revert_type_error/1,
    ensure_revert_error/3
]).

%% The author of the edit that an undo makes.
-define(UNDO_AUTHOR, <<"repl/revert">>).

%% The object of the class, and the entries of a method that were undone.
-type undone() :: {ClassObject :: term(), [non_neg_integer()]}.

-doc """
Revert a single ChangeEntry (ADR 0082 Phase 4; `remove-method`/
`remove-class` extension ADR 0113).

Called via `(Erlang beamtalk_workspace_interface_primitives) changeLogRevert: anEntry`
from `ChangeLog>>revert:`. `Entry` is a `ChangeEntry` value-object map (or a
plain map shaped the same way) carrying at least `className` (Symbol) and
`selector` (Symbol). Looks up the most recent active entry for that
`(class, selector)` target and, depending on what kind of entry it is:

  - a *modify* (`instance`/`class` patch, or a `'remove-method'` removal) —
    re-installs its recorded `prev_source` via the durable `compile:source:`
    install path, emitting a fresh `#instance`/`#class` ChangeEntry (per ADR
    0082, revert is "itself a patch, not log mutation", so the original
    entry's audit history is preserved);
  - an *add* (`'new-class'`, or a brand-new method) — removes what was added and
    retires its pending entries, so a later flush does not write it;
  - trial edits (`tryCompile:source:`) over a saved change that is still pending —
    brings back what was saved, which stays pending, and retires the trials (BT-6979);
  - a `'remove-class'` removal — recompiles and reinstalls the whole class
    from `prev_source_ref`, reusing the `newClass:at:` install path (ADR 0113);
  - a `'rename-class'`/`'rename-method'` — restores every rewritten site
    (ADR 0114);
  - a `'class-def'` of a class that has a file — puts the old header and fields
    back, keeps the methods, and retires the class's pending `'class-def'`
    entries (BT-6973);
  - a `'class-def'` of a class that a whole new text replaced — gives the class
    back the source and the file it had before the first pending replacement, methods
    included, and retires what was defined since. Refused while a method edited since
    then would be lost by it.

Returns the class object, or `nil` when a `'new-class'` entry is reverted.

Once flushed, an entry drops out of the active view (`is_active/1`) and
`find_revert_target/3` reports `{error, no_entry}` for it — post-flush revert
is unsupported by design (ADR 0082/0113: "best-effort, pre-flush semantics
only"; post-flush undo is git's job, or a fresh corrective operation from the
archived `prev_source_ref`).
""".
-spec changeLogRevert(term()) -> term().
changeLogRevert(#{?BT_CLASS_TAG_KEY := 'ChangeEntry', kind := file, sourceFile := File}) ->
    revert_file(File);
changeLogRevert(Entry) ->
    case extract_revert_target(Entry) of
        {ok, ClassNameBin, SelectorAtom, Side} ->
            {ClassObject, _Undone} = do_revert(ClassNameBin, SelectorAtom, Side),
            ClassObject;
        {error, Err} ->
            beamtalk_error:raise(Err)
    end.

-doc """
Revert a single method patch by `(Class, Selector)` binaries, returning a
structured result instead of raising (ADR 0082 Phase 5).

Side-agnostic: falls back to `find_revert_target/3`'s highest-seq selection
across both sides, same as passing `undefined` to `revert_method/3`. Kept for
callers with no side information (and for backward compatibility — this was
the original LiveView-facing surface); the LiveView `Workspace changes` row
now calls `revert_method/3` with its own `side` instead (ADR 0112),
since a same-selector instance-side and class-side entry are otherwise
indistinguishable by `(Class, Selector)` alone and the wrong one — whichever
has the higher `seq` — would be reverted.

See `revert_method/3` for the full doc (error contract, atom-safety note on
`SelectorBin`, etc.) — this is `revert_method/3(ClassNameBin, SelectorBin,
undefined)`.
""".
-spec revert_method(binary(), binary()) -> {ok, term()} | {error, #beamtalk_error{}}.
revert_method(ClassNameBin, SelectorBin) when
    is_binary(ClassNameBin), is_binary(SelectorBin)
->
    revert_method(ClassNameBin, SelectorBin, undefined).

-doc """
Revert a single method patch by `(Class, Selector, Side)`, returning a
structured result instead of raising (ADR 0082 Phase 5; side
parameter added ADR 0112).

The message-send entry point `changeLogRevert/1` `error/1`-raises a wrapped
`#beamtalk_error{}` on any failure, which crosses an `rpc:call/4` as an opaque
`{badrpc, {'EXIT', _}}`. The LiveView Attach client (`BtAttach.Workspace`)
needs the same clean `{ok, _} | {error, #beamtalk_error{}}` contract that
`beamtalk_repl_eval:compile_method/6` and `new_class/2` already offer, so this
wrapper catches the wrapped error and returns it directly. The `Selector` is
the method-name binary carried by a `Workspace changes` row; for a class-level
entry (which has no selector) pass its kind (`<<"new-class">>`, `<<"class-def">>`,
`<<"remove-class">>` or `<<"rename-class">>`), which `find_revert_target/3`
resolves to the class's own entry of that kind.

`Side` disambiguates a same-selector instance-side entry from a class-side one
(e.g. an unflushed instance-side patch to `#foo` and a later class-side
`removeSelector: #foo`, both active): without it, `find_revert_target/3` would
pick whichever has the higher `seq` regardless of which row the owner actually
clicked "revert" on. `SideArg` accepts the atoms `instance`/`class` (an
in-node Erlang caller) or the binaries `<<"instance">>`/`<<"class">>` (the
LiveView row's `phx-value-side`, which rides the LiveSocket as a string);
`revert_side_field/1` (shared with `changeLogRevert/1`'s ChangeEntry-map path)
normalises either to `find_revert_target/3`'s expected shape, and anything
else (`undefined`, `nil`, an empty binary for a sideless new-class row) falls
back to the side-agnostic highest-seq selection.

`SelectorBin` is owner-controlled (it rides the `phx-value-selector` attribute
over the LiveSocket), so the binary is resolved with `binary_to_existing_atom/2`
rather than `binary_to_atom/2`: a never-compiled selector has no atom and
therefore nothing to revert, and — critically — we must not mint a fresh atom
per request, which would let a crafted loop exhaust the (un-GC'd) atom table and
crash the node.

`ClassNameBin` needs no such guard: it is used only as a binary comparison key
(`find_revert_target/2` matches it against each entry's `#entry.class` binary and
fails early for an unknown class), never converted to an atom.
""".
-spec revert_method(binary(), binary(), term()) -> {ok, term()} | {error, #beamtalk_error{}}.
revert_method(ClassNameBin, SelectorBin, SideArg) ->
    maybe
        {ok, {ClassObject, _Undone}} ?= revert_target(ClassNameBin, SelectorBin, SideArg),
        {ok, ClassObject}
    end.

-doc """
`revert_method/3` that answers the sequence numbers of the entries it undid, for
`beamtalk_workspace_revert_set:put_back_entries/1`. There are none when what was undone is not
an edit of a method.
""".
-spec undo_method(binary(), binary(), term()) ->
    {ok, [non_neg_integer()]} | {error, #beamtalk_error{}}.
undo_method(ClassNameBin, SelectorBin, SideArg) ->
    maybe
        {ok, {_ClassObject, Undone}} ?= revert_target(ClassNameBin, SelectorBin, SideArg),
        {ok, Undone}
    end.

-doc """
Whether an entry is the edit that an undo made: the text from before, installed again. The edit
that it undid is the one before it of the same method, and is not marked as undone.
""".
-spec is_undo(beamtalk_workspace_changelog:entry()) -> boolean().
is_undo(Entry) ->
    beamtalk_workspace_changelog:entry_author(Entry) =:= ?UNDO_AUTHOR.

-spec revert_target(binary(), binary(), term()) ->
    {ok, undone()} | {error, #beamtalk_error{}}.
revert_target(ClassNameBin, SelectorBin, SideArg) when
    is_binary(ClassNameBin), is_binary(SelectorBin)
->
    Side = revert_side_field(SideArg),
    case existing_selector_atom(SelectorBin) of
        {ok, SelectorAtom} ->
            try
                {ok, do_revert(ClassNameBin, SelectorAtom, Side)}
            catch
                %% `beamtalk_error:raise/1` wraps the structured error in a
                %% `#{'$beamtalk_class' => _, error => #beamtalk_error{}}` map
                %% and `error/1`-raises it; unwrap back to the structured error.
                error:#{error := #beamtalk_error{} = Err} ->
                    {error, Err};
                %% Any other exception is an internal contract violation (e.g. a
                %% case_clause if find_revert_target/2 returned an unexpected
                %% term). Without this arm it would escape as an `rpc:call/4`
                %% `{badrpc, {'EXIT', _}}` and the Attach client would mislabel it
                %% "workspace unreachable". Log it loudly (so the bug is not
                %% hidden) and return an accurate structured error.
                Class:Reason:Stacktrace ->
                    ?LOG_ERROR(
                        #{
                            msg => "revert_method internal error",
                            class => Class,
                            reason => Reason,
                            target_class => ClassNameBin,
                            selector => SelectorAtom,
                            side => Side,
                            stacktrace => Stacktrace
                        },
                        #{domain => [beamtalk, runtime]}
                    ),
                    {error, revert_state_error(<<"revert: internal error; see node logs">>)}
            end;
        error ->
            %% No atom exists for this selector, so no method by that name has
            %% ever been compiled — there is nothing to revert. Surface the same
            %% "nothing to revert" error `do_revert` raises for `no_entry`.
            {error,
                revert_state_error(
                    iolist_to_binary([
                        <<"revert: no active ChangeEntry found for ">>,
                        ClassNameBin,
                        <<">>">>,
                        SelectorBin,
                        <<"; nothing to revert">>
                    ])
                )}
    end.

%% Resolve a selector binary to its atom WITHOUT minting a new one. Returns
%% `error` when no such atom exists (the selector was never compiled), so the
%% caller can reject owner-supplied junk without growing the atom table.
-spec existing_selector_atom(binary()) -> {ok, atom()} | error.
existing_selector_atom(SelectorBin) ->
    beamtalk_text:to_existing_atom(SelectorBin).

%% Pull the `(class, selector, side)` triple out of a ChangeEntry. The argument
%% is normally the `$beamtalk_class => ChangeEntry`-tagged map produced by the
%% FFI surface, so the keys are atoms (`className`, `selector`, `side`). We
%% also accept the raw `#beamtalk_object{}` defensively so tests / future
%% Beamtalk-side callers can synthesise the input from a different shape.
%% Take all unsaved changes of a file back, so that it is what it is on disk again.
-spec revert_file(binary()) -> nil.
revert_file(File) ->
    Pending = beamtalk_workspace_text_files:pending(File),
    case
        beamtalk_workspace_revert_set:revert_entries([
            beamtalk_workspace_changelog:entry_seq(E)
         || E <- Pending
        ])
    of
        {ok, #{left := []}} ->
            nil;
        {ok, #{left := [#{reason := Reason} | _]}} ->
            beamtalk_error:raise(revert_state_error(<<"revert: ", Reason/binary>>));
        {error, Error} ->
            beamtalk_error:raise(Error)
    end.

-spec extract_revert_target(term()) ->
    {ok, binary(), atom(), instance | class | undefined} | {error, #beamtalk_error{}}.
extract_revert_target(#{?BT_CLASS_TAG_KEY := 'ChangeEntry'} = M) ->
    extract_revert_target_from_map(M);
extract_revert_target(#{className := _} = M) ->
    extract_revert_target_from_map(M);
extract_revert_target(_Other) ->
    {error, revert_type_error(<<"revert: expects a ChangeEntry, got an unrelated value">>)}.

-spec extract_revert_target_from_map(map()) ->
    {ok, binary(), atom(), instance | class | undefined} | {error, #beamtalk_error{}}.
extract_revert_target_from_map(M) ->
    %% ADR 0112 required fix: a same-selector instance-side entry and
    %% class-side entry are otherwise indistinguishable to `find_revert_target/2`
    %% (which is keyed on `(class, selector)` only) — it would pick whichever has
    %% the higher `seq`, silently reverting the wrong side. `side` rides the same
    %% ChangeEntry map (`change_entry.bt`'s `side` field, populated from
    %% `entry_to_value/2`'s `side_symbol(entry_side(E))`), so extracting it here
    %% and threading it into `find_revert_target/3` lets the caller-selected
    %% entry's side (not just its class+selector) constrain which candidate wins.
    Side = revert_side_field(maps:get(side, M, undefined)),
    case {maps:get(className, M, undefined), maps:get(selector, M, undefined)} of
        {ClassAtom, SelectorAtom} when
            is_atom(ClassAtom),
            is_atom(SelectorAtom),
            SelectorAtom =/= nil,
            SelectorAtom =/= undefined
        ->
            {ok, atom_to_binary(ClassAtom, utf8), SelectorAtom, Side};
        {ClassAtom, nil} when is_atom(ClassAtom), ClassAtom =/= nil, ClassAtom =/= undefined ->
            %% An entry of a whole class carries `selector = nil`: its kind names it
            %% (`find_revert_target/3`). It is always sideless, so `Side` is
            %% `undefined` here regardless of what the map carried.
            Target =
                case maps:get(kind, M, undefined) of
                    Kind when is_atom(Kind), Kind =/= nil, Kind =/= undefined -> Kind;
                    _ -> 'new-class'
                end,
            {ok, atom_to_binary(ClassAtom, utf8), Target, undefined};
        _ ->
            {error,
                revert_type_error(
                    <<
                        "revert: ChangeEntry is missing className/selector fields; pass an "
                        "entry obtained from `Workspace changes do:` or `select:`"
                    >>
                )}
    end.

%% Normalise a caller-supplied side value to `find_revert_target/3`'s expected
%% shape. Shared by both revert entry points (ADR 0112): a
%% ChangeEntry map's `side` field arrives as the atom `instance`/`class`/`nil`
%% (`extract_revert_target_from_map/1`), while a LiveView `phx-value-side`
%% attribute (`revert_method/3`) arrives as the binary `<<"instance">>`/
%% `<<"class">>` over the LiveSocket. `nil`/`undefined`/an empty binary (a
%% sideless new-class row's `side`) and any other unrecognised value all mean
%% "no side constraint".
-spec revert_side_field(term()) -> instance | class | undefined.
revert_side_field(instance) -> instance;
revert_side_field(class) -> class;
revert_side_field(<<"instance">>) -> instance;
revert_side_field(<<"class">>) -> class;
revert_side_field(_Other) -> undefined.

%% `TargetSide` (ADR 0112) narrows `find_revert_target/3`'s candidate
%% search to entries on that side, so a same-selector instance-side entry and
%% class-side entry are not ambiguous by `(class, selector)` alone — see
%% `extract_revert_target_from_map/1`'s doc. Pass `undefined` (from a caller
%% with no side information, e.g. `revert_method/2`) to fall back to the
%% side-agnostic, highest-seq selection.
-spec do_revert(binary(), atom(), instance | class | undefined) -> undone().
do_revert(ClassNameBin, SelectorAtom, TargetSide) ->
    %% ChangeLog revert (ADR 0082/0113/0114) is a workspace operation: its
    %% branches reinstall, remove or recompile classes and methods, bypassing
    %% the gates on `compile:source:`/`removeFromSystem`/`newClass:at:`. Every
    %% entry point (`changeLogRevert/1`, and the LiveView RPC `revert_method/2,3`)
    %% funnels through here, so one check refuses it on a release node, even
    %% one built with `include_compiler` (ADR 0125 §1.5).
    ok = beamtalk_capability:require(
        'changes revert:', 'Workspace', <<"Workspace changes revert:">>
    ),
    %% The author is the caller's: resolved outside the job the edit runs in.
    Author = beamtalk_refactor_support:current_author_context(),
    %% One edit: a rename that runs or waits when the undo is asked for is in the
    %% ChangeLog by the time the change is looked up and checked.
    beamtalk_repl_loader_support:edit_module_classes([ClassNameBin], fun() ->
        revert_in_edit(ClassNameBin, SelectorAtom, TargetSide, Author)
    end).

-spec revert_in_edit(
    binary(), atom(), instance | class | undefined, beamtalk_refactor_support:author()
) -> undone().
revert_in_edit(ClassNameBin, SelectorAtom, TargetSide, {_, AuthorKind} = Author) ->
    case beamtalk_workspace_changelog:find_revert_target(ClassNameBin, SelectorAtom, TargetSide) of
        {ok, PrevBody, Entry} ->
            %% A *modify* revert: re-install the recorded prior body on the
            %% entry's side. Instance and class side are both supported.
            %% This also covers reverting a `'remove-method'` entry
            %% (ADR 0112) — when its `prev_source_ref` is set (the
            %% removed method's prior body), it reaches this branch exactly
            %% like an ordinary modify, and re-installing that body IS what
            %% undoes the removal. `prev_source_ref` is NOT always set, though:
            %% `beamtalk_repl_loader:resolve_removal_span_entry/6`'s
            %% `not_on_disk` branch (a live, never-flushed method being
            %% removed) records no `prev_source`/`source_file` at all, so that
            %% case never reaches here — `find_revert_target/3` raises a loud
            %% `no_prev_source` error instead, which is the correct behavior
            %% (never silently drop the revert). `revert_side/1` resolves the
            %% side for both shapes via `entry_side/1` (derived from `kind` for
            %% legacy instance/class entries, read directly for
            %% `'remove-method'` ones). A `'new-class'`/`unknown` kind cannot
            %% reach this branch: new-class yields `{remove, _}`, and any
            %% future sideless kind fails loudly via `revert_side/1`.
            Side = revert_side(Entry),
            ok = refuse_when_name_was_taken(Entry),
            ok = refuse_edit_with_later_rename(Entry),
            ok = refuse_edit_of_earlier_definition(Entry),
            {
                install_revert_patch(ClassNameBin, SelectorAtom, PrevBody, Side, AuthorKind),
                [beamtalk_workspace_changelog:entry_seq(Entry)]
            };
        {revert_trials, [Newest | _] = Trials} ->
            %% Trials are thrown away. The saved change under them is live again and
            %% stays pending; nothing new is recorded (BT-6979).
            ok = refuse_when_name_was_taken(Newest),
            ok = refuse_edit_with_later_rename(Newest),
            case beamtalk_workspace_revert_set:undo_edits(ClassNameBin, Trials) of
                ok ->
                    Seqs = [beamtalk_workspace_changelog:entry_seq(E) || E <- Trials],
                    {class_object_for(ClassNameBin), Seqs};
                {error, Error} ->
                    beamtalk_error:raise(Error)
            end;
        {remove, Entry} ->
            %% An *add* revert: the pre-patch state was "absent", so undo the add
            %% by removing the method or the new class. The kind tells us which.
            ok = refuse_when_name_was_taken(Entry),
            revert_removal(ClassNameBin, SelectorAtom, Entry);
        {reinstall_class, PrevBody, Entry} ->
            %% A `'remove-class'` revert (ADR 0113): the pre-removal
            %% state was "this class existed", so undo the removal by
            %% recompiling and reinstalling the whole class from its recorded
            %% prior source — a class-level target, not a single-method patch.
            %% `revertAll:` undoes a removal the same way.
            ok = beamtalk_workspace_revert_set:undo_removal(ClassNameBin, PrevBody, Entry),
            ok = beamtalk_repl_loader_renamed:after_undone_removal(ClassNameBin, Author),
            {class_object_for(ClassNameBin), []};
        restore_class ->
            {restore_replaced_class(ClassNameBin), []};
        {redefine_class, _PrevDefinition, Entry} ->
            ok = refuse_when_name_was_taken(Entry),
            ok = refuse_edit_with_later_rename(Entry),
            {revert_class_def(ClassNameBin, SelectorAtom, TargetSide), []};
        {revert_rename, Entry} ->
            %% A `'rename-class'`/`'rename-method'` revert (ADR 0114): a
            %% multi-site target, not a single prior body — undo
            %% by rewriting every one of `Entry`'s own `sites` back to its own
            %% recorded `prev_source_ref`.
            ok = refuse_when_name_was_taken(Entry),
            {revert_rename_entry(ClassNameBin, Entry), []};
        {error, no_entry} ->
            beamtalk_error:raise(
                revert_state_error(
                    iolist_to_binary([
                        <<"revert: no active ChangeEntry found for ">>,
                        ClassNameBin,
                        <<">>">>,
                        atom_to_binary(SelectorAtom, utf8),
                        <<"; nothing to revert">>
                    ])
                )
            );
        {error, no_prev_source} ->
            %% Shared by every kind that can raise it: a method modify/removal
            %% (the ChangeLog's own `sources/` copy is missing and the on-disk
            %% span no longer resolves) and a `'remove-class'` removal (the
            %% ChangeLog copy is missing AND either there is no recorded
            %% `sourceFile` to fall back to — a dynamically-defined class — or
            %% that file itself can no longer be read). "Prior body" covers
            %% both a method body and a whole-file class source without
            %% picking the wrong noun for either.
            beamtalk_error:raise(no_prior_body_error())
    end.

-spec no_prior_body_error() -> #beamtalk_error{}.
no_prior_body_error() ->
    revert_state_error(
        <<
            "revert: this entry's prior body could not be recovered (the "
            "ChangeLog's recorded copy is missing, and no readable on-disk "
            "fallback exists). Cannot reconstruct the pre-patch state"
        >>
    ).

%% Resolve a ChangeEntry's revert install/remove side (ADR 0112's
%% required fix to ADR 0082's shipped revert logic — see
%% `beamtalk_workspace_changelog:entry_side/1`'s doc). Delegates the actual
%% instance/class resolution to that single accessor rather than pattern-
%% matching `kind` here, so this stays correct for both legacy
%% `instance`/`class`-kind entries (side derived from `kind`) and
%% `'remove-method'` entries (side read from the entry's own `side` field).
%% `entry_side/1` returning `undefined` (a `'new-class'`/`unknown` kind, or
%% any future sideless kind reaching this path unexpectedly) raises a loud
%% structured error rather than silently picking a side.
-spec revert_side(beamtalk_workspace_changelog:entry()) -> instance | class.
revert_side(Entry) ->
    case beamtalk_workspace_changelog:entry_side(Entry) of
        undefined ->
            beamtalk_error:raise(
                revert_kind_error(
                    iolist_to_binary([
                        <<"revert: cannot revert a ">>,
                        atom_to_binary(beamtalk_workspace_changelog:entry_kind(Entry), utf8),
                        <<" entry as a method patch; use `Workspace changes clear` to discard it">>
                    ])
                )
            );
        Side ->
            Side
    end.

%% Perform an *add* revert by removing what was added. A `new-class` entry removes
%% the class; a method entry removes that method on its side.
%% The removal does not emit a ChangeEntry (it is the inverse of the add, not a
%% new patch — symmetrical with how a modify-revert's re-install is the only
%% entry), so the add's own entries are retired: they stay in the audit log but
%% are no longer pending, and a later flush does not write what was undone.
%% `remove_class/1` retires a never-flushed new class's entries itself.
-spec revert_removal(binary(), atom(), beamtalk_workspace_changelog:entry()) -> undone().
revert_removal(ClassNameBin, SelectorAtom, Entry) ->
    case beamtalk_workspace_changelog:entry_kind(Entry) of
        'new-class' ->
            {remove_reverted_class(ClassNameBin), []};
        _ ->
            %% `revert_side/1` resolves instance/class (and raises a loud
            %% structured error for any other, sideless kind) via
            %% `entry_side/1` — see its doc.
            ok = refuse_edit_with_later_rename(Entry),
            ok = refuse_edit_of_earlier_definition(Entry),
            remove_reverted_method(ClassNameBin, SelectorAtom, revert_side(Entry), Entry)
    end.

%% A change is found by the name of its class. When the class was renamed or removed
%% since, or another file with a class of that name was loaded, the name can mean another
%% class, which an undo must not touch. Not asked for a removal: a class that has the
%% name again stands in its way already, and it can be undone once the name is free.
-spec refuse_when_name_was_taken(beamtalk_workspace_changelog:entry()) -> ok.
refuse_when_name_was_taken(Entry) ->
    case check_name_not_taken(Entry, []) of
        ok -> ok;
        {error, Error} -> beamtalk_error:raise(Error)
    end.

%% `Together` are entries that are undone together with `Entry`.
-spec check_name_not_taken(
    beamtalk_workspace_changelog:entry(), [beamtalk_workspace_changelog:entry()]
) -> ok | {error, #beamtalk_error{}}.
check_name_not_taken(Entry, Together) ->
    ClassNameBin = beamtalk_workspace_changelog:entry_class(Entry),
    Seq = beamtalk_workspace_changelog:entry_seq(Entry),
    Known = [beamtalk_workspace_changelog:entry_seq(E) || E <- Together],
    Since = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:changed_code_since(E, Seq),
        is_other_class(E, ClassNameBin),
        not is_move(E),
        not lists:member(beamtalk_workspace_changelog:entry_seq(E), Known)
    ],
    case {Since, lists:any(fun is_written_removal/1, Since)} of
        {[], _} -> check_not_in_another_file(Entry);
        {_, true} -> {error, removal_was_written_error(Entry)};
        {_, false} -> {error, name_was_taken_error(Entry)}
    end.

%% Whether `Entry` removed a class, and its file is deleted, so that no undo brings it back.
-spec is_written_removal(beamtalk_workspace_changelog:entry()) -> boolean().
is_written_removal(Entry) ->
    beamtalk_workspace_changelog:entry_kind(Entry) =:= 'remove-class' andalso
        beamtalk_workspace_changelog:entry_flushed(Entry) andalso
        not beamtalk_workspace_changelog:entry_cancelled(Entry).

%% Whether a rename left the name as it was and only moved the file.
-spec is_move(beamtalk_workspace_changelog:entry()) -> boolean().
is_move(Entry) ->
    beamtalk_workspace_changelog:entry_kind(Entry) =:= 'rename-class' andalso
        beamtalk_workspace_changelog:entry_old_class(Entry) =:=
            beamtalk_workspace_changelog:entry_class(Entry).

%% A load is not in the ChangeLog. A class that has no file now was redefined.
-spec check_not_in_another_file(beamtalk_workspace_changelog:entry()) ->
    ok | {error, #beamtalk_error{}}.
check_not_in_another_file(Entry) ->
    ClassNameBin = beamtalk_workspace_changelog:entry_class(Entry),
    Recorded = beamtalk_workspace_changelog:entry_source_file(Entry),
    Now = beamtalk_repl_loader_changelog_entries:class_source_file(ClassNameBin),
    InAnother =
        is_binary(Recorded) andalso is_binary(Now) andalso
            not lists:member(Now, files_since(Recorded)),
    %% What an edit without a file recorded is not what the loaded file says: a flush
    %% would write it there.
    LoadedSince =
        is_binary(Now) andalso is_edit_without_file(Entry) andalso
            beamtalk_repl_loader_changelog_entries:has_project_file(ClassNameBin),
    case {InAnother, LoadedSince} of
        {true, _} -> {error, name_was_taken_error(Entry)};
        {_, true} -> {error, loaded_since_error(edit_change(Entry), Now)};
        _ -> ok
    end.

%% `File` and where renames and moves put it, one after the other. One from before the
%% change counts too: until it is saved the class keeps its file, and a change made by
%% then is recorded with that.
-spec files_since(binary()) -> [binary()].
files_since(File) ->
    Renames = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_kind(E) =:= 'rename-class',
        not beamtalk_workspace_changelog:entry_cancelled(E)
    ],
    files_since([File], Renames, []).

-spec files_since([binary()], [beamtalk_workspace_changelog:entry()], [binary()]) -> [binary()].
files_since([], _Renames, Found) ->
    Found;
files_since([File | Files], Renames, Found) ->
    Next = [
        New
     || R <- Renames,
        beamtalk_workspace_changelog:entry_old_path(R) =:= File,
        New <- [beamtalk_workspace_flush_rename:resolve_new_path(R)],
        is_binary(New),
        not lists:member(New, [File | Files] ++ Found)
    ],
    files_since(Next ++ Files, Renames, [File | Found]).

%% The edits of a class retire when its removal is written. Only a rename can be left, for
%% the other files that it changed (BT-7104).
-spec removal_was_written_error(beamtalk_workspace_changelog:entry()) -> #beamtalk_error{}.
removal_was_written_error(Entry) ->
    Error = revert_state_error(
        iolist_to_binary([
            <<"revert: cannot undo the change of ">>,
            beamtalk_workspace_changelog:entry_name(Entry),
            <<": since then ">>,
            beamtalk_workspace_changelog:entry_class(Entry),
            <<" was removed, and its file is deleted">>
        ])
    ),
    %% A class typed at the prompt has no file, so it is named itself. With one of those, a
    %% flush writes nothing of the rename.
    Places = lists:usort([
        case File of
            undefined -> Class;
            _ -> File
        end
     || #{class := Class, source_file := File} <-
            beamtalk_workspace_changelog:entry_open_sites(Entry)
    ]),
    Named = lists:join(<<", ">>, Places),
    case beamtalk_workspace_changelog:entry_flushable(Entry) of
        _ when Places =:= [] ->
            Error;
        true ->
            beamtalk_error:with_hint(
                Error,
                iolist_to_binary([
                    <<"What is left of the rename is in ">>,
                    Named,
                    <<
                        ". Write it with `Workspace flushIncludingDestructive`, and then change "
                        "the code there that uses the removed class"
                    >>
                ])
            );
        false ->
            beamtalk_error:with_hint(
                Error,
                iolist_to_binary([
                    <<
                        "A flush does not write what is left of the rename. Change the code that "
                        "uses the removed class in "
                    >>,
                    Named
                ])
            )
    end.

-spec name_was_taken_error(beamtalk_workspace_changelog:entry()) -> #beamtalk_error{}.
name_was_taken_error(Entry) ->
    ClassNameBin = beamtalk_workspace_changelog:entry_class(Entry),
    revert_state_error(
        iolist_to_binary([
            <<"revert: cannot undo the change of ">>,
            beamtalk_workspace_changelog:entry_name(Entry),
            <<": since then ">>,
            ClassNameBin,
            <<
                " was renamed, removed or loaded from another file, so the name can mean "
                "another class now. Undo the rename or the removal first, or load the "
                "file that the class was in"
            >>
        ])
    ).

%% The text from before the edit has the old names. Going back to it would bring a
%% renamed method back next to the new one, send a name that is gone, or name a
%% superclass that is gone. The rename has to be undone first; it can be, since it was
%% made after the edit.
-spec refuse_edit_with_later_rename(beamtalk_workspace_changelog:entry()) -> ok.
refuse_edit_with_later_rename(Entry) ->
    Active = beamtalk_workspace_changelog:active_entries(),
    case beamtalk_workspace_renamed_text:renames_after(Entry, Active) of
        [] ->
            ok;
        Renames ->
            beamtalk_error:raise(
                revert_state_error(
                    iolist_to_binary([
                        <<"revert: cannot undo the change of ">>,
                        beamtalk_workspace_changelog:entry_name(Entry),
                        <<" after a later rename changed ">>,
                        case beamtalk_workspace_changelog:entry_selector(Entry) of
                            undefined -> <<"its definition">>;
                            _Selector -> <<"that method">>
                        end,
                        <<"; undo that first: ">>,
                        <<"the rename to ">>,
                        rename_target(lists:last(Renames))
                    ])
                )
            )
    end.

%% What an edit recorded says nothing about a definition that replaced the class since.
%% Going back to it would take away what that brought, and undoing the definition would
%% bring back what was undone. Once the class was loaded from its file again, the file
%% has what to go back to; `check_not_in_another_file/1` is for an edit made without one.
-spec refuse_edit_of_earlier_definition(beamtalk_workspace_changelog:entry()) -> ok.
refuse_edit_of_earlier_definition(Entry) ->
    Seq = beamtalk_workspace_changelog:entry_seq(Entry),
    Current = beamtalk_workspace_changelog:edits_since_defined(
        beamtalk_workspace_changelog:entry_class(Entry),
        beamtalk_workspace_changelog:entry_selector(Entry),
        beamtalk_workspace_changelog:entry_side(Entry)
    ),
    IsCurrent = lists:any(
        fun(E) -> beamtalk_workspace_changelog:entry_seq(E) =:= Seq end, Current
    ),
    HasFile = beamtalk_repl_loader_changelog_entries:has_project_file(
        beamtalk_workspace_changelog:entry_class(Entry)
    ),
    case IsCurrent orelse HasFile of
        true -> ok;
        false -> beamtalk_error:raise(defined_since_error(Entry))
    end.

%% Whether `Entry` is a kept edit of a method, made while its class had no project file.
-spec is_edit_without_file(beamtalk_workspace_changelog:entry()) -> boolean().
is_edit_without_file(Entry) ->
    lists:member(
        beamtalk_workspace_changelog:entry_kind(Entry), [instance, class, 'remove-method']
    ) andalso
        beamtalk_workspace_changelog:entry_source_file(Entry) =:= undefined andalso
        beamtalk_workspace_changelog:entry_intent(Entry) =:= durable.

-spec defined_since_error(beamtalk_workspace_changelog:entry()) -> #beamtalk_error{}.
defined_since_error(Entry) ->
    revert_state_error(
        iolist_to_binary([
            <<"revert: cannot undo ">>,
            edit_change(Entry),
            <<": since then ">>,
            beamtalk_workspace_changelog:entry_class(Entry),
            <<" got a whole new definition. Undo that first">>
        ])
    ).

-spec edit_change(beamtalk_workspace_changelog:entry()) -> iodata().
edit_change(Entry) ->
    [<<"the change of ">>, beamtalk_workspace_changelog:entry_name(Entry)].

%% The new name that a rename gave.
-spec rename_target(beamtalk_workspace_changelog:entry()) -> binary().
rename_target(Rename) ->
    case beamtalk_workspace_changelog:entry_selector(Rename) of
        undefined -> beamtalk_workspace_changelog:entry_class(Rename);
        NewSelector -> NewSelector
    end.

-doc """
Undo every pending replacement of a class by a whole new text: load the source it
had before the first of them, and retire them. When its file was loaded between two of
them, that is the source from after the load, so that the class is not behind its file.
A change of its header and fields that was pending before that is part of the source and
stays pending. Live objects are treated as for any other new definition of their class.

A method edited after the redefinition has its own ChangeLog entry. When going
back would lose such an edit, the undo is refused with its name, because the edit
would be gone while its entry stayed pending. An edit that was itself undone since,
or that says what the earlier source says, does not stand in the way: its entries
are retired with the redefinitions. A method that was edited before the
redefinition and undone after it would come back, with no entry, so that is refused
with its name too. A class created, removed or renamed since is
refused as well, and so is one that a rename elsewhere rewrote.
""".
-spec restore_replaced_class(binary()) -> term().
restore_replaced_class(ClassNameBin) ->
    %% The entries are chosen and retired inside the edit: one queued behind it is
    %% live when it ends, so its entry must stay pending.
    Undone = beamtalk_repl_loader_support:edit_module_classes(
        [ClassNameBin],
        fun() ->
            maybe
                {ok, Seqs} ?=
                    beamtalk_repl_loader_methods:restore_class_source(ClassNameBin, fun() ->
                        earlier_definition(ClassNameBin)
                    end),
                {ok,
                    retire_entries(
                        ClassNameBin,
                        Seqs,
                        <<
                            " has its earlier definition back, but the ChangeLog entries could "
                            "not be retired (ChangeLog unreachable), so they may still show as "
                            "pending; revert the entry again to retry"
                        >>
                    )}
            end
        end,
        fun(Busy) -> {error, Busy} end
    ),
    case Undone of
        {ok, ok} ->
            class_object_for(ClassNameBin);
        {ok, {error, Error}} ->
            beamtalk_error:raise(Error);
        {error, Reason} ->
            beamtalk_error:raise(ensure_revert_error(Reason, ClassNameBin, undefined))
    end.

%% The source to go back to with its module and file, and the pending entries that undoes.
-spec earlier_definition(binary()) ->
    {ok, binary(), {binary() | undefined, binary() | undefined}, [non_neg_integer()]}
    | {error, #beamtalk_error{}}.
earlier_definition(ClassNameBin) ->
    maybe
        {ok, [First | _] = Replacements} ?= pending_replacements(ClassNameBin),
        Start = replacement_to_undo_from(Replacements),
        {ok, Earlier, {_Module, File} = Home} ?= undo_source(Start),
        ok ?= check_not_loaded_since(ClassNameBin, Earlier, File),
        Live = live_source(ClassNameBin),
        [] ?= [E || E <- touched_by_going_back(First, File), is_other_class(E, ClassNameBin)],
        Touched = touched_by_going_back(Start, File),
        [] ?= [E || E <- Touched, not is_edit_of_same_class(E)],
        {Undone, Edited} = lists:partition(
            fun beamtalk_workspace_changelog:entry_cancelled/1, Touched
        ),
        Lost = fun(Entries) ->
            different_methods(changed_since(lists:last(Replacements), Entries, Live), Live, Earlier)
        end,
        {edited, []} ?= {edited, Lost(Edited)},
        {undone, []} ?= {undone, Lost(Undone)},
        {ok, Earlier, Home,
            lists:usort([
                beamtalk_workspace_changelog:entry_seq(E)
             || E <- Replacements ++ Touched, is_pending(E)
            ])}
    else
        {edited, Methods} -> {error, later_edits_error(ClassNameBin, Methods)};
        {undone, Methods} -> {error, undone_since_error(ClassNameBin, Methods)};
        [_ | _] -> {error, no_longer_same_class_error(ClassNameBin)};
        {error, _} = Error -> Error
    end.

%% `Entries` without those made since `Replacement` that leave the method as that
%% definition has it, because they were undone: it goes away with the definition.
-spec changed_since(
    beamtalk_workspace_changelog:entry(), [beamtalk_workspace_changelog:entry()], binary()
) -> [beamtalk_workspace_changelog:entry()].
changed_since(Replacement, Entries, Live) ->
    case beamtalk_workspace_changelog:read_source_body(Replacement) of
        {ok, Text} ->
            Seq = beamtalk_workspace_changelog:entry_seq(Replacement),
            [
                E
             || E <- Entries,
                beamtalk_workspace_changelog:entry_seq(E) < Seq orelse
                    different_methods([E], Live, Text) =/= []
            ];
        {error, _} ->
            Entries
    end.

-spec undo_source(beamtalk_workspace_changelog:entry()) ->
    {ok, binary(), {binary() | undefined, binary() | undefined}} | {error, #beamtalk_error{}}.
undo_source(Entry) ->
    case beamtalk_workspace_changelog:read_undo_source(Entry) of
        {ok, _, _} = Found -> Found;
        {error, _} -> {error, no_prior_body_error()}
    end.

%% The last of a class's replacements that took its file away, or the first when none
%% did. The ones before it were made over by loading the file.
-spec replacement_to_undo_from([beamtalk_workspace_changelog:entry(), ...]) ->
    beamtalk_workspace_changelog:entry().
replacement_to_undo_from([First | _] = Replacements) ->
    HadFile = fun(E) -> beamtalk_workspace_changelog:entry_undo_source_file(E) =/= undefined end,
    case lists:filter(HadFile, Replacements) of
        [] -> First;
        [_ | _] = Taken -> lists:last(Taken)
    end.

%% A replaced class has no file. When it has one, that was loaded since, or a flush of
%% its rename gave it one, and going back to `Source` would not be going back to that
%% file. A class that has `Source` and `File` already is not behind: an undo that could
%% not retire its entries left it so.
-spec check_not_loaded_since(binary(), binary(), binary() | undefined) ->
    ok | {error, #beamtalk_error{}}.
check_not_loaded_since(ClassNameBin, Source, File) ->
    case beamtalk_repl_loader_changelog_entries:class_source_file(ClassNameBin) of
        nil ->
            ok;
        Loaded ->
            case Loaded =:= File andalso live_source(ClassNameBin) =:= Source of
                true ->
                    ok;
                false ->
                    {error,
                        loaded_since_error([<<"the new definition of ">>, ClassNameBin], Loaded)}
            end
    end.

%% `Change` names what is not undone.
-spec loaded_since_error(iodata(), binary()) -> #beamtalk_error{}.
loaded_since_error(Change, File) ->
    revert_state_error(
        iolist_to_binary([
            <<"revert: cannot undo ">>,
            Change,
            <<
                ": since then the class's file was loaded, or its rename was saved, and it "
                "belongs to "
            >>,
            File,
            <<". Load that file to go back to what it says">>
        ])
    ).

%% The pending replacements of a class, oldest first: a change of its header and fields
%% has a file. They may have been undone since the caller found one.
-spec pending_replacements(binary()) ->
    {ok, [beamtalk_workspace_changelog:entry(), ...]} | {error, #beamtalk_error{}}.
pending_replacements(ClassNameBin) ->
    Pending = [
        {beamtalk_workspace_changelog:entry_seq(E), E}
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:is_of_class(E, ClassNameBin),
        is_definition(E),
        beamtalk_workspace_changelog:entry_source_file(E) =:= undefined
    ],
    case lists:keysort(1, Pending) of
        [_ | _] = Sorted ->
            {ok, [E || {_Seq, E} <- Sorted]};
        [] ->
            {error,
                revert_state_error(
                    <<"revert: ", ClassNameBin/binary, " has no pending new definition to undo">>
                )}
    end.

%% The entries that loading the source from before `First` goes behind: those that
%% changed the class since, a rename of something it uses included. An edit that a
%% flush of one method has written since is no less lost from the running class, and
%% a change undone since, which that source still has, would come back.
-spec touched_by_going_back(beamtalk_workspace_changelog:entry(), binary() | undefined) ->
    [beamtalk_workspace_changelog:entry()].
touched_by_going_back(First, File) ->
    Seq = beamtalk_workspace_changelog:entry_seq(First),
    ClassNameBin = beamtalk_workspace_changelog:entry_class(First),
    Files = [
        F
     || F <- [File, beamtalk_workspace_changelog:entry_source_file(First)], F =/= undefined
    ],
    [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:changed_code_since(E, Seq),
        names(E, ClassNameBin) orelse beamtalk_workspace_changelog:rewrote(E, ClassNameBin, Files)
    ].

-spec is_definition(beamtalk_workspace_changelog:entry()) -> boolean().
is_definition(Entry) ->
    beamtalk_workspace_changelog:entry_kind(Entry) =:= 'class-def'.

-spec is_pending(beamtalk_workspace_changelog:entry()) -> boolean().
is_pending(Entry) ->
    not beamtalk_workspace_changelog:entry_flushed(Entry).

-spec is_edit_of_same_class(beamtalk_workspace_changelog:entry()) -> boolean().
is_edit_of_same_class(Entry) ->
    lists:member(
        beamtalk_workspace_changelog:entry_kind(Entry),
        ['class-def', instance, class, 'remove-method']
    ).

%% Whether the class of that name was another one before `Entry`. A rename that only
%% rewrote its source is none of these: the source to go back to has it.
-spec is_other_class(beamtalk_workspace_changelog:entry(), binary()) -> boolean().
is_other_class(Entry, ClassNameBin) ->
    names(Entry, ClassNameBin) andalso
        lists:member(
            beamtalk_workspace_changelog:entry_kind(Entry),
            ['new-class', 'remove-class', 'rename-class']
        ).

%% Whether `Entry` is about the class of that name, or took the name away from one.
-spec names(beamtalk_workspace_changelog:entry(), binary()) -> boolean().
names(Entry, ClassNameBin) ->
    beamtalk_workspace_changelog:entry_class(Entry) =:= ClassNameBin orelse
        beamtalk_workspace_changelog:entry_old_class(Entry) =:= ClassNameBin.

%% The methods that `Entries` edited and that loading `Earlier` over `Live` changes.
-spec different_methods([beamtalk_workspace_changelog:entry()], binary(), binary()) -> [binary()].
different_methods(Entries, Live, Earlier) ->
    lists:usort([
        edit_label(Selector, Side)
     || E <- Entries,
        Selector <- [beamtalk_workspace_changelog:entry_selector(E)],
        Selector =/= undefined,
        Side <- [beamtalk_workspace_changelog:entry_side(E)],
        ClassNameBin <- [beamtalk_workspace_changelog:entry_class(E)],
        method_text(Live, ClassNameBin, Selector, Side) =/=
            method_text(Earlier, ClassNameBin, Selector, Side)
    ]).

-spec live_source(binary()) -> binary().
live_source(ClassNameBin) ->
    case beamtalk_workspace_meta:get_class_source(ClassNameBin) of
        undefined -> <<>>;
        Source -> unicode:characters_to_binary(Source)
    end.

-spec method_text(binary(), binary(), binary(), instance | class) -> binary() | absent.
method_text(ClassSource, ClassNameBin, Selector, Side) ->
    case beamtalk_compiler:resolve_method_span(ClassSource, ClassNameBin, Selector, Side) of
        {ok, _Span, Text} -> string:trim(Text);
        {error, _Reason, _Message} -> absent
    end.

-spec edit_label(binary(), instance | class) -> binary().
edit_label(Selector, class) -> <<"class ", Selector/binary>>;
edit_label(Selector, instance) -> Selector.

-spec no_longer_same_class_error(binary()) -> #beamtalk_error{}.
no_longer_same_class_error(ClassNameBin) ->
    revert_state_error(
        iolist_to_binary([
            <<"revert: cannot undo the new definition of ">>,
            ClassNameBin,
            <<
                ": the class was removed, created or renamed since, or a rename of "
                "something it uses was made or undone. Undo that first, or define the "
                "class again as it should be"
            >>
        ])
    ).

-spec later_edits_error(binary(), [binary()]) -> #beamtalk_error{}.
later_edits_error(ClassNameBin, Edits) ->
    revert_state_error(
        iolist_to_binary([
            <<"revert: cannot undo the new definition of ">>,
            ClassNameBin,
            <<"; edits made since would be lost: ">>,
            lists:join(<<", ">>, Edits),
            <<". Undo those first, or define the class again with what you want to keep">>
        ])
    ).

-spec undone_since_error(binary(), [binary()]) -> #beamtalk_error{}.
undone_since_error(ClassNameBin, Methods) ->
    revert_state_error(
        iolist_to_binary([
            <<"revert: cannot undo the new definition of ">>,
            ClassNameBin,
            <<"; what was undone since would come back: ">>,
            lists:join(<<", ">>, Methods),
            <<". Define the class again as it should be">>
        ])
    ).

-spec remove_reverted_class(binary()) -> term().
remove_reverted_class(ClassNameBin) ->
    case beamtalk_repl_eval:remove_class(ClassNameBin) of
        {ok, _Module} ->
            nil;
        {error, Reason} ->
            beamtalk_error:raise(ensure_revert_error(Reason, ClassNameBin, undefined))
    end.

-doc """
Undo a `'remove-class'` entry (ADR 0113): recompile and reinstall the
whole class from `Body`, its source at the removal, reusing
the same `newClass:at:` install chokepoint `new-class` revert already uses
(ADR 0082) rather than a second whole-class-install mechanism.

`Entry`'s `sourceFile` — the removed class's own recorded absolute path — is
the reinstall target. A class removed with no recorded source file (a
dynamically-defined class with nothing on disk to begin with, `flushable:
false, not_flushable_reason: "dynamic"`) has nothing to reinstall *from*; this
is a loud structured error rather than a silent no-op, matching this module's
error contract elsewhere (never guess, never drop a revert silently).

Before reinstalling, `check_no_external_drift/3` compares the file currently
on disk at `File` against `OnDisk`, what it says when nobody has edited it since: a still-*pending* `'remove-class'` entry never touches disk
itself (Tier 2 removals only unlink on an explicit
`flushIncludingDestructive`), so in the common case the file this reads is
exactly what was there when the class was removed — unless someone edited it
out-of-band (another session, git, an editor) while the removal sat pending,
in which case reinstalling `Body` over that edit and retiring the entry
as "cleanly reverted" would silently discard it. The class's *live* source at removal
time also has the edits that were pending then, which `OnDisk` is without; pending
renames are applied to the file before it is compared (BT-6963). On
any mismatch, this raises a structured error and returns *before* reinstalling or
retiring — the class stays removed and the
original entry stays pending, exactly as if revert had never been called.
""".
-spec reinstall_reverted_class(
    binary(), binary(), binary(), binary() | undefined, beamtalk_workspace_changelog:entry()
) -> term().
reinstall_reverted_class(ClassNameBin, Body, OnDisk, File, Entry) ->
    case File of
        undefined ->
            beamtalk_error:raise(
                revert_state_error(
                    iolist_to_binary([
                        <<"revert: cannot recreate ">>,
                        ClassNameBin,
                        <<
                            "; its removal recorded no source file (a dynamically-defined "
                            "class has nothing on disk to reinstall from)"
                        >>
                    ])
                )
            );
        SourceFile ->
            case check_no_external_drift(SourceFile, OnDisk, ClassNameBin) of
                ok ->
                    reinstall_reverted_class_body(ClassNameBin, Body, SourceFile, Entry);
                {error, Err} ->
                    beamtalk_error:raise(Err)
            end
    end.

%% Actually recompile+reinstall and retire the original entry, once
%% `check_no_external_drift/3` has confirmed disk still matches `PrevBody`.
-spec reinstall_reverted_class_body(
    binary(), binary(), binary(), beamtalk_workspace_changelog:entry()
) ->
    term().
reinstall_reverted_class_body(ClassNameBin, PrevBody, SourceFile, Entry) ->
    case beamtalk_repl_loader_newclass:revert_remove_class(PrevBody, SourceFile) of
        {ok, _Objects} ->
            %% Mirrors `revert_removal/3`'s "undoing an add emits no new
            %% entry" symmetry: undoing this removal doesn't emit one
            %% either (`new_class_install/8`'s `no_log` mode), so the
            %% original `'remove-class'` entry must be retired here —
            %% otherwise it stays active/pending forever even though
            %% its effect has been undone (ADR 0113 review
            %% fix: a stale `'remove-class'` entry would misreport
            %% `skipped: destructive`/block a real future removal).
            retire_reverted_remove_class_entry(ClassNameBin, Entry);
        {error, Reason} ->
            beamtalk_error:raise(ensure_revert_error(Reason, ClassNameBin, undefined))
    end.

-doc """
Drift check for a pending `'remove-class'` entry's reinstall (ADR 0113 —
closes a gap where reverting a pending remove-class entry could silently
discard a concurrent out-of-band edit).

Reads `SourceFile` off disk and compares it byte-for-byte against `PrevBody`
(the entry's recorded whole-file `prev_source_ref` snapshot), the same
comparison mechanism `beamtalk_workspace_flush_sites:splice_with_prev/5` uses to
detect an `external_edit` conflict on the ordinary flush path — just applied
to a whole file instead of a byte span, since a `'remove-class'` entry
records the whole prior file rather than a span. Three outcomes:

  - disk bytes == `PrevBody`, or they are once the pending edits and renames of the
    file are applied (`beamtalk_workspace_renamed_text:pending_text/1`): no drift,
    `ok` — the file is exactly what it was when the class was removed, safe to
    reinstall over.
  - disk bytes differ: the on-disk content no longer matches the recorded
    pre-removal snapshot — an out-of-band edit (another session, git, an editor)
    landed while the removal sat pending, or the class had an edit that no flush can
    write. A structured error, so the caller can reconcile manually rather than risk
    losing either silently.
  - the file is missing or unreadable: it was deleted or replaced out-of-band
    (an even bigger divergence than an edit). Also a structured error — never
    silently treat "gone" as "safe to overwrite with the old snapshot".

Either error case returns *without* reinstalling or retiring the entry, so a
failed revert leaves the class removed and the original entry pending — the
caller (`reinstall_reverted_class/5`) never reaches the reinstall step.
""".
-spec check_no_external_drift(binary(), binary(), binary()) -> ok | {error, #beamtalk_error{}}.
check_no_external_drift(SourceFile, PrevBody, ClassNameBin) ->
    %% `binary_to_list/1` here mirrors `beamtalk_workspace_flush_sites:prepare_splice/2`'s
    %% / `prepare_remove_class/3`'s own `file:read_file(binary_to_list(File))`
    %% convention for a ChangeEntry's recorded `sourceFile` binary, rather than
    %% passing the binary straight through.
    case file:read_file(beamtalk_native_text:to_native(SourceFile)) of
        {ok, PrevBody} ->
            ok;
        {ok, _DiskBody} ->
            case beamtalk_workspace_renamed_text:pending_text(SourceFile) of
                {ok, PrevBody} -> ok;
                _ -> {error, drift_error(SourceFile, ClassNameBin)}
            end;
        {error, enoent} ->
            {error,
                revert_state_error(
                    iolist_to_binary([
                        <<"revert: cannot reinstall ">>,
                        ClassNameBin,
                        <<
                            "; its recorded source file no longer exists on disk (deleted "
                            "externally while the removal was pending): "
                        >>,
                        SourceFile
                    ])
                )};
        {error, Reason} ->
            {error,
                revert_state_error(
                    iolist_to_binary([
                        <<"revert: cannot reinstall ">>,
                        ClassNameBin,
                        <<"; its recorded source file could not be read (">>,
                        atom_to_binary(Reason, utf8),
                        <<"): ">>,
                        SourceFile
                    ])
                )}
    end.

-spec drift_error(binary(), binary()) -> #beamtalk_error{}.
drift_error(SourceFile, ClassNameBin) ->
    revert_state_error(
        iolist_to_binary([
            <<"revert: cannot reinstall ">>,
            ClassNameBin,
            <<
                "; its file's current on-disk content no longer matches "
                "the class's recorded pre-removal snapshot: "
            >>,
            SourceFile,
            <<
                ". This means either the file was edited externally "
                "(another session, git, an editor) while the removal was "
                "pending, or the class had an earlier patch that no flush "
                "can write. Reconcile the file manually "
                "before reverting, or use `Workspace changes clear` to "
                "discard this pending removal without reinstalling"
            >>
        ])
    ).

-doc """
Undo the change of a class's header and fields (BT-6973). A flushable entry records
the definition the file has, as a method patch does, so this undoes every pending
`'class-def'` entry of the class and retires them all: nothing is left to flush, and
an earlier `'new-class'` entry can be undone next. An entry that a flush does not
write records the definition it replaced, so only that one is undone.
""".
-spec revert_class_def(binary(), atom(), instance | class | undefined) -> term().
revert_class_def(ClassNameBin, SelectorAtom, TargetSide) ->
    Target = fun() -> class_def_target(ClassNameBin, SelectorAtom, TargetSide) end,
    Retire = fun(Seqs) ->
        retire_entries(
            ClassNameBin,
            Seqs,
            <<
                " has its old definition back, but the ChangeLog entry could not be "
                "retired (ChangeLog unreachable); it may still show as pending"
            >>
        )
    end,
    case beamtalk_repl_loader_redefine:revert(ClassNameBin, Target, Retire) of
        {ok, _Seqs, ok} ->
            class_object_for(ClassNameBin);
        {ok, _Seqs, {error, Error}} ->
            beamtalk_error:raise(Error);
        {error, Reason} ->
            beamtalk_error:raise(ensure_revert_error(Reason, ClassNameBin, undefined))
    end.

%% What to undo, looked up again inside the edit.
-spec class_def_target(binary(), atom(), instance | class | undefined) ->
    {ok, beamtalk_repl_loader_redefine:target()} | {error, term()}.
class_def_target(ClassNameBin, SelectorAtom, TargetSide) ->
    maybe
        {redefine_class, Previous, Entry} ?=
            beamtalk_workspace_changelog:find_revert_target(ClassNameBin, SelectorAtom, TargetSide),
        {ok, Definition} ?= beamtalk_workspace_changelog:read_source_body(Entry),
        Undone =
            case beamtalk_workspace_changelog:entry_flushable(Entry) of
                true ->
                    %% Not one from before a rename that this one was made after:
                    %% `Previous` has it.
                    Key = beamtalk_workspace_changelog:shadow_key(Entry),
                    [
                        E
                     || {EKey, E} <- beamtalk_workspace_changelog:with_shadow_keys(
                            beamtalk_workspace_changelog:active_entries()
                        ),
                        EKey =:= Key
                    ];
                false ->
                    [Entry]
            end,
        {ok, #{
            definition => Definition,
            previous => Previous,
            seqs => [beamtalk_workspace_changelog:entry_seq(E) || E <- Undone]
        }}
    else
        _ ->
            {error,
                revert_state_error(<<
                    "revert: the definition of ",
                    ClassNameBin/binary,
                    " was saved, undone or changed in the meantime, or its recorded text "
                    "could not be read. Look at the pending changes and try again"
                >>)}
    end.

-spec retire_reverted_remove_class_entry(binary(), beamtalk_workspace_changelog:entry()) ->
    term().
retire_reverted_remove_class_entry(ClassNameBin, Entry) ->
    Class = retire_reverted_entries(
        ClassNameBin,
        [beamtalk_workspace_changelog:entry_seq(Entry)],
        <<
            " was reinstalled, but its old removal entry could not be "
            "retired (ChangeLog unreachable); it may still show as "
            "pending until a future flush or manual cleanup"
        >>
    ),
    ok = beamtalk_repl_loader_renamed:restore_records(),
    Class.

%% Retire the ChangeLog entries `Seqs` of a revert that is already live and answer
%% the class object. `Failure` completes the message `revert: <class>...`.
-spec retire_reverted_entries(binary(), [non_neg_integer()], binary()) -> term().
retire_reverted_entries(ClassNameBin, Seqs, Failure) ->
    case retire_entries(ClassNameBin, Seqs, Failure) of
        ok -> class_object_for(ClassNameBin);
        {error, Error} -> beamtalk_error:raise(Error)
    end.

%% A failed ChangeLog write must not leave the entries silently pending although their
%% effect has been undone.
-spec retire_entries(binary(), [non_neg_integer()], binary()) -> ok | {error, #beamtalk_error{}}.
retire_entries(ClassNameBin, Seqs, Failure) ->
    case beamtalk_workspace_changelog:retire_entries(Seqs) of
        ok ->
            ok;
        {error, Reason} ->
            ?LOG_ERROR(
                "revert: change undone but its ChangeLog entries could not be retired",
                #{
                    class => ClassNameBin,
                    seqs => Seqs,
                    reason => Reason,
                    domain => [beamtalk, runtime]
                }
            ),
            {error, revert_state_error(iolist_to_binary([<<"revert: ">>, ClassNameBin, Failure]))}
    end.

-doc """
Undo a `'rename-class'`/`'rename-method'` entry (ADR 0114):
delegates the actual multi-site reverse-splice to `beamtalk_repl_loader_rewrite:
revert_rename_sites/2` (see that function's own doc for the full mechanism —
locating each site's current position, resolving its owning class, and, for
`'rename-class'`, restoring the class's registry identity), then retires the
original entry on success — mirroring `reinstall_reverted_class_body/4`'s
"undoing an add emits no new entry, so the original entry must be retired
here" convention for `'remove-class'`, since a rename revert is symmetric:
the reverted state IS the pre-rename state, nothing new needs recording.
""".
-spec revert_rename_entry(binary(), beamtalk_workspace_changelog:entry()) -> term().
revert_rename_entry(ClassNameBin, Entry) ->
    ok = refuse_half_written_rename(Entry),
    Seq = beamtalk_workspace_changelog:entry_seq(Entry),
    Pending = beamtalk_workspace_changelog:durable_pending(),
    MadeAfter = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        lists:any(
            fun(R) -> beamtalk_workspace_changelog:entry_seq(R) =:= Seq end,
            beamtalk_workspace_renamed_text:renames_before(E, Pending)
        )
    ],
    %% BT-6963: undoing a class rename moves nothing on disk, but a method rename made
    %% since names the class as it is now.
    LaterRenames = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_kind(Entry) =:= 'rename-class',
        beamtalk_workspace_changelog:entry_kind(E) =:= 'rename-method',
        beamtalk_workspace_changelog:entry_seq(E) > Seq,
        OldPath <- [beamtalk_workspace_changelog:entry_old_path(Entry)],
        beamtalk_workspace_renamed_text:renames_in(OldPath, [E]) =/= []
    ],
    ok = refuse_rename_with_later_edits(
        Entry, beamtalk_workspace_changelog:without_undone(MadeAfter) ++ LaterRenames
    ),
    ok = refuse_uses_of_undone_name(Entry),
    Retire = fun(RevertedClassBin) ->
        retire_reverted_rename_entry(RevertedClassBin, Entry, MadeAfter)
    end,
    case beamtalk_repl_loader_rewrite:revert_rename_sites(Entry, Retire) of
        {ok, RevertedClassBin} ->
            %% The class can have had the old name of another renamed class, which now leads
            %% to it and not to that one.
            ok = beamtalk_repl_loader_renamed:restore_records(),
            class_object_for(RevertedClassBin);
        {error, Reason} ->
            beamtalk_error:raise(ensure_revert_error(Reason, ClassNameBin, undefined))
    end.

%% The undo of a class rename takes the present name away, as a rename does with the old
%% one, so the same uses are in its way (BT-7028).
-spec refuse_uses_of_undone_name(beamtalk_workspace_changelog:entry()) -> ok.
refuse_uses_of_undone_name(Entry) ->
    Class = beamtalk_workspace_changelog:entry_class(Entry),
    case
        beamtalk_workspace_changelog:entry_kind(Entry) =:= 'rename-class' andalso
            beamtalk_workspace_changelog:entry_old_class(Entry) =/= Class
    of
        true ->
            ok = beamtalk_class_refactor:refuse_uses_outside_classes('revert:', Class),
            refuse_uses_not_renamed(Entry, Class);
        false ->
            ok
    end.

%% The undo changes back what the rename changed. A class that was loaded or edited since,
%% and uses the present name, is not part of that: its use would name no class. Nor is a use
%% from before the rename, left by an earlier class of that name (BT-7190). A load leaves no
%% entry, so the two can't be told apart, and the message is one that holds for both.
-spec refuse_uses_not_renamed(beamtalk_workspace_changelog:entry(), binary()) -> ok.
refuse_uses_not_renamed(Rename, Class) ->
    Old = beamtalk_workspace_changelog:entry_old_class(Rename),
    [_Definition | Sites] = beamtalk_workspace_changelog:entry_sites(Rename),
    %% The sites have the names from before the rename, and a use the present ones.
    Renames = [Rename | renames_since(Rename)],
    Changed = [
        lists:foldl(fun renamed_use/2, {Owner, Selector, Side}, Renames)
     || #{method := #{class := Owner, selector := Selector, side := Side}} <- Sites
    ],
    %% An older build did not record the methods: then it can't be told which use is new.
    Known = length(Changed) =:= length(Sites),
    case
        Known andalso lists:usort(beamtalk_class_refactor:class_uses('revert:', Class) -- Changed)
    of
        false ->
            ok;
        [] ->
            ok;
        Others ->
            beamtalk_error:raise(
                beamtalk_error:with_hint(
                    revert_state_error(
                        iolist_to_binary([
                            <<"Cannot undo the rename: ">>,
                            Class,
                            <<" is also used by ">>,
                            lists:join(<<", ">>, [use_text(Use) || Use <- Others]),
                            <<", which the rename did not change. Nothing was changed.">>
                        ])
                    ),
                    iolist_to_binary([
                        <<"If they mean this class, rename it back, which changes them too: `">>,
                        Class,
                        <<" renameTo: #">>,
                        Old,
                        <<"`. If not, take the name out of them first.">>
                    ])
                )
            )
    end.

-type use() :: {binary(), binary() | undefined, instance | class | undefined}.

%% The renames made after `Rename` that were not undone, saved ones included, oldest first.
-spec renames_since(beamtalk_workspace_changelog:entry()) ->
    [beamtalk_workspace_changelog:entry()].
renames_since(Rename) ->
    Seq = beamtalk_workspace_changelog:entry_seq(Rename),
    [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_seq(E) > Seq,
        beamtalk_workspace_kinds:rename(beamtalk_workspace_changelog:entry_kind(E)) =/= none,
        not beamtalk_workspace_changelog:entry_cancelled(E)
    ].

%% What the method or declaration is called after `Rename`.
-spec renamed_use(beamtalk_workspace_changelog:entry(), use()) -> use().
renamed_use(Rename, {Owner, Selector, Side} = Use) ->
    Class = beamtalk_workspace_changelog:entry_class(Rename),
    case beamtalk_workspace_changelog:entry_kind(Rename) of
        'rename-class' ->
            case beamtalk_workspace_changelog:entry_old_class(Rename) of
                Owner -> {Class, Selector, Side};
                _Other -> Use
            end;
        'rename-method' ->
            Renamed = {
                Class,
                beamtalk_workspace_changelog:entry_old_selector(Rename),
                beamtalk_workspace_changelog:entry_side(Rename)
            },
            case Renamed of
                Use -> {Owner, beamtalk_workspace_changelog:entry_selector(Rename), Side};
                _Other -> Use
            end
    end.

-spec use_text(use()) -> iodata().
use_text({Owner, undefined, _}) -> [<<"the declaration of ">>, Owner];
use_text({Owner, Selector, instance}) -> [Owner, <<">>">>, Selector];
use_text({Owner, Selector, class}) -> [Owner, <<" class>>">>, Selector].

%% BT-6910: a flush wrote the rename in some of its files and failed on another. An undo
%% changes no file, so the written ones would keep the new name with nothing pending.
-spec refuse_half_written_rename(beamtalk_workspace_changelog:entry()) -> ok.
refuse_half_written_rename(Rename) ->
    Sites =
        case beamtalk_workspace_changelog:entry_sites(Rename) of
            undefined -> [];
            All -> All
        end,
    case lists:usort([File || #{written := _, source_file := File} <- Sites]) of
        [] ->
            ok;
        Written ->
            beamtalk_error:raise(
                revert_state_error(
                    iolist_to_binary([
                        <<"revert: cannot undo the rename: it is already written in ">>,
                        lists:join(<<", ">>, Written),
                        <<
                            ", and not in all its files. Write the rest with `Workspace "
                            "flushIncludingDestructive`, then rename back"
                        >>
                    ])
                )
            )
    end.

%% BT-6910: an edit made after the rename applies to the renamed file. With the
%% rename undone it would have no place, so it has to be undone first.
-spec refuse_rename_with_later_edits(
    beamtalk_workspace_changelog:entry(), [beamtalk_workspace_changelog:entry()]
) -> ok.
refuse_rename_with_later_edits(_Rename, []) ->
    ok;
refuse_rename_with_later_edits(Rename, Edits) ->
    Names = lists:usort([beamtalk_workspace_changelog:entry_name(E) || E <- Edits]),
    beamtalk_error:raise(
        revert_state_error(
            iolist_to_binary([
                <<"revert: cannot undo the rename to ">>,
                rename_target(Rename),
                <<" while a later edit depends on it; undo that first: ">>,
                lists:join(<<", ">>, Names)
            ])
        )
    ).

-spec retire_reverted_rename_entry(
    binary(), beamtalk_workspace_changelog:entry(), [beamtalk_workspace_changelog:entry()]
) -> ok | {error, #beamtalk_error{}}.
retire_reverted_rename_entry(RevertedClassBin, Entry, MadeAfter) ->
    retire_entries(
        RevertedClassBin,
        [beamtalk_workspace_changelog:entry_seq(E) || E <- [Entry | MadeAfter]],
        <<
            " was reverted, but its old rename entry could not be "
            "retired (ChangeLog unreachable); it may still show as "
            "pending until a future flush or manual cleanup"
        >>
    ).

%% Undo the add of a method: remove it and retire its pending entries, as one edit.
%% A patch of the same method that another caller queued behind it is live when it
%% ends, so its entry must stay pending, and no other undo sees the method gone while
%% its entries are not retired.
%%
%% A method that is already gone from the class (an earlier undo whose retire
%% step failed, or a reload of the class from disk) only has its entries left to
%% retire, so undoing again finishes the job.
-spec remove_reverted_method(
    binary(), atom(), instance | class, beamtalk_workspace_changelog:entry()
) -> undone().
remove_reverted_method(ClassNameBin, SelectorAtom, Side, Entry) ->
    Seqs = undone_with(Entry),
    Removed = beamtalk_repl_loader_support:edit_module_classes(
        [ClassNameBin],
        fun() ->
            case beamtalk_repl_eval:remove_method(ClassNameBin, SelectorAtom, Side) of
                {ok, _ClassName} ->
                    retire_undone_add(ClassNameBin, SelectorAtom, Seqs);
                {error, {method_span_unresolved, selector_not_found, _Message}} ->
                    retire_undone_add(ClassNameBin, SelectorAtom, Seqs);
                {error, _} = Error ->
                    Error
            end
        end,
        fun(Busy) -> {error, Busy} end
    ),
    case Removed of
        ok ->
            {class_object_for(ClassNameBin), Seqs};
        {error, Reason} ->
            beamtalk_error:raise(ensure_revert_error(Reason, ClassNameBin, SelectorAtom))
    end.

%% The entries that undoing the add `Entry` takes back.
-spec undone_with(beamtalk_workspace_changelog:entry()) -> [non_neg_integer()].
undone_with(Entry) ->
    Target = beamtalk_workspace_changelog:shadow_key(Entry),
    HasFile = beamtalk_repl_loader_changelog_entries:has_project_file(
        beamtalk_workspace_changelog:entry_class(Entry)
    ),
    case HasFile of
        true -> beamtalk_workspace_changelog:pending_target_seqs(Target);
        false -> beamtalk_workspace_changelog:pending_seqs_since_defined(Target)
    end.

-spec retire_undone_add(binary(), atom(), [non_neg_integer()]) ->
    ok | {error, #beamtalk_error{}}.
retire_undone_add(ClassNameBin, SelectorAtom, Seqs) ->
    retire_entries(
        ClassNameBin,
        Seqs,
        iolist_to_binary([
            revert_target_suffix(SelectorAtom),
            <<
                " was removed, but its ChangeLog entries could not be "
                "retired (ChangeLog unreachable), so a flush would write it to "
                "disk; revert the entry again to retry"
            >>
        ])
    ).

%% Wrap a removal failure as a structured revert error. An already-structured
%% `#beamtalk_error{}` (e.g. from `remove_class/1`) passes through; a raw reason
%% becomes a `revert_install_error` so the caller always sees a clean error.
-spec ensure_revert_error(term(), binary(), atom() | undefined) -> #beamtalk_error{}.
ensure_revert_error(#beamtalk_error{} = Err, _ClassNameBin, _SelectorAtom) ->
    Err;
ensure_revert_error(Reason, ClassNameBin, SelectorAtom) ->
    revert_install_error(ClassNameBin, SelectorAtom, Reason).

-spec install_revert_patch(binary(), atom(), binary(), instance | class, human | agent) -> term().
install_revert_patch(ClassNameBin, SelectorAtom, PrevBody, Side, AuthorKind) ->
    %% Reverts are durable patches of whoever reverts that re-install the prior
    %% source on the original side. The install chokepoint emits the new
    %% ChangeEntry; the original entry is left in place for audit (ADR 0082,
    %% "Undo": revert is itself a patch, not a log mutation).
    case
        beamtalk_repl_eval:compile_method(
            ClassNameBin,
            SelectorAtom,
            {whole, bare_method(ClassNameBin, SelectorAtom, PrevBody)},
            durable,
            ?UNDO_AUTHOR,
            AuthorKind,
            Side
        )
    of
        {ok, _ClassName} ->
            class_object_for(ClassNameBin);
        {error, Reason} ->
            beamtalk_error:raise(revert_install_error(ClassNameBin, SelectorAtom, Reason))
    end.

%% The recorded prior body is the text of the file, which for a method defined
%% outside its class starts with `Thing >>' (BT-6940). An install takes the method
%% alone; the class and the side are its other arguments.
-spec bare_method(binary(), atom(), binary()) -> binary().
bare_method(ClassNameBin, SelectorAtom, PrevBody) ->
    case beamtalk_compiler:reshape_method_source(PrevBody, <<>>, undefined) of
        {ok, Method} ->
            Method;
        {error, _Reason, Message} ->
            beamtalk_error:raise(
                revert_install_error(ClassNameBin, SelectorAtom, {compile_error, Message})
            )
    end.

-spec class_object_for(binary()) -> term().
class_object_for(ClassNameBin) ->
    case safe_existing_atom(ClassNameBin) of
        undefined ->
            nil;
        Atom ->
            case beamtalk_runtime_api:class_exists(Atom) of
                false ->
                    nil;
                true ->
                    beamtalk_class_object:new(Atom)
            end
    end.

-spec safe_existing_atom(binary()) -> atom() | undefined.
safe_existing_atom(Bin) ->
    case beamtalk_text:to_existing_atom(Bin) of
        {ok, Atom} -> Atom;
        error -> undefined
    end.

-spec revert_type_error(binary()) -> #beamtalk_error{}.
revert_type_error(Message) ->
    Err0 = beamtalk_error:new(type_error, 'ChangeLog'),
    Err1 = beamtalk_error:with_selector(Err0, 'revert:'),
    beamtalk_error:with_message(Err1, Message).

-spec revert_kind_error(binary()) -> #beamtalk_error{}.
revert_kind_error(Message) ->
    Err0 = beamtalk_error:new(unsupported_revert_kind, 'ChangeLog'),
    Err1 = beamtalk_error:with_selector(Err0, 'revert:'),
    beamtalk_error:with_message(Err1, Message).

-spec revert_state_error(binary()) -> #beamtalk_error{}.
revert_state_error(Message) ->
    Err0 = beamtalk_error:new(revert_not_possible, 'ChangeLog'),
    Err1 = beamtalk_error:with_selector(Err0, 'revert:'),
    beamtalk_error:with_message(Err1, Message).

-spec revert_install_error(binary(), atom() | undefined, term()) -> #beamtalk_error{}.
revert_install_error(ClassNameBin, SelectorAtom, {revert_site_drifted, Changed, _} = Reason) ->
    Err0 = beamtalk_error:new(revert_install_failed, 'ChangeLog'),
    Err1 = beamtalk_error:with_selector(Err0, 'revert:'),
    Err2 = beamtalk_error:with_message(
        Err1,
        iolist_to_binary([
            <<"revert: could not undo change for ">>,
            ClassNameBin,
            revert_target_suffix(SelectorAtom),
            <<": the source of ">>,
            Changed,
            <<" was changed or renamed since. Nothing was changed.">>
        ])
    ),
    Err3 = beamtalk_error:with_details(Err2, #{reason => Reason}),
    beamtalk_error:with_hint(
        Err3,
        iolist_to_binary([
            <<"Undo the later changes and renames of ">>, Changed, <<" first, then this one.">>
        ])
    );
revert_install_error(ClassNameBin, SelectorAtom, Reason) ->
    Err0 = beamtalk_error:new(revert_install_failed, 'ChangeLog'),
    Err1 = beamtalk_error:with_selector(Err0, 'revert:'),
    Msg = iolist_to_binary([
        <<"revert: could not undo change for ">>,
        ClassNameBin,
        revert_target_suffix(SelectorAtom)
    ]),
    Err2 = beamtalk_error:with_message(Err1, Msg),
    beamtalk_error:with_details(Err2, #{reason => Reason}).

%% `>>selector` suffix for a method target, or empty for a class-level target
%% (new-class revert, where there is no selector).
-spec revert_target_suffix(atom() | undefined) -> binary().
revert_target_suffix(undefined) -> <<>>;
revert_target_suffix(SelectorAtom) -> <<">>", (atom_to_binary(SelectorAtom, utf8))/binary>>.
