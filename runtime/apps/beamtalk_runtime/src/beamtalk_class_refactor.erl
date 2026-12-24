%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_refactor).

%%% **DDD Context:** Object System Context

-moduledoc """
Class-level live-refactoring primitives: method removal, class rename and
live method patch.

These back the `Behaviour` refactoring primitives declared in
`stdlib/src/behaviour.bt` and are emitted by name from
`beamtalk-codegen`'s `primitives/behaviour.rs`. They were split out of
`beamtalk_behaviour_intrinsics` (BT-4703), whose identity is class
introspection; the code moved verbatim.

| Erlang function                | Primitive                                              |
|--------------------------------|--------------------------------------------------------|
| classRemoveSelector/2          | `removeSelector:` (ADR 0112 Phase 2)                   |
| classRemoveSelectorIfAbsent/3  | `removeSelector:ifAbsent:` (ADR 0112 Phase 2)          |
| classRenameTo/2                | `renameTo:` (ADR 0114 Phase 2)                         |
| install_class_rename/3         | identity-move-then-retire step of `renameTo:`; also called by `beamtalk_repl_loader` for the `'rename-class'` revert (ADR 0114 Phase 4) |
| classCompileSource/3           | `compile:source:` (ADR 0082 Phase 1)                   |
| classTryCompileSource/3        | `tryCompile:source:` (ADR 0082 Phase 1)                |
| classPrecheckCompileSource/3   | `precheckCompile:source:` (ADR 0105 Phase 3)           |

## Dependencies

* `beamtalk_refactor_support` — reentrancy/capability guards and the
  removal change-log helpers shared with `beamtalk_behaviour_intrinsics`
  and `beamtalk_selector_refactor`.
* **Workspace layer.** The runtime application cannot depend on
  `beamtalk_workspace` or `beamtalk_compiler` at compile time (they sit
  above it). Calls into the registered workspace callback module `beamtalk_workspace_callback_impl` (`rewrite_sites/2`,
  `validate_sites/2`, `emit_rewrite_change_entry/2`, `remove_method/4`,
  `emit_remove_change_entry/6`,
  `compile_method/7`, `precheck_method/4`) go through
  `beamtalk_workspace_callback`, which xref sees and which answers
  `{error, no_workspace}` when no workspace is running. The remaining
  dynamic `erlang:apply/3` calls (invisible to `rebar3 xref`) are
  `beamtalk_repl_loader_changelog_entries:class_source_file/1`,
  `beamtalk_repl_loader_support:project_declarations/0`,
  `beamtalk_workspace_meta:get_class_source/1` and
  `beamtalk_compiler:resolve_class_span/2` / `resolve_method_span/4` /
  `find_declaration_uses/4` / `find_uses_outside_classes/2`. The
  same indirection is used by `beamtalk_selector_refactor` and
  `beamtalk_refactor_support`.

## Exports used by `beamtalk_selector_refactor`

`class_source_file_for/1`, `current_class_source/1`, `method_token_span/4`,
`refuse_if_protocol_provided/4`, `removal_target/1`, `rewrite_class_sites/5`
and `selector_not_found_error/2` are exported only because method rename
(`beamtalk_selector_refactor`) reuses the class-rename site-rewrite pipeline
and the removal target/refusal helpers; they are not part of any
Beamtalk-visible surface.

`ensure_valid_class_name/2` is exported for the workspace `rename-class` op,
which checks the new name before it turns it into an atom (BT-5728), and
`refuse_uses_outside_classes/2` for the undo of a class rename (BT-7028).
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    classRemoveSelector/2,
    classRemoveSelector/3,
    classRemoveSelectorIfAbsent/3,
    classRenameTo/2,
    classRenameTo/3,
    refuse_uses_outside_classes/2,
    class_uses/2,
    %% ADR 0114 Phase 4: `Workspace changes revert:`'s `'rename-class'` undo needs the
    %% SAME identity-move-then-retire sequence `classRenameTo/2`'s own forward path
    %% uses (`beamtalk_repl_loader:finish_rename_class_revert/1` calls this directly;
    %% `beamtalk_workspace` depends on `beamtalk_runtime` at compile time, so no
    %% `erlang:apply/3` indirection is needed) rather than duplicating its
    %% whereis/stop/purge sequence.
    install_class_rename/3,
    %% The same revert's post-move rewrite and its partial-state error, so a
    %% failure after the identity moved back is reported as the forward path
    %% reports it (BT-5777).
    rewrite_after_identity_move/4,
    rename_partial_failure_error/3,
    classCompileSource/3,
    classTryCompileSource/3,
    classPrecheckCompileSource/3,
    %% Shared with beamtalk_selector_refactor (see moduledoc).
    class_source_file_for/1,
    current_class_source/1,
    declaration_uses/2,
    method_token_span/4,
    refuse_if_protocol_provided/4,
    removal_target/1,
    rewrite_class_sites/5,
    selector_not_found_error/2,
    %% Shared with the workspace `rename-class` op (BT-5728).
    ensure_valid_class_name/2,
    %% The class-name rule, pinned to the compiler's by a shared fixture.
    is_valid_class_name/1
]).

-doc """
Remove `Selector` from the receiver, raising if it is not defined locally.

Backs `@primitive "classRemoveSelector"` (`Behaviour>>removeSelector:`). Side
follows `classIncludesSelector/2`'s own convention: a `Self` that is a
metaclass object (i.e. `Counter class removeSelector: #foo`) touches the
class-side method table; any other `Self` (`Counter removeSelector: #foo`)
touches the instance-side table.

Resolution follows the order dispatch uses: a class-side runtime fun (ADR
0084) before the compiled method, else the local method table. Removing a
locally-defined override
re-exposes whatever the superclass chain supplies with no restart needed
(ADR 0032's chain-walk dispatch does the work; nothing here invalidates a
cache because there isn't one).

Installs unconditionally — no receiver-side stdlib/sealed refusal, unlike
`classRemoveFromSystemByName/1`. What varies is whether the change is
flushable to disk (a later concern, ADR 0112 Phase 3), not whether it takes
effect in memory — the same "flushability, not refusal" rule
`classCompileSource/3` already follows for stdlib/dynamic/dependency classes.

Raises a `selector_not_found` `#beamtalk_error{}` — deliberately not
`does_not_understand` (see the ADR's *Error behaviour on absent selector*) —
when the selector resolves nowhere.

A class object stands for its class name (BT-6443). When no class holds the name
(the class crashed and was removed, or was removed on purpose) this raises a
structured `class_not_found` naming the class, never `noproc` and never a silent
no-op. When a class holds the name now (a new one after a redefine) it acts on that
class.
""".
-spec classRemoveSelector(beamtalk_class_object:t(), atom()) -> beamtalk_class_object:t().
classRemoveSelector(Self, Selector) ->
    classRemoveSelector(Self, Selector, beamtalk_refactor_support:current_author_context()).

-doc """
`classRemoveSelector/2` for an author the caller already holds (ADR 0157): the
REPL `remove-method` op names its request's author and passes it, instead of
stamping the process dictionary. `classRemoveSelector/2` resolves the calling
process's author once and calls this.
""".
-spec classRemoveSelector(beamtalk_class_object:t(), atom(), beamtalk_refactor_support:author()) ->
    beamtalk_class_object:t().
classRemoveSelector(Self, Selector, Author) ->
    case remove_selector(Self, Selector, Author) of
        removed -> Self;
        absent -> beamtalk_error:raise(selector_not_found_error(Self, Selector))
    end.

-doc """
Remove `Selector` from the receiver like `classRemoveSelector/2`, but
evaluate `AbsentBlock` instead of raising when the selector resolves nowhere.

Backs `@primitive "classRemoveSelectorIfAbsent"`
(`Behaviour>>removeSelector:ifAbsent:`). `AbsentBlock` arrives as an ordinary
compiled Block value — a 0-arity Erlang fun (Beamtalk blocks compile to
funs; see `block.bt`) — called directly here, exactly as
`beamtalk_actor.erl`'s `onExit:` callback calls its own block argument.

Unlike a block argument received by a *locally-defined* class method (which
runs inside that class's own gen_server call, per AGENTS.md's "Blocks into
class methods" rule), this primitive — like every `Behaviour` tower
primitive — is itself reached via the Class -> Behaviour chain-walk
fallthrough (`beamtalk_dispatch:lookup/5`) when sent to a class object,
which runs in the *sender's* process, not the receiver's. `AbsentBlock`
therefore runs there too: messaging the receiver class back from inside it
is an ordinary cross-process send, not a re-entrant one — verified
empirically (`tests/repl-protocol/cases/remove_selector.btscript`) rather
than assumed from the general class-method-block rule, which does not apply
to this call shape.

Returns the receiver on success, or `AbsentBlock`'s value on absence.
""".
-spec classRemoveSelectorIfAbsent(beamtalk_class_object:t(), atom(), fun(() -> term())) ->
    beamtalk_class_object:t() | term().
classRemoveSelectorIfAbsent(Self, Selector, AbsentBlock) ->
    Author = beamtalk_refactor_support:current_author_context(),
    case remove_selector(Self, Selector, Author) of
        removed -> Self;
        absent -> AbsentBlock()
    end.

%% Shared resolution + removal for classRemoveSelector/2 and
%% classRemoveSelectorIfAbsent/3. Resolves `Selector` against whichever table
%% currently supplies dispatch for it on `Self`'s side — a class-side runtime
%% fun first, local method table second — removes
%% it there, and reports whether anything was found. A removal that resolves
%% but then fails unexpectedly (e.g. a local-method recompile error) raises
%% directly rather than returning through this function, so its return type
%% only distinguishes "removed" from "nothing to remove here".
-spec remove_selector(
    beamtalk_class_object:t(), atom(), beamtalk_refactor_support:author()
) -> removed | absent.
remove_selector(Self, Selector, Author) ->
    {Side, ClassName} = removal_target(Self),
    case Side =:= instance andalso beamtalk_protocol_registry:is_protocol(ClassName) of
        true -> remove_protocol_selector(ClassName, Selector, Author);
        false -> remove_class_selector(Self, ClassName, Side, Selector, Author)
    end.

%% ADR 0127 §11: `Describable removeSelector: #sel` removes a protocol's
%% PROVISION (a required signature is not removable this way — that is a
%% protocol-definition edit) and re-expands its users through the same
%% two-stage, all-or-nothing fan-out a protocol file reload uses. The
%% workspace loader performs it (and raises its structured refusal for a
%% stdlib protocol or a user that can no longer compile); this side only
%% decides present-vs-absent.
-spec remove_protocol_selector(atom(), atom(), beamtalk_refactor_support:author()) ->
    removed | absent.
remove_protocol_selector(ClassName, Selector, Author) ->
    case lists:member(Selector, beamtalk_protocol_registry:provided_methods(ClassName)) of
        false ->
            absent;
        true ->
            remove_local_method(ClassName, Selector, instance, Author),
            removed
    end.

-spec remove_class_selector(
    beamtalk_class_object:t(),
    atom(),
    instance | class,
    atom(),
    beamtalk_refactor_support:author()
) -> removed | absent.
remove_class_selector(Self, ClassName, Side, Selector, Author) ->
    %% ADR 0142 §2 (BT-4299): a class-side removal is a class-metadata write;
    %% erase the derived direct-call flag before it becomes visible.
    case Side of
        class -> beamtalk_class_shadow_flags:invalidate(ClassName);
        instance -> ok
    end,
    remove_runtime_or_local_selector(Self, ClassName, Side, Selector, Author).

%% BT-4438: a class-side removal checks the
%% class's ADR 0084 runtime fun (a ClassBuilder `classMethods:` fun) before its compiled
%% method -- the order `beamtalk_class_dispatch:apply_class_method_body/7`
%% resolves them in. The registrar drops the fun and answers `absent`
%% if the fun went in the meantime, in which case the compiled method (if
%% any) is the next thing to remove.
-spec remove_runtime_or_local_selector(
    beamtalk_class_object:t(),
    atom(),
    instance | class,
    atom(),
    beamtalk_refactor_support:author()
) -> removed | absent.
remove_runtime_or_local_selector(Self, ClassName, class, Selector, Author) ->
    case beamtalk_refactor_support:has_runtime_class_fun(ClassName, Selector) of
        true ->
            case beamtalk_object_class:remove_class_method(ClassName, Selector) of
                removed -> removed;
                absent -> remove_local_selector(Self, ClassName, class, Selector, Author)
            end;
        false ->
            remove_local_selector(Self, ClassName, class, Selector, Author)
    end;
remove_runtime_or_local_selector(Self, ClassName, instance, Selector, Author) ->
    remove_local_selector(Self, ClassName, instance, Selector, Author).

-spec remove_local_selector(
    beamtalk_class_object:t(), atom(), instance | class, atom(), beamtalk_refactor_support:author()
) -> removed | absent.
remove_local_selector(Self, ClassName, Side, Selector, Author) ->
    case beamtalk_behaviour_intrinsics:compiled_includes_selector(Self, Selector) of
        true ->
            ok = refuse_if_protocol_provided(ClassName, Side, Selector, remove),
            remove_local_method(ClassName, Selector, Side, Author),
            removed;
        false ->
            absent
    end.

%% ADR 0127 §11: `DateTime removeSelector: #max:` where `max:` is
%% trait-provided is an error naming the trait and the `excluding:` escape
%% hatch — flattening put the provision in the class's own module, but it is
%% still conceptually the trait's, and a silent drop would desync the class
%% from what its `uses:` line promises. `renameSelector:to:` refuses the same
%% selector for the symmetric reason (ADR 0114/0127 §12): the site closure
%% for a trait-provided selector spans every user, which a single-class
%% rename cannot safely rewrite.
%%
%% Keyed off `beamtalk_xref:method_origin/3` (`provenance := protocol,
%% origin`, ADR 0127 §12) rather than a separate check — the same row
%% `CompiledMethod origin` reads. Codegen stamps `'provenance' => 'protocol'`
%% and `'origin'` on every flattened `uses:` provision (`xref.rs`), so this
%% refusal fires for real compiled classes; `rename_selector_test.bt`
%% covers it end-to-end against `DateTime` (`uses: Comparable`), and the
%% EUnit tests install a `protocol`-provenance row directly.
%%
%% Does NOT cover the second §11 case — removing a class's own override that
%% would *re-expose* a hidden provision failing §3a — which needs per-class
%% knowledge of which provisions an override shadowed. That bookkeeping does
%% not exist at runtime yet (tracked as a follow-up; see this issue's
%% completion notes).
-spec refuse_if_protocol_provided(atom(), instance | class, atom(), remove | rename) -> ok.
refuse_if_protocol_provided(ClassName, Side, Selector, Op) ->
    case beamtalk_xref:method_origin(ClassName, Side =:= class, Selector) of
        nil ->
            ok;
        Protocol ->
            beamtalk_error:raise(
                protocol_provided_selector_error(ClassName, Selector, Protocol, Op)
            )
    end.

-spec protocol_provided_selector_error(atom(), atom(), atom(), remove | rename) ->
    #beamtalk_error{}.
protocol_provided_selector_error(ClassName, Selector, Protocol, Op) ->
    SelectorBin = atom_to_binary(Selector, utf8),
    ProtocolBin = atom_to_binary(Protocol, utf8),
    Error0 = beamtalk_error:new(protocol_provided_selector, ClassName, Selector),
    Error1 = beamtalk_error:with_message(
        Error0,
        iolist_to_binary([
            beamtalk_primitive:symbol_literal(SelectorBin),
            <<" is provided by trait ">>,
            ProtocolBin,
            <<" on ">>,
            atom_to_binary(ClassName, utf8)
        ])
    ),
    beamtalk_error:with_hint(Error1, protocol_provided_selector_hint(SelectorBin, ProtocolBin, Op)).

-spec protocol_provided_selector_hint(binary(), binary(), remove | rename) -> binary().
protocol_provided_selector_hint(SelectorBin, ProtocolBin, remove) ->
    iolist_to_binary([
        <<"exclude it with uses: ">>,
        ProtocolBin,
        <<" excluding: #(#">>,
        SelectorBin,
        <<") or remove it from the trait">>
    ]);
protocol_provided_selector_hint(SelectorBin, ProtocolBin, rename) ->
    iolist_to_binary([
        <<"rename #">>,
        SelectorBin,
        <<" on protocol ">>,
        ProtocolBin,
        <<" itself; every class using it shares this one definition">>
    ]).

%% `Self`'s removal side and the name of the class its name stands for now
%% (`beamtalk_refactor_support:current_class/1`; `class_not_found` when no class holds it,
%% BT-6443). A metaclass-tagged receiver (`Counter class removeSelector: #foo`) is class-side;
%% any other class object (`Counter removeSelector: #foo`) is instance-side.
-spec removal_target(beamtalk_class_object:t()) -> {instance | class, atom()}.
removal_target(Self) ->
    Side =
        case Self of
            _ when ?IS_METACLASS_OBJECT(Self) -> class;
            _ -> instance
        end,
    {Side, beamtalk_refactor_support:current_class(Self)}.

%% Remove `Selector` from `ClassName`'s own method table via
%% the existing revert-of-add removal mechanism (ADR 0082, generalized
%% by ADR 0112 rather than duplicated — see the ADR's *Implementation*
%% section), with the stdlib gate relaxed (the `allow_stdlib` policy)
%% since `removeSelector:` installs unconditionally. Routed via
%% `beamtalk_workspace_callback` (no compile-time dependency on `beamtalk_workspace`).
%% Raises `no_workspace` when no workspace is running on this node, and a
%% structured `runtime_error` if the removal itself fails (recompile error). Best-effort logs a
%% `"remove-method"` ChangeLog entry after a successful removal (ADR 0112
%% Phase 3) — see log_local_removal/5.
-spec remove_local_method(atom(), atom(), instance | class, beamtalk_refactor_support:author()) ->
    ok.
remove_local_method(ClassName, Selector, Side, Author) ->
    ok = beamtalk_capability:require_workspace('removeSelector:', ClassName),
    ClassNameBin = atom_to_binary(ClassName, utf8),
    %% The removal takes the text away that an undo needs.
    Before = beamtalk_workspace_callback:method_text_before(ClassNameBin, Selector, Side),
    case beamtalk_workspace_callback:remove_method(ClassNameBin, Selector, Side, allow_stdlib) of
        {ok, _} ->
            log_local_removal(ClassNameBin, Selector, Side, Before, Author),
            ok;
        {error, no_workspace} ->
            %% The workspace stopped after the require_workspace guard above.
            beamtalk_capability:raise_no_workspace('removeSelector:', ClassName);
        {error, #beamtalk_error{} = Structured} ->
            %% A refusal the workspace already worded (e.g. a stdlib protocol,
            %% a protocol edit rejected by its users' recompile).
            beamtalk_error:raise(Structured);
        {error, Reason} ->
            Error0 = beamtalk_error:new(runtime_error, ClassName, Selector),
            Msg = beamtalk_error:format_text("Could not remove method: ~tp", [
                Reason
            ]),
            beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg))
    end.

%% Best-effort ChangeLog append after a successful local-method removal (ADR
%% 0112 Phase 3) — the install already succeeded above, so a logging
%% failure must never raise to the caller. `emit_remove_change_entry/6`
%% never raises; it answers `{warning, Text}` for a failed append, which becomes
%% an eval warning (`beamtalk_refactor_support:note_changelog_result/1`). A
%% `{error, no_workspace}` answer (the workspace stopped right after the removal
%% above) is ignored.
-spec log_local_removal(
    binary(),
    atom(),
    instance | class,
    map() | {error, no_workspace},
    beamtalk_refactor_support:author()
) -> ok.
log_local_removal(ClassNameBin, Selector, Side, Before, {Author, AuthorKind}) when
    is_map(Before)
->
    beamtalk_refactor_support:note_changelog_result(
        beamtalk_workspace_callback:emit_remove_change_entry(
            ClassNameBin, Selector, Side, Before, Author, AuthorKind
        )
    );
log_local_removal(ClassNameBin, Selector, Side, {error, no_workspace}, Author) ->
    log_local_removal(ClassNameBin, Selector, Side, #{}, Author).

-doc """
Rename the receiver class to `NewName`, rewriting every in-project reference
site, in methods (`SystemNavigation referencesTo:`) and in class declarations
(`declaration_uses/2`), and re-registering it under `NewName` in memory.

Backs `@primitive "classRenameTo"` (`Behaviour>>renameTo:`), modelled on
`classRemoveSelector/2`'s shape immediately above: resolve the target,
validate, mutate, best-effort log, return the receiver. Unlike
`removeSelector:`'s "flushable, not refusal" rule, this primitive follows
ADR 0114 § "Refusal vs flushability"'s per-operation table — a stdlib or
dependency class is refused BEFORE any memory mutation (the xref index only
covers in-project source, so site discovery for either could never be
complete), while a dynamic (`ClassBuilder`) class is allowed with
`flushable: false` (`"dynamic"`), same as a project class's disk half
(out of scope here — this primitive is in-memory only).

## Ordering

1. Resolve `OldName` from the receiver's live class-object state (mirrors
   `className/1` — never trust `Self`'s own possibly-stale `class` field).
2. Collision refusal: `NewName` already a loaded class — raised before any
   other check, cheapest and most fundamental ("nothing about this call can
   proceed").
3. Stdlib/dependency refusal, reusing `capture_class_removal_snapshot/1`'s
   existing flushability classification (no new stdlib/dependency/dynamic
   detection logic — see that function's own doc). Still read-only.
4. Site discovery (`discover_rename_sites/4`) — read-only: computes the
   union of `referencesTo:` and the uses in class declarations translated into
   `beamtalk_repl_loader_rewrite:rewrite_site()` maps, plus the class's own
   declaration-header span as the definition site. It runs again
   inside the rename's edit, and the mutation works on what it found there
   (BT-5798, BT-5824).
5. Mutate: for an ordinary (project) class, `rewrite_sites/2` (the shared
   mechanism) installs every site transactionally and that same
   install is what publishes the new name, so `install_class_rename/3` only
   retires the old registry identity afterward. For a dynamic class, the
   two mutations are unrelated calls into different subsystems with no
   shared rollback, so `do_rename_and_rewrite/5` validates the rewrite
   FIRST (`validate_class_sites/4`, non-mutating), moves the registry
   identity from `OldName` to `NewName` second (`install_class_rename/3` —
   see its own doc for the dynamic-vs-compiled split), and only then
   performs the real rewrite — see `do_rename_and_rewrite/5`'s own doc for
   why. Either way the mutation is one edit of the workspace's single writer, so a
   refusal of the edit moves nothing and raises the workspace's busy error
   (BT-5777, BT-5824), and it works on the sites found inside it (BT-5798,
   BT-5824). Once a dynamic class's identity has
   moved, every failure of the rewrite is reported as a partial rename.
6. Best-effort ChangeLog append (`log_class_rename/4`), mirroring
   `log_local_removal/3`'s placement — the rename is already live in memory
   by this point, so a logging failure must never surface to the caller.

Raises a structured `#beamtalk_error{}` for the collision/stdlib/dependency
refusals, for a busy site class (the workspace's busy error), and for a
`rewrite_sites/2` failure (validation or partial install); returns the receiver, re-pointed at the newly-installed class
object, on success.
""".
-spec classRenameTo(beamtalk_class_object:t(), atom()) -> beamtalk_class_object:t().
classRenameTo(Self, NewName) when is_atom(NewName) ->
    classRenameTo(Self, NewName, beamtalk_refactor_support:current_author_context()).

-doc """
`classRenameTo/2` for an author the caller already holds (ADR 0157): the REPL
`rename-class` op passes its request's author. The ChangeLog entry is written
inside the rename's edit, which runs in an install job, so the author
is a value closed over here and never read from a process dictionary there.
""".
-spec classRenameTo(beamtalk_class_object:t(), atom(), beamtalk_refactor_support:author()) ->
    beamtalk_class_object:t().
classRenameTo(Self, NewName, Author) when is_atom(NewName) ->
    %% By name (BT-6468): the class the object's name holds now, `class_not_found` when
    %% none does.
    OldName = beamtalk_refactor_support:current_class(Self),
    ok = beamtalk_refactor_support:require_class_capability(
        'renameTo:', OldName, [<<"renameTo: #">>, atom_to_binary(NewName, utf8)]
    ),
    ok = ensure_rename_collision_free(OldName, NewName),
    %% Refused before it waits for other edits; the rename itself reads this again inside
    %% its edit, as an edit or a flush that runs first may move the class's file.
    _ = renamable_class(OldName),
    ok = ensure_valid_class_name(OldName, NewName),
    NewNameBin = atom_to_binary(NewName, utf8),
    do_rename_and_rewrite(OldName, atom_to_binary(OldName, utf8), NewName, NewNameBin, Author).

%% The workspace's classification of a class that may be renamed. Only the workspace can
%% tell a stdlib, dependency or dynamic class; without it a stdlib class would look
%% "dynamic" and be renamed, so this fails closed.
-spec renamable_class(atom()) -> map().
renamable_class(OldName) ->
    case beamtalk_refactor_support:classify_class(atom_to_binary(OldName, utf8)) of
        {ok, Classification} ->
            ok = ensure_class_renamable(OldName, Classification),
            Classification;
        {error, no_workspace} ->
            beamtalk_capability:raise_no_workspace('renameTo:', OldName);
        {error, {classify_failed, _}} ->
            %% Unknown stdlib/dependency/dynamic status: refuse rather than guess.
            beamtalk_error:raise(
                beamtalk_error:with_message(
                    beamtalk_error:new(runtime_error, OldName, 'renameTo:'),
                    <<"Cannot rename: the workspace failed to classify the class (see the log); refusing rather than guessing whether it is a stdlib or dependency class">>
                )
            )
    end.

%% Ordering for a DYNAMIC class differs from an ordinary one (review
%% feedback on PR #3523): a dynamic class's registry-identity move
%% (`install_class_rename/3` -> `beamtalk_object_class:rename/2`) is a
%% SEPARATE call from its reference-site rewrite — `rewrite_class_sites/4`
%% only ever touches OTHER classes' files for a dynamic class, since it has
%% no source of its own to fold into that transaction. Committing either
%% mutation before confirming the OTHER would succeed risks the same class
%% of half-applied state either way round: identity-move-first leaves
%% referencing files un-rewritten if the rewrite then fails (a real,
%% reachable case — `validation_failed`/`invalid_or_overlapping_span`/
%% `workspace_unavailable`, not just the TOCTOU registration race the
%% comment on `install_class_rename/3` describes); rewrite-first leaves
%% referencing files pointing at a name the class never adopted if the
%% identity move then fails. Neither mutation has a rollback, so the fix
%% is to validate the rewrite FIRST via `validate_class_sites/4` (the same
%% non-mutating compile-only check `rewrite_sites/2` itself runs before its
%% own install pass, exposed standalone for exactly this cross-subsystem
%% ordering need) — only once that passes does the identity move run,
%% and only then the real (now expected-to-succeed) rewrite. A rewrite
%% failure at that final step despite passing validation is the same
%% already-accepted residual risk `rewrite_sites/2`'s own doc names for its
%% `partial_install_failure` case (no cross-gen-server rollback), not a new
%% gap this function introduces — surfaced via `rename_partial_failure_error/3`
%% rather than `rename_rewrite_failed_error/2` since it is a genuinely
%% different situation for the caller: the class HAS been renamed at that
%% point. For an ordinary (project) class, the definition site's own
%% recompile (part of the SAME `rewrite_sites/2` transaction as the
%% reference sites) is what installs the new name — there is no separate
%% identity-move step to reorder, so the original
%% site-rewrite-then-retire-old-identity order stands.
%%
%% All steps are one edit of the workspace's single writer (BT-5777, BT-5824): a refusal
%% of that edit comes before anything changes, as the workspace's "nothing changed, try
%% again" busy error. The class's file and the sites are read inside the edit (BT-5798,
%% BT-6996): what landed while the rename waited is not spliced over at stale offsets, and
%% a class that gained a reference to `OldName` meanwhile is rewritten too.
-spec do_rename_and_rewrite(
    atom(), binary(), atom(), binary(), beamtalk_refactor_support:author()
) -> beamtalk_class_object:t().
do_rename_and_rewrite(OldName, OldNameBin, NewName, NewNameBin, Author) ->
    beamtalk_workspace_callback:with_discovered_classes_edit_lock(
        locked_rename_sites(OldName, OldNameBin, NewNameBin),
        fun({Classification, DefinitionSite, ReferenceSites}) ->
            ok = ensure_rename_collision_free(OldName, NewName),
            RewriteResult = rename_and_rewrite(
                OldName, NewName, DefinitionSite, ReferenceSites, Classification
            ),
            log_class_rename(OldNameBin, NewNameBin, Classification, RewriteResult, Author),
            beamtalk_class_object:new(NewName)
        end
    ).

-spec rename_and_rewrite(atom(), atom(), map() | undefined, [map()], map()) -> map().
rename_and_rewrite(
    OldName,
    NewName,
    DefinitionSite,
    ReferenceSites,
    Classification
) when DefinitionSite =:= undefined ->
    case validate_class_sites(OldName, DefinitionSite, ReferenceSites, Classification) of
        ok ->
            ok = install_class_rename(OldName, NewName, row),
            case
                rewrite_after_identity_move(
                    OldName, DefinitionSite, ReferenceSites, Classification
                )
            of
                {ok, RewriteResult} ->
                    RewriteResult;
                {error, Reason} ->
                    beamtalk_error:raise(rename_partial_failure_error(OldName, NewName, Reason))
            end;
        {error, Reason} ->
            beamtalk_error:raise(rename_rewrite_failed_error(OldName, Reason))
    end;
rename_and_rewrite(OldName, NewName, DefinitionSite, ReferenceSites, Classification) ->
    case rewrite_class_sites(OldName, DefinitionSite, ReferenceSites, Classification) of
        {ok, RewriteResult} ->
            ok = install_class_rename(OldName, NewName, recompiled),
            RewriteResult;
        {error, Reason} ->
            beamtalk_error:raise(rename_rewrite_failed_error(OldName, Reason))
    end.

%% The discovery a rename runs inside its edit
%% (`beamtalk_workspace_callback:with_discovered_classes_edit_lock/2`): the
%% sites' classes and the sites themselves. The new name's collision check runs
%% inside the edit too (BT-5829): a class loaded under the new name while the
%% rename waited in the queue is then refused, not overwritten by the renamed
%% class.
-spec locked_rename_sites(atom(), binary(), binary()) ->
    fun(() -> {[binary()], {map(), map() | undefined, [map()]}}).
locked_rename_sites(OldName, OldNameBin, NewNameBin) ->
    fun() ->
        Classification = renamable_class(OldName),
        {DefinitionSite, ReferenceSites} =
            discover_rename_sites(OldName, OldNameBin, NewNameBin, Classification),
        {
            [NewNameBin | beamtalk_refactor_support:site_classes(DefinitionSite, ReferenceSites)],
            {Classification, DefinitionSite, ReferenceSites}
        }
    end.

%% BT-5728: the new name is spliced into source (the declaration header, every
%% subclass header and reference site), so a name that is not a class name
%% could add code. `is_valid_class_name/1` decides
%% (the compiler's rule, pinned by a shared fixture), with no compiler needed,
%% after the workspace classification and before any side effect. The
%% workspace `rename-class` op calls this with the new name as a binary, before
%% making its atom, so a name that fails this check creates no atom.
-spec ensure_valid_class_name(atom(), atom() | binary()) -> ok.
ensure_valid_class_name(OldName, NewName) ->
    case is_valid_class_name(NewName) of
        true ->
            ok;
        false ->
            NewNameBin =
                case is_atom(NewName) of
                    true -> atom_to_binary(NewName, utf8);
                    false -> NewName
                end,
            beamtalk_error:raise(
                beamtalk_refactor_support:invalid_new_name_error(
                    OldName,
                    'renameTo:',
                    iolist_to_binary([<<"'">>, NewNameBin, <<"' is not a class name">>]),
                    <<"A class name starts with an uppercase letter, then letters, digits or underscores.">>
                )
            )
    end.

%% BT-5728: whether `Name` is a class name: an ASCII uppercase letter, then
%% ASCII letters, digits or underscores. This is the compiler's
%% `beamtalk_core::source_analysis::is_valid_class_name` (which MCP and LSP
%% use); `class_name_conformance.json` pins the two together, read by
%% `beamtalk_class_refactor_tests` and by that Rust function's tests. It is
%% checked here rather than through the compiler port so `renameTo:` works
%% where no compiler server runs (`beamtalk test`, a dynamic class).
-spec is_valid_class_name(atom() | binary()) -> boolean().
is_valid_class_name(Name) when is_atom(Name) ->
    is_valid_class_name(atom_to_binary(Name, utf8));
is_valid_class_name(<<First, Rest/binary>>) when First >= $A, First =< $Z ->
    lists:all(fun is_class_name_char/1, binary_to_list(Rest));
is_valid_class_name(_) ->
    false.

-spec is_class_name_char(byte()) -> boolean().
is_class_name_char(C) when C >= $a, C =< $z -> true;
is_class_name_char(C) when C >= $A, C =< $Z -> true;
is_class_name_char(C) when C >= $0, C =< $9 -> true;
is_class_name_char($_) -> true;
is_class_name_char(_) -> false.

%% Collision refusal (ADR 0114 § Decision): `renameTo: #Existing` when
%% `Existing` already names a loaded class raises rather than silently
%% overwriting — exact hint text from the ADR's own worked example.
-spec ensure_rename_collision_free(atom(), atom()) -> ok.
ensure_rename_collision_free(OldName, NewName) ->
    beamtalk_refactor_support:raise_if_colliding(
        beamtalk_class_registry:class_exists(NewName),
        fun() -> beamtalk_refactor_support:rename_collision_error(class, OldName, NewName) end
    ).

%% Stdlib/dependency refusal (ADR 0114 § "Refusal vs flushability"): a
%% dynamic class (`not_flushable_reason: "dynamic"`) and an ordinary project
%% class (`flushable: true`) both proceed; only "stdlib" and "dependency:*"
%% refuse, BEFORE any site discovery or mutation runs.
-spec ensure_class_renamable(atom(), map()) -> ok.
ensure_class_renamable(ClassName, #{not_flushable_reason := <<"stdlib">>}) ->
    beamtalk_error:raise(stdlib_rename_refusal_error(ClassName));
ensure_class_renamable(ClassName, #{not_flushable_reason := <<"dependency:", _/binary>> = Reason}) ->
    beamtalk_error:raise(dependency_rename_refusal_error(ClassName, Reason));
ensure_class_renamable(ClassName, _Classification) ->
    beamtalk_refactor_support:require_not_a_protocol(ClassName, 'renameTo:').

-spec stdlib_rename_refusal_error(atom()) -> #beamtalk_error{}.
stdlib_rename_refusal_error(ClassName) ->
    Error0 = beamtalk_error:new(runtime_error, ClassName),
    Error1 = beamtalk_error:with_message(
        Error0,
        iolist_to_binary([
            <<"Cannot rename stdlib class '">>, atom_to_binary(ClassName, utf8), <<"'">>
        ])
    ),
    beamtalk_error:with_hint(
        Error1,
        <<
            "Stdlib classes are protected and cannot be renamed; the xref "
            "index only covers in-project source, so references outside the "
            "project could never be found and rewritten."
        >>
    ).

-spec dependency_rename_refusal_error(atom(), binary()) -> #beamtalk_error{}.
dependency_rename_refusal_error(ClassName, Reason) ->
    Error0 = beamtalk_error:new(runtime_error, ClassName),
    Error1 = beamtalk_error:with_message(
        Error0,
        iolist_to_binary([
            <<"Cannot rename dependency class '">>, atom_to_binary(ClassName, utf8), <<"'">>
        ])
    ),
    beamtalk_error:with_hint(
        Error1,
        iolist_to_binary([
            <<"This class is defined outside the project (">>,
            Reason,
            <<
                "); the xref index only covers in-project source, so its "
                "references cannot be found and rewritten safely."
            >>
        ])
    ).

%% A non-dynamic classification with neither a definition nor any reference
%% site (`no_sites`) — the divergent-classification edge case
%% `rewrite_class_sites/4`'s own doc describes, falling through to a real
%% `{error, no_sites}` from `rewrite_sites/2` instead of that function's
%% dynamic-only trivial-success shortcut.
-spec rename_rewrite_failed_error(atom(), term()) -> #beamtalk_error{}.
rename_rewrite_failed_error(OldName, Reason) ->
    beamtalk_refactor_support:rename_rewrite_failed_error(
        OldName,
        <<"renameTo:">>,
        <<"class">>,
        <<"renameTo: found no declaration or reference site to rewrite">>,
        Reason
    ).

%% A dynamic class's identity move committed AFTER `validate_class_sites/4`
%% already passed, yet the real rewrite still failed (`do_rename_and_rewrite/5`'s
%% own doc names this the same already-accepted residual risk
%% `rewrite_sites/2`'s `partial_install_failure` case describes — no
%% cross-gen-server rollback). Deliberately a distinct error from
%% `rename_rewrite_failed_error/2`: that one always means "nothing changed",
%% this one means the class IS renamed but some reference sites are not.
-spec rename_partial_failure_error(atom(), atom(), term()) -> #beamtalk_error{}.
rename_partial_failure_error(OldName, NewName, Reason) ->
    Error0 = beamtalk_error:new(runtime_error, OldName),
    Msg = beamtalk_error:format_text(
        "Renamed ~tp to ~tp, but rewriting its reference sites failed after "
        "validation passed (partial state — the class's own identity has "
        "already moved; investigate before retrying): ~ts",
        [OldName, NewName, reason_text(Reason)]
    ),
    beamtalk_error:with_message(Error0, Msg).

%% `Reason` as text for a message: a structured error's own message (a busy
%% class, BT-5749), anything else printed as a term.
-spec reason_text(term()) -> unicode:chardata().
reason_text(#beamtalk_error{message = {beamtalk_string, Message}}) when is_binary(Message) ->
    Message;
reason_text(Reason) ->
    io_lib:format("~tp", [beamtalk_value_redaction:redact(Reason)]).

%% Full site list: the class's own declaration header as the definition site, the
%% methods that `referencesTo:` names, and the uses in class declarations
%% (`declaration_rewrite_sites/3`). `referencesTo:` only says WHICH method mentions
%% `OldName` (owner, side, selector), without a byte span, so each hit is resolved to
%% an exact span via `beamtalk_compiler:resolve_method_span/4` (ADR 0082). A dynamic
%% class (no `source_file` in `Classification`) has no declaration to rewrite, matching
%% the ChangeLog schema's `sites[0] = null` case.
-spec discover_rename_sites(atom(), binary(), binary(), map()) ->
    {map() | undefined, [map()]}.
discover_rename_sites(OldName, OldNameBin, NewNameBin, Classification) ->
    DefinitionSite = definition_rewrite_site(OldNameBin, NewNameBin, Classification),
    ReferenceSites = use_sites('renameTo:', OldNameBin, NewNameBin),
    ok = refuse_compiled_without_definition(OldName, DefinitionSite),
    %% Last: a source that does not parse is refused above, naming the method.
    ok = refuse_uses_outside_classes('renameTo:', OldNameBin),
    {DefinitionSite, ReferenceSites}.

%% The sites of every use of the class but its own header: those in methods, then those in
%% class declarations. A method's span is of whole lines, so it can have the header and other
%% methods in it. Each use is one site: the header's are left to the declarations, and one that
%% two methods have is the first one's (BT-7105).
-spec use_sites(renaming(), binary(), binary()) -> [map()].
use_sites(Renaming, OldNameBin, NewNameBin) ->
    %% First: when a source does not parse, the refusal names the method.
    InMethods = reference_rewrite_sites(Renaming, binary_to_atom(OldNameBin, utf8), NewNameBin),
    InDeclarations = declaration_rewrite_sites(Renaming, OldNameBin, NewNameBin),
    InHeaders =
        case own_header(OldNameBin) of
            {ok, _Start, Own} -> [{OldNameBin, Own}];
            not_found -> []
        end ++ [{Class, Span} || #{class := Class, span := Span} <- InDeclarations],
    [
        Site
     || #{class := Class, span := Span} = Site <- lists:uniq(fun site_place/1, InMethods),
        not lists:member({Class, Span}, InHeaders)
    ] ++ InDeclarations.

-spec site_place(map()) -> {binary(), map()}.
site_place(#{class := Class, span := Span}) ->
    {Class, Span}.

%% Where the class's name is in its own header, in its tracked source.
-spec own_header(binary()) -> {ok, non_neg_integer(), map()} | not_found.
own_header(ClassNameBin) ->
    case current_class_source(ClassNameBin) of
        undefined ->
            not_found;
        Source ->
            Pattern = <<"subclass:\\s*(", ClassNameBin/binary, ")\\b">>,
            header_token_span(Source, ClassNameBin, Pattern)
    end.

%% The class's own header, in its tracked source. `undefined` when there is none: for a class
%% made with ClassBuilder, and for a compiled class whose source is not known, which
%% `refuse_compiled_without_definition/2` refuses. The source decides, not the file: a class
%% typed at the prompt, or loaded and then redefined and patched, has a source and no file
%% (BT-7105).
-spec definition_rewrite_site(binary(), binary(), map()) ->
    map() | undefined.
definition_rewrite_site(OldNameBin, NewNameBin, Classification) ->
    maybe
        false ?= beamtalk_class_metadata:is_module_less(binary_to_existing_atom(OldNameBin, utf8)),
        {ok, Start, Span} ?= own_header(OldNameBin),
        #{
            class => OldNameBin,
            source_file => maps:get(source_file, Classification, undefined),
            span => Span,
            new_text => NewNameBin,
            method => header_site(OldNameBin, Start)
        }
    else
        _ -> undefined
    end.

%% A compiled class takes a new name by being compiled again: its code has the name in it.
%% Without its source only the row could move, and its instances would keep the old name
%% (BT-7105).
-spec refuse_compiled_without_definition(atom(), map() | undefined) -> ok.
refuse_compiled_without_definition(OldName, undefined) ->
    case beamtalk_class_metadata:is_module_less(OldName) of
        true -> ok;
        false -> beamtalk_error:raise(rename_without_source_error(OldName))
    end;
refuse_compiled_without_definition(_OldName, _DefinitionSite) ->
    ok.

-spec rename_without_source_error(atom()) -> #beamtalk_error{}.
rename_without_source_error(ClassName) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(runtime_error, ClassName, 'renameTo:'),
            iolist_to_binary([
                <<"Cannot rename '">>,
                atom_to_binary(ClassName, utf8),
                <<"': it has to be compiled again under the new name, and its source is not available. Nothing was changed">>
            ])
        ),
        <<"Load or define the class from its source, then rename it">>
    ).

-doc """
Each use of the class `ClassNameBin` in the loaded classes that a rename of it would
change now, as the method it is in. One in a class declaration has no selector and no
side. The class's own header is not among them. `Renaming` is who asks, for the error when
a use can't be looked up.
""".
-spec class_uses(renaming(), binary()) ->
    [{binary(), binary() | undefined, instance | class | undefined}].
class_uses(Renaming, ClassNameBin) ->
    [
        {Owner, Selector, Side}
     || #{method := #{class := Owner, selector := Selector, side := Side}} <-
            use_sites(Renaming, ClassNameBin, ClassNameBin)
    ].

%% What takes the name of a class away: a rename, or the undo of one.
-type renaming() :: 'renameTo:' | 'revert:'.

-doc """
A protocol or a type alias that uses the class refuses its rename (BT-6990), and the undo
of one: the rewrite changes classes only, and these would keep a name that is gone. A
method that a protocol provides would then fail in every class that uses the protocol.
`ClassNameBin` is the name that goes away.
""".
-spec refuse_uses_outside_classes(renaming(), binary()) -> ok.
refuse_uses_outside_classes(Renaming, ClassNameBin) ->
    Used = [
        Use
     || {Where, Source} <- sources_outside_classes(Renaming, ClassNameBin),
        binary:match(Source, ClassNameBin) =/= nomatch,
        Use <- uses_outside_classes_or_refuse(Renaming, ClassNameBin, Where, Source)
    ],
    case lists:usort(Used) of
        [] -> ok;
        Uses -> beamtalk_error:raise(used_outside_classes_error(Renaming, ClassNameBin, Uses))
    end.

%% Everything that can declare a protocol or a type alias: the sources of the loaded
%% classes, and what the workspace knows of the project's other files.
-spec sources_outside_classes(renaming(), binary()) -> [{binary(), binary()}].
sources_outside_classes(Renaming, OldNameBin) ->
    OfClasses = [
        {<<"the file of ", Owner/binary>>, Source}
     || Class <- beamtalk_class_registry:all_class_names(),
        Owner <- [atom_to_binary(Class)],
        Source <- [current_class_source(Owner)],
        Source =/= undefined
    ],
    try erlang:apply(beamtalk_repl_loader_support, project_declarations, []) of
        {ok, OfProject} ->
            lists:ukeysort(2, OfClasses ++ OfProject);
        {error, Reason, Message} ->
            raise_references_unresolved(
                Renaming, OldNameBin, <<"the type aliases of the project">>, Reason, Message
            )
    catch
        error:undef -> OfClasses
    end.

-spec uses_outside_classes_or_refuse(renaming(), binary(), binary(), binary()) -> [binary()].
uses_outside_classes_or_refuse(Renaming, OldNameBin, Where, Source) ->
    try erlang:apply(beamtalk_compiler, find_uses_outside_classes, [Source, OldNameBin]) of
        {ok, Uses} ->
            Uses;
        {error, Reason, Message} ->
            raise_references_unresolved(Renaming, OldNameBin, Where, Reason, Message)
    catch
        error:undef ->
            raise_references_unresolved(
                Renaming,
                OldNameBin,
                Where,
                workspace_unavailable,
                <<"the compiler is not available">>
            )
    end.

-spec used_outside_classes_error(renaming(), binary(), [binary()]) -> #beamtalk_error{}.
used_outside_classes_error(Renaming, OldNameBin, Uses) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(runtime_error, binary_to_atom(OldNameBin, utf8), Renaming),
            iolist_to_binary([
                cannot(Renaming),
                <<": ">>,
                OldNameBin,
                <<" is used by ">>,
                lists:join(<<", ">>, Uses),
                <<". A live rename changes classes only. Nothing was changed.">>
            ])
        ),
        uses_outside_classes_hint(Renaming)
    ).

-spec uses_outside_classes_hint(renaming()) -> binary().
uses_outside_classes_hint('renameTo:') ->
    <<
        "Rename the class in the files, for example with the editor's Rename Symbol, "
        "then run `Workspace sync`. A type that was typed at the prompt is in no file: "
        "type it again without the class first."
    >>;
uses_outside_classes_hint('revert:') ->
    <<
        "Take the class out of them first, then undo the rename. A type that was typed at "
        "the prompt is in no file: type it again without the class."
    >>.

-spec cannot(renaming()) -> binary().
cannot('renameTo:') -> <<"Cannot rename">>;
cannot('revert:') -> <<"Cannot undo the rename">>.

%% The uses of `OldName` in the declarations of all classes, outside their methods, which
%% `referencesTo:` does not cover (BT-6990): the superclass and its type arguments, and
%% the types and default values of fields. The renamed class's own fields are among them.
-spec declaration_rewrite_sites(renaming(), binary(), binary()) -> [map()].
declaration_rewrite_sites(Renaming, OldNameBin, NewNameBin) ->
    [
        #{
            class => Owner,
            source_file => class_source_file_for(Owner),
            span => Span,
            new_text => NewNameBin,
            method => header_site(Owner, Start)
        }
     || {Owner, Found} <- declaration_uses(OldNameBin, class),
        {Start, Spans} <- [declaration_uses_or_refuse(Renaming, OldNameBin, Owner, Found)],
        Span <- Spans
    ].

-spec declaration_uses_or_refuse(renaming(), binary(), binary(), declaration_uses()) ->
    {non_neg_integer(), [map()]}.
declaration_uses_or_refuse(_Renaming, _OldNameBin, _Owner, {ok, #{start := Start, spans := Spans}}) ->
    {Start, Spans};
declaration_uses_or_refuse(Renaming, OldNameBin, Owner, {error, Reason, Message}) ->
    raise_references_unresolved(
        Renaming, OldNameBin, <<"the declaration of ", Owner/binary>>, Reason, Message
    ).

-type declaration_uses() ::
    {ok, #{start := non_neg_integer(), spans := [map()]}} | {error, atom(), binary()}.

-doc """
What the compiler finds of the class or selector `Name` in the declaration of each loaded
class that has a source, outside its methods (`beamtalk_compiler:find_declaration_uses/4`).
Only a class whose source has the text at all is asked for; one whose source does not
declare it is left out.
""".
-spec declaration_uses(binary(), class | selector) -> [{binary(), declaration_uses()}].
declaration_uses(Name, Kind) ->
    %% `at:put:` is written with its arguments in between.
    [Text | _] = binary:split(Name, <<":">>),
    [
        {Owner, Found}
     || Class <- lists:sort(beamtalk_class_registry:all_class_names()),
        Owner <- [atom_to_binary(Class)],
        Source <- [current_class_source(Owner)],
        Source =/= undefined,
        binary:match(Source, Text) =/= nomatch,
        Found <- [find_declaration_uses(Source, Owner, Name, Kind)],
        not is_class_not_found(Found)
    ].

-spec find_declaration_uses(binary(), binary(), binary(), class | selector) ->
    declaration_uses().
find_declaration_uses(Source, Owner, Name, Kind) ->
    try
        erlang:apply(beamtalk_compiler, find_declaration_uses, [Source, Owner, Name, Kind])
    catch
        error:undef -> {error, workspace_unavailable, <<"the compiler is not available">>}
    end.

-spec is_class_not_found(declaration_uses()) -> boolean().
is_class_not_found({error, class_not_found, _}) -> true;
is_class_not_found(_) -> false.

%% Resolve `ClassNameBin`'s declaration-header + state-declaration span
%% (`beamtalk_compiler:resolve_class_span/2`, ADR 0082 — deliberately
%% never a method body) and search `Pattern` WITHIN that slice only, not the
%% whole file — a doc comment example mentioning the identical header text
%% (common in stdlib doc comments) must never be mistaken for the real
%% declaration. Returns where the header starts and the matched capture group's span
%% translated back to absolute offsets into `Source`.
-spec header_token_span(binary(), binary(), binary()) ->
    {ok, non_neg_integer(), map()} | not_found.
header_token_span(Source, ClassNameBin, Pattern) ->
    case class_header_span(Source, ClassNameBin) of
        {ok, {HStart, HEnd}} ->
            HeaderText = binary:part(Source, HStart, HEnd - HStart),
            case re:run(HeaderText, Pattern, [{capture, [1], index}]) of
                {match, [{Start, Len}]} ->
                    {ok, HStart, #{start => HStart + Start, 'end' => HStart + Start + Len}};
                nomatch ->
                    not_found
            end;
        not_found ->
            not_found
    end.

%% The `method` key of a site in a class header (BT-6963): no selector and no side.
-spec header_site(binary(), non_neg_integer()) -> map().
header_site(ClassNameBin, Start) ->
    #{class => ClassNameBin, selector => undefined, side => undefined, start => Start}.

-spec class_header_span(binary(), binary()) ->
    {ok, {non_neg_integer(), non_neg_integer()}} | not_found.
class_header_span(Source, ClassNameBin) ->
    try erlang:apply(beamtalk_compiler, resolve_class_span, [Source, ClassNameBin]) of
        {ok, #{start := S, 'end' := E}, _PrevSource} -> {ok, {S, E}};
        {error, _Reason, _Message} -> not_found
    catch
        error:undef -> not_found
    end.

%% Every `{owner, class_side, method}` triple `referencesTo:` reports for
%% `OldName`, deduped across its possibly-multiple line-rows (ADR 0114
%% site-discovery spike finding #2: two mentions on two different lines of
%% the same method are two rows; this only needs the method once).
-spec reference_rewrite_sites(renaming(), atom(), binary()) -> [map()].
reference_rewrite_sites(Renaming, OldName, NewNameBin) ->
    Sites = beamtalk_xref:references_to(OldName),
    OldNameBin = atom_to_binary(OldName, utf8),
    Triples = lists:usort([
        {Owner, ClassSide, Method}
     || #{owner := Owner, class_side := ClassSide, method := Method} <- Sites
    ]),
    lists:flatmap(
        fun({Owner, ClassSide, Method}) ->
            method_body_rewrite_sites(
                Renaming, {Owner, ClassSide, Method}, OldNameBin, NewNameBin
            )
        end,
        Triples
    ).

%% Every reference to `OldNameBin` within `{Owner, ClassSide, Method}`'s own
%% resolved byte span (`resolve_method_span/4`) becomes its own rewrite site —
%% a method can mention the renamed class more than once (e.g. a param type
%% AND a return type, spike finding #2's `Duration>>+` case), each needing its
%% own splice. The references come from the compiler's syntax tree
%% (`find_class_reference_spans/2`, BT-6233), not a text match: the class name
%% inside a string literal, a comment or a `#Name` symbol is not a reference
%% and stays as written.
-spec method_body_rewrite_sites(renaming(), {atom(), boolean(), atom()}, binary(), binary()) ->
    [map()].
method_body_rewrite_sites(Renaming, {Owner, IsClassSide, Method}, OldNameBin, NewNameBin) ->
    OwnerBin = atom_to_binary(Owner, utf8),
    case current_class_source(OwnerBin) of
        undefined ->
            [];
        Source ->
            SelectorBin = atom_to_binary(Method, utf8),
            %% `beamtalk_xref:site()`'s `class_side` field is a boolean (`true`
            %% = class-side, `false` = instance-side) — translate to the
            %% `instance | class` atom `resolve_method_span/4` expects.
            Side =
                case IsClassSide of
                    true -> class;
                    false -> instance
                end,
            case method_token_span(Source, OwnerBin, SelectorBin, Side) of
                {ok, {MStart, MEnd}} ->
                    MethodText = binary:part(Source, MStart, MEnd - MStart),
                    SourceFile = class_source_file_for(OwnerBin),
                    [
                        #{
                            class => OwnerBin,
                            source_file => SourceFile,
                            span => #{start => MStart + LStart, 'end' => MStart + LEnd},
                            new_text => NewNameBin,
                            method => #{
                                class => OwnerBin,
                                selector => SelectorBin,
                                side => Side,
                                start => MStart
                            }
                        }
                     || {LStart, LEnd} <- class_reference_spans(
                            Renaming, MethodText, OldNameBin, {OwnerBin, Side, SelectorBin}
                        )
                    ];
                not_found ->
                    [];
                {error, Reason, Message} ->
                    %% A method the index says mentions the class, whose span
                    %% cannot be resolved (compiler down, transport error,
                    %% ambiguous definition), is refused: skipping it would
                    %% leave the old name in that method (BT-6248).
                    raise_references_unresolved(
                        Renaming,
                        OldNameBin,
                        method_text({OwnerBin, Side, SelectorBin}),
                        Reason,
                        Message
                    )
            end
    end.

%% The byte span of `OwnerBin>>SelectorBin` in `Source`. `not_found` only when
%% the compiler answered that the class or selector is not in `Source`; a
%% compiler that cannot answer at all (not loaded, not running, a transport
%% failure) or an ambiguous definition is `{error, Reason, Message}`, never
%% `not_found`, so a caller that rewrites source does not read "could not
%% ask" as "nothing to rewrite" (BT-6248).
-spec method_token_span(binary(), binary(), binary(), instance | class) ->
    {ok, {non_neg_integer(), non_neg_integer()}}
    | not_found
    | {error, atom(), binary()}.
method_token_span(Source, OwnerBin, SelectorBin, ClassSide) ->
    try
        erlang:apply(beamtalk_compiler, resolve_method_span, [
            Source, OwnerBin, SelectorBin, ClassSide
        ])
    of
        {ok, #{start := S, 'end' := E}, _PrevSource} -> {ok, {S, E}};
        {error, class_not_found, _Message} -> not_found;
        {error, selector_not_found, _Message} -> not_found;
        {error, Reason, Message} -> {error, Reason, Message}
    catch
        error:undef -> {error, workspace_unavailable, <<"the compiler is not available">>}
    end.

%% Every reference to the class `ClassNameBin` in `MethodText`, as `{Start,
%% End}` byte offsets relative to `MethodText`'s own start, taken from the
%% compiler (`beamtalk_compiler:find_class_reference_spans/2`). A failure of
%% this call refuses the rename, naming the reason, with nothing changed: a
%% compiler that is down, and a method that does not parse
%% (`method_parse_error`), are failures, not "no references" (BT-6248). The
%% same holds one step earlier, for `method_token_span/4`.
-spec class_reference_spans(
    renaming(), binary(), binary(), {binary(), instance | class, binary()}
) -> [{non_neg_integer(), non_neg_integer()}].
class_reference_spans(Renaming, MethodText, ClassNameBin, Method) ->
    Result =
        try
            erlang:apply(beamtalk_compiler, find_class_reference_spans, [MethodText, ClassNameBin])
        catch
            error:undef -> {error, workspace_unavailable, <<"the compiler is not available">>}
        end,
    case Result of
        {ok, Spans} ->
            [{S, E} || #{start := S, 'end' := E} <- Spans];
        {error, Reason, Message} ->
            raise_references_unresolved(
                Renaming, ClassNameBin, method_text(Method), Reason, Message
            )
    end.

%% `Owner>>selector`, or `Owner class>>selector`.
-spec method_text({binary(), instance | class, binary()}) -> binary().
method_text({OwnerBin, instance, SelectorBin}) -> <<OwnerBin/binary, ">>", SelectorBin/binary>>;
method_text({OwnerBin, class, SelectorBin}) -> <<OwnerBin/binary, " class>>", SelectorBin/binary>>.

%% Refuse `renameTo:`, or the undo of one, because the references to `ClassNameBin` in `Where` could not be
%% found, naming the place and the reason. The one refusal for every way that lookup
%% fails (BT-6248).
-spec raise_references_unresolved(renaming(), binary(), binary(), atom(), binary()) ->
    no_return().
raise_references_unresolved(Renaming, ClassNameBin, Where, Reason, Message) ->
    beamtalk_error:raise(
        beamtalk_error:with_message(
            beamtalk_error:new(
                runtime_error, binary_to_atom(ClassNameBin, utf8), Renaming
            ),
            beamtalk_error:format_text(
                "~ts: the references to ~ts in ~ts could not be "
                "found (~tp: ~ts). Nothing was changed.",
                [cannot(Renaming), ClassNameBin, Where, Reason, Message]
            )
        )
    ).

%% `ClassNameBin`'s CURRENT tracked source (`beamtalk_workspace_meta:
%% get_class_source/1` — the in-memory-merged text `rewrite_sites/2` itself
%% splices against, per that function's own doc; NOT necessarily identical
%% to what's on disk). Routed via `erlang:apply/3` to avoid a compile-time
%% dependency from `beamtalk_runtime` to `beamtalk_workspace`, the same
%% indirection every other cross-app call in this module already uses.
-spec current_class_source(binary()) -> binary() | undefined.
current_class_source(ClassNameBin) ->
    try erlang:apply(beamtalk_workspace_meta, get_class_source, [ClassNameBin]) of
        Source when is_list(Source) -> unicode:characters_to_binary(Source);
        undefined -> undefined
    catch
        error:undef -> undefined
    end.

%% `ClassNameBin`'s on-disk source file, for a `rewrite_site()`'s
%% `source_file` ChangeLog-attribution field only (see that type's doc) —
%% reuses `beamtalk_repl_loader_changelog_entries:class_source_file/1` (already exported for
%% exactly this kind of cross-module reuse) rather than re-deriving
%% it. `undefined` for a class with no backing file.
-spec class_source_file_for(binary()) -> binary() | undefined.
class_source_file_for(ClassNameBin) ->
    try erlang:apply(beamtalk_repl_loader_changelog_entries, class_source_file, [ClassNameBin]) of
        SourceFile when is_binary(SourceFile) -> SourceFile;
        nil -> undefined
    catch
        error:undef -> undefined
    end.

%% Thin forwarding to the shared multi-site rewrite mechanism through
%% `beamtalk_workspace_callback`. A dynamic class with neither a definition site nor
%% any reference site (never mentioned anywhere in-project) has nothing to
%% rewrite at all; `rewrite_sites/2` itself refuses that shape
%% (`{error, no_sites}`) since it is normally a caller bug, but here it is
%% the ordinary, legitimate "freestanding dynamic class" case, so it is
%% special-cased to a trivial success rather than surfaced as an error.
%%
%% The trivial-success shortcut is gated on `Classification` actually being
%% `"dynamic"`, NOT merely on the site shape (per review feedback on PR
%% #3523): `current_class_source/1` (`beamtalk_workspace_meta:
%% get_class_source/1`) is a separate source of truth from the BEAM-module
%% check `capture_class_removal_snapshot/1` classifies from, and the two
%% could in principle diverge for a project class (e.g. tracked source never
%% set). Were the shortcut keyed on shape alone, that divergence would
%% silently skip `rewrite_sites/2` for an ORDINARY class too, and
%% `install_class_rename/3` would then stop and purge the old class with
%% nothing ever installed under `NewName` — a `class_not_found`-flavoured
%% crash after the old class is already gone. Falling through to the real
%% `rewrite_sites/2` call for that shape on a non-dynamic classification
%% instead surfaces a clean `{error, no_sites}` — translated by
%% `rename_rewrite_failed_error/2` into a structured error — before any
%% mutation happens.
-spec rewrite_class_sites(atom(), map() | undefined, [map()], map()) ->
    {ok, map()} | {error, term()}.
rewrite_class_sites(OldName, DefinitionSite, ReferenceSites, Classification) ->
    rewrite_class_sites(OldName, DefinitionSite, ReferenceSites, Classification, 'renameTo:').

%% As `rewrite_class_sites/4`, naming `Selector` (the operation the caller
%% actually sent) in a `no_workspace` refusal.
-spec rewrite_class_sites(atom(), map() | undefined, [map()], map(), atom()) ->
    {ok, map()} | {error, term()}.
rewrite_class_sites(
    _OldName, undefined, [], #{not_flushable_reason := <<"dynamic">>}, _Selector
) ->
    {ok, #{definition => undefined, sites => []}};
rewrite_class_sites(OldName, DefinitionSite, ReferenceSites, _Classification, Selector) ->
    ok = beamtalk_capability:require_workspace(Selector, OldName),
    beamtalk_workspace_callback:rewrite_sites(DefinitionSite, ReferenceSites).

%% The reference-site rewrite that runs AFTER `install_class_rename/3` has
%% already moved the registry identity. A `no_workspace` refusal here (the
%% workspace stopped between validation and this rewrite) must not escape as
%% a bare raise: it is reported as `{error, workspace_unavailable}` so the
%% caller raises `rename_partial_failure_error/3`, which tells the user the
%% class HAS been renamed but its reference sites were not rewritten. So is
%% every other exception the rewrite raises (BT-5798): a structured
%% error (the edit queue's busy refusal, say), or a crash (an `error` or `exit`; a `throw` is control flow and passes on).
%% The identity has moved, so none of them may escape as if nothing changed.
%% A crash is logged with its stack for the investigation the partial-state
%% error asks for.
-spec rewrite_after_identity_move(atom(), map() | undefined, [map()], map()) ->
    {ok, map()} | {error, term()}.
rewrite_after_identity_move(OldName, DefinitionSite, ReferenceSites, Classification) ->
    try rewrite_class_sites(OldName, DefinitionSite, ReferenceSites, Classification) of
        {error, no_workspace} -> {error, workspace_unavailable};
        Result -> Result
    catch
        error:#{error := #beamtalk_error{kind = no_workspace}} ->
            {error, workspace_unavailable};
        error:#{error := #beamtalk_error{} = Error} ->
            {error, Error};
        Class:Reason:Stack when Class =:= error; Class =:= exit ->
            ?LOG_ERROR(
                "Rename of ~tp: the reference-site rewrite crashed after the class's "
                "identity moved",
                [OldName],
                #{
                    domain => [beamtalk, runtime],
                    class => OldName,
                    kind => Class,
                    reason => Reason,
                    stacktrace => Stack
                }
            ),
            {error, {Class, Reason}}
    end.

%% `rewrite_class_sites/4`'s own non-mutating validation half — same shape
%% and same trivial-success shortcut for a freestanding dynamic class with
%% nothing to rewrite, but reporting `ok`/`{error, _}` rather than
%% `{ok, map()}`/`{error, _}` since there is no install result to return.
%% Used by `do_rename_and_rewrite/5`'s dynamic-class branch to confirm the
%% reference-site rewrite WOULD succeed before committing the separate,
%% unrelated registry-identity move — see that function's own doc for why.
-spec validate_class_sites(atom(), map() | undefined, [map()], map()) ->
    ok | {error, term()}.
validate_class_sites(_OldName, undefined, [], #{not_flushable_reason := <<"dynamic">>}) ->
    ok;
validate_class_sites(OldName, DefinitionSite, ReferenceSites, _Classification) ->
    ok = beamtalk_capability:require_workspace('renameTo:', OldName),
    beamtalk_workspace_callback:validate_sites(DefinitionSite, ReferenceSites).

-doc """
Move the class registry identity from `OldName` to `NewName` after a
successful `rewrite_sites/2` install, returning the pid now serving
`NewName`.

Exported (ADR 0114 Phase 4) beyond `classRenameTo/2`'s own forward
path: reverting a pending `'rename-class'` ChangeEntry re-splices the
definition site's `prev_source_ref` back in, which makes `rewrite_sites/2`'s
own install pipeline register a fresh pid under `old_class` exactly the same
way the forward rename's splice originally registered `NewName` — so undo
only needs the identical retire-the-stale-registration step below, called
with the two names swapped (`beamtalk_repl_loader:finish_rename_class_
revert/1`), not a second copy of it.

Ordinary (project) class: the definition site's recompile already installed
a fresh class-object process under `NewName` as an ordinary side effect of
loading it: its `on_load` calls `register_class/0` ->
`beamtalk_class_builder:register/1` (a NEW pid — hot-reload only
reuses the SAME pid when the registered name is unchanged, which a rename by
definition is not). This branch therefore only needs to retire `OldName`:
stop its now-orphaned class-object gen_server (`terminate/2` cleans up the
ETS hierarchy entry, pg group, and loaded-class/backing-module indexes —
NOT actors, per ADR 0114 Constraint 3: existing instances dispatch via
`class_mod` bound at spawn, never by looking the class up by its registered
name) and purge the four name-keyed derived registries
(`beamtalk_class_lifecycle:purge_class_registries/1`, reused rather than
`class_removed/2`'s full teardown — see that function's doc for why
`purge_protocol/1`'s module-keyed purge must NOT run here: the SAME BEAM
module atom still backs the renamed class, in-memory-only, no disk flush).

Dynamic (`ClassBuilder`) class: nothing above ever ran (no source, no
`rewrite_sites/2` recompile) — `beamtalk_object_class:rename/2` moves the
class itself to the new name.
""".
-spec install_class_rename(atom(), atom(), row | recompiled) -> ok.
install_class_rename(OldName, NewName, row) ->
    %% A class made with ClassBuilder can have been loaded from source since the rename that
    %% is now undone.
    ok = refuse_compiled_without_definition(OldName, undefined),
    case beamtalk_object_class:rename(OldName, NewName) of
        {ok, NewName} ->
            ok;
        {error, Reason} ->
            Error0 = beamtalk_error:new(runtime_error, OldName),
            Msg = beamtalk_error:format_text(
                "The dynamic class's own registration could not move, so no reference sites were rewritten: ~tp",
                [
                    Reason
                ]
            ),
            beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg))
    end;
install_class_rename(OldName, NewName, recompiled) ->
    %% Defensive backstop (review feedback on PR #3523): a successful
    %% `rewrite_sites/2` call for an ordinary class is expected to have
    %% already installed `NewName` via the normal compile/activate pipeline
    %% (see this function's own doc) — checked here BEFORE touching
    %% `OldName` so an unexpected miss raises cleanly with the old class
    %% left intact.
    case beamtalk_class_registry:class_exists(NewName) of
        false ->
            beamtalk_error:raise(rename_install_incomplete_error(OldName, NewName));
        true ->
            %% BT-6479: a class object that holds `OldName` follows the rename by name.
            beamtalk_class_registry:record_rename(OldName, NewName),
            case retire_old_name(OldName, NewName) of
                {error, Reason} ->
                    beamtalk_error:raise(
                        beamtalk_class_registrar:request_error(OldName, Reason)
                    );
                _ ->
                    beamtalk_class_lifecycle:purge_class_registries(OldName)
            end
    end.

%% A ClassBuilder subclass has only its row, which still names the old superclass.
-spec retire_old_name(atom(), atom()) -> ok | gone | {error, term()}.
retire_old_name(OldName, NewName) ->
    maybe
        ok ?= beamtalk_class_registrar:reparent_subclasses_of(OldName, NewName),
        beamtalk_class_registrar:remove(OldName)
    end.

-spec rename_install_incomplete_error(atom(), atom()) -> #beamtalk_error{}.
rename_install_incomplete_error(OldName, NewName) ->
    Error0 = beamtalk_error:new(runtime_error, OldName),
    Msg = beamtalk_error:format_text(
        "renameTo: reported success but '~tp' was never installed under '~tp'; "
        "the old class was left untouched",
        [OldName, NewName]
    ),
    beamtalk_error:with_message(Error0, Msg).

%% Best-effort ChangeLog append after a successful `renameTo:` (ADR 0114 §
%% ChangeLog schema, `kind: "rename-class"`) — mirrors `log_local_removal/3`'s
%% placement and self-swallowing failure handling: the rename is already
%% live in memory by this point, so a logging failure must never surface to
%% the caller. `side`/`selector`/`old_selector` are absent (`null`) — a
%% class rename has no method-level target, matching the schema.
-spec log_class_rename(binary(), binary(), map(), map(), beamtalk_refactor_support:author()) -> ok.
log_class_rename(OldNameBin, NewNameBin, Classification, RewriteResult, Author) ->
    beamtalk_refactor_support:log_rename_change(
        #{
            kind => 'rename-class',
            class => NewNameBin,
            old_class => OldNameBin,
            old_path => maps:get(source_file, Classification, undefined),
            new_path => undefined
        },
        RewriteResult,
        Author
    ).

%% Structured `selector_not_found` error for the bare `removeSelector:` form
%% (ADR 0112 § Error behaviour on absent selector) — deliberately distinct
%% from `does_not_understand`: the message itself (`removeSelector:`) was
%% understood and executed; only its *argument* had nothing to act on. Carries
%% a hint pointing at the discovery/escape-hatch methods a caller most likely
%% wants next.
%%
%% `Selector` may be a binary with no atom (BT-5728: the `remove-method` /
%% `rename-method` ops refuse a selector no method could be named by without
%% creating an atom for it); the error then carries no selector field.
-spec selector_not_found_error(beamtalk_class_object:t(), atom() | binary()) -> #beamtalk_error{}.
selector_not_found_error(Self, Selector) ->
    ClassName = beamtalk_class_object:current_name(Self),
    {Error0, SelectorBin} =
        case is_atom(Selector) of
            true ->
                {
                    beamtalk_error:new(selector_not_found, ClassName, Selector),
                    atom_to_binary(Selector, utf8)
                };
            false ->
                {beamtalk_error:new(selector_not_found, ClassName), Selector}
        end,
    Msg = iolist_to_binary([
        atom_to_binary(ClassName, utf8),
        <<" does not define #">>,
        SelectorBin,
        <<" locally">>
    ]),
    Error1 = beamtalk_error:with_message(Error0, Msg),
    beamtalk_error:with_hint(
        Error1,
        <<
            "Use includesSelector: or whichClassIncludesSelector: to check "
            "first, or removeSelector:ifAbsent: to supply a fallback."
        >>
    ).

-doc """
Compile a method body String and install it in this class as a **durable** live
patch (ADR 0082 Phase 1).

Backs `@primitive "classCompileSource"' (`Behaviour>>compile:source:') and the
target of MCP `save_method' / the browser "Save" action. The `>>' patcher form
and `compile:source:' are distinct front doors that converge at the runtime
install chokepoint (`beamtalk_repl_loader_methods:load_recompiled_method/7'): `>>' is not
parser sugar for this primitive, but both produce the same in-memory patch and
ChangeLog entry there. `Selector' is a Symbol (atom), `Source' the method body
String (binary) passed as a value. Installs in memory and attempts (best-effort)
to record a durable ChangeLog entry; returns the receiver class.
""".
-spec classCompileSource(beamtalk_class_object:t(), atom(), binary()) -> beamtalk_class_object:t().
classCompileSource(Self, Selector, Source) ->
    do_compile_source(Self, Selector, Source, durable).

-doc """
Compile a method body String and install it as an **ephemeral** live patch
(ADR 0082 Phase 1).

Backs `@primitive "classTryCompileSource"' (`Behaviour>>tryCompile:source:') and
the MCP `try_method' tool. Identical install to `classCompileSource/3' but the
ChangeLog entry is tagged `intent: ephemeral' so it auto-prunes on flush and on
workspace restart unless promoted via `compile:source:'. Returns the receiver.
""".
-spec classTryCompileSource(beamtalk_class_object:t(), atom(), binary()) ->
    beamtalk_class_object:t().
classTryCompileSource(Self, Selector, Source) ->
    do_compile_source(Self, Selector, Source, ephemeral).

-spec compile_source_op(durable | ephemeral) -> beamtalk_capability:operation().
compile_source_op(durable) -> 'compile:source:';
compile_source_op(ephemeral) -> 'tryCompile:source:'.

%% Shared compile-and-install path for compile:source: / tryCompile:source:.
%% Routes to the workspace's compile_method/7 via beamtalk_workspace_callback
%% (beamtalk_runtime has no compile-time dependency on beamtalk_workspace).
%% The side follows the receiver (BT-5165): a metaclass object
%% (`Counter class compile: #sel source: ...`) installs class-side, any other
%% class object installs instance-side — the same rule as removal_target/1.
-spec do_compile_source(beamtalk_class_object:t(), atom(), binary(), durable | ephemeral) ->
    beamtalk_class_object:t().
do_compile_source(Self, Selector, Source, Intent) ->
    {Side, ClassName} = removal_target(Self),
    ok = beamtalk_capability:require_workspace(compile_source_op(Intent), ClassName),
    ok = beamtalk_refactor_support:require_method_capability(
        compile_source_op(Intent), ClassName, Selector
    ),
    ClassNameBin = atom_to_binary(ClassName, utf8),
    SourceBin = ensure_source_binary(Selector, Source, Intent, ClassName),
    {Author, AuthorKind} = beamtalk_refactor_support:current_author_context(),
    case
        beamtalk_workspace_callback:compile_method(
            ClassNameBin, Selector, SourceBin, Intent, Author, AuthorKind, Side
        )
    of
        {ok, _ClassNameBin} ->
            Self;
        {error, no_workspace} ->
            beamtalk_capability:raise_no_workspace(compile_source_op(Intent), ClassName);
        {error, #beamtalk_error{} = StructuredError} ->
            beamtalk_refactor_support:raise_in_context(
                StructuredError, ClassName, compile_source_op(Intent), Selector
            );
        {error, Reason} ->
            Error0 = beamtalk_error:new(compile_failed, ClassName),
            Msg = beamtalk_error:format_text("Could not compile method: ~tp", [
                Reason
            ]),
            beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg))
    end.

-doc """
Compile a pending method edit and report would-be-stale dependents,
**without installing** (ADR 0105 Phase 3).

Backs `@primitive "classPrecheckCompileSource"' (`Behaviour>>precheckCompile:
source:') — the editor/LSP's "check before save" hook (ADR 0105's Phase 3
steelman accommodation: non-blocking, the post-reload image check remains
the authority; this is an early warning against the *pending* edit).
`Selector' is a Symbol (atom), `Source' the pending method body String
(binary), same argument shape as `compile:source:'. Nothing installs and
nothing is recorded to the ChangeLog — this is read-only. Returns a
Dictionary with keys `#findings` (List of finding Dictionaries: `#owner`,
`#changedClass`, `#selector`, `#classification`, `#severity`, `#category`,
`#message`, `#note`, `#sites`, `#start`, `#end`), `#checked`,
`#totalCandidates`, `#notChecked`, `#capNote`, `#checkedOwners` — mirroring
`beamtalk_recheck:result()`/`finding()`, camelCased for the Beamtalk surface
(matching `Workspace flush`'s `#newClasses` convention;
`precheck_result_to_dictionary/1` is this primitive's own encoder, parallel
to `beamtalk_ws_handler:encode_reload_check_event/1`'s wire encoder for the
same underlying shape).
""".
-spec classPrecheckCompileSource(beamtalk_class_object:t(), atom(), binary()) -> map().
classPrecheckCompileSource(Self, Selector, Source) ->
    %% By name (BT-6468): the precheck reads no pid of the receiver.
    ClassName = beamtalk_class_object:current_name(Self),
    ok = beamtalk_capability:require_workspace('precheckCompile:source:', ClassName),
    ok = beamtalk_refactor_support:require_method_capability(
        'precheckCompile:source:', ClassName, Selector
    ),
    ClassNameBin = atom_to_binary(ClassName, utf8),
    SourceBin = ensure_precheck_source_binary(Source, ClassName),
    %% instance-side only: unlike classCompileSource/3 (BT-5165), precheck
    %% does not follow a metaclass receiver; the class-side patch path
    %% (`Class class >> sel') does not route through this primitive — see beamtalk_repl_loader's patch_side/1 callers.
    case beamtalk_workspace_callback:precheck_method(ClassNameBin, Selector, SourceBin, instance) of
        {ok, Result} ->
            precheck_result_to_dictionary(Result);
        {error, no_workspace} ->
            beamtalk_capability:raise_no_workspace('precheckCompile:source:', ClassName);
        %% BT-5882: already structured (compile failure, stdlib refusal) -
        %% re-raise as-is rather than burying it in a raw `~tp' dump.
        {error, #beamtalk_error{} = StructuredError} ->
            beamtalk_refactor_support:raise_in_context(
                StructuredError, ClassName, 'precheckCompile:source:', Selector
            );
        {error, Reason} ->
            Error0 = beamtalk_error:new(compile_failed, ClassName),
            Msg = beamtalk_error:format_text("Could not precheck method: ~tp", [
                Reason
            ]),
            beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg))
    end.

%% Validate the `Source' argument for `precheckCompile:source:' is a String
%% (binary). Distinct from ensure_source_binary/4 because there is no
%% `Intent' to derive the error's selector name from — precheck only ever
%% backs one public selector.
-spec ensure_precheck_source_binary(term(), atom()) -> binary().
%% BT-4173: a String body arrives tagged — unwrap to bytes.
ensure_precheck_source_binary({beamtalk_string, Source}, _ClassName) when is_binary(Source) ->
    Source;
ensure_precheck_source_binary(Source, _ClassName) when is_binary(Source) ->
    Source;
ensure_precheck_source_binary(Source, ClassName) ->
    Error0 = beamtalk_error:new(type_error, ClassName),
    Msg = beamtalk_error:format_text("precheckCompile:source: expects a String body, got: ~tp", [
        Source
    ]),
    beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg)).

%% Encode a `beamtalk_recheck:result()' as a Beamtalk-facing Dictionary,
%% camelCasing the compound-word keys (`total_candidates' -> `totalCandidates',
%% etc.) — Beamtalk-facing maps use camelCase (`Workspace flush''s
%% `newClasses'), while the internal ADR 0105 result/finding shape is
%% snake_case throughout the Erlang side. Parallels
%% `beamtalk_ws_handler:encode_reload_check_event/1', which does the same
%% translation for the `reload_check' WS push frame's JSON wire shape.
%% `map()`, not `beamtalk_recheck:result()`: beamtalk_runtime has no
%% compile-time dependency on beamtalk_workspace (same reason do_compile_source/4
%% dispatches via erlang:apply/3 rather than a direct call) — the shape is
%% documented above instead of type-referenced.
-spec precheck_result_to_dictionary(map()) -> map().
precheck_result_to_dictionary(#{
    findings := Findings,
    checked := Checked,
    total_candidates := TotalCandidates,
    not_checked := NotChecked,
    cap_note := CapNote,
    checked_owners := CheckedOwners
}) ->
    %% BT-4173: finding text answers Strings (scripts bind `at: #message`
    %% through String methods); counts pass through.
    S = fun beamtalk_primitive:string_from_binary/1,
    MaybeS = fun
        (undefined) -> undefined;
        (Bin) when is_binary(Bin) -> S(Bin)
    end,
    #{
        findings => [precheck_finding_to_dictionary(F) || F <- Findings],
        checked => Checked,
        totalCandidates => TotalCandidates,
        notChecked => NotChecked,
        capNote => MaybeS(CapNote),
        checkedOwners => [S(O) || O <- CheckedOwners]
    }.

-spec precheck_finding_to_dictionary(map()) -> map().
precheck_finding_to_dictionary(#{
    owner := Owner,
    changed_class := ChangedClass,
    selector := Selector,
    classification := Classification,
    severity := Severity,
    category := Category,
    message := Message,
    note := Note,
    sites := Sites,
    start := Start,
    'end' := End
}) ->
    %% BT-4173: text fields answer Strings (see precheck_result_to_dictionary/1).
    S = fun beamtalk_primitive:string_from_binary/1,
    MaybeS = fun
        (undefined) -> undefined;
        (Bin) when is_binary(Bin) -> S(Bin)
    end,
    #{
        owner => S(Owner),
        changedClass => S(ChangedClass),
        selector => S(Selector),
        classification => Classification,
        severity => S(Severity),
        category => MaybeS(Category),
        message => S(Message),
        note => MaybeS(Note),
        sites => Sites,
        start => Start,
        'end' => End
    }.

%% Validate the `Source' argument is a String (binary). Raises a typed error for
%% a non-binary so callers get a clear message instead of a deep crash. The
%% message names the actual selector invoked (derived from `Intent') so callers
%% of `tryCompile:source:' do not see a misleading `compile:source:' message.
-spec ensure_source_binary(atom(), term(), durable | ephemeral, atom()) -> binary().
%% BT-4173: a String body arrives tagged — unwrap to bytes.
ensure_source_binary(_Selector, {beamtalk_string, Source}, _Intent, _ClassName) when
    is_binary(Source)
->
    Source;
ensure_source_binary(_Selector, Source, _Intent, _ClassName) when is_binary(Source) ->
    Source;
ensure_source_binary(_Selector, Source, Intent, ClassName) ->
    Error0 = beamtalk_error:new(type_error, ClassName),
    SelectorName = intent_selector(Intent),
    Msg = beamtalk_error:format_text("~ts expects a String body, got: ~tp", [
        SelectorName, Source
    ]),
    beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg)).

%% Surface selector for the public message: `compile:source:' is durable,
%% `tryCompile:source:' is ephemeral.
-spec intent_selector(durable | ephemeral) -> binary().
intent_selector(ephemeral) -> <<"tryCompile:source:">>;
intent_selector(durable) -> <<"compile:source:">>.
