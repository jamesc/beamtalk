%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_interface_primitives).

%%% **DDD Context:** Workspace Context

-moduledoc """
Primitive implementations for the Workspace sealed Object.

Implements methods for the Workspace class. Workspace is
a `sealed Object subclass:` (value type, no gen_server process). Methods
are called via Erlang FFI from the compiled Beamtalk module.

## State management

User-registered bindings (`bind:as:` / `unbind:`) are stored in a public
named ETS table `beamtalk_wi_user_bindings` keyed by `Name` (atom).
Since Workspace is a singleton (one per workspace), no per-process
keying is needed. The ETS table is normally created during workspace startup
via `create_bindings_table/0` (called by `beamtalk_workspace_bootstrap`),
which ensures the long-lived bootstrap process owns it. A lazy fallback via
`ensure_bindings_table/0` is also available for cases where the table is
accessed before bootstrap completes. Both paths produce the same singleton
table. The table is accessible from external processes via
`get_user_bindings/0` and `get_session_bindings/0`.

## External API

`get_user_bindings/0` and `get_session_bindings/0` are called by
`beamtalk_repl_eval` and `beamtalk_repl_shell` to inject workspace bindings
into REPL session state. Workspace readiness is detected via
`whereis(beamtalk_workspace_meta)`.

## Methods

| Selector      | Description                                         |
|---------------|-----------------------------------------------------|
| `classes'     | List all loaded user classes                        |
| `load:'       | Compile and load a .bt file                         |
| `bindings'    | Full workspace namespace snapshot (Dictionary)      |
| `sync'        | Incremental project sync (compile changed files)   |
| `bind:as:'    | Register a value in workspace namespace             |
| `unbind:'     | Remove a value from workspace namespace             |
| `recheckImage'| Whole-image re-check (ADR 0105 Phase 3)    |
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% What a flush answers to Beamtalk code. The compiler reads the class from the tag.
-type flush_result() :: #{?BT_CLASS_TAG_KEY := 'FlushResult', atom() => term()}.
-export_type([flush_result/0]).

-export([dispatch/3]).
%% Stable external API (called by repl_eval and repl_shell)
-export([get_user_bindings/0, get_session_bindings/0]).
%% ADR 0081 Phase 1: shared lazy name resolver. Single source of truth
%% for bare-name resolution (REPL codegen fallthrough) and Session resolve:.
-export([resolve_name/2]).
%% Capitalised class-reference resolution (REPL codegen). Shares the
%% class-registry tier with resolve_name/2 but keeps the class_not_found
%% terminal so the "No class is called `X`." error is preserved.
-export([resolve_class_reference/2]).
%% Called by beamtalk_workspace_bootstrap to create the ETS table under a
%% long-lived process (prevents table from being deleted when eval workers exit)
-export([create_bindings_table/0]).
%% Direct exports for Erlang FFI calls from sealed Object Workspace
-export([classes/0, load/1, bindings/0, bind/2, unbind/1]).

-export([currentSession/0, sessions/0]).
%% Supervisor lifecycle management
-export([startSupervisor/1, stopSupervisor/1]).
%% Package reflection (ADR 0070 Phase 5)
-export([dependencies/0]).
%% Project sync
-export([sync/0]).
%% New-class creation (ADR 0082 Phase 1)
-export([newClass/2]).
%% Class file move — pure path change, no identity change (ADR 0114 Phase 2).
-export([moveClass/2]).
%% Workspace flush (ADR 0082 Phase 2; destructive tiering ADR 0113
%% Phase 2).
-export([flush/0, flush/1, flush/2, flushIncludingDestructive/0]).
%% Whole-image re-check (ADR 0105 Phase 3)
-export([recheckImage/0]).
%% ChangeLog Phase 4 operations and autoflush setting (ADR 0082 Phase 4)
-export([
    changeLogRevert/1,
    changeLogRevertAll/1,
    changeLogClear/0,
    changeLogFlushKinds/1, changeLogFlushKinds/2
]).
%% Reverts that answer an error instead of raising it, for callers on this node (ADR 0082
%% Phase 5). `revert_method/3` knows the side of the method (ADR 0112), `revert_method/2` takes
%% the newest change on either. The IDE's `revert-method` op calls the same revert through
%% `beamtalk_workspace_revert:undo_method/3`, which also answers what it undid.
-export([revert_method/2, revert_method/3]).
-export([autoflush/0, setAutoflush/1]).
%% Shared with beamtalk_repl_loader_newclass:new_class/2 to surface created classes to the
%% REPL identically to a file load.
-export([loaded_class_objects/1]).

%% ETS table name for user workspace bindings
-define(WI_BINDINGS_TABLE, beamtalk_wi_user_bindings).

%%% ============================================================================
%%% dispatch/3 — kept for backward compatibility; delegates to direct functions
%%% ============================================================================

-doc """
Dispatch a primitive method call for Workspace.

Retained for backward compatibility. The compiled sealed Object module
uses Erlang FFI calls to the direct exports instead of this dispatch/3.
""".
-spec dispatch(atom(), list(), term()) -> term().
dispatch(classes, [], _Self) ->
    classes();
dispatch('load:', [Path], _Self) ->
    load(Path);
dispatch(bindings, [], _Self) ->
    bindings();
dispatch('bind:as:', [Value, Name], _Self) ->
    bind(Value, Name);
dispatch('unbind:', [Name], _Self) ->
    unbind(Name);
dispatch(currentSession, [], _Self) ->
    currentSession();
dispatch(sessions, [], _Self) ->
    sessions();
dispatch('startSupervisor:', [ClassArg], _Self) ->
    startSupervisor(ClassArg);
dispatch('stopSupervisor:', [ClassArg], _Self) ->
    stopSupervisor(ClassArg);
dispatch(sync, [], _Self) ->
    sync();
dispatch('newClass:at:', [Source, Path], _Self) ->
    newClass(Source, Path);
dispatch('moveClass:to:', [ClassArg, NewPath], _Self) ->
    moveClass(ClassArg, NewPath);
dispatch(flush, [], _Self) ->
    flush();
dispatch('flush:', [Filter], _Self) ->
    flush(Filter);
dispatch('flush:confirmDestructive:', [Filter, ConfirmDestructive], _Self) ->
    flush(Filter, ConfirmDestructive);
dispatch(flushIncludingDestructive, [], _Self) ->
    flushIncludingDestructive();
dispatch(recheckImage, [], _Self) ->
    recheckImage();
dispatch(autoflush, [], _Self) ->
    autoflush();
dispatch('autoflush:', [Value], _Self) ->
    setAutoflush(Value);
dispatch(Selector, _Args, _Self) ->
    Err0 = beamtalk_error:new(does_not_understand, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, Selector),
    beamtalk_error:raise(
        beamtalk_error:with_near(
            Err1,
            {selector, 'Workspace', class, Selector},
            <<"To list available selectors, use: Workspace methods">>
        )
    ).

%%% ============================================================================
%%% Direct exports for Erlang FFI (called via ErlangModule proxy)
%%% ============================================================================

-doc """
Return all loaded user classes.
Called via `(Erlang beamtalk_workspace_interface_primitives) classes`.
""".
-spec classes() -> [tuple()].
classes() ->
    handle_classes().

-doc """
Compile and load a .bt file.
Called via `(Erlang beamtalk_workspace_interface_primitives) load: path`.
Returns the loaded class object (or a list of class objects for multi-class files).
""".
-spec load(term()) -> term().
load(Path) ->
    ok = beamtalk_capability:require('load:', 'Workspace', <<"Workspace load:">>),
    case handle_load(Path) of
        {error, Err} -> beamtalk_error:raise(Err);
        Result -> Result
    end.

-doc """
Create a brand-new class from a source String at a target path (ADR 0082 Phase 1).

Called via `(Erlang beamtalk_workspace_interface_primitives) newClass: source at: path`.
Compiles and installs the class in memory and logs a durable `kind: "new-class"`
ChangeEntry (no disk write — that happens later in `Workspace flush`, Phase 2).
Raises a loud, specific `#beamtalk_error{}` (no silent fallback) when the target
already exists, lies outside the project tree, the declared class name does not
match the path basename, or a class of that name is already loaded. On success
returns the loaded class object(s), matching `load:`.
""".
-spec newClass(term(), term()) -> term().
newClass(Source, Path) ->
    ok = beamtalk_capability:require('newClass:at:', 'Workspace', <<"Workspace newClass:at:">>),
    case validate_new_class_args(Source, Path) of
        {ok, SourceBin, PathBin} ->
            case beamtalk_repl_loader_newclass:new_class(SourceBin, PathBin) of
                {ok, [ClassObject | _] = ClassObjects} ->
                    Name = atom_to_binary(beamtalk_class_object:name(ClassObject)),
                    Author = beamtalk_refactor_support:current_author_context(),
                    Recorded = beamtalk_workspace_class_source:text(Name),
                    beamtalk_refactor_support:note_warnings(
                        beamtalk_workspace_lint:notes(Name, undefined, class, Author) ++
                            beamtalk_workspace_layout:recorded_note(SourceBin, Recorded, Author)
                    ),
                    ClassObjects;
                {error, Err} ->
                    beamtalk_error:raise(Err)
            end;
        {error, Err} ->
            beamtalk_error:raise(Err)
    end.

%% Both arguments must be Strings. A non-String surfaces a typed error at the
%% `newClass:at:` boundary rather than a deep crash inside the loader.
-spec validate_new_class_args(term(), term()) ->
    {ok, binary(), binary()} | {error, #beamtalk_error{}}.
validate_new_class_args(Source, Path) ->
    case {beamtalk_text:unwrap(Source), beamtalk_text:unwrap(Path)} of
        {{ok, SourceBin}, {ok, PathBin}} -> {ok, SourceBin, PathBin};
        {error, _} -> {error, new_class_arg_type_error(<<"source">>, Source)};
        {_, error} -> {error, new_class_arg_type_error(<<"path">>, Path)}
    end.

-spec new_class_arg_type_error(binary(), term()) -> #beamtalk_error{}.
new_class_arg_type_error(ArgName, Value) ->
    TypeName = value_type_name(Value),
    Err0 = beamtalk_error:new(type_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'newClass:at:'),
    beamtalk_error:with_message(
        Err1,
        iolist_to_binary([
            <<"newClass:at: expects a String ">>, ArgName, <<", got ">>, TypeName
        ])
    ).

-doc """
Move `aClass`'s `.bt` file to `aNewPath` without changing its name (ADR 0114
Phase 2).

Called via `(Erlang beamtalk_workspace_interface_primitives) moveClass:
aClass to: aNewPath`, backing `Workspace moveClass:to:` — a pure filesystem-
organization operation modelled on `newClass:at:` (ADR 0082) the same way
`newClass:at:` itself is: a `Workspace`-level concern, not a class-protocol
message, since the class itself is completely unaffected (no name change, no
reference rewrite — every existing call site still names the class
correctly, because the class's own identity never changes).

Delegates classification, span resolution, and ChangeLog bookkeeping to
`beamtalk_repl_loader_rewrite:move_class/2`
— see that function's doc for the full refusal table (`no_source_file` for a
dynamic class, stdlib/dependency refusal mirroring `renameTo:`) and for why
this never needs to reinstall or re-resolve a class object: the class's own
pid never moves, so `aClass` itself is still the correct return value.

Raises a structured `#beamtalk_error{}` for a non-class-object `aClass`, a
non-String `aNewPath`, or any failure `move_class/2` reports. Returns `aClass`
unchanged on success.
""".
-spec moveClass(term(), term()) -> beamtalk_class_object:class_object().
moveClass(ClassArg, NewPath) ->
    ok = beamtalk_capability:require('moveClass:to:', 'Workspace', <<"Workspace moveClass:to:">>),
    case beamtalk_class_object:is_class(ClassArg) of
        false ->
            beamtalk_error:raise(move_class_arg_type_error(<<"a Behaviour for aClass">>, ClassArg));
        true ->
            ok
    end,
    NewPathBin =
        case beamtalk_text:unwrap(NewPath) of
            {ok, Bin} ->
                Bin;
            error ->
                beamtalk_error:raise(
                    move_class_arg_type_error(<<"a String for aNewPath">>, NewPath)
                )
        end,
    ClassName = beamtalk_class_object:name(ClassArg),
    case beamtalk_repl_loader_rewrite:move_class(ClassName, NewPathBin) of
        ok -> ClassArg;
        {error, Err} -> beamtalk_error:raise(Err)
    end.

-spec move_class_arg_type_error(binary(), term()) -> #beamtalk_error{}.
move_class_arg_type_error(Expected, Value) ->
    TypeName = value_type_name(Value),
    Err0 = beamtalk_error:new(type_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'moveClass:to:'),
    beamtalk_error:with_message(
        Err1,
        iolist_to_binary([
            <<"moveClass:to: expects ">>, Expected, <<", got ">>, TypeName
        ])
    ).

-doc """
Flush every pending durable+flushable Tier 1 ChangeEntry to disk (ADR 0082
Phase 2; Tier 1/2 split per ADR 0113 Phase 2).

Called via `(Erlang beamtalk_workspace_interface_primitives) flush`. Returns a
`FlushResult`-tagged map summarising what was written, what was skipped, and
what conflicted — a pending `'remove-class'` (Tier 2) entry is reported in
`skipped` (`reason => <<"destructive">>`), never applied here; see
`flushIncludingDestructive/0`. Hard runtime errors (e.g. the changelog server
is missing) are raised as structured `#beamtalk_error{}` so they surface at
the call site.
""".
-spec flush() -> flush_result().
flush() ->
    ok = beamtalk_capability:require(flush, 'Workspace', <<"Workspace flush">>),
    ok = beamtalk_repl_ops:require_save(flush, <<"Workspace flush">>),
    flush_result(beamtalk_workspace_flush:flush()).

-doc """
Flush only the Tier 1 ChangeEntries that match `Filter` (ADR 0082 Phase 2).

Called via `(Erlang beamtalk_workspace_interface_primitives) flush: filter`.
`Filter` may be a Class, a Symbol (e.g. `#'new-class'`), or a Dictionary
`#{ #file => "..." }` (Symbol-keyed). Anything else surfaces a structured
`#beamtalk_error{}`. Equivalent to `flush(Filter, false)`.
""".
-spec flush(term()) -> flush_result().
flush(Filter) ->
    ok = beamtalk_capability:require('flush:', 'Workspace', <<"Workspace flush:">>),
    ok = beamtalk_repl_ops:require_save('flush:', <<"Workspace flush:">>),
    ok = check_flush_class(Filter),
    flush_result(beamtalk_workspace_flush:flush(Filter)).

-doc """
Flush the ChangeEntries that match `Filter`, additionally applying Tier 2
(`'remove-class'`) entries within that scope when `ConfirmDestructive` is
`true` (ADR 0113 Phase 2).

Called via `(Erlang beamtalk_workspace_interface_primitives) flush: filter
confirmDestructive: confirmDestructive`, backing `Workspace flush: aClass
confirmDestructive: true`. `ConfirmDestructive` must be a literal Boolean —
never read from a workspace setting.
""".
-spec flush(term(), term()) -> flush_result().
flush(Filter, ConfirmDestructive) ->
    ok = beamtalk_capability:require(
        'flush:confirmDestructive:', 'Workspace', <<"Workspace flush:confirmDestructive:">>
    ),
    ok = beamtalk_repl_ops:require_save(
        'flush:confirmDestructive:', <<"Workspace flush:confirmDestructive:">>
    ),
    ok = check_flush_class(Filter),
    flush_result(beamtalk_workspace_flush:flush(Filter, ConfirmDestructive)).

%% The `FlushResult` value for Beamtalk code. The flush answers its texts (paths, class
%% names, reasons) as plain binaries, for the JSON of the REPL ops; here they are Strings
%% (BT-6914).
-spec flush_result({ok, map()} | {error, #beamtalk_error{}}) -> flush_result().
flush_result({ok, Summary}) -> beamtalk_primitive:deep_tag_strings(Summary);
flush_result({error, Err}) -> beamtalk_error:raise(Err).

%% A class given as the filter that is neither there nor in the ChangeLog raises
%% `class_not_found`: the flush would match nothing.
-spec check_flush_class(term()) -> ok.
check_flush_class(Filter) when ?IS_CLASS_OBJECT(Filter) ->
    Name = beamtalk_class_object:name(Filter),
    case beamtalk_workspace_changelog_views:class_or_entries_exist(atom_to_binary(Name, utf8)) of
        true -> ok;
        false -> beamtalk_refactor_support:raise_class_not_found(Name)
    end;
check_flush_class(_Filter) ->
    ok.

-doc """
Flush every pending durable+flushable ChangeEntry, Tier 1 *and* Tier 2
(ADR 0113 Phase 2).

Called via `(Erlang beamtalk_workspace_interface_primitives)
flushIncludingDestructive`, backing the unscoped `Workspace
flushIncludingDestructive` bare-unary selector.
""".
-spec flushIncludingDestructive() -> flush_result().
flushIncludingDestructive() ->
    ok = beamtalk_capability:require(
        flushIncludingDestructive, 'Workspace', <<"Workspace flushIncludingDestructive">>
    ),
    ok = beamtalk_repl_ops:require_save(
        flushIncludingDestructive, <<"Workspace flushIncludingDestructive">>
    ),
    flush_result(beamtalk_workspace_flush:flush_including_destructive()).

-doc """
Whole-image re-check (ADR 0105 Phase 3).

Called via `(Erlang beamtalk_workspace_interface_primitives) recheckImage`
from `Workspace recheckImage` / the REPL `:recheck image` alias. The
"complete but unbounded" path ADR 0105's Alternatives section keeps out of
the default per-reload trigger: re-checks every live class the workspace
has a recorded source for, unlike the automatic post-reload check (which
only re-checks the xref-filtered dependents of one changed selector).
Returns a Dictionary: `#findings` (a List of finding Dictionaries —
`#owner`, `#severity`, `#category`, `#message`, `#start`, `#end`),
`#checked` (classes a re-check round-trip completed for), `#stale`
(distinct classes with at least one finding).
""".
-spec recheckImage() -> map().
recheckImage() ->
    beamtalk_recheck:trigger_image().

-doc """
Revert a single ChangeEntry (ADR 0082 Phase 4; ADR 0113). Called via
`(Erlang beamtalk_workspace_interface_primitives) changeLogRevert: anEntry`
from `ChangeLog>>revert:`; the machinery lives in `beamtalk_workspace_revert`.
""".
-spec changeLogRevert(term()) -> term().
changeLogRevert(Entry) ->
    beamtalk_workspace_revert:changeLogRevert(Entry).

-doc """
Undo a list of ChangeEntry values in one step (ADR 0169). Called from
`ChangeLog>>revertAll:`; see `beamtalk_workspace_revert_set`.
""".
-spec changeLogRevertAll(term()) -> beamtalk_workspace_revert_set:summary().
changeLogRevertAll(Entries) ->
    beamtalk_workspace_revert_set:changeLogRevertAll(Entries).

-doc """
Side-agnostic revert by `(class, selector)` for non-FFI callers (ADR 0082
Phase 5). See `beamtalk_workspace_revert:revert_method/3`.
""".
-spec revert_method(binary(), binary()) -> {ok, term()} | {error, #beamtalk_error{}}.
revert_method(ClassNameBin, SelectorBin) ->
    beamtalk_workspace_revert:revert_method(ClassNameBin, SelectorBin).

-doc """
Side-aware revert (ADR 0112); see `beamtalk_workspace_revert:revert_method/3`.
""".
-spec revert_method(binary(), binary(), term()) -> {ok, term()} | {error, #beamtalk_error{}}.
revert_method(ClassNameBin, SelectorBin, SideArg) ->
    beamtalk_workspace_revert:revert_method(ClassNameBin, SelectorBin, SideArg).

-doc """
Discard every pending ChangeLog entry without writing to disk
(ADR 0082 Phase 4).

Called via `(Erlang beamtalk_workspace_interface_primitives) changeLogClear`
from `ChangeLog>>clear`. Drops every entry from the in-memory active view and
truncates the on-disk metadata segment (audit history is therefore reset).
Memory still holds the latest patched method versions until the next workspace
restart, when disk wins — matching the ADR contract:

  > `Workspace changes clear` discards the ChangeLog without writing. Memory
  > still holds the latest patched versions until the next workspace restart,
  > when disk wins.

Returns `nil` (Beamtalk's unit value). Idempotent: clearing an empty log is a
successful no-op.
""".
-spec changeLogClear() -> nil.
changeLogClear() ->
    ok = beamtalk_workspace_changelog:clear(),
    nil.

-doc """
Flush only the Tier 1 ChangeEntries whose kind or author_kind is in `KindsSet`
(ADR 0082 Phase 4).

Called via `(Erlang beamtalk_workspace_interface_primitives) changeLogFlushKinds: aSet`
from `ChangeLog>>flushKinds:`. `KindsSet` is a Beamtalk `Set` (tagged map)
or a List of Symbols. Accepted symbols:

  - entry kinds: `#instance`, `#class`, `#'new-class'`, `#'remove-method'`,
    `#'remove-class'`
  - author kinds: `#human`, `#agent`

Returns the same `FlushResult` summary as `Workspace flush`. Equivalent to
`changeLogFlushKinds(KindsSet, false)` — a matching Tier 2 entry
(`#'remove-class'`) is reported in `skipped`, not applied; see
`changeLogFlushKinds/2`.
""".
-spec changeLogFlushKinds(term()) -> flush_result().
changeLogFlushKinds(KindsSet) ->
    changeLogFlushKinds(KindsSet, false).

-doc """
Flush the ChangeEntries whose kind or author_kind is in `KindsSet`,
additionally applying Tier 2 (`#'remove-class'`) entries within that scope
when `ConfirmDestructive` is `true` (ADR 0113 Phase 2).

Called via `(Erlang beamtalk_workspace_interface_primitives) changeLogFlushKinds:
aSet confirmDestructive: confirmDestructive` from `ChangeLog>>flushKinds:confirmDestructive:`,
backing `Workspace changes flushKinds: aSet confirmDestructive: true`.
""".
-spec changeLogFlushKinds(term(), term()) -> flush_result().
changeLogFlushKinds(KindsSet, ConfirmDestructive) ->
    %% Same flush machinery as `flush/0,1,2`, so the same refusal on a release
    %% node (ADR 0125 §1.5). `changeLogFlushKinds/1` delegates here.
    ok = beamtalk_capability:require(
        'changes flushKinds:', 'Workspace', <<"Workspace changes flushKinds:">>
    ),
    ok = beamtalk_repl_ops:require_save('changes flushKinds:', <<"Workspace changes flushKinds:">>),
    case kinds_to_list(KindsSet) of
        {ok, Kinds} ->
            flush_result(beamtalk_workspace_flush:flush_kinds(Kinds, ConfirmDestructive));
        {error, Err} ->
            beamtalk_error:raise(Err)
    end.

%% Accept a Beamtalk Set (tagged map) or a List of atoms. Anything else
%% surfaces a type error rather than being silently coerced — a typo at the
%% callsite (`#agent` written as `agent`, a non-symbol element) should fail
%% loudly. An empty list flows through to `flush_kinds/1`, which rejects it
%% with the "use Workspace flush to flush everything" message.
-spec kinds_to_list(term()) -> {ok, [atom()]} | {error, #beamtalk_error{}}.
kinds_to_list(#{?BT_CLASS_TAG_KEY := 'Set'} = Set) ->
    {ok, beamtalk_set:as_list(Set)};
kinds_to_list(List) when is_list(List) ->
    {ok, List};
kinds_to_list(_Other) ->
    {error,
        filter_error_for(
            'flushKinds:',
            <<"flushKinds: expects a Set or List of kind Symbols">>
        )}.

-spec filter_error_for(atom(), binary()) -> #beamtalk_error{}.
filter_error_for(Selector, Message) ->
    Err0 = beamtalk_error:new(type_error, 'ChangeLog'),
    Err1 = beamtalk_error:with_selector(Err0, Selector),
    beamtalk_error:with_message(Err1, Message).

-doc """
Read the `autoflush` workspace setting (ADR 0082 Phase 4).

Default is `false`. When `true`, every successful durable in-memory patch
triggers `Workspace flush` synchronously after the install. Called via
`(Erlang beamtalk_workspace_interface_primitives) autoflush`.
""".
-spec autoflush() -> boolean().
autoflush() ->
    beamtalk_workspace_meta:get_setting(autoflush, false).

-doc """
Set the `autoflush` workspace setting (ADR 0082 Phase 4).

`Value` must be a Boolean. Setting `true` enables auto-flush after every
successful durable in-memory patch; `false` reverts to the explicit-flush
default. Persists to `metadata.json` so the setting survives workspace
restart. Called via
`(Erlang beamtalk_workspace_interface_primitives) autoflush: aBoolean`.

Returns the new value so the caller sees the effective state.
""".
-spec setAutoflush(term()) -> boolean().
setAutoflush(Value) when is_boolean(Value) ->
    %% To turn it on writes the edits of others from then on; off writes nothing.
    ok =
        case Value of
            true -> beamtalk_repl_ops:require_save('autoflush:', <<"Workspace autoflush: true">>);
            false -> ok
        end,
    ok = beamtalk_workspace_meta:set_setting(autoflush, Value),
    Value;
setAutoflush(Other) ->
    Err0 = beamtalk_error:new(type_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'autoflush:'),
    Msg = beamtalk_error:format_text("autoflush: expects a Boolean, got: ~tp", [
        Other
    ]),
    beamtalk_error:raise(beamtalk_error:with_message(Err1, Msg)).

-doc """
Return the full workspace namespace snapshot.
Called via `(Erlang beamtalk_workspace_interface_primitives) bindings`.
""".
-spec bindings() -> map().
bindings() ->
    UserBindings = all_user_bindings(),
    handle_bindings(UserBindings).

-doc """
Register a value in the workspace namespace under a given atom name.
Called via `(Erlang beamtalk_workspace_interface_primitives) bind: value as: name`.
""".
-spec bind(term(), As :: atom() | term()) -> 'nil'.
bind(Value, Name) ->
    ensure_bindings_table(),
    case to_atom_name(Name) of
        {error, Err} ->
            beamtalk_error:raise(Err);
        AtomName ->
            case check_bind_conflicts(AtomName) of
                ok ->
                    ok = beamtalk_eval_limits:check_copies(Value),
                    ets:insert(?WI_BINDINGS_TABLE, {AtomName, Value}),
                    nil;
                {error, Err} ->
                    beamtalk_error:raise(Err)
            end
    end.

-doc """
Remove a registered name from the workspace namespace.
Called via `(Erlang beamtalk_workspace_interface_primitives) unbind: name`.
""".
-spec unbind(atom() | term()) -> 'nil'.
unbind(Name) ->
    ensure_bindings_table(),
    case to_atom_name(Name) of
        {error, Err} ->
            beamtalk_error:raise(Err);
        AtomName ->
            case ets:lookup(?WI_BINDINGS_TABLE, AtomName) of
                [] ->
                    Err0 = beamtalk_error:new(name_not_found, 'Workspace'),
                    Err1 = beamtalk_error:with_selector(Err0, 'unbind:'),
                    beamtalk_error:raise(
                        beamtalk_error:with_message(
                            Err1,
                            iolist_to_binary([
                                atom_to_binary(AtomName, utf8),
                                <<" is not a registered workspace name">>
                            ])
                        )
                    );
                _ ->
                    ets:delete(?WI_BINDINGS_TABLE, AtomName),
                    nil
            end
    end.

%%% ============================================================================
%%% Session navigation (ADR 0081 Phases 5 & 7)
%%% ============================================================================

-doc """
Return the calling session as a `Session` value, or `nil` outside a REPL eval.

Called via `(Erlang beamtalk_workspace_interface_primitives) currentSession`,
backing `Workspace currentSession`. Delegates to `beamtalk_session_primitives:current/0`
so it returns the *identical* value to `Session current` (the same minted
`Session` carrying the calling session's id and shell PID, or `nil` when no
session context is seeded — e.g. compiled program code). There is no `hasSession`
predicate: callers guard with `Workspace currentSession isNil` /
`Session current ifNotNil: [:s | ...]`.
""".
-spec currentSession() -> beamtalk_session_primitives:session() | nil.
currentSession() ->
    beamtalk_session_primitives:current().

-doc """
Return a `List` of `Session` values, one per live shell, backing
`Workspace sessions`.

Called via `(Erlang beamtalk_workspace_interface_primitives) sessions`. Delegates
to `beamtalk_session_primitives:liveSessions/0`, which enumerates live shells and
mints each `Session` value the same way `withId/1` does, so the values work with
the instance reads (`s id`, `s bindings keys`) and reject cross-session writes.
""".
-spec sessions() -> [beamtalk_session_primitives:session()].
sessions() ->
    beamtalk_session_primitives:liveSessions().

%%% ============================================================================
%%% Supervisor lifecycle management
%%% ============================================================================

-doc """
Start and attach a user supervisor to the workspace supervision tree.

Called via `(Erlang beamtalk_workspace_interface_primitives) startSupervisor: MySup`.
The class must be a Supervisor or DynamicSupervisor subclass. The supervisor
is started as a dynamic child of `beamtalk_workspace_sup` with `temporary`
restart (user supervisors are not auto-restarted — the user re-attaches
explicitly during iterative development).

If the supervisor is already running under the workspace tree, returns the
existing instance (idempotent).
""".
-spec startSupervisor(term()) -> term().
startSupervisor(ClassArg) ->
    case beamtalk_class_object:is_class(ClassArg) of
        false ->
            raise_start_supervisor_type_error(<<"Expected a Supervisor class">>);
        true ->
            ok
    end,
    {ClassName, Module} = beamtalk_refactor_support:argument_class(ClassArg),
    case beamtalk_supervisor:is_supervisor(ClassName) of
        false ->
            NameBin = atom_to_binary(ClassName, utf8),
            raise_start_supervisor_type_error(
                iolist_to_binary([NameBin, <<" is not a Supervisor or DynamicSupervisor subclass">>])
            );
        true ->
            ok
    end,
    do_start_supervisor(ClassName, Module).

do_start_supervisor(ClassName, Module) ->
    ChildId = {user_supervisor, ClassName},
    ChildSpec = #{
        id => ChildId,
        start => {Module, start_link, []},
        restart => temporary,
        shutdown => infinity,
        type => supervisor,
        modules => [Module]
    },
    case supervisor:start_child(beamtalk_workspace_sup, ChildSpec) of
        {ok, Pid} ->
            {beamtalk_supervisor, ClassName, Module, Pid};
        {error, {already_started, _Pid}} ->
            %% Process is already running. If the child spec is registered
            %% under our workspace supervisor (same ChildId), this is an
            %% idempotent call — return the actual handle from which_children
            %% (not the caller's Module, which may be stale after a reload).
            %% Otherwise, the supervisor was started standalone.
            case workspace_child_handle(ChildId) of
                {ok, Handle} ->
                    Handle;
                not_found ->
                    NameBin = atom_to_binary(ClassName, utf8),
                    raise_start_supervisor_error(
                        iolist_to_binary([
                            NameBin,
                            <<" is already running; stop it first, then attach to the workspace">>
                        ])
                    )
            end;
        {error, already_present} ->
            %% Child spec exists but process is not running (was previously stopped).
            %% Delete the stale spec and re-add to support iterative development.
            _ = supervisor:delete_child(beamtalk_workspace_sup, ChildId),
            case supervisor:start_child(beamtalk_workspace_sup, ChildSpec) of
                {ok, Pid} ->
                    {beamtalk_supervisor, ClassName, Module, Pid};
                {error, Reason} ->
                    raise_start_supervisor_error(Reason)
            end;
        {error, Reason} ->
            raise_start_supervisor_error(Reason)
    end.

-doc """
Return the actual attached handle for a workspace child.
Reads from which_children to get the real module and pid (which may differ
from the caller's ClassArg after a class reload).
""".
-spec workspace_child_handle(term()) -> {ok, tuple()} | not_found.
workspace_child_handle(ChildId = {user_supervisor, ClassName}) ->
    case lists:keyfind(ChildId, 1, supervisor:which_children(beamtalk_workspace_sup)) of
        {ChildId, Pid, supervisor, [RunningModule]} when is_pid(Pid) ->
            {ok, {beamtalk_supervisor, ClassName, RunningModule, Pid}};
        _ ->
            not_found
    end.

% elp:fixme W0048 intentional suppression for dynamic dispatch
-dialyzer({no_return, raise_start_supervisor_type_error/1}).
raise_start_supervisor_type_error(Message) ->
    Err0 = beamtalk_error:new(type_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'startSupervisor:'),
    beamtalk_error:raise(beamtalk_error:with_message(Err1, Message)).

% elp:fixme W0048 intentional suppression for dynamic dispatch
-dialyzer({no_return, raise_start_supervisor_error/1}).
raise_start_supervisor_error(Message) when is_binary(Message) ->
    Err0 = beamtalk_error:new(runtime_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'startSupervisor:'),
    beamtalk_error:raise(beamtalk_error:with_message(Err1, Message));
raise_start_supervisor_error(Reason) ->
    Err0 = beamtalk_error:new(runtime_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'startSupervisor:'),
    beamtalk_error:raise(
        beamtalk_error:with_message(
            Err1,
            beamtalk_error:format_text("Failed to start supervisor: ~tp", [
                Reason
            ])
        )
    ).

-doc """
Stop and remove a supervisor from the workspace.

Called via `(Erlang beamtalk_workspace_interface_primitives) stopSupervisor: MySup`.
Works for both workspace-attached supervisors and the root application
supervisor. Cleanly shuts down the supervisor and all its children.
""".
-spec stopSupervisor(term()) -> nil.
stopSupervisor(ClassArg) ->
    case beamtalk_class_object:is_class(ClassArg) of
        false ->
            raise_stop_supervisor_type_error(<<"Expected a Supervisor class">>);
        true ->
            ok
    end,
    {ClassName, _Module} = beamtalk_refactor_support:argument_class(ClassArg),
    case beamtalk_supervisor:is_supervisor(ClassName) of
        false ->
            raise_stop_supervisor_type_error(
                iolist_to_binary([
                    atom_to_binary(ClassName, utf8),
                    <<" is not a Supervisor or DynamicSupervisor subclass">>
                ])
            );
        true ->
            ok
    end,
    do_stop_supervisor(ClassName).

do_stop_supervisor(ClassName) ->
    ChildId = {user_supervisor, ClassName},
    case supervisor:terminate_child(beamtalk_workspace_sup, ChildId) of
        ok ->
            _ = supervisor:delete_child(beamtalk_workspace_sup, ChildId),
            nil;
        {error, not_found} ->
            %% Not a workspace-attached supervisor — check if it's the root
            %% application supervisor. If so, stop it and clear the ETS entry.
            case beamtalk_supervisor:get_root() of
                {beamtalk_supervisor, ClassName, _Module, Pid} ->
                    try
                        gen_server:stop(Pid)
                    catch
                        %% gen_server:stop/1 exits with bare `noproc` for a
                        %% dead root (BT-3984); already stopped is the goal.
                        exit:noproc -> ok;
                        exit:{noproc, _} -> ok
                    end,
                    beamtalk_supervisor:clear_root(),
                    nil;
                _ ->
                    NameBin = atom_to_binary(ClassName, utf8),
                    Err0 = beamtalk_error:new(runtime_error, 'Workspace'),
                    Err1 = beamtalk_error:with_selector(Err0, 'stopSupervisor:'),
                    beamtalk_error:raise(
                        beamtalk_error:with_message(
                            Err1,
                            iolist_to_binary([NameBin, <<" is not attached to the workspace">>])
                        )
                    )
            end
    end.

% elp:fixme W0048 intentional suppression for dynamic dispatch
-dialyzer({no_return, raise_stop_supervisor_type_error/1}).
raise_stop_supervisor_type_error(Message) ->
    Err0 = beamtalk_error:new(type_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'stopSupervisor:'),
    beamtalk_error:raise(beamtalk_error:with_message(Err1, Message)).

-doc """
Return the direct dependencies of the current workspace package.

Called via `(Erlang beamtalk_workspace_interface_primitives) dependencies`.
Returns a map of `#{PackageName => PackageInfoMap}` for each direct dependency
of the current workspace package. Returns an empty map if the workspace
has no package name or no dependencies.
""".
-spec dependencies() -> #{beamtalk_string:t() => map()}.
dependencies() ->
    case beamtalk_workspace_meta:get_package_name() of
        undefined ->
            #{};
        PkgName ->
            DepNames = beamtalk_package:dependencies_if_loaded(PkgName),
            maps:from_list(
                lists:filtermap(
                    fun(DepName) ->
                        try
                            Info = beamtalk_package:named(DepName),
                            {true, {DepName, Info}}
                        catch
                            error:_ -> false
                        end
                    end,
                    DepNames
                )
            )
    end.

%%% ============================================================================
%%% Project sync
%%% ============================================================================

-doc """
Perform an incremental project sync from the current working directory.

Called via `(Erlang beamtalk_workspace_interface_primitives) sync`.
Delegates to `beamtalk_workspace_project_sync:sync_project/2` which handles
incremental compilation (mtime tracking, native .erl files, dependency
ordering) and returns a result map.

Returns a Dictionary with keys:
  - `#summary` — human-readable summary (e.g. "Reloaded 2 of 5 files (3 unchanged)")
  - `#classes` — List of loaded class name Strings
  - `#errors` — List of error Dictionaries (empty on success)
  - `#changedCount` — number of files reloaded
  - `#unchangedCount` — number of unchanged files
  - `#deletedCount` — number of deleted files
  - `#dependencies` — List of names of the dependencies that were reloaded
""".
-spec sync() -> map().
sync() ->
    ok = beamtalk_capability:require(sync, 'Workspace', <<"Workspace sync">>),
    case beamtalk_workspace_project_sync:sync_project(".", #{}) of
        {ok, Result} ->
            %% For the caller's reply, such as an eval's.
            ok = beamtalk_refactor_support:note_warnings(
                maps:get(warnings, Result) ++ beamtalk_workspace_staging:kept_warnings()
            ),
            #{
                summary => maps:get(summary, Result),
                classes => maps:get(classes, Result),
                %% Those of the dependencies too, as `load-project` reports them.
                errors => beamtalk_workspace_project_sync:sync_errors(Result),
                changedCount => maps:get(changed_count, Result),
                unchangedCount => maps:get(unchanged_count, Result),
                deletedCount => maps:get(deleted_count, Result),
                dependencies => maps:get(dependencies, Result)
            };
        {error, Err} ->
            beamtalk_error:raise(Err)
    end.

%%% ============================================================================
%%% Stable external API
%%% ============================================================================

-doc """
Return workspace-level user bindings (for REPL session injection).
Called before each eval to merge workspace bindings into session bindings.
Returns #{} when the workspace meta process is not running (workspace down).
""".
-spec get_user_bindings() -> #{atom() => term()}.
get_user_bindings() ->
    case whereis(beamtalk_workspace_meta) of
        undefined ->
            #{};
        _ ->
            all_user_bindings()
    end.

-doc """
Return non-class workspace globals for session binding injection:
the user-registered bind:as: names. Class objects are excluded.
""".
-spec get_session_bindings() -> #{atom() => term()}.
get_session_bindings() ->
    get_user_bindings().

-doc """
Resolve a bare name against the session locals and the live workspace sources.

ADR 0081 Phase 1: the single shared resolver. Replaces eager workspace
injection — instead of copying globals into each session at init, a free
identifier is resolved lazily, in order:

1. session locals map (`Locals`) — checked first so a session local **shadows**
   a workspace global of the same name (e.g. `x := 5` then `x` resolves to the
   local even if `x` is also a `bind:as:` entry);
2. an object that the IDE lent to its agent (`beamtalk_workspace_lent_names`), for a
   name of that form only; one that was taken back raises an error that says so;
3. `bind:as:` registry (the workspace user-bindings ETS table);
4. class registry (`Counter`, `Integer`, `Transcript`, …) → a class object;
5. otherwise raise `undefined_variable`.

(There is no singleton tier since ADR 0129: `Beamtalk`, `Workspace` and
`Transcript` are ordinary class-side facades.)

Used by **both** the REPL codegen free-identifier fallthrough and (later)
`Session resolve:`, so the two cannot drift. `Locals` is the eval-time
bindings map, which carries internal keys (the `__`-prefixed convention, e.g.
`__workspace_user_bindings__`); these never collide with a resolved name
because they are not valid source identifiers, so callers never look them up
here.
""".
-spec resolve_name(map(), atom()) -> term().
resolve_name(Locals, Name) when is_map(Locals), is_atom(Name) ->
    case maps:find(Name, Locals) of
        {ok, Value} ->
            Value;
        error ->
            resolve_workspace_name(Name)
    end.

%% Tiers 2–5 of resolve_name/2: the live workspace sources, checked after locals.
-spec resolve_workspace_name(atom()) -> term().
resolve_workspace_name(Name) ->
    case beamtalk_workspace_lent_names:lookup(Name) of
        {ok, Value} ->
            Value;
        gone ->
            beamtalk_error:raise(beamtalk_workspace_lent_names:gone_error(Name));
        busy ->
            beamtalk_error:raise(beamtalk_workspace_lent_names:busy_error(Name));
        error ->
            resolve_bound_name(Name)
    end.

-spec resolve_bound_name(atom()) -> term().
resolve_bound_name(Name) ->
    case lookup_user_binding(Name) of
        {ok, BindValue} ->
            BindValue;
        error ->
            case lookup_class_object(Name) of
                {ok, ClassObj} ->
                    ClassObj;
                error ->
                    raise_undefined_variable(Name)
            end
    end.

%% Tier 3: bind:as: registry (workspace user bindings ETS).
-spec lookup_user_binding(atom()) -> {ok, term()} | error.
lookup_user_binding(Name) ->
    case ets:info(?WI_BINDINGS_TABLE, id) of
        undefined ->
            error;
        _ ->
            case ets:lookup(?WI_BINDINGS_TABLE, Name) of
                [{Name, Value}] -> {ok, Value};
                [] -> error
            end
    end.

%% Tier 4: class registry → a class object tuple, mirroring REPL codegen for a
%% capitalised name (`{'$beamtalk_class', Name}`).
-spec lookup_class_object(atom()) -> {ok, tuple()} | error.
lookup_class_object(Name) ->
    case beamtalk_runtime_api:class_exists(Name) of
        false -> error;
        true -> {ok, beamtalk_class_object:new(Name)}
    end.

%% Tier 5: genuinely unknown name — raise undefined_variable (same error the
%% REPL surfaces today for an unbound identifier).
-spec raise_undefined_variable(atom()) -> no_return().
raise_undefined_variable(Name) ->
    beamtalk_error:raise(beamtalk_repl_errors:ensure_structured_error({undefined_variable, Name})).

-doc """
Resolve a capitalised class reference whose name is not a session local.

ADR 0081 Phase 1: the REPL codegen for a `ClassReference` checks the
session locals map first (so a session local of the same name takes precedence)
and, on a miss, calls this. Reuses the same class-registry tier as
`resolve_name/2` so resolution cannot drift, but raises `class_not_found`
(not `undefined_variable`) for a genuinely unknown class — preserving the
existing "No class is called `X`." REPL error.

(Note: a capitalised name parses as a `ClassReference`, not an assignment
target, so it cannot itself be rebound via `:=`; the locals check still runs
for symmetry with `resolve_name/2` and is essentially always a miss here.)

`Locals` is accepted for symmetry with `resolve_name/2` and to allow a future
caller to thread the session map; the codegen has already excluded a local hit
before reaching here.
""".
-spec resolve_class_reference(map(), atom()) -> term().
resolve_class_reference(_Locals, Name) when is_atom(Name) ->
    case lookup_class_object(Name) of
        {ok, ClassObj} ->
            ClassObj;
        error ->
            raise_class_not_found(Name)
    end.

-spec raise_class_not_found(atom()) -> no_return().
raise_class_not_found(Name) ->
    Err0 = beamtalk_error:new(class_not_found, Name),
    Hint = iolist_to_binary([
        <<"Define ">>,
        atom_to_binary(Name, utf8),
        <<" with: Object subclass: ">>,
        atom_to_binary(Name, utf8)
    ]),
    beamtalk_error:raise(beamtalk_error:with_near(Err0, {class, Name}, Hint)).

%%% ============================================================================
%%% Internal helpers — ETS management
%%% ============================================================================

-doc """
Create the bindings ETS table owned by the calling process.
Must be called from a long-lived process (beamtalk_workspace_bootstrap) so that
the table is not deleted when short-lived eval worker processes exit.
""".
-spec create_bindings_table() -> ok.
create_bindings_table() ->
    case ets:info(?WI_BINDINGS_TABLE, id) of
        undefined ->
            ets:new(?WI_BINDINGS_TABLE, [set, public, named_table]),
            ok;
        _ ->
            ok
    end.

-doc """
Ensure the bindings ETS table exists.
Creates it on first call; safe to call repeatedly.
""".
-spec ensure_bindings_table() -> ok.
ensure_bindings_table() ->
    case ets:info(?WI_BINDINGS_TABLE, id) of
        undefined ->
            try
                ets:new(?WI_BINDINGS_TABLE, [set, public, named_table])
            catch
                error:badarg ->
                    %% Another process created it concurrently — that's fine
                    ok
            end,
            ok;
        _ ->
            ok
    end.

-doc "Read all user bindings as a map.".
-spec all_user_bindings() -> #{atom() => term()}.
all_user_bindings() ->
    case ets:info(?WI_BINDINGS_TABLE, id) of
        undefined ->
            #{};
        _ ->
            maps:from_list(evict_class_shadowing_bindings(ets:tab2list(?WI_BINDINGS_TABLE)))
    end.

-doc """
`bind:as:` refuses a class name, but a class can be defined (REPL, file load,
dependency) after a binding of the same name exists. The binding would hide the
class, so the class wins: the stale binding is removed and a warning logged
(BT-6185). Every read of the bindings goes through `all_user_bindings/0`, so
every load path is covered without a per-call-site hook.
""".
-spec evict_class_shadowing_bindings([{atom(), term()}]) -> [{atom(), term()}].
evict_class_shadowing_bindings(Entries) ->
    lists:filter(
        fun({Name, _Value}) ->
            case is_registered_class_name(Name) of
                true ->
                    ets:delete(?WI_BINDINGS_TABLE, Name),
                    ?LOG_WARNING(
                        "Binding ~ts removed: a class of that name was defined",
                        [Name],
                        #{domain => [beamtalk, runtime]}
                    ),
                    false;
                false ->
                    true
            end
        end,
        Entries
    ).

%%% ============================================================================
%%% Internal method implementations
%%% ============================================================================

-doc "Return all loaded user classes (those with a source file recorded).".
-spec handle_classes() -> [tuple()].
handle_classes() ->
    beamtalk_runtime_api:user_classes().

-doc """
Load a .bt file, compiling and registering the class.
On success, returns the loaded class object(s) so the REPL displays what was loaded.
""".
-spec handle_load(term()) -> term() | {error, #beamtalk_error{}}.
handle_load(Path) ->
    case beamtalk_text:unwrap(Path) of
        {ok, Bin} ->
            load_path(beamtalk_native_text:to_native(Bin));
        error ->
            Err0 = beamtalk_error:new(type_error, 'Workspace'),
            Err1 = beamtalk_error:with_selector(Err0, 'load:'),
            {error,
                beamtalk_error:with_message(
                    Err1,
                    iolist_to_binary([
                        <<"load: expects a String path, got ">>, value_type_name(Path)
                    ])
                )}
    end.

-spec load_path(string()) -> term() | {error, #beamtalk_error{}}.
load_path(Path) ->
    %% Demand-driven native .erl recompilation. Previously
    %% wired into the deprecated `load-file` op handler; mirror the same
    %% pre-step here so `Workspace load: "path"` keeps native FFI working
    %% for package projects with `native/*.erl` sources.
    %%
    %% Native compile failures are surfaced as a structured `#beamtalk_error{}`
    %% so callers see the FFI break at the `load:` boundary rather than a
    %% silent log + downstream "function undefined" at runtime.
    case
        beamtalk_workspace_native_build:maybe_recompile_native_deps(
            Path, beamtalk_workspace_native_build:find_project_root(Path)
        )
    of
        {ok, _Count} ->
            handle_load_after_native(Path);
        {error, NativeErrors} ->
            ?LOG_ERROR(
                "Workspace load: native .erl compilation failed for ~ts: ~p",
                [Path, NativeErrors],
                #{domain => [beamtalk, workspace]}
            ),
            Err0 = beamtalk_error:new(native_compile_failed, 'Workspace'),
            Err1 = beamtalk_error:with_selector(Err0, 'load:'),
            Err2 = beamtalk_error:with_message(
                Err1,
                iolist_to_binary([
                    <<"Native .erl compilation failed for ">>,
                    beamtalk_native_text:from_native(Path)
                ])
            ),
            Err3 = beamtalk_error:with_details(Err2, #{
                %% BT-4229: `Path` is a charlist here; record it as a String.
                path => beamtalk_primitive:string_from_binary(
                    beamtalk_native_text:from_native(Path)
                ),
                errors => NativeErrors
            }),
            {error, Err3}
    end.

%% Path post-step extracted so the native-compile error path
%% short-circuits without falling through to reload_class_file/1.
-spec handle_load_after_native(string()) -> term() | {error, #beamtalk_error{}}.
handle_load_after_native(Path) ->
    case beamtalk_repl_loader_reload:reload_class_file(Path) of
        {ok, ClassNames} ->
            %% The reload recorded each class's stored source (the file it
            %% compiled) in one edit of the single writer (BT-5724), so subsequent
            %% `Class >> selector => body` patches merge into it.
            loaded_class_objects(ClassNames);
        {error, {file_not_found, _}} ->
            Err0 = beamtalk_error:new(file_not_found, 'Workspace'),
            Err1 = beamtalk_error:with_selector(Err0, 'load:'),
            {error,
                beamtalk_error:with_message(
                    Err1,
                    iolist_to_binary([
                        <<"File not found: ">>, beamtalk_native_text:from_native(Path)
                    ])
                )};
        {error, Reason} ->
            %% Surface structured compile/semantic errors through `Workspace load:`
            %% so e2e callers see specific error reasons (cannot subclass sealed class,
            %% cannot assign to field, etc.) rather than a generic "Failed to load".
            %% The migration target for the deprecated `load-file` op was already running
            %% through `ensure_structured_error/1`; mirror that here.
            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
    end.

-doc "Return the full workspace bindings snapshot.".
-spec handle_bindings(map()) -> map().
handle_bindings(UserBindings) ->
    Base = UserBindings,
    Classes = handle_classes(),
    lists:foldl(
        fun
            (ClassObj, Acc) when ?IS_CLASS_OBJECT(ClassObj) ->
                Acc#{beamtalk_class_object:name(ClassObj) => ClassObj};
            (_, Acc) ->
                Acc
        end,
        Base,
        Classes
    ).

-doc "Convert a name argument to an atom.".
-spec to_atom_name(term()) -> atom() | {error, #beamtalk_error{}}.
to_atom_name(Name) when is_atom(Name) -> Name;
to_atom_name(Other) ->
    TypeName = value_type_name(Other),
    Err0 = beamtalk_error:new(type_error, 'Workspace'),
    {error,
        beamtalk_error:with_message(
            Err0,
            iolist_to_binary([<<"Expected a Symbol name, got ">>, TypeName])
        )}.

-doc "Check if a name conflicts with Beamtalk system globals.".
-spec check_bind_conflicts(atom()) -> ok | {error, #beamtalk_error{}}.
check_bind_conflicts(AtomName) ->
    case is_registered_class_name(AtomName) of
        true ->
            Err0 = beamtalk_error:new(name_conflict, 'Workspace'),
            Err1 = beamtalk_error:with_selector(Err0, 'bind:as:'),
            {error,
                beamtalk_error:with_message(
                    Err1,
                    iolist_to_binary([
                        atom_to_binary(AtomName, utf8),
                        <<" is a class name and cannot be shadowed by a binding">>
                    ])
                )};
        false ->
            ok
    end.

-doc """
Whether `Name` is a live registered class, from the stdlib, the project or a
dependency: `bind:as:` must not shadow any class name, because a binding wins
over the class at name resolution and would hide it (BT-6185).
""".
-spec is_registered_class_name(atom()) -> boolean().
is_registered_class_name(Name) ->
    beamtalk_class_registry:class_exists(Name).

-doc """
Resolve loaded ClassNames maps to a Beamtalk List of class objects.
Always returns a List (possibly empty) so callers have a uniform type.
""".
-spec loaded_class_objects([map()]) -> list().
loaded_class_objects(ClassNames) ->
    Objects = lists:filtermap(
        fun
            (#{name := Name}) when is_list(Name) ->
                try list_to_existing_atom(Name) of
                    Atom ->
                        case beamtalk_runtime_api:class_exists(Atom) of
                            false ->
                                ?LOG_WARNING(
                                    "loaded_class_objects: class ~p not found in registry after load",
                                    [Name],
                                    #{domain => [beamtalk, runtime]}
                                ),
                                false;
                            true ->
                                {true, beamtalk_class_object:new(Atom)}
                        end
                catch
                    error:badarg ->
                        ?LOG_WARNING(
                            "loaded_class_objects: class name ~p is not a known atom",
                            [Name],
                            #{domain => [beamtalk, runtime]}
                        ),
                        false
                end;
            (Entry) ->
                ?LOG_WARNING("loaded_class_objects: unexpected entry shape ~p", [Entry], #{
                    domain => [beamtalk, runtime]
                }),
                false
        end,
        ClassNames
    ),
    Objects.

-doc "The name of the class of `Value`, for an error about a wrong argument.".
-spec value_type_name(term()) -> binary().
value_type_name(Value) ->
    atom_to_binary(beamtalk_runtime_api:primitive_class_of(Value), utf8).
