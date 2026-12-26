%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_callback).

%%% **DDD Context:** Runtime Context

-moduledoc """
The runtime's seam into the workspace layer (BT-4792).

`beamtalk_runtime` sits below `beamtalk_workspace` and cannot depend on it at
compile time, yet its refactoring and reload primitives (`removeSelector:`,
`renameTo:`, `compile:source:`, `reload`, the Inspector's `evaluate:`) need
the workspace's compile-and-install pipeline. This module is that seam:

* **`-callback`s** declare the operations the workspace layer provides. The
  workspace module that implements them (`beamtalk_workspace_callback_impl`) declares
  `-behaviour(beamtalk_workspace_callback)`, so the compiler checks its
  exports against this contract.
* **Wrapper functions** (one per callback) are what runtime code calls. They
  are ordinary exported functions in this app, so `rebar3 xref` sees every
  call site — unlike the `erlang:apply/3` calls they replace.
* **Registration** is a `persistent_term`. The workspace installs its module
  with `register/1` when it starts and removes it with `unregister/0` when it
  stops. With nothing registered every wrapper answers
  `{error, no_workspace}` (the `ok`-returning best-effort ones answer
  `{error, no_workspace}` too, and their callers ignore it).
""".

-include("beamtalk.hrl").

-export([register/1, register_if_loaded/1, unregister/0, registered_module/0]).
-export([install/1, uninstall/0]).

%% Wrappers, one per callback.
-export([
    reload_class_file/2,
    eval_with_self/2,
    compile_method/7,
    precheck_method/4,
    remove_method/5,
    rewrite_sites/2,
    validate_sites/2,
    emit_rewrite_change_entry/2,
    capture_class_removal_snapshot/1,
    emit_remove_class_change_entry/4,
    report_late_hot_reload_failure/3,
    installs_class/1,
    with_class_edit_lock/2,
    commit_class_removal/3,
    claim_commit/0,
    with_free_class_edit_lock/2,
    with_free_class_edit_lock/3,
    with_discovered_classes_edit_lock/2
]).

-define(KEY, {beamtalk_runtime, workspace_callback}).
-define(PREVIOUS_KEY, {beamtalk_runtime, workspace_callback_previous}).

-type no_workspace() :: {error, no_workspace}.
%% Outcome of recording a ChangeLog entry: `ok`, or a user-visible warning when
%% the live change was not recorded (BT-5084).
-type emit_result() :: ok | {warning, binary()}.
-export_type([no_workspace/0, emit_result/0]).

-callback reload_class_file(string(), atom()) -> {ok, [map()]} | {error, term()}.
-callback eval_with_self(term(), binary() | string()) ->
    {ok, term()} | {error, term()}.
-callback compile_method(
    binary(),
    atom() | binary(),
    binary(),
    durable | ephemeral,
    binary(),
    human | agent,
    instance | class
) -> {ok, binary()} | {error, term()}.
-callback precheck_method(binary(), atom() | binary(), binary(), instance | class) ->
    {ok, term()} | {error, term()}.
-callback remove_method(binary(), atom() | binary(), instance | class, binary(), human | agent) ->
    {ok, binary()} | {error, term()}.
-callback rewrite_sites(map() | undefined, [map()]) -> {ok, map()} | {error, term()}.
-callback validate_sites(map() | undefined, [map()]) -> ok | {error, term()}.
-callback emit_rewrite_change_entry(map(), map()) -> emit_result().
-callback capture_class_removal_snapshot(binary()) -> map().
-callback emit_remove_class_change_entry(binary(), map(), binary(), human | agent) ->
    emit_result() | {appended, non_neg_integer()}.
-callback report_late_hot_reload_failure(atom(), pid(), {error, term()}) -> ok.
-callback installs_class(atom()) -> boolean().
-callback with_class_edit_lock(atom(), fun(() -> T)) -> T.
-callback commit_class_removal(atom(), fun(() -> ok), fun((record | recorded) -> T)) -> T.
-callback claim_commit() -> ok.
-callback with_free_class_edit_lock([atom()], fun(() -> T), integer()) -> T.
-callback with_discovered_classes_edit_lock(
    fun(() -> {[atom() | binary()], P}), fun((P) -> T)
) -> T.

%%% Registration

-doc "Install `Module` as this node's workspace callback module.".
-spec register(module()) -> ok.
register(Module) when is_atom(Module) ->
    %% persistent_term:put/2 of an unchanged value is a no-op (no global GC).
    persistent_term:put(?KEY, Module).

-doc """
Install `Module` only if its code can be loaded; otherwise leave the node as
it is (no workspace). For hosts that have the workspace code on the path but
run no workspace supervisor — `beamtalk test` — where the callback's pure
classification and compile entry points must still answer, exactly as the
`erlang:apply` calls this module replaced did.
""".
-spec register_if_loaded(module()) -> ok.
register_if_loaded(Module) when is_atom(Module) ->
    case code:ensure_loaded(Module) of
        {module, Module} -> register(Module);
        {error, _} -> ok
    end.

-doc """
Install `Module` for the life of a workspace, remembering what was registered
before so `uninstall/0` can put it back. `beamtalk test` registers a callback
before any workspace runs; a workspace that starts and stops under it must not
leave later tests without one. The first install records the original value
and later installs keep it, so a workspace guard that is killed and restarted
(its `terminate/2` never ran) does not mistake its own registration for the
original.
""".
-spec install(module()) -> ok.
install(Module) when is_atom(Module) ->
    case persistent_term:get(?PREVIOUS_KEY, undefined) of
        undefined -> persistent_term:put(?PREVIOUS_KEY, registered_module());
        _Recorded -> ok
    end,
    register(Module).

-doc "Undo `install/1`: restore the registration that preceded it, or remove it.".
-spec uninstall() -> ok.
uninstall() ->
    case persistent_term:get(?PREVIOUS_KEY, undefined) of
        {ok, Previous} -> register(Previous);
        _NoneOrUnrecorded -> unregister()
    end,
    _ = persistent_term:erase(?PREVIOUS_KEY),
    ok.

-doc "Remove the workspace callback module (the workspace is stopping).".
-spec unregister() -> ok.
unregister() ->
    _ = persistent_term:erase(?KEY),
    ok.

-doc "The registered workspace callback module, or `none`.".
-spec registered_module() -> {ok, module()} | none.
registered_module() ->
    case persistent_term:get(?KEY, undefined) of
        undefined -> none;
        Module -> {ok, Module}
    end.

%%% Wrappers

-spec reload_class_file(string(), atom()) -> {ok, [map()]} | {error, term()} | no_workspace().
reload_class_file(Path, ExpectedClassName) ->
    invoke(reload_class_file, [Path, ExpectedClassName]).

-spec eval_with_self(term(), binary() | string()) ->
    {ok, term()} | {error, term()} | no_workspace().
eval_with_self(Self, Source) ->
    invoke(eval_with_self, [Self, Source]).

-spec compile_method(
    binary(),
    atom() | binary(),
    binary(),
    durable | ephemeral,
    binary(),
    human | agent,
    instance | class
) -> {ok, binary()} | {error, term()} | no_workspace().
compile_method(ClassNameBin, Selector, Source, Intent, Author, AuthorKind, Side) ->
    invoke(compile_method, [ClassNameBin, Selector, Source, Intent, Author, AuthorKind, Side]).

-spec precheck_method(binary(), atom() | binary(), binary(), instance | class) ->
    {ok, term()} | {error, term()} | no_workspace().
precheck_method(ClassNameBin, Selector, Source, Side) ->
    invoke(precheck_method, [ClassNameBin, Selector, Source, Side]).

-doc """
Remove a method and record it in the ChangeLog, as one edit: a removal that lands is recorded
whatever happens to the caller (BT-7208).
""".
-spec remove_method(binary(), atom() | binary(), instance | class, binary(), human | agent) ->
    {ok, binary()} | {error, term()} | no_workspace().
remove_method(ClassNameBin, Selector, Side, Author, AuthorKind) ->
    invoke(remove_method, [ClassNameBin, Selector, Side, Author, AuthorKind]).

-spec rewrite_sites(map() | undefined, [map()]) -> {ok, map()} | {error, term()} | no_workspace().
rewrite_sites(DefinitionSite, ReferenceSites) ->
    invoke(rewrite_sites, [DefinitionSite, ReferenceSites]).

-spec validate_sites(map() | undefined, [map()]) -> ok | {error, term()} | no_workspace().
validate_sites(DefinitionSite, ReferenceSites) ->
    invoke(validate_sites, [DefinitionSite, ReferenceSites]).

-spec emit_rewrite_change_entry(map(), map()) -> emit_result() | no_workspace().
emit_rewrite_change_entry(Spec, RewriteResult) ->
    invoke(emit_rewrite_change_entry, [Spec, RewriteResult]).

-spec capture_class_removal_snapshot(binary()) -> map() | no_workspace().
capture_class_removal_snapshot(ClassNameBin) ->
    invoke(capture_class_removal_snapshot, [ClassNameBin]).

-spec emit_remove_class_change_entry(binary(), map(), binary(), human | agent) ->
    emit_result() | {appended, non_neg_integer()} | no_workspace().
emit_remove_class_change_entry(ClassNameBin, Snapshot, Author, AuthorKind) ->
    invoke(emit_remove_class_change_entry, [ClassNameBin, Snapshot, Author, AuthorKind]).

-spec report_late_hot_reload_failure(atom(), pid(), {error, term()}) -> ok | no_workspace().
report_late_hot_reload_failure(Module, Pid, Failure) ->
    invoke(report_late_hot_reload_failure, [Module, Pid, Failure]).

-doc """
Whether an install of the workspace is loading the module of `ClassName` now. It then sees to the
subclasses itself (`beamtalk_class_heritage:warn_changed/3`).
""".
-spec installs_class(atom()) -> boolean() | no_workspace().
installs_class(ClassName) ->
    invoke(installs_class, [ClassName]).

-doc """
Run `Fun` as an edit of the workspace's single writer for `ClassName` and the
other classes of its module (BT-5743), so a runtime primitive that changes a
class (`removeFromSystem`) runs wholly before or after any other edit of it.
With no workspace registered there is no writer to queue behind, and `Fun` just
runs.
""".
-spec with_class_edit_lock(atom(), fun(() -> T)) -> T.
with_class_edit_lock(ClassName, Fun) ->
    case registered_module() of
        {ok, Module} -> Module:with_class_edit_lock(ClassName, Fun);
        none -> Fun()
    end.

-doc """
The part of a class removal that has to be done as a whole: `Drop()` drops the class's row (and
raises if it did not), `Finish(record)` does the rest. If the edit is ended after `Drop`, the
workspace calls `Finish` again, with `recorded` if the ChangeLog has the removal already. An
interrupt that came before raises here, with nothing removed. With no workspace registered the
two just run.
""".
-spec commit_class_removal(atom(), fun(() -> ok), fun((record | recorded) -> T)) -> T.
commit_class_removal(ClassName, Drop, Finish) ->
    case registered_module() of
        {ok, Module} ->
            Module:commit_class_removal(ClassName, Drop, Finish);
        none ->
            ok = Drop(),
            Finish(record)
    end.

-doc """
Say that the edit in progress now makes its first change that an interrupt cannot stop. Raises if
it was interrupted before. A load says so itself; an edit that changes a class's row first asks here.
""".
-spec claim_commit() -> ok.
claim_commit() ->
    case registered_module() of
        {ok, Module} -> Module:claim_commit();
        none -> ok
    end.

-doc """
A `ClassBuilder` registration as an edit of the workspace's single writer
(ADR 0157 A2, BT-5956) that never waits long: it queues with a deadline below
the builder actor's 5 s call and, past it, raises the workspace's structured busy
error ("nothing changed, try again") before `Fun` runs (BT-5844). With no workspace registered `Fun` just
runs.
""".
-spec with_free_class_edit_lock([atom()], fun(() -> T)) -> T.
with_free_class_edit_lock(ClassNames, Fun) when is_list(ClassNames) ->
    with_free_class_edit_lock(ClassNames, Fun, erlang:monotonic_time(millisecond)).

-doc """
`with_free_class_edit_lock/2` for a registration that began at the monotonic time
`StartedAt` (ms): the time it has already spent (a ClassBuilder define's wait for a rename
of its superclass, BT-6558) comes off its queue deadline, so the whole registration still
answers inside the builder actor's 5 s call.
""".
-spec with_free_class_edit_lock([atom()], fun(() -> T), integer()) -> T.
with_free_class_edit_lock(ClassNames, Fun, StartedAt) when is_list(ClassNames) ->
    case registered_module() of
        {ok, Module} -> Module:with_free_class_edit_lock(ClassNames, Fun, StartedAt);
        none -> Fun()
    end.

-doc """
Run `Fun(Payload)` as one edit of the workspace's single writer, where
`{ClassNames, Payload} = Discover()` is read inside the edit (BT-5777, BT-5798,
BT-5957). A runtime refactor that makes a change outside the workspace (a
dynamic class's identity move) and then rewrites those classes works on what it
found inside the edit: a class that came to need rewriting while the edit
waited in the queue is found too, and no other edit runs between the discovery
and the last change.

When the edit queue refuses the edit (the writer stopped before it started),
raises the workspace's structured busy error before `Fun` runs; an error raised
inside `Fun` propagates unchanged. With no workspace registered there is no
writer to queue behind, and `Fun` just runs on `Discover()`'s payload.
""".
-spec with_discovered_classes_edit_lock(
    fun(() -> {[atom() | binary()], P}), fun((P) -> T)
) -> T.
with_discovered_classes_edit_lock(Discover, Fun) ->
    case registered_module() of
        {ok, Module} ->
            Module:with_discovered_classes_edit_lock(Discover, Fun);
        none ->
            {_ClassNames, Payload} = Discover(),
            Fun(Payload)
    end.

%%% Internal

-spec invoke(atom(), [term()]) -> term() | no_workspace().
invoke(Function, Args) ->
    case registered_module() of
        {ok, Module} -> erlang:apply(Module, Function, Args);
        none -> {error, no_workspace}
    end.
