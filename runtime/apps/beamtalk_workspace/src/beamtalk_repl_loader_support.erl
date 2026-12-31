%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_support).

%%% **DDD Context:** Workspace Context

-moduledoc """
Shared leaf helpers for the loader modules: class-name atom extraction, scoped binary loading, loaded-module tracking, class-source key normalisation, path classification and patch-target shaping. Moved verbatim out of `beamtalk_repl_loader` (BT-4907) so the activate, reload and method-install modules can use them without calling back up into the loader.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

%% How long a load waits for the processes that run the module's old code to leave
%% it (for all its attempts together), and how often it tries again after a racing
%% load left old code. It checks every `?NOT_PURGED_RETRY_MS`.
-define(OLD_CODE_WAIT_MS, 500).
-define(NOT_PURGED_RETRIES, 25).
-define(NOT_PURGED_RETRY_MS, 20).
%% How many modules the processes are asked about at once, and how many answers may be under way: in
%% a node with many processes, fewer modules.
-define(OLD_CODE_BATCH, 64).
-define(OLD_CODE_ANSWERS, 20000).
%% How many processes a message about old code names.
-define(SHOWN_HOLDERS, 5).

%% The process-dictionary key of the `load_wait()` of the project load this process
%% works for.
-define(LOAD_WAIT_KEY, '$beamtalk_load_wait').

-export([
    new_load_wait/0,
    end_load_wait/1,
    in_project_load/0,
    with_load_wait/2,
    take_load_wait/1,
    take_users_later/1,
    tracked_sources/1,
    unless_edited/2,
    not_purged_error/3,
    track_protocol_source/3,
    protocol_sources_of/3,
    project_declarations/0,
    protocol_sources_with/1,
    live_protocol_source/1,
    module_protocols/1,
    track_module_protocols/2,
    track_module_protocols/3,
    track_declared_protocols/3,
    forget_module_protocols/1,
    forget_file_protocols/2,
    move_file_protocols/3,
    with_ambient_protocol_sources/1,
    class_name_atoms/1,
    is_stdlib_path/1,
    load_binary_scoped/4,
    load_module_binary/3,
    await_old_code_unused/1,
    note_loaded/1,
    load_class_binary/4,
    load_class_binary/5,
    install_step/2,
    install_protocol/3,
    load_failure/3,
    store_class_source/2,
    decode_source/1,
    source_text/1,
    encode_source/1,
    class_keys/1,
    module_class_keys/1,
    edit_module_classes/2,
    edit_module_classes/3,
    edit_discovered_module_classes/3,
    run_edit/3,
    run_edit_of/3,
    class_busy_error/1,
    normalize_class_source_key/1,
    patch_module_target/1,
    source_path_binary/1,
    source_path_or_empty/1,
    to_snake_case/1,
    safe_atom_result/1
]).

%% What the loads of one project load share, so that they wait for processes in
%% old code once and not once per module (BT-6801).
-opaque load_wait() :: ets:tid().
-type tracked_sources() :: [{binary() | {protocol, binary()}, term()}].
-export_type([tracked_sources/0]).
-export_type([load_wait/0]).

-doc """
ADR 0107 Phase A caller-discipline hardening: load a class-defining module's
compiled `Binary` and compute `superclasses_losing_leaf_status/1` against
`Classes` in the one required order, as a single call.

Every generated class module's `on_load` hook (`register_class/0`)
runs **synchronously inside** `code:load_binary/3` and registers
any new subclass link before that call returns — so
`superclasses_losing_leaf_status/1` MUST run against `Classes` *before*
`code:load_binary/3`, never after (`activate_module/4`'s doc has the full
mechanism). Every one of today's four class-defining call sites
(`load_class_module/3`, `load_compiled_module/6`,
`reload_compile_and_load/5`, `beamtalk_repl_loader_newclass:new_class_install/8`) already followed this
exact two-step sequence by convention alone, with nothing enforcing it —
this collapses the two steps into one call so a future call site (or a
refactor of an existing one) cannot obtain a `{module, ModuleName}` result
without `superclasses_losing_leaf_status/1` having already run first: there
is no way to call this function and skip that step, unlike calling
`code:load_binary/3` directly ever again would allow.

Returns `{ok, NewlyNonLeafSuperclasses}` — feed straight into
`activate_module/4`'s fourth argument — on a successful load, or
`{error, Reason}` (the load itself failed; nothing installed, nothing to
re-check) otherwise.
""".
-spec load_class_binary(atom(), string(), binary(), [map()]) ->
    {ok, [binary()]} | {error, term()}.
load_class_binary(ModuleName, LoadPath, Binary, Classes) ->
    load_class_binary(ModuleName, LoadPath, Binary, Classes, undefined).

-doc """
`load_class_binary/4` for an install journalled by
`beamtalk_workspace_install_journal`: the superclasses losing leaf status are
noted in the journal entry before the load, so recovery activates with the
same `activate_module/4` argument the forward path would have used.
""".
-spec load_class_binary(
    atom(), string(), binary(), [map()], beamtalk_workspace_install_journal:id()
) -> {ok, [binary()]} | {error, term()}.
load_class_binary(ModuleName, LoadPath, Binary, Classes, Journal) ->
    NewlyNonLeafSuperclasses = beamtalk_repl_loader_recheck:superclasses_losing_leaf_status(
        Classes
    ),
    beamtalk_workspace_install_journal:note(Journal, newly_non_leaf, NewlyNonLeafSuperclasses),
    case load_binary_scoped(ModuleName, LoadPath, Binary, Classes) of
        {module, ModuleName} -> {ok, NewlyNonLeafSuperclasses};
        {error, Reason} -> {error, Reason}
    end.

-type install_opts() :: #{
    %% How the module is loaded. `class` (default): `load_class_binary/5`, which
    %% notes the superclasses losing leaf status before the load. `scoped`:
    %% `load_binary_scoped/4` alone (a protocol has no superclass link).
    load => class | scoped,
    %% The module's file (`code:which/1`). Default: the step's `source_path`.
    load_path => string(),
    %% The error for a load that failed with a reason nothing parked in the
    %% pending-load-error table. Default: `{load_error, Reason}`.
    on_load_error => fun((term()) -> term()),
    %% The classes this load replaces besides those it defines, for
    %% `beamtalk_repl_module_owner:check/3`: the old name of a renamed class. `any` for a
    %% module whose name the build fixed.
    replaces => [binary()] | any,
    %% Whoever asks for the load sees to the subclasses (`beamtalk_repl_loader_recompile`).
    subclasses => later
}.

-doc """
The one journaled install of a loaded module: `Step`'s load, activation, source
store and ChangeLog entry run under `beamtalk_workspace_install_journal:install/2`
(ADR 0157 A1b), and its outcome maps to `{ok, Warnings}` or
`{error, Reason}`. Every loader install that does not carry its own tail between
the journal's last marker and its close goes through here: file and inline
class load, protocol load, reload, `newClass:at:`.

`Step` is the journal's step; it also carries the load arguments (`module`,
`classes`, `binary`, and `source_path` where the loader has one).

The differences between callers are options, not copies of the body (`install_opts()`):
`load` (a class or a protocol module) and `on_load_error` (what a load that
parked no structured error answers). A load failure is the structured error the
module's `on_load` parked for these classes, else `on_load_error`'s answer
(`load_failure/3`).
""".
-spec install_step(beamtalk_workspace_install_journal:step(), install_opts()) ->
    {ok, [binary()]} | {error, term()}.
install_step(#{module := Module, classes := Classes} = Step, Opts) ->
    Owned =
        case Opts of
            #{load := scoped} ->
                ok;
            #{replaces := any} ->
                ok;
            _ ->
                beamtalk_repl_module_owner:check(
                    Module, class_keys(Classes), maps:get(replaces, Opts, [])
                )
        end,
    case Owned of
        ok -> install_step_of(maps:get(load, Opts, class), Step, Opts);
        {error, _} = Error -> Error
    end.

%% A protocol has no subclasses.
-spec install_step_of(class | scoped, beamtalk_workspace_install_journal:step(), install_opts()) ->
    {ok, [binary()]} | {error, term()}.
install_step_of(scoped, Step, Opts) ->
    install_owned_step(Step, Opts);
install_step_of(class, Step, #{subclasses := later} = Opts) ->
    install_owned_step(Step, Opts);
install_step_of(class, #{classes := Classes} = Step, Opts) ->
    beamtalk_repl_loader_recompile:with_subclasses(class_name_atoms(Classes), fun() ->
        install_owned_step(Step, Opts)
    end).

-spec install_owned_step(beamtalk_workspace_install_journal:step(), install_opts()) ->
    {ok, [binary()]} | {error, term()}.
install_owned_step(#{module := Module, classes := Classes, binary := Binary} = Step, Opts) ->
    LoadPath = maps:get(
        load_path, Opts, source_path_or_empty(maps:get(source_path, Step, undefined))
    ),
    %% Remote calls (`?MODULE:`): the loader tests gate these two with `meck`,
    %% which only sees a call that goes through the module's external entry.
    Load =
        case maps:get(load, Opts, class) of
            class ->
                fun(Journal) ->
                    ?MODULE:load_class_binary(Module, LoadPath, Binary, Classes, Journal)
                end;
            scoped ->
                fun(_Journal) ->
                    case ?MODULE:load_binary_scoped(Module, LoadPath, Binary, Classes) of
                        {module, Module} -> {ok, []};
                        {error, _} = LoadError -> LoadError
                    end
                end
        end,
    case beamtalk_workspace_install_journal:install(Step, Load) of
        {ok, _Warnings} = Ok ->
            Ok;
        {load_error, Reason} ->
            OnLoadError = maps:get(on_load_error, Opts, fun(R) -> {load_error, R} end),
            {error, load_failure(Classes, Reason, OnLoadError)}
    end.

-doc """
Load a protocol module as one journaled install. `Opts` is `#{source => Source}`
when the protocol source is to be tracked once the module is live (the journal
tracks it with the load, ADR 0157 A1b), or `#{}` when the caller has tracked it
already. `Path` is the protocol's file, or `undefined` for one defined inline.
The one protocol install: `beamtalk_repl_loader:load_protocol_module/4` (session)
and the reload path (`beamtalk_repl_loader_reload:install_reload_result/2`) both
call it.
""".
-spec install_protocol(map(), string() | undefined, #{source => string()}) ->
    {ok, [map()]} | {error, term()}.
install_protocol(
    #{binary := Binary, module_name := ModuleName, protocols := Protocols} = Info, Path, Opts
) ->
    ProtocolClassNames = [#{name => binary_to_list(P), superclass => "Object"} || P <- Protocols],
    Step0 = #{
        module => ModuleName,
        classes => ProtocolClassNames,
        binary => Binary,
        source_path => Path,
        sources => []
    },
    Step =
        case maps:find(source, Opts) of
            {ok, Source} ->
                Step0#{track => fun() -> track_protocol_source(Info, Source, Path) end};
            error ->
                Step0
        end,
    case install_step(Step, #{load => scoped}) of
        {ok, _Warnings} -> {ok, ProtocolClassNames};
        {error, _} = Error -> Error
    end.

-doc """
The error for a load that failed with `Reason` (BT-3722): the structured refusal
(e.g. `abi_mismatch`) parked for `Classes` during the module's `-on_load`, which
this drains, else `OnLoadError(Reason)`.
""".
-spec load_failure([map()], term(), fun((term()) -> term())) -> term().
load_failure(Classes, Reason, OnLoadError) ->
    case beamtalk_runtime_api:drain_pending_load_errors_by_names(class_name_atoms(Classes)) of
        [{_ClassName, StructuredError} | _] -> StructuredError;
        [] -> OnLoadError(Reason)
    end.

-doc """
`code:load_binary/3` with the pending-load-error table scoped to this attempt
(BT-3773). Every REPL loader load goes through here, so the drain after a
failed load sees a structured refusal (`abi_mismatch`,
`stdlib_shadowing`) parked by THIS load's `-on_load` hook (assuming no concurrent
load of the same class: clear/load/drain is not atomic, so a racing loader can
clear it and the load then falls back to `on_load_failure`): an entry left behind
by an earlier load nothing drained (`beamtalk_module_activation`, code-server
autoload) is discarded first instead of being blamed on this load's real cause.
""".
-spec load_binary_scoped(atom(), string(), binary(), [map()]) ->
    {module, atom()} | {error, term()}.
load_binary_scoped(ModuleName, LoadPath, Binary, Classes) ->
    %% BT-5724: the one place a loader installs a class module, as one edit of
    %% the single writer (re-entrant: inline inside the edit that calls it).
    run_edit(
        class_keys(Classes),
        fun() ->
            ok = beamtalk_runtime_api:clear_pending_load_errors_by_names(class_name_atoms(Classes)),
            %% BT-5928: past this claim an interrupt can no longer stop the install.
            ok = beamtalk_workspace_install_job:claim_commit(),
            load_binary_retrying(
                ModuleName, LoadPath, Binary, not_started, ?NOT_PURGED_RETRIES, Classes
            )
        end,
        fun(Busy) -> {error, Busy} end
    ).

-doc """
`code:load_binary/3` for a module that defines no class (a project's native
`.erl`): the same wait for processes that run its old code, and the same warning
naming those the load ended, as for a class (BT-6784).
""".
-spec load_module_binary(atom(), string(), binary()) -> {module, atom()} | {error, term()}.
load_module_binary(ModuleName, LoadPath, Binary) ->
    %% No class row is written, so nothing else moves the code mark
    %% (`Beamtalk codeMark`, BT-6758). Before as well: the load ends processes
    %% in old code, also when it then fails.
    ok = beamtalk_class_derived_cache:invalidate(),
    Result = load_binary_retrying(
        ModuleName, LoadPath, Binary, not_started, ?NOT_PURGED_RETRIES, []
    ),
    ok = beamtalk_class_derived_cache:invalidate(),
    Result.

-doc """
Start a project load. Its loads run inside `with_load_wait/2`, in whichever
process each one runs. The caller ends it with `end_load_wait/1`.
""".
-spec new_load_wait() -> load_wait().
new_load_wait() ->
    ets:new(beamtalk_load_wait, [set, public]).

-doc """
The `load_wait` of a batch's options, and the options without it: the rest go to
the compiler port.
""".
-spec take_load_wait(map()) -> {load_wait() | undefined, map()}.
take_load_wait(Opts) ->
    {maps:get(load_wait, Opts, undefined), maps:remove(load_wait, Opts)}.

-doc """
Whether the caller compiles the users of the protocols it loads itself, and the options
without that: a project load does it once for all of its protocols (BT-6964).
""".
-spec take_users_later(map()) -> {boolean(), map()}.
take_users_later(Opts) ->
    {maps:get(users_later, Opts, false), maps:remove(users_later, Opts)}.

-doc """
The sources that the workspace holds for these classes and protocols, to be compared later
(`unless_edited/2`).
""".
-spec tracked_sources([binary() | {protocol, binary()}]) -> tracked_sources().
tracked_sources(Definitions) ->
    [
        case Definition of
            {protocol, Name} -> {Definition, beamtalk_workspace_meta:protocol_sources(Name)};
            Name -> {Definition, beamtalk_workspace_meta:get_class_source(Name)}
        end
     || Definition <- Definitions
    ].

-doc """
Run `Load`, a load with the options `Opts`, unless somebody edited what the file defines since
the options' `tracked_sources` were read: then nothing is loaded, and whoever loads decides anew
(BT-7305). To be called inside the edit that loads the file. `Load` gets the other options.
""".
-spec unless_edited(map(), fun((map()) -> Result)) -> Result | edited.
unless_edited(#{tracked_sources := Tracked} = Opts, Load) ->
    case tracked_sources([Definition || {Definition, _} <- Tracked]) of
        Tracked -> Load(maps:remove(tracked_sources, Opts));
        _ -> edited
    end;
unless_edited(Opts, Load) ->
    Load(Opts).

-spec end_load_wait(load_wait()) -> ok.
end_load_wait(Wait) ->
    true = ets:delete(Wait),
    ok.

-doc """
Run `Fun` with the loads in this process sharing `Wait`, or each with a wait of
its own for `undefined`. An edit runs in a job process, so this goes inside the
edit.
""".
-spec with_load_wait(load_wait() | undefined, fun(() -> Result)) -> Result.
with_load_wait(undefined, Fun) ->
    Fun();
with_load_wait(Wait, Fun) ->
    Outer = put(?LOAD_WAIT_KEY, Wait),
    try
        Fun()
    after
        case Outer of
            undefined -> erase(?LOAD_WAIT_KEY);
            _ -> put(?LOAD_WAIT_KEY, Outer)
        end
    end.

%% When a load of `ModuleName` that finds processes in old code stops waiting for
%% them. In a project load that is one moment for all modules, set by the first
%% load that has to wait: a process in another module's old code has had the same
%% time to leave by then. A module the project load has already loaded once has
%% newer old code, whose processes get their time from that load on.
-spec old_code_deadline(atom()) -> integer().
old_code_deadline(ModuleName) ->
    Own = erlang:monotonic_time(millisecond) + ?OLD_CODE_WAIT_MS,
    case get(?LOAD_WAIT_KEY) of
        undefined ->
            Own;
        Wait ->
            try
                _ = ets:insert_new(Wait, {shared, Own}),
                Shared = ets:lookup_element(Wait, shared, 2),
                case ets:lookup(Wait, {loaded, ModuleName}) of
                    [] -> Shared;
                    [{_, LoadedAt}] -> max(Shared, LoadedAt + ?OLD_CODE_WAIT_MS)
                end
            catch
                %% The project load ended without this one (its process died).
                error:badarg -> Own
            end
    end.

-doc "Whether this process loads for a project load (`with_load_wait/2`).".
-spec in_project_load() -> boolean().
in_project_load() ->
    get(?LOAD_WAIT_KEY) =/= undefined.

-doc "Tell the current project load that it loaded `ModuleName`.".
-spec note_loaded(atom()) -> ok.
note_loaded(ModuleName) ->
    case get(?LOAD_WAIT_KEY) of
        undefined ->
            ok;
        Wait ->
            try
                true = ets:insert(
                    Wait, {{loaded, ModuleName}, erlang:monotonic_time(millisecond)}
                ),
                ok
            catch
                error:badarg -> ok
            end
    end.

-doc """
The error for an edit refused while another edit is running (`no_wait`, or a
`{deadline, Ms}` that passed in the queue), naming class `Key`.
""".
-spec class_busy_error(binary()) -> #beamtalk_error{}.
class_busy_error(Key) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(load_error, 'Workspace'),
            iolist_to_binary([<<"Class ">>, Key, <<" is being changed by another edit">>])
        ),
        <<"Try again once that edit has finished.">>
    ).

-doc """
The keys for every class in `ClassName`'s current module, `ClassName`
included: what an edit of one class touches, since loading the
module replaces them all (BT-5724). Just `ClassName` when it has no module.
""".
-spec module_class_keys(binary() | atom()) -> [binary()].
module_class_keys(ClassName) ->
    Key = normalize_class_source_key(ClassName),
    Others =
        case ?ENTRIES:class_module(Key) of
            {ok, Module} -> beamtalk_module_activation:extract_class_names(Module);
            error -> []
        end,
    lists:usort([Key | [normalize_class_source_key(C) || C <- Others]]).

-doc """
Run `Fun` as one edit of the single writer, `beamtalk_workspace_edit_executor`,
touching `ClassNames` and the other classes of their modules (`module_class_keys/1`,
since loading a module replaces every class in it). Inline inside an edit.
Answers `OnBusy(Error)` when the edit was refused and nothing ran (see
`run_edit/3`).
""".
-spec edit_module_classes([binary() | atom()], fun(() -> T)) -> T.
edit_module_classes(ClassNames, Fun) ->
    edit_module_classes(ClassNames, Fun, fun beamtalk_error:raise/1).

-spec edit_module_classes(
    [binary() | atom()], fun(() -> T), fun((#beamtalk_error{}) -> T)
) -> T.
edit_module_classes(ClassNames, Fun, OnBusy) ->
    run_edit(lists:flatmap(fun module_class_keys/1, ClassNames), Fun, OnBusy).

-doc """
`edit_module_classes/3` for an edit whose classes depend on state the
edit reads (BT-5798): `Discover()` answers `{ClassNames, Payload}` inside the
edit, where nothing else can change them, and the edit runs as `Fun(Payload)`.
Every class and selector rename, and the revert of each, finds its rewrite
sites so (BT-5798, BT-5824): a class that gains a reference while a rename
waits in the queue is rewritten too, and an edit that lands while a revert
waits is seen by its drift check.
""".
-spec edit_discovered_module_classes(
    fun(() -> {[binary() | atom()], P}), fun((P) -> T), fun((#beamtalk_error{}) -> T)
) -> T.
edit_discovered_module_classes(Discover, Fun, OnBusy) ->
    run_edit(
        [],
        fun() ->
            {_ClassNames, Payload} = Discover(),
            Fun(Payload)
        end,
        OnBusy
    ).

-doc """
Run `Body` as one edit of the single writer, `beamtalk_workspace_edit_executor`
(ADR 0157 A2). `Keys` names the classes it touches, for the queue and the
own-class rule. A refusal where nothing ran (the executor stopped before the edit
started) is answered `OnBusy(Error)`, in the entry point's own result shape. What
`Body` raises is raised in the caller. Inline inside an edit.
""".
-spec run_edit([binary() | atom()], fun(() -> T), fun((#beamtalk_error{}) -> T)) -> T.
run_edit(Keys, Body, OnBusy) ->
    run_edit_as(#{keys => Keys}, Body, OnBusy).

-doc """
`run_edit/3` for an edit whose classes are known only once it runs: `Subject`
(a class name or a file path) names it if its job dies.
""".
-spec run_edit_of(binary(), fun(() -> T), fun((#beamtalk_error{}) -> T)) -> T.
run_edit_of(Subject, Body, OnBusy) ->
    run_edit_as(#{keys => [], subject => Subject}, Body, OnBusy).

-spec run_edit_as(
    beamtalk_workspace_edit_executor:edit(), fun(() -> T), fun((#beamtalk_error{}) -> T)
) -> T.
run_edit_as(Edit, Body, OnBusy) ->
    case beamtalk_workspace_edit_executor:run(Edit, Body) of
        {ok, Result} -> Result;
        {error, Busy} -> OnBusy(Busy)
    end.

-doc """
Record `Source` as class `Name`'s stored source (`beamtalk_workspace_meta`), the
text the next method save merges into. The one place a loader writes it
(BT-5724), as an edit of the single writer, so a write never lands between
another edit's read of the source and its own write.
""".
-spec store_class_source(atom() | binary() | string(), string()) -> ok.
store_class_source(Name, Source) ->
    Key = normalize_class_source_key(Name),
    run_edit(
        [Key],
        fun() -> beamtalk_workspace_meta:set_class_source(Key, Source) end,
        fun beamtalk_error:raise/1
    ).

-doc """
The text of a source file or a Beamtalk String as the loaders and
`beamtalk_workspace_meta` hold it: a list of code points. `{error, _}` for bytes that
are not UTF-8.

Every tracked source has this one form, whether it came from a file or from an edit.
Taking a file's bytes for characters garbled every character above U+007F in a class
as soon as one of its methods was edited (BT-6888).
""".
-spec decode_source(binary()) -> {ok, string()} | {error, binary()}.
decode_source(Binary) ->
    case unicode:characters_to_list(Binary) of
        Source when is_list(Source) -> {ok, Source};
        _ -> {error, <<"it is not valid UTF-8">>}
    end.

-doc "`decode_source/1`, with bytes that are not UTF-8 taken as Latin-1.".
-spec source_text(binary()) -> string().
source_text(Binary) ->
    case decode_source(Binary) of
        {ok, Source} -> Source;
        {error, _} -> binary_to_list(Binary)
    end.

-doc "The UTF-8 bytes of a source held as `decode_source/1` answers it.".
-spec encode_source(string()) -> binary().
encode_source(Source) ->
    <<_/binary>> = unicode:characters_to_binary(Source).

-doc "The class keys for a loader's `[#{name := _}]` class list.".
-spec class_keys([map()]) -> [binary()].
class_keys(Classes) ->
    [normalize_class_source_key(Name) || #{name := Name} <- Classes].

%% BT-6765: `code:load_binary/3` purges the module's old code hard, which kills
%% every process that still runs it: the BEAM keeps two versions of a module, and
%% the new one needs the place of the older. Hot code loading must always work, so
%% that stays, but not silently. The old code is purged softly first, retried so
%% that a process about to leave it survives, and `report_ended/3` names the ones
%% that did not.
%%
%% BT-5415: `not_purged` means another load of the same module finished between
%% that purge and this load (a module's `on_load` hook widens the window).
%% Nothing was loaded (the `on_load` hook did not run), so try again. The loader
%% paths run as edits of the single writer (`beamtalk_workspace_edit_executor`),
%% so what is left is a load from outside them (module activation, the code
%% server's autoload). If the race outlasts the retries, the load fails with an
%% error naming the class (BT-5724).
%%
%% The two waits have a budget each, `Deadline` and `Retries`: a process that uses
%% up the first must not leave the load to fail at the first race. `Deadline` is
%% shared by all the attempts, so a load waits half a second at most for each
%% cause, and by all the loads of a project load (`old_code_deadline/1`).
-spec load_binary_retrying(
    atom(), string(), binary(), not_started | integer(), non_neg_integer(), [map()]
) ->
    {module, atom()} | {error, term()}.
load_binary_retrying(ModuleName, LoadPath, Binary, Deadline0, Retries, Classes) ->
    Deadline = soft_purge(ModuleName, Deadline0),
    %% Described now: a killed process answers nothing afterwards.
    %% Also after a clean purge: a load from outside the single writer may have
    %% finished since, and left old code of its own.
    Holders =
        case erlang:check_old_code(ModuleName) of
            true -> describe_holders(ModuleName);
            false -> []
        end,
    %% BT-7286: a session whose evaluation this ends says why.
    ok = note_ending(ModuleName, Classes, Holders),
    Result = code:load_binary(ModuleName, LoadPath, Binary),
    ok = report_ended(ModuleName, Classes, Holders),
    case Result of
        {error, not_purged} when Retries =:= 0 ->
            {error, not_purged_error(ModuleName, Classes, old_code_holders(ModuleName))};
        {error, not_purged} ->
            wait_before_retry(),
            load_binary_retrying(ModuleName, LoadPath, Binary, Deadline, Retries - 1, Classes);
        {module, _} ->
            ok = note_loaded(ModuleName),
            ok = beamtalk_workspace_loaded_code:keep(ModuleName, Binary),
            Result;
        _ ->
            Result
    end.

%% Purge `ModuleName`'s old code without killing anyone, waiting until `Deadline`
%% for the processes that run it. The wait starts, and the deadline is set, at the
%% first check that finds one. Answers the deadline; some may still run the code.
-spec soft_purge(atom(), not_started | integer()) -> not_started | integer().
soft_purge(ModuleName, Deadline0) ->
    case code:soft_purge(ModuleName) of
        true ->
            Deadline0;
        false ->
            Deadline =
                case Deadline0 of
                    not_started -> old_code_deadline(ModuleName);
                    _ -> Deadline0
                end,
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    wait_before_retry(),
                    soft_purge(ModuleName, Deadline);
                false ->
                    Deadline
            end
    end.

-doc """
Wait until no process runs old code of any of `Modules`, for as long as the current
project load waits. Purges and loads nothing. Answers, for each module still in use,
the processes that run its old code.
""".
-spec await_old_code_unused([atom()]) -> ok | {in_use, [{atom(), binary()}]}.
await_old_code_unused(Modules) ->
    case [InUse || M <- in_use(Modules), InUse <- await_unused(M, not_started)] of
        [] -> ok;
        InUse -> {in_use, InUse}
    end.

%% Those of `Modules` whose old code a process runs now. A node in which much was loaded again has old
%% code of hundreds of modules, nearly all unused. Asked about one by one, each takes a turn of the
%% scheduler on a busy machine, so they are asked about in batches (BT-7470).
-spec in_use([atom()]) -> [atom()].
in_use([]) ->
    [];
in_use(Modules) ->
    Most = max(1, ?OLD_CODE_ANSWERS div erlang:system_info(process_count)),
    {Batch, Rest} = lists:split(lists:min([?OLD_CODE_BATCH, Most, length(Modules)]), Modules),
    Held = [M || {_Pid, M} <- holders([M || M <- Batch, erlang:check_old_code(M)])],
    [M || M <- Batch, lists:member(M, Held)] ++ in_use(Rest).

-spec await_unused(atom(), not_started | integer()) -> [{atom(), binary()}].
await_unused(ModuleName, Deadline0) ->
    case erlang:check_old_code(ModuleName) andalso describe_holders(ModuleName) of
        NoneLeft when NoneLeft =:= false; NoneLeft =:= [] ->
            [];
        Holders ->
            Deadline =
                case Deadline0 of
                    not_started -> old_code_deadline(ModuleName);
                    _ -> Deadline0
                end,
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    wait_before_retry(),
                    await_unused(ModuleName, Deadline);
                false ->
                    [{ModuleName, holders_text(Holders)}]
            end
    end.

-spec wait_before_retry() -> ok.
wait_before_retry() ->
    receive
    after ?NOT_PURGED_RETRY_MS -> ok
    end.

%% A process that runs a module's old code: its actor class and registered name
%% (`nil` if none), and the function it is in, as shown to a user.
-type holder() :: #{pid := pid(), class := atom(), name := atom(), function := binary()}.

-spec describe_holders(atom()) -> [holder()].
describe_holders(ModuleName) ->
    [
        #{
            pid => Pid,
            class => beamtalk_actor_registry:pid_class_name(Pid),
            name => beamtalk_actor_registry:registered_name_for_pid(Pid),
            function => function_in(ModuleName, Pid)
        }
     || Pid <- old_code_holders(ModuleName)
    ].

%% The function `Pid` is in, and the innermost one of `ModuleName` that called it.
%% Both, because the compiler inlines a small method into its class's `dispatch`.
-spec function_in(atom(), pid()) -> binary().
function_in(ModuleName, Pid) ->
    case erlang:process_info(Pid, current_stacktrace) of
        {current_stacktrace, [{M, F, A, _} | _] = Stack} ->
            Current = beamtalk_stack_frame:render_mfa({M, F, A}),
            case lists:keyfind(ModuleName, 1, Stack) of
                {ModuleName, Function, Arity, _} when M =/= ModuleName ->
                    Caller = beamtalk_stack_frame:render_mfa({ModuleName, Function, Arity}),
                    <<Current/binary, ", called from ", Caller/binary>>;
                _ ->
                    Current
            end;
        _ ->
            <<"an unknown function">>
    end.

%% Say which of `Holders` the load ended, in the log and in the reply of whoever
%% asked for the load (the same queue as a ChangeLog warning, so every surface
%% that loads a class shows it). One that returned out of the old code at the
%% last moment is alive and not named. One that ended on its own in that moment
%% can't be told from one the load ended, and is named too.
-spec report_ended(atom(), [map()], [holder()]) -> ok.
report_ended(ModuleName, Classes, Holders) ->
    {Survivors, AllEnded} = lists:partition(
        fun(#{pid := Pid}) -> is_process_alive(Pid) end, Holders
    ),
    ok = beamtalk_eval_module_pool:forget_ending([Pid || #{pid := Pid} <- Survivors]),
    case AllEnded of
        [] ->
            ok;
        Ended ->
            ?LOG_WARNING(
                "Load ended processes that still ran the module's old code",
                #{module => ModuleName, ended => Ended, domain => [beamtalk, runtime]}
            ),
            beamtalk_refactor_support:note_changelog_result(
                {warning, ended_text(ModuleName, Classes, Ended)}
            )
    end.

-spec note_ending(atom(), [map()], [holder()]) -> ok.
note_ending(_ModuleName, _Classes, []) ->
    ok;
note_ending(ModuleName, Classes, Holders) ->
    beamtalk_eval_module_pool:note_ending(
        [Pid || #{pid := Pid} <- Holders],
        iolist_to_binary([
            <<"Evaluation was ended by a load of ">>,
            classes_text(ModuleName, Classes),
            <<": it still ran code from before the previous load">>
        ])
    ).

-spec ended_text(atom(), [map()], [holder(), ...]) -> binary().
ended_text(ModuleName, Classes, Ended) ->
    iolist_to_binary([
        <<"Loading ">>,
        classes_text(ModuleName, Classes),
        <<" ended ">>,
        integer_to_binary(length(Ended)),
        <<" process(es) that still ran its code from before the previous load: ">>,
        holders_text(Ended)
    ]).

-spec holders_text([holder(), ...]) -> binary().
holders_text(Holders) ->
    Shown = lists:sublist(Holders, ?SHOWN_HOLDERS),
    More =
        case length(Holders) - length(Shown) of
            0 -> <<>>;
            N -> [<<" and ">>, integer_to_binary(N), <<" more">>]
        end,
    iolist_to_binary([lists:join(<<", ">>, [holder_text(Holder) || Holder <- Shown]), More]).

-spec holder_text(holder()) -> binary().
holder_text(#{pid := Pid, class := Class, name := Name, function := Function}) ->
    Labels = [atom_to_binary(Label, utf8) || Label <- [Class, Name], Label =/= nil],
    iolist_to_binary([
        lists:join(<<" ">>, Labels ++ [pid_to_list(Pid)]), <<" in ">>, Function
    ]).

-spec old_code_holders(atom()) -> [pid()].
old_code_holders(ModuleName) ->
    [Pid || {Pid, _} <- holders([ModuleName])].

%% The processes still running old code of one of `Modules`, each with the module. Each process
%% answers for itself, once it is scheduled. So all are asked before the first answer is awaited: one
%% after the other, a busy machine takes a turn of its scheduler for each process (BT-7470). The
%% answers are taken as they come: to look for a certain one passes over all that came before it.
-spec holders([atom()]) -> [{pid(), atom()}].
holders([]) ->
    [];
holders(Modules) ->
    Tag = make_ref(),
    Asked = [
        async = erlang:check_process_code(P, M, [{async, {Tag, P, M}}])
     || P <- processes(), P =/= self(), M <- Modules
    ],
    lists:sort(collect_holders(Tag, length(Asked), [])).

-spec collect_holders(reference(), non_neg_integer(), [{pid(), atom()}]) -> [{pid(), atom()}].
collect_holders(_Tag, 0, Held) ->
    Held;
collect_holders(Tag, Left, Held) ->
    receive
        {check_process_code, {Tag, P, M}, true} -> collect_holders(Tag, Left - 1, [{P, M} | Held]);
        {check_process_code, {Tag, _, _}, _} -> collect_holders(Tag, Left - 1, Held)
    end.

-doc """
The error for a load that kept finding old code of `ModuleName` (BT-5724): it
names the classes, says another load of the same module raced it, and lists
the processes still running the old code, if any.
""".
-spec not_purged_error(atom(), [map()], [pid()]) -> #beamtalk_error{}.
not_purged_error(ModuleName, Classes, Holders) ->
    Shown = lists:sublist(Holders, ?SHOWN_HOLDERS),
    HolderText =
        case Shown of
            [] ->
                <<>>;
            _ ->
                iolist_to_binary([
                    <<"; ">>,
                    integer_to_binary(length(Holders)),
                    <<" process(es) still run the old code (">>,
                    lists:join(<<", ">>, [list_to_binary(pid_to_list(P)) || P <- Shown]),
                    <<")">>
                ])
        end,
    beamtalk_error:with_details(
        beamtalk_error:with_hint(
            beamtalk_error:with_message(
                beamtalk_error:new(load_error, 'Workspace'),
                iolist_to_binary([
                    <<"Cannot replace the code of ">>,
                    classes_text(ModuleName, Classes),
                    <<": another load of its module (">>,
                    atom_to_binary(ModuleName, utf8),
                    <<") kept replacing it at the same time">>,
                    HolderText
                ])
            ),
            <<"Another tool or session was loading the same class. Load it again.">>
        ),
        #{module => ModuleName, holders => Shown}
    ).

-spec classes_text(atom(), [map()]) -> binary().
classes_text(ModuleName, Classes) ->
    case class_keys(Classes) of
        [] -> atom_to_binary(ModuleName, utf8);
        Names -> iolist_to_binary(lists:join(<<", ">>, Names))
    end.

-doc "Check if a file path refers to a stdlib file (under stdlib/src/ directory).".
-spec is_stdlib_path(string()) -> boolean().
is_stdlib_path("stdlib/src/" ++ _) ->
    true;
is_stdlib_path(Path) ->
    case string:find(Path, "/stdlib/src/") of
        nomatch -> false;
        _ -> true
    end.

-doc """
Convert a string to snake_case (e.g., "SchemeSymbol" -> "scheme_symbol").
Matches the Rust to_module_name() convention: inserts underscore before
uppercase only when the previous character was lowercase.

Delegates to `beamtalk_module_name:camel_to_snake/1`, the single
Erlang-side authority for this conversion. This function previously had its
own drifted copy that force-lowercased the first character unconditionally
(discarding whether it actually started lowercase) and used Unicode
`string:to_lower/1` where the other three copies used ASCII-only `$A..$Z`
arithmetic — e.g. `"eTag"` wrongly became `"etag"` instead of `"e_tag"`.
""".
-spec to_snake_case(string()) -> string().
to_snake_case(Str) ->
    beamtalk_module_name:camel_to_snake(Str).

-spec normalize_class_source_key(atom() | binary() | list()) -> binary().
normalize_class_source_key(Name) ->
    beamtalk_workspace_edit_executor:key(Name).

%% Resolve a class's package-qualified module name + on-disk source path for a
%% patch, by reusing the class's CURRENT loaded module (which already carries the
%% correct package-qualified name for both project and dependency classes) and
%% its `beamtalk_source' attribute. Returns `{undefined, undefined}' for
%% dynamic/source-less classes so they keep the default stem naming.
-spec patch_module_target(binary()) -> {binary() | undefined, string() | undefined}.
patch_module_target(ClassNameBin) ->
    case ?ENTRIES:class_module(ClassNameBin) of
        {ok, Module} ->
            case beamtalk_reflection:source_file_from_module(Module) of
                Path when is_binary(Path) ->
                    {atom_to_binary(Module, utf8), beamtalk_native_text:to_native(Path)};
                _ ->
                    %% Typed at the prompt. A renamed class, or one beside it, has another
                    %% module than its name gives. A `ClassBuilder` class has none.
                    case beamtalk_module_name:is_class_module(Module) of
                        true -> {atom_to_binary(Module, utf8), undefined};
                        false -> {undefined, undefined}
                    end
            end;
        error ->
            {undefined, undefined}
    end.

-spec source_path_binary(string() | undefined) -> binary() | undefined.
source_path_binary(undefined) -> undefined;
source_path_binary(Path) -> beamtalk_native_text:from_native(Path).

-spec source_path_or_empty(string() | undefined) -> string().
source_path_or_empty(undefined) -> "";
source_path_or_empty(Path) -> Path.

%% Convert a list of class info maps to a list of existing atoms.
-spec class_name_atoms([map()]) -> [atom()].
class_name_atoms(Classes) ->
    lists:filtermap(
        fun
            (#{name := Name}) when is_list(Name) ->
                safe_atom_result(beamtalk_repl_errors:safe_to_existing_atom(list_to_binary(Name)));
            (#{name := Name}) when is_binary(Name) ->
                safe_atom_result(beamtalk_repl_errors:safe_to_existing_atom(Name));
            (_) ->
                false
        end,
        Classes
    ).

-spec safe_atom_result({ok, atom()} | {error, badarg}) -> {true, atom()} | false.
safe_atom_result({ok, Atom}) -> {true, Atom};
safe_atom_result({error, badarg}) -> false.

-doc """
`Options` with the text and path of every protocol the workspace has tracked
(ADR 0127 §10a / BT-3593), unless `Options` has some already. Called through
`beamtalk_repl_compiler:with_image_context/1`, which says who needs it and why.
""".
-spec with_ambient_protocol_sources(map()) -> map().
with_ambient_protocol_sources(#{protocol_sources := _} = Options) ->
    Options;
with_ambient_protocol_sources(Options) ->
    Options#{protocol_sources => protocol_sources_with([])}.

-doc """
A compile's `protocol_sources`: every protocol the workspace has tracked, with each of
`New` in place of the one of its name and package.

The path rides beside the text, so codegen can attribute a cross-file protocol's
methods to its own file (BT-4828), and the compiler can tell which package has it.
""".
-spec protocol_sources_with([beamtalk_workspace_meta:protocol_source()]) ->
    [wire_protocol_source()].
protocol_sources_with(New) ->
    Key = fun(#{name := Name, package := Package}) -> {Name, Package} end,
    Kept = [
        Tracked
     || Tracked <- beamtalk_workspace_meta:all_protocol_sources(),
        not lists:any(fun(N) -> Key(N) =:= Key(Tracked) end, New)
    ],
    [wire_protocol_source(ProtocolSource) || ProtocolSource <- New ++ Kept].

-type wire_protocol_source() :: #{
    name := binary(), text := binary(), path => binary(), package => binary()
}.

-spec wire_protocol_source(beamtalk_workspace_meta:protocol_source()) -> wire_protocol_source().
wire_protocol_source(#{name := Name, package := Package, source := Source} = ProtocolSource) ->
    Named = #{name => Name, text => encode_source(Source)},
    %% Else the compiler asks the manifest above the path.
    Entry =
        case Package of
            Dependency when is_binary(Dependency) -> Named#{package => Dependency};
            _ -> Named
        end,
    case ProtocolSource of
        #{path := Path} -> Entry#{path => source_path_binary(Path)};
        _ -> Entry
    end.

-doc """
The tracked source of protocol `Name` that an edit by name is about: the one of the
module that registered the protocol last, when several packages have one of that name
(BT-6949).
""".
-spec live_protocol_source(binary()) -> beamtalk_workspace_meta:protocol_source() | undefined.
live_protocol_source(Name) ->
    case beamtalk_workspace_meta:protocol_sources(Name) of
        [] ->
            undefined;
        [Only] ->
            Only;
        Several ->
            Live = registered_module(Name),
            case [P || #{module := M} = P <- Several, M =:= Live] of
                [ProtocolSource | _] -> ProtocolSource;
                [] -> undefined
            end
    end.

-doc """
Track the source of the protocols `Module` defines, for a module that was loaded
from its compiled file: a class that `uses:` one compiles against that source,
whoever loaded the protocol. A module without protocols is left alone.

The text is the file's as it is now. When it was edited after the build, it is newer
than the loaded code until the next sync, as is the class source that the workspace
stores at startup.
""".
-spec track_module_protocols(module(), file:filename() | undefined) -> ok.
track_module_protocols(Module, SourcePath) ->
    case module_protocols(Module) of
        [] ->
            ok;
        Protocols when SourcePath =/= undefined ->
            with_file_source(Module, SourcePath, fun(Source) ->
                Info = #{protocols => Protocols, module_name => Module},
                track_protocol_source(Info, Source, SourcePath)
            end);
        _ ->
            ok
    end.

-doc """
As `track_module_protocols/2`, for a module that may have replaced another version of
itself. `Registered` is what `module_protocols/1` answered when the module was loaded: a
module of another package that is loaded after it can register a protocol of the same name.
""".
-spec track_module_protocols(module(), [binary()], file:filename() | undefined) -> ok.
track_module_protocols(_Module, _Registered, undefined) ->
    ok;
track_module_protocols(Module, Registered, SourcePath) ->
    case Registered =/= [] orelse has_tracked_protocols(Module, SourcePath) of
        true ->
            with_file_source(Module, SourcePath, fun(Source) ->
                track_declared(Module, Registered, Source, SourcePath)
            end);
        false ->
            ok
    end.

-doc """
Track the protocols that `Source`, the text that the class module `Module` was just
compiled from, declares: none, for a file that had one before (it has a class or a
protocol, never both).
""".
-spec track_declared_protocols(module(), string(), string() | undefined) -> ok.
track_declared_protocols(_Module, _Source, NoPath) when NoPath =:= undefined; NoPath =:= "" ->
    ok;
track_declared_protocols(Module, Source, Path) ->
    Registered = module_protocols(Module),
    case Registered =/= [] orelse has_tracked_protocols(Module, Path) of
        true -> track_declared(Module, Registered, Source, Path);
        false -> ok
    end.

%% The registry still names `Module` for a protocol that only its previous version had, so
%% the text decides. Without a compiler the registry has to do.
-spec track_declared(module(), [binary()], string(), string()) -> ok.
track_declared(Module, Registered, Source, Path) ->
    Declared =
        case beamtalk_workspace_project_files:scan_bt_source(encode_source(Source), Path) of
            {ok, #{protocols := Protocols}} -> Protocols;
            error -> Registered
        end,
    track_protocol_source(#{protocols => Declared, module_name => Module}, Source, Path).

-spec has_tracked_protocols(module(), string()) -> boolean().
has_tracked_protocols(Module, Path) ->
    Sources = beamtalk_workspace_meta:all_protocol_sources(),
    lists:any(fun(#{module := M}) -> M =:= Module end, Sources) orelse
        begin
            [File | Files] = beamtalk_repl_paths:project_files(
                [Path | [P || #{path := P} <- Sources]]
            ),
            lists:member(File, Files)
        end.

-spec with_file_source(module(), file:filename(), fun((string()) -> ok)) -> ok.
with_file_source(Module, SourcePath, Fun) ->
    case file:read_file(SourcePath) of
        {ok, Source} ->
            Fun(source_text(Source));
        {error, Reason} ->
            ?LOG_WARNING(
                "Source of protocol module ~p not read: ~p",
                [Module, Reason],
                #{domain => [beamtalk, runtime]}
            )
    end.

-doc "Forget `Module`, which was removed, and the texts of the protocols it defines.".
-spec forget_module_protocols(module()) -> ok.
forget_module_protocols(Module) ->
    Owned = [
        P
     || #{module := M} = P <- beamtalk_workspace_meta:all_protocol_sources(), M =:= Module
    ],
    ok = beamtalk_workspace_meta:unregister_module(Module),
    hand_over(Owned).

-doc """
Forget the texts of the protocols of a dependency's file that is gone, a live edit's
included. `Module` is what the file was compiled to.
""".
-spec forget_file_protocols(module(), string() | undefined) -> ok.
forget_file_protocols(_Module, undefined) ->
    ok;
forget_file_protocols(Module, Path) ->
    File = #{package => beamtalk_module_name:package_of(Module), module => Module, path => Path},
    hand_over(beamtalk_workspace_meta:replace_protocol_sources(File, [])).

-doc """
The dependency's file at `Old` is at `New` now, with the same text: so are its protocols,
one with a live edit included. `Module` is what the file was compiled to.
""".
-spec move_file_protocols(module(), string() | undefined, string() | undefined) -> ok.
move_file_protocols(_Module, Old, New) when Old =:= New; Old =:= undefined; New =:= undefined ->
    ok;
move_file_protocols(Module, Old, New) ->
    Package = beamtalk_module_name:package_of(Module),
    Moved = [
        P#{path := New}
     || #{package := Of, path := Path} = P <- beamtalk_workspace_meta:all_protocol_sources(),
        Of =:= Package,
        Path =:= Old
    ],
    File = #{package => Package, module => Module, path => Old},
    _ = beamtalk_workspace_meta:replace_protocol_sources(File, Moved),
    ok.

%% The registry has one protocol of a name. Where that was one of `Dropped`, which are
%% gone, and another package has one too, that one is registered in its place (BT-6949).
%% Else the name is no protocol any more, as in a build.
-spec hand_over([beamtalk_workspace_meta:protocol_source()]) -> ok.
hand_over(Dropped) ->
    lists:foreach(
        fun(#{name := Name, module := Module}) ->
            Remaining = beamtalk_workspace_meta:protocol_sources(Name),
            case [M || #{module := M} <- Remaining, M =/= undefined] of
                [Next | _] = Modules ->
                    registered_module(Name) =:= Module andalso
                        not lists:member(Module, Modules) andalso
                        %% It logs a failure.
                        beamtalk_module_activation:activate_module(Next, #{});
                [] ->
                    maybe
                        {ok, Protocol} ?= beamtalk_repl_errors:safe_to_existing_atom(Name),
                        beamtalk_protocol_registry:unregister_protocol(Protocol, Module)
                    end
            end
        end,
        Dropped
    ).

%% The module that registered protocol `Name` last.
-spec registered_module(binary()) -> module() | undefined.
registered_module(Name) ->
    maybe
        {ok, Protocol} ?= beamtalk_repl_errors:safe_to_existing_atom(Name),
        #{module := Module} ?= beamtalk_protocol_registry:protocol_info(Protocol),
        Module
    else
        _ -> undefined
    end.

-doc "The names of the registered protocols that `Module` defines.".
-spec module_protocols(module()) -> [binary()].
module_protocols(Module) ->
    [
        atom_to_binary(Name)
     || Name <- beamtalk_protocol_registry:all_protocol_names(),
        #{module := M} <- [beamtalk_protocol_registry:protocol_info(Name)],
        M =:= Module
    ].

%% Record this file's protocol source(s) (ADR 0127 §10a / BT-3593) so a
%% LATER cross-file `uses:` — an ordinary `:load` of a class in a different
%% file, or a protocol-reload fan-out's own recompile of ITS users — can
%% carry this protocol's full AST via `with_ambient_protocol_sources/1`.
%% Best-effort bookkeeping: called just before the actual `code:load_binary/3`
%% this protocol's own install still has to run, mirroring this module's
%% other pre-install bookkeeping calls (e.g. `prime_shape_capture/1`).
-spec track_protocol_source(map(), string(), string() | undefined) -> ok.
track_protocol_source(ProtocolInfo, Source, "") ->
    track_protocol_source(ProtocolInfo, Source, undefined);
track_protocol_source(#{module_name := Module} = ProtocolInfo, Source, Path) ->
    hand_over(
        beamtalk_workspace_meta:replace_protocol_sources(
            protocol_file(Module, Path), protocol_sources_of(ProtocolInfo, Source, Path)
        )
    ).

-doc """
What the workspace tracks for the protocols that `Source` defines (`ProtocolInfo` is
the compiler's answer). `Path` is the file, `undefined` or `""` for a protocol that
was defined without one.
""".
-spec protocol_sources_of(map(), string(), string() | undefined) ->
    [beamtalk_workspace_meta:protocol_source()].
protocol_sources_of(ProtocolInfo, Source, "") ->
    protocol_sources_of(ProtocolInfo, Source, undefined);
protocol_sources_of(#{protocols := Names, module_name := Module}, Source, Path) ->
    File = protocol_file(Module, Path),
    [File#{name => Name, source => Source} || Name <- Names].

-doc """
The protocols and type aliases of the workspace, each as what it is and its text. An alias
is in no loaded module: the compiler reads those of the project from its files, and keeps
those typed at a prompt. For `renameTo:`, which cannot change them (BT-6990), and its undo.
""".
-spec project_declarations() -> {ok, [{binary(), binary()}]} | {error, atom(), binary()}.
project_declarations() ->
    Protocols = [
        {<<"protocol ", Name/binary>>, unicode:characters_to_binary(Source)}
     || #{name := Name, package := undefined, source := Source} <-
            beamtalk_workspace_meta:all_protocol_sources()
    ],
    Typed = [
        {<<"a type typed at the prompt">>, Line}
     || Line <- lists:sort(beamtalk_compiler_server:get_aliases())
    ],
    InMemory = Protocols ++ Typed,
    maybe
        {ok, Root} ?= beamtalk_repl_paths:project_root(),
        {ok, Rows} ?= beamtalk_compiler:project_alias_declarations(Root),
        Aliases = [
            {<<"type ", Name/binary>>, beamtalk_repl_state:alias_declaration(Name, Row)}
         || #{name := Name, expansion := _} = Row <- Rows
        ],
        {ok, InMemory ++ Aliases}
    else
        {error, _NoProject} -> {ok, InMemory};
        {error, _, _} = Error -> Error
    end.

-spec protocol_file(module(), string() | undefined) -> beamtalk_workspace_meta:protocol_file().
protocol_file(Module, undefined) ->
    #{package => undefined, module => Module};
protocol_file(Module, Path) ->
    #{
        package => protocol_package(Module, Path),
        module => Module,
        path => beamtalk_repl_paths:project_file(Path)
    }.

%% The package the file is in (see `beamtalk_workspace_meta:protocol_file()`). Without a
%% project no package is the workspace's own, so a name has one text there.
-spec protocol_package(module(), string()) -> binary() | file:filename() | undefined.
protocol_package(Module, Path) ->
    maybe
        {ok, ProjectRoot} ?= beamtalk_repl_paths:project_root(),
        Dir = beamtalk_source_path:find_package_root(Path),
        true ?= Dir =/= undefined,
        false ?=
            beamtalk_workspace_file:same_dir(ProjectRoot, Dir),
        %% A dependency's module says whose it is. A live edit's does not, but the text
        %% it edits is one of that directory that is tracked.
        undefined ?= beamtalk_module_name:package_of(Module),
        Tracked = beamtalk_workspace_meta:all_protocol_sources(),
        case
            [
                Package
             || #{path := P, package := Package} <- Tracked,
                is_binary(Package),
                beamtalk_source_path:find_package_root(P) =:= Dir
            ]
        of
            [Package | _] -> Package;
            [] -> Dir
        end
    else
        Dependency when is_binary(Dependency) -> Dependency;
        _ -> undefined
    end.
