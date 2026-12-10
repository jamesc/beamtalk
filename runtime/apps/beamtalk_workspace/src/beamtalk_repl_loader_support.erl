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

%% How often a `not_purged` load is retried, `?NOT_PURGED_RETRY_MS` apart.
-define(NOT_PURGED_RETRIES, 25).
-define(NOT_PURGED_RETRY_MS, 20).

-export([
    not_purged_error/3,
    track_protocol_source/2,
    track_protocol_source/3,
    with_ambient_protocol_sources/1,
    with_ambient_protocol_sources/2,
    class_name_atoms/1,
    is_stdlib_path/1,
    load_binary_scoped/4,
    load_class_binary/4,
    load_class_binary/5,
    store_class_source/2,
    class_keys/1,
    module_class_keys/1,
    edit_module_classes/2,
    edit_module_classes/3,
    edit_discovered_module_classes/3,
    run_edit/3,
    class_busy_error/1,
    maybe_add_loaded_module/2,
    normalize_class_source_key/1,
    patch_module_target/1,
    source_path_binary/1,
    source_path_or_empty/1,
    track_module_source/3,
    to_snake_case/1,
    safe_atom_result/1
]).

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
`reload_compile_and_load/4`, `beamtalk_repl_loader_newclass:new_class_install/8`) already followed this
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
            load_binary_retrying(ModuleName, LoadPath, Binary, ?NOT_PURGED_RETRIES, Classes)
        end,
        fun(Busy) -> {error, Busy} end
    ).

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
waits is seen by its drift check. An edit of the caller's own class process is
refused before `Fun` runs.
""".
-spec edit_discovered_module_classes(
    fun(() -> {[binary() | atom()], P}), fun((P) -> T), fun((#beamtalk_error{}) -> T)
) -> T.
edit_discovered_module_classes(Discover, Fun, OnBusy) ->
    run_edit(
        [],
        fun() ->
            {ClassNames, Payload} = Discover(),
            ok = beamtalk_workspace_install_job:refuse_own_class(
                lists:usort(lists:flatmap(fun module_class_keys/1, ClassNames))
            ),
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
    case beamtalk_workspace_edit_executor:run(#{keys => Keys}, fun(_Ctx) -> Body() end) of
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

-doc "The class keys for a loader's `[#{name := _}]` class list.".
-spec class_keys([map()]) -> [binary()].
class_keys(Classes) ->
    [normalize_class_source_key(Name) || #{name := Name} <- Classes].

%% BT-5415: `not_purged` means the module still had old code when this load
%% came to replace it. `code:load_binary/3` hard-purges old code before it
%% loads, so that old code was left by another load of the same module that
%% finished in between (two loads racing; a module's `on_load` hook widens the
%% window). Nothing was loaded (the `on_load` hook did not run), so purge softly
%% and try again. The loader paths run as edits of the single writer
%% (`beamtalk_workspace_edit_executor`), so what is left is a load from outside
%% them (module activation, the code server's autoload). If the race outlasts
%% the retries, the load fails with an error naming the class (BT-5724).
-spec load_binary_retrying(atom(), string(), binary(), non_neg_integer(), [map()]) ->
    {module, atom()} | {error, term()}.
load_binary_retrying(ModuleName, LoadPath, Binary, Retries, Classes) ->
    case code:load_binary(ModuleName, LoadPath, Binary) of
        {error, not_purged} when Retries =:= 0 ->
            {error, not_purged_error(ModuleName, Classes, old_code_holders(ModuleName))};
        {error, not_purged} ->
            case code:soft_purge(ModuleName) of
                true ->
                    ok;
                false ->
                    receive
                    after ?NOT_PURGED_RETRY_MS -> ok
                    end
            end,
            load_binary_retrying(ModuleName, LoadPath, Binary, Retries - 1, Classes);
        Result ->
            Result
    end.

%% The processes still running `ModuleName`'s old code.
-spec old_code_holders(atom()) -> [pid()].
old_code_holders(ModuleName) ->
    [
        P
     || P <- processes(),
        P =/= self(),
        try erlang:check_process_code(P, ModuleName) of
            Holds -> Holds
        catch
            _:_ -> false
        end
    ].

-doc """
The error for a load that kept finding old code of `ModuleName` (BT-5724): it
names the classes, says another load of the same module raced it, and lists
the processes still running the old code, if any.
""".
-spec not_purged_error(atom(), [map()], [pid()]) -> #beamtalk_error{}.
not_purged_error(ModuleName, Classes, Holders) ->
    Shown = lists:sublist(Holders, 5),
    ClassText =
        case class_keys(Classes) of
            [] -> atom_to_binary(ModuleName, utf8);
            Names -> iolist_to_binary(lists:join(<<", ">>, Names))
        end,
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
                    ClassText,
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

%% Add a module to the loaded modules list if not already present.
-spec maybe_add_loaded_module(atom(), beamtalk_repl_state:state()) -> beamtalk_repl_state:state().
maybe_add_loaded_module(ModuleName, State) ->
    LoadedModules = beamtalk_repl_state:get_loaded_modules(State),
    case lists:member(ModuleName, LoadedModules) of
        true -> State;
        false -> beamtalk_repl_state:add_loaded_module(ModuleName, State)
    end.

%% Track loaded module in the module tracker.
-spec track_module_source(atom(), string() | undefined, beamtalk_repl_state:state()) ->
    beamtalk_repl_state:state().
track_module_source(ModuleName, SourcePath, State) ->
    Tracker = beamtalk_repl_state:get_module_tracker(State),
    NewTracker = beamtalk_repl_modules:add_module(ModuleName, SourcePath, Tracker),
    beamtalk_repl_state:set_module_tracker(NewTracker, State).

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
                    {atom_to_binary(Module, utf8), binary_to_list(Path)};
                _ ->
                    {undefined, undefined}
            end;
        error ->
            {undefined, undefined}
    end.

-spec source_path_binary(string() | undefined) -> binary() | undefined.
source_path_binary(undefined) -> undefined;
source_path_binary(Path) -> list_to_binary(Path).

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
Merge the ambient `protocol_sources` context (ADR 0127 §10a / BT-3593) into
`Indexes` — every protocol source `beamtalk_workspace_meta` has tracked so
far this session (`all_protocol_sources/0`), keeping any entry `Indexes`
already carries (a caller's own value always wins over the ambient default,
same convention `class_hierarchy`/`protocol_registry` follow elsewhere in
this file).

Without this, a class in one file `uses:`ing a protocol defined in a
DIFFERENT file only resolves within the compile-time-known
`class_superclass_index`/`class_module_index` indexes above — never the
protocol's own full AST, which `trait_expansion::expand_module` needs to
flatten provided methods. `protocol_registry` (injected unconditionally by
`beamtalk_compiler_server` itself, see its own doc) is signature-only and
cannot substitute for this.
""".
-spec with_ambient_protocol_sources(map()) -> map().
with_ambient_protocol_sources(Indexes) ->
    with_ambient_protocol_sources(Indexes, beamtalk_workspace_meta:all_protocol_sources()).

-doc """
`with_ambient_protocol_sources/1` with the protocol sources given: the
snapshot a class load re-checks after it installs
(`beamtalk_repl_loader_protocol:recheck_users/3`, BT-5743), so the compile
reads exactly the sources the re-check compares against.
""".
-spec with_ambient_protocol_sources(map(), #{binary() => string()}) -> map().
with_ambient_protocol_sources(Indexes, ProtocolSources) ->
    maps:merge(
        #{
            protocol_sources => ProtocolSources,
            %% BT-4828: the paths ride beside the texts, so codegen can
            %% attribute a cross-file protocol's methods to its own file.
            protocol_source_paths => beamtalk_workspace_meta:all_protocol_source_paths()
        },
        Indexes
    ).

%% Record this file's protocol source(s) (ADR 0127 §10a / BT-3593) so a
%% LATER cross-file `uses:` — an ordinary `:load` of a class in a different
%% file, or a protocol-reload fan-out's own recompile of ITS users — can
%% carry this protocol's full AST via `with_ambient_protocol_sources/1`.
%% Best-effort bookkeeping: called just before the actual `code:load_binary/3`
%% this protocol's own install still has to run, mirroring this module's
%% other pre-install bookkeeping calls (e.g. `prime_shape_capture/1`).
-spec track_protocol_source(map(), string()) -> ok.
track_protocol_source(ProtocolInfo, Source) ->
    track_protocol_source(ProtocolInfo, Source, undefined).

%% BT-4828: also records the protocol file's path (`undefined` for a
%% REPL-defined protocol) so it can ride to codegen beside the source.
-spec track_protocol_source(map(), string(), string() | undefined) -> ok.
track_protocol_source(#{protocols := ProtocolNameBins}, Source, Path) ->
    lists:foreach(
        fun(NameBin) -> beamtalk_workspace_meta:set_protocol_source(NameBin, Source, Path) end,
        ProtocolNameBins
    ).
