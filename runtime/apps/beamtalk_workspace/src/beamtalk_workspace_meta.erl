%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_meta).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
Workspace metadata tracking

Stores metadata about the workspace including:
- Workspace ID
- Project path
- Creation timestamp
- Last activity timestamp

This module provides a gen_server that tracks workspace state
and can be queried by other components (e.g., idle monitor).
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("kernel/include/file.hrl").

%% BT-3672: leftover anonymous foreground workspace dirs idle longer than this
%% are pruned when a new foreground workspace starts.
-define(FOREGROUND_MAX_AGE_SECONDS, 7 * 24 * 3600).

%% Public API
-export([new_foreground_id/0, is_foreground_id/1]).

-export([prune_stale_foreground_workspaces_async/3]).
-export([start_link/1, get_metadata/0, update_activity/0, get_last_activity/0]).
-export([register_module/1, register_module/2, unregister_module/1, loaded_modules/0]).
-export([set_class_source/2, get_class_source/1, all_class_sources/0, remove_class_source/1]).
%% ADR 0127 §10a / BT-3593: protocol source tracking, mirroring the class
%% source API above — see replace_protocol_sources/2's own doc for why this
%% exists (cross-file `uses:` flattening for both an ordinary `:load` and
%% the protocol-reload fan-out). Deliberately NOT persisted to
%% `metadata.json` like `class_sources` is — see that function's doc.
-export([
    replace_protocol_sources/2,
    protocol_sources/1,
    all_protocol_sources/0
]).
-export_type([protocol_source/0, protocol_file/0]).
%% File mtime tracking for incremental load-project.
-export([set_file_mtime/2, get_file_mtimes/0, remove_file_mtime/1]).
-export([stale_uses/0, sync_started/1, changed_protocols/1, sync_finished/2]).
-export([superclass_changed/2]).
-export([put_off_subclasses/1, superclasses_before/0, subclasses_done/1, load_file_again/1]).
-export([protocol_removed/2, removed_protocols/0, forget_removed_protocols/1]).
-export([get_package_name/0]).
-export([set_project_root_if_not_project/1]).
%% ADR 0082 Phase 4: workspace-scoped boolean settings (autoflush).
-export([get_setting/2, set_setting/2]).
%% per-project-path cache of the project's path below its git repository
%% toplevel, so beamtalk_git resolves `git rev-parse --show-prefix` at most once
%% per project path (BT-5727).
-export([get_git_prefix/1, set_git_prefix/2]).
% Alias for get_metadata/0
-export([get/0]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

%% Exported for white-box tests only (no production caller).
-ifdef(TEST).
-export([
    clear_file_mtimes/0,
    prune_stale_foreground_workspaces/3
]).
-endif.

-define(WORKSPACE_META_TABLE, beamtalk_workspace_registry).
% Debounce disk writes to every 2 seconds
-define(PERSIST_DELAY_MS, 2000).
%% ETS row key for the cached git repo prefix. Stored as its own
%% small row (`{?GIT_PREFIX_KEY, ProjectPath, Prefix}`) so the git hot path
%% reads only this tuple via `ets:lookup/2` without a gen_server round-trip.
%% this used to sit alongside a `{metadata, #state{}}` row that
%% mirrored the *entire* gen_server state (including class_sources and
%% loaded_modules) into ETS after nearly every mutation — pure copy cost,
%% since nothing in-tree ever read it (every public getter already goes
%% through `gen_server:call`). That row is gone; this is now the table's only
%% content.
-define(GIT_PREFIX_KEY, git_prefix).

%% The mtime of the version of a file that is loaded. `load_again`: a project sync is to
%% compile it again, though the file has not changed.
-type file_mtime() ::
    beamtalk_workspace_project_files:file_stamp()
    | {load_again, beamtalk_workspace_project_files:file_stamp()}.
%% A class that still has the methods of an older version of a protocol it uses.
-type stale_use() :: {Class :: atom(), Protocol :: binary()}.
%% A protocol and the file that declares it.
-type removed_protocol() :: {Name :: binary(), File :: string()}.
-type file_mtimes() :: #{string() => file_mtime()}.

-doc """
Where a protocol came from. `package` is the name of the dependency that declares it, so
that it stays the same when the dependency's directory is another; the root directory of
a package that is neither; `undefined` for the workspace's own project and for a protocol
defined without a file, so a definition at the prompt and the project's file replace
each other. `path` is the `.bt` file (absent without one), `module` the module that
defines the protocol.
""".
-type protocol_file() :: #{
    package := binary() | file:filename() | undefined,
    module := module() | undefined,
    path => string()
}.

-doc "The text of a protocol and where it came from.".
-type protocol_source() :: #{
    name := binary(),
    package := binary() | file:filename() | undefined,
    source := string(),
    module := module() | undefined,
    path => string()
}.

-record(state, {
    workspace_id :: binary(),
    project_path :: binary() | undefined,
    package_name :: binary() | undefined,
    created_at :: integer(),
    last_activity :: integer(),
    node_name :: atom(),
    repl_port :: inet:port_number() | undefined,
    mode :: beamtalk_capability:mode(),
    loaded_modules :: #{atom() => string() | undefined},
    class_sources :: #{binary() => string()},
    %% ADR 0127 §10a / BT-3593: protocol source tracking — see
    %% replace_protocol_sources/2's doc. Deliberately not persisted (see that
    %% same doc), unlike class_sources.
    protocol_sources :: #{{binary(), binary() | file:filename() | undefined} => protocol_source()},
    %% Map from absolute file path (string) to mtime (erlang:universaltime()).
    %% Used by incremental load-project to detect changed files.
    file_mtimes :: file_mtimes(),
    %% What a project sync has still to compile again.
    stale_uses = [] :: [stale_use()],
    %% What superclasses handed down before a project sync loaded them, until it has compiled
    %% their subclasses again. It outlives a sync that is stopped.
    superclasses_before = #{} :: #{atom() => [beamtalk_class_heritage:heritage(), ...]},
    %% Removed in the workspace, while the file still declares them.
    removed_protocols = [] :: [removed_protocol()],
    %% By project, while its sync has not finished: the protocols from before it, and the
    %% names of those that changed in syncs before it that did not finish.
    protocols_before = #{} :: #{string() => {#{term() => protocol_source()}, [binary()]}},
    %% ADR 0082 Phase 4: workspace-scoped settings (e.g. `autoflush`).
    %% Keyed by atom; persisted to metadata.json. Treated as opaque so future
    %% settings slot in without a schema migration.
    settings :: #{atom() => term()},
    metadata_path :: string() | undefined,
    persist_timer :: reference() | undefined
}).

%% init_metadata/0 is the input contract for start_link/1.
%% It extends metadata() with init-only fields (mode) that are consumed during
%% initialisation and not exposed through get_metadata/0.
-type init_metadata() :: #{
    workspace_id := binary(),
    project_path => binary() | undefined,
    created_at := integer(),
    repl_port => inet:port_number() | undefined,
    mode => beamtalk_capability:mode()
}.

%% metadata/0 is the output contract returned by get_metadata/0.
-type metadata() :: #{
    workspace_id => binary(),
    project_path => binary() | undefined,
    package_name => binary() | undefined,
    created_at => integer(),
    last_activity => integer(),
    node_name => atom(),
    repl_port => inet:port_number() | undefined,
    loaded_modules => [atom()]
}.

-export_type([
    init_metadata/0, metadata/0, file_mtime/0, file_mtimes/0, stale_use/0, removed_protocol/0
]).

%%% Public API

-doc "Start the workspace metadata server.".
-spec start_link(init_metadata()) -> {ok, pid()} | {error, term()}.
start_link(InitialMetadata) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, InitialMetadata, []).

-doc "Get all workspace metadata.".
-spec get_metadata() -> {ok, metadata()} | {error, not_started}.
get_metadata() ->
    try
        gen_server:call(?MODULE, get_metadata)
    catch
        exit:{noproc, _} ->
            {error, not_started}
    end.

-doc "Alias for get_metadata/0 (ADR 0004 API)".
-spec get() -> {ok, metadata()} | {error, not_started}.
get() ->
    get_metadata().

-doc """
Get the package name for the current workspace.
Returns `undefined` if no package is configured or the server is not started.
""".
-spec get_package_name() -> binary() | undefined.
get_package_name() ->
    try
        gen_server:call(?MODULE, get_package_name)
    catch
        exit:{noproc, _} ->
            undefined
    end.

-doc """
Update the last activity timestamp to now.
Called by other components when activity occurs (message sent, code loaded, etc.)
""".
-spec update_activity() -> ok.
update_activity() ->
    try
        gen_server:cast(?MODULE, update_activity)
    catch
        exit:{noproc, _} ->
            % Gracefully handle if server not running
            ok
    end.

-doc """
Get the last activity timestamp.
Returns the timestamp in seconds since epoch, or {error, not_started}.
""".
-spec get_last_activity() -> {ok, integer()} | {error, not_started}.
get_last_activity() ->
    try
        gen_server:call(?MODULE, get_last_activity)
    catch
        exit:{noproc, _} ->
            {error, not_started}
    end.

-doc "Register a loaded module with no source path.".
-spec register_module(atom()) -> ok.
register_module(Module) ->
    register_module(Module, undefined).

-doc """
Register a loaded module with its `.bt` source file, kept by the project's name for it
(`beamtalk_repl_paths:project_file/1`): a sync that finds the file gone looks for it.
""".
-spec register_module(atom(), string() | binary() | undefined) -> ok.
register_module(Module, SourcePath) when is_atom(Module) ->
    %% Normalise binary to string so persist_metadata_to_disk/1 always sees a list.
    NormalizedPath =
        case normalize_source_path(SourcePath) of
            undefined -> undefined;
            Path -> beamtalk_repl_paths:project_file(Path)
        end,
    try
        gen_server:cast(?MODULE, {register_module, Module, NormalizedPath})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
Unregister a loaded module (called when a class is removed from the system).
""".
-spec unregister_module(atom()) -> ok.
unregister_module(Module) when is_atom(Module) ->
    try
        gen_server:cast(?MODULE, {unregister_module, Module})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc "Get list of loaded modules with their source paths.".
-spec loaded_modules() -> {ok, [{atom(), string() | undefined}]} | {error, not_started}.
loaded_modules() ->
    try
        gen_server:call(?MODULE, loaded_modules)
    catch
        exit:{noproc, _} ->
            {error, not_started}
    end.

-doc "Store source text for a class (for later method patching via >>).".
-spec set_class_source(binary(), string()) -> ok.
set_class_source(ClassName, Source) when is_binary(ClassName) ->
    try
        gen_server:call(?MODULE, {set_class_source, ClassName, Source})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
Get stored source text for a class. Returns undefined if not found or server not started.
""".
-spec get_class_source(binary()) -> string() | undefined.
get_class_source(ClassName) when is_binary(ClassName) ->
    try
        gen_server:call(?MODULE, {get_class_source, ClassName})
    catch
        exit:{noproc, _} ->
            undefined
    end.

-doc """
Remove stored source text for a class.

Called when a class is removed from the system (`removeFromSystem` /
`classRemoveFromSystemByName/1`), so a stale `class_sources` entry for a
removed class does not survive — including in the persisted
`metadata.json` — the way it did before this existed (only `set_class_source/2`
was available). Mirrors `unregister_module/1`'s precedent: a
fire-and-forget cast that degrades silently (returns `ok`) if the server is
not running. Idempotent — removing a class with no stored source is a no-op.
""".
-spec remove_class_source(binary()) -> ok.
remove_class_source(ClassName) when is_binary(ClassName) ->
    try
        gen_server:cast(?MODULE, {remove_class_source, ClassName})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
Every currently-recorded `{ClassName, Source}` pair (ADR 0105 Phase 3)
— the candidate set for `Workspace recheckImage`'s whole-image
re-check (`beamtalk_recheck:trigger_image/0`), which needs every live class
with a tracked source, not just one. Returns an empty map (not an error) if
the server is not started, mirroring `get_class_source/1`'s degrade-silently
contract.
""".
-spec all_class_sources() -> #{binary() => string()}.
all_class_sources() ->
    try
        gen_server:call(?MODULE, all_class_sources)
    catch
        exit:{noproc, _} ->
            #{};
        exit:{timeout, _} ->
            #{}
    end.

-doc """
Store the source texts of the protocols that `File` defines (ADR 0127 §10a / BT-3593),
in place of everything stored for that file and of what its package had under these
names. A file that declares a protocol no more so takes its text along. Two packages can
each have a protocol of one name (BT-6949), so the package is part of the key.

Answers the stored protocols that the file no longer has.

Recorded on every successful load or reload of a protocol file
(`beamtalk_repl_loader:load_protocol_module/3`,
`beamtalk_repl_loader_support:install_protocol/3`) so `all_protocol_sources/0` can hand
all of them (the `protocol_sources` option, ADR 0127 §10a) to
`beamtalk_compiler:compile/2` for both an ordinary `:load`
of a class in a DIFFERENT file from the protocol it `uses:`, and each fan-out
user's own recompile during a protocol reload — neither can otherwise see a
cross-file protocol's full AST (the ambient `protocol_registry` cache is
signature-only: selector + arity, no method bodies, useless for flattening).

Unlike `class_sources`, this is NOT persisted into `metadata.json` — a
protocol source is needed only within the CURRENT session's own compiler
calls (rebuilt from the live, already-registered protocol every time a
class using it gets compiled), never read back after a workspace restart the
way a class's tracked source is (for `Workspace recheckImage`, `>>` method
patching, etc.). Adding persistence here is a reasonable follow-up if a
cross-session need for it emerges, not a gap this feature depends on today.
""".
-spec replace_protocol_sources(protocol_file(), [protocol_source()]) -> [protocol_source()].
replace_protocol_sources(#{package := _, module := _} = File, ProtocolSources) ->
    try
        gen_server:call(?MODULE, {replace_protocol_sources, File, ProtocolSources})
    catch
        exit:{noproc, _} ->
            []
    end.

-doc "The stored sources of the protocols named `Name`, at most one of each package.".
-spec protocol_sources(binary()) -> [protocol_source()].
protocol_sources(Name) when is_binary(Name) ->
    [ProtocolSource || #{name := N} = ProtocolSource <- all_protocol_sources(), N =:= Name].

-doc """
The stored source of every protocol, in no order. Empty (not an error) if the server
is not started, mirroring `all_class_sources/0`'s contract.
""".
-spec all_protocol_sources() -> [protocol_source()].
all_protocol_sources() ->
    try
        gen_server:call(?MODULE, all_protocol_sources)
    catch
        exit:{noproc, _} ->
            [];
        exit:{timeout, _} ->
            []
    end.

-doc """
Store the mtime for a loaded .bt file.
Called after each successful file load during load-project, and by the
bootstrap for each source whose activated `.beam` was built from it.
""".
-spec set_file_mtime(string(), file_mtime()) -> ok.
set_file_mtime(FilePath, Mtime) when is_list(FilePath) ->
    try
        gen_server:cast(?MODULE, {set_file_mtime, FilePath, Mtime})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
The classes that go on with the methods of an older version of a protocol, because they
did not compile with the new one. A project sync compiles them again, whatever they were
loaded from.
""".
-spec stale_uses() -> [stale_use()].
stale_uses() ->
    sync_call(stale_uses, []).

-doc """
A sync of `Project` starts. The protocols are remembered as they are now until
`sync_finished/2`. What changed in a sync that was stopped before that, or that failed,
counts as changed in this one too, also when it is undone: it can have reached some of the
classes that use it, and not others.
""".
-spec sync_started(string()) -> ok.
sync_started(Project) ->
    sync_call({sync_started, Project}, ok).

-doc "The names of the protocols that came, went or changed since `sync_started/1`.".
-spec changed_protocols(string()) -> [binary()].
changed_protocols(Project) ->
    sync_call({changed_protocols, Project}, []).

-doc """
The protocol `Name` of `File` was removed in the workspace. The next sync loads the file
again, though it has not changed.
""".
-spec protocol_removed(binary(), string()) -> ok.
protocol_removed(Name, File) ->
    sync_call({protocol_removed, {Name, File}}, ok).

-doc "The protocols that were removed in the workspace, until a sync has seen to them.".
-spec removed_protocols() -> [removed_protocol()].
removed_protocols() ->
    sync_call(removed_protocols, []).

-spec forget_removed_protocols([removed_protocol()]) -> ok.
forget_removed_protocols([]) ->
    ok;
forget_removed_protocols(Protocols) ->
    sync_call({forget_removed_protocols, Protocols}, ok).

-doc "The sync of `Project` is complete, and `Uses` are still to be compiled again.".
-spec sync_finished(string(), [stale_use()]) -> ok.
sync_finished(Project, Uses) ->
    sync_call({sync_finished, Project, Uses}, ok).

-doc """
A project sync has loaded these classes, given with what they handed down to their subclasses
before. The subclasses are compiled again at the end of the sync, or of the next one if it is
stopped. `false` when there is nobody to remember it.
""".
-spec put_off_subclasses([{atom(), beamtalk_class_heritage:heritage()}]) -> boolean().
put_off_subclasses(Before) ->
    sync_call({put_off_subclasses, maps:from_list(Before)}, false).

-doc """
`put_off_subclasses/1` for a class that something else than the workspace has changed. The caller
is the class registrar, so it does not wait.
""".
-spec superclass_changed(atom(), beamtalk_class_heritage:heritage()) -> ok.
superclass_changed(Class, Before) ->
    gen_server:cast(?MODULE, {superclass_changed, Class, Before}).

-doc """
The classes of `put_off_subclasses/1` and `superclass_changed/2`, each once with everything that
it handed down before a change since then.
""".
-spec superclasses_before() -> [{atom(), beamtalk_class_heritage:heritage()}].
superclasses_before() ->
    [
        {Class, Heritage}
     || {Class, Heritages} <- maps:to_list(sync_call(superclasses_before, #{})),
        Heritage <- Heritages
    ].

-doc "The subclasses of these classes have been compiled again, as far as they can be.".
-spec subclasses_done([atom()]) -> ok.
subclasses_done(Classes) ->
    sync_call({subclasses_done, Classes}, ok).

-doc "Have the next sync that covers the file load it again, though it has not changed.".
-spec load_file_again(string()) -> ok.
load_file_again(File) ->
    sync_call({load_file_again, File}, ok).

-spec sync_call(term(), Default) -> Default.
sync_call(Request, Default) ->
    try
        gen_server:call(?MODULE, Request)
    catch
        exit:{noproc, _} -> Default
    end.

%% A subclass can have been compiled for any of what a class has handed down: one that is new
%% between two changes, for what it was then.
-spec put_off(#{atom() => beamtalk_class_heritage:heritage()}, #state{}) -> #state{}.
put_off(New, State) ->
    Add = fun(Class, Heritage, Before) ->
        maps:update_with(Class, fun(Hs) -> lists:usort([Heritage | Hs]) end, [Heritage], Before)
    end,
    State#state{superclasses_before = maps:fold(Add, State#state.superclasses_before, New)}.

-spec load_again(term(), file_mtimes()) -> file_mtimes().
load_again(File, Mtimes) ->
    case Mtimes of
        #{File := {load_again, _}} -> Mtimes;
        #{File := Stamp} -> Mtimes#{File := {load_again, Stamp}};
        #{} -> Mtimes
    end.

-spec changed_names({Sources, [binary()]}, Sources) -> [binary()] when
    Sources :: #{term() => protocol_source()}.
changed_names({Same, Earlier}, Same) ->
    Earlier;
changed_names({Before, Earlier}, Now) ->
    Text = fun(Key, Sources) ->
        case Sources of
            #{Key := #{source := Source}} -> Source;
            #{} -> undefined
        end
    end,
    lists:usort(
        Earlier ++
            [
                Name
             || {Key, #{name := Name}} <- maps:to_list(Before) ++ maps:to_list(Now),
                Text(Key, Before) =/= Text(Key, Now)
            ]
    ).

-doc """
Get all tracked file mtimes.
Returns a map from absolute file path to its mtime at last load.
""".
-spec get_file_mtimes() -> {ok, file_mtimes()} | {error, not_started}.
get_file_mtimes() ->
    try
        gen_server:call(?MODULE, get_file_mtimes)
    catch
        exit:{noproc, _} ->
            {error, not_started}
    end.

%% Only the tests call this (BT-5048).
-ifdef(TEST).
-doc """
Clear all tracked file mtimes.
Used when force-reloading a project.
""".
-spec clear_file_mtimes() -> ok.
clear_file_mtimes() ->
    try
        gen_server:cast(?MODULE, clear_file_mtimes)
    catch
        exit:{noproc, _} ->
            ok
    end.
-endif.

-doc """
Remove mtime tracking for a single file.
Used when a file is detected as deleted during incremental reload.
""".
-spec remove_file_mtime(string()) -> ok.
remove_file_mtime(FilePath) when is_list(FilePath) ->
    try
        gen_server:cast(?MODULE, {remove_file_mtime, FilePath})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
Read a workspace-scoped setting (ADR 0082 Phase 4).

Returns the stored value for `Key`, or `Default` if the setting was never set
or the server is not running (run mode). Used today for the `autoflush` flag;
the surface is intentionally generic so future workspace-wide booleans
(e.g. confirm-on-flush, prune-ephemerals-on-flush) can reuse it.
""".
-spec get_setting(atom(), term()) -> term().
get_setting(Key, Default) when is_atom(Key) ->
    try
        gen_server:call(?MODULE, {get_setting, Key, Default})
    catch
        exit:{noproc, _} ->
            Default
    end.

-doc """
Record `Path` as the workspace's project root when the current one is not a
project (BT-6625): unset, or a directory with no `beamtalk.toml`.

A node started outside a project has no project root (the launcher falls back
to its cwd), so `:help <Alias>`, which reads the project's files through
`beamtalk_repl_paths:project_root/0`, found no project after `load-project`. The
first project loaded becomes the root. A root that is a project (the launcher's
runtime fact, BT-3664) is never replaced. No-op when the server is not running
(run mode).
""".
-spec set_project_root_if_not_project(binary()) -> ok.
set_project_root_if_not_project(Path) when is_binary(Path) ->
    try
        gen_server:call(?MODULE, {set_project_root_if_not_project, Path})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
Set a workspace-scoped setting (ADR 0082 Phase 4).

Updates the in-memory value, mirrors it to ETS, and schedules the debounced
persist so the setting survives workspace restart. No-op (returns `ok`) when
the server is not running (run mode).
""".
-spec set_setting(atom(), term()) -> ok.
set_setting(Key, Value) when is_atom(Key) ->
    try
        gen_server:call(?MODULE, {set_setting, Key, Value})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
Read the cached git repository prefix (the project's path below the toplevel) for `ProjectPath`.

Returns `{ok, Prefix}` only when a prefix was previously cached for *exactly*
this project path; otherwise `miss` (never resolved, the project path changed
since caching, or the server is not running). Reads straight from ETS so the git
hot path (`git_status` on every panel refresh) pays no gen_server round-trip.
""".
-spec get_git_prefix(binary()) -> {ok, binary()} | miss.
get_git_prefix(ProjectPath) when is_binary(ProjectPath) ->
    case ets:whereis(?WORKSPACE_META_TABLE) of
        undefined ->
            miss;
        _ ->
            case ets:lookup(?WORKSPACE_META_TABLE, ?GIT_PREFIX_KEY) of
                [{?GIT_PREFIX_KEY, ProjectPath, Prefix}] ->
                    {ok, Prefix};
                _ ->
                    miss
            end
    end.

-doc """
Cache the resolved git repository prefix (the project's path below the toplevel) for `ProjectPath`.

Stores a single `{ProjectPath, Prefix}` entry; a later lookup for a different
project path misses and forces re-resolution, so the cache self-invalidates when
the workspace switches projects. Best-effort (a cast): a no-op when the server
is not running.
""".
-spec set_git_prefix(binary(), binary()) -> ok.
set_git_prefix(ProjectPath, Prefix) when is_binary(ProjectPath), is_binary(Prefix) ->
    try
        gen_server:cast(?MODULE, {set_git_prefix, ProjectPath, Prefix})
    catch
        exit:{noproc, _} ->
            ok
    end.

-doc """
Generate a workspace id for an anonymous foreground (REPL) workspace.

BT-3670: ids must be unique across runs, because `metadata.json` under
`~/.beamtalk/workspaces/<id>/` is restored when the id matches (that is
intended for explicitly named/persistent workspaces only). A bare
`erlang:unique_integer/1` is a small per-VM counter and collided across
runs, resurrecting settings/timestamps/sources from an unrelated session
(ADR 0129: no image mechanics). The OS pid, wall-clock microseconds and a
per-VM counter together make a collision across runs practically impossible.
""".
-spec new_foreground_id() -> binary().
new_foreground_id() ->
    iolist_to_binary([
        <<"foreground_">>,
        os:getpid(),
        $_,
        integer_to_binary(erlang:system_time(microsecond)),
        $_,
        integer_to_binary(erlang:unique_integer([positive]))
    ]).

-doc """
True when `WorkspaceId` has the shape produced by `new_foreground_id/0`
(`foreground_<pid>_<microseconds>_<counter>`, BT-3672). Such workspaces are
anonymous and per-run: their metadata is never persisted, and their leftover
directories are eligible for age-based pruning. The strict shape (rather than
a bare `foreground_` prefix) keeps a user-chosen name like `foreground_demo`
persistent.
""".
-spec is_foreground_id(binary() | string()) -> boolean().
is_foreground_id(Id) when is_list(Id) ->
    try iolist_to_binary(Id) of
        Bin -> is_foreground_id(Bin)
    catch
        _:_ -> false
    end;
is_foreground_id(<<"foreground_", Rest/binary>>) ->
    case binary:split(Rest, <<"_">>, [global]) of
        [Pid, Micros, Counter] ->
            lists:all(fun is_digits/1, [Pid, Micros, Counter]);
        _ ->
            false
    end;
is_foreground_id(_) ->
    false.

is_digits(<<>>) -> false;
is_digits(Bin) -> lists:all(fun(C) -> C >= $0 andalso C =< $9 end, binary_to_list(Bin)).

-doc """
Remove leftover directories of anonymous foreground workspaces under `BaseDir`
(BT-3672). Returns the number of directories removed.

A directory is removed only when ALL of these hold; anything inconclusive
keeps it:

1. its name passes `is_foreground_id/1` (strict shape);
2. it is a real directory (symlinks are never followed or removed);
3. it looks stale: the newest mtime among the directory, its top-level
   entries (`workspace.log`, `cookie`, `port`, `changes/`, ...) and the
   entries one level inside `changes/` (appends there do not bump the
   `changes/` directory mtime) is older than `MaxAgeSeconds`;
4. its owner is conclusively not running: the OS pid embedded in the id is
   gone (POSIX `kill -0` reports "No such process"; checked first, so a live
   pid keeps the dir without any probe) AND no `port` file points at a TCP
   port that accepts a connection on 127.0.0.1 (current foreground REPLs write
   no port file, so for them the pid check alone decides; legacy dirs may
   have one). On other
   platforms, or on any other outcome (EPERM, unparsable port file, probe
   timeout, unreadable directory), the directory is kept.

Known limit: a foreground workspace from another PID namespace or host that
shares this home directory, bound to a non-loopback address and quiet for
more than `MaxAgeSeconds`, is indistinguishable from a dead one. Errors are
swallowed (best effort).
""".
-spec prune_stale_foreground_workspaces(file:filename(), non_neg_integer(), integer()) ->
    non_neg_integer().
prune_stale_foreground_workspaces(BaseDir, MaxAgeSeconds, NowSeconds) ->
    try file:list_dir(BaseDir) of
        {ok, Names} ->
            Cutoff = NowSeconds - MaxAgeSeconds,
            lists:foldl(
                fun(Name, Removed) ->
                    case
                        is_foreground_id(Name) andalso
                            prune_if_stale(filename:join(BaseDir, Name), Name, Cutoff)
                    of
                        true -> Removed + 1;
                        false -> Removed
                    end
                end,
                0,
                Names
            );
        {error, _} ->
            0
    catch
        _:_ -> 0
    end.

-doc """
Run `prune_stale_foreground_workspaces/3` in a spawned, unlinked process so
workspace startup never waits on it (it may spawn a shell and probe a port per
stale candidate). Errors are swallowed. Returns the worker pid; it exits only
once pruning has finished, so callers (tests) can monitor it to wait.
""".
-spec prune_stale_foreground_workspaces_async(file:filename(), non_neg_integer(), integer()) ->
    pid().
prune_stale_foreground_workspaces_async(BaseDir, MaxAgeSeconds, NowSeconds) ->
    spawn(fun() ->
        try
            _ = prune_stale_foreground_workspaces(BaseDir, MaxAgeSeconds, NowSeconds),
            ok
        catch
            _:_ -> ok
        end
    end).

-spec prune_if_stale(file:filename(), file:filename(), integer()) -> boolean().
prune_if_stale(Dir, Name, Cutoff) ->
    try
        case file:read_link_info(Dir, [{time, posix}]) of
            {ok, #file_info{type = directory, mtime = DirMtime}} ->
                newest_mtime(Dir, DirMtime) < Cutoff andalso
                    owner_conclusively_dead(Dir, Name) andalso
                    beamtalk_file_tree:delete(Dir) =:= ok;
            _ ->
                false
        end
    catch
        _:_ -> false
    end.

%% Newest mtime of Dir, its entries, and the entries one level inside any
%% subdirectory (`changes/`). Unreadable => "now" so we never delete it.
-spec newest_mtime(file:filename(), integer()) -> integer().
newest_mtime(Dir, DirMtime) ->
    case file:list_dir(Dir) of
        {ok, Entries} ->
            lists:foldl(
                fun(E, Acc) ->
                    Path = filename:join(Dir, E),
                    case file:read_link_info(Path, [{time, posix}]) of
                        {ok, #file_info{type = directory, mtime = M}} ->
                            max(Acc, newest_child_mtime(Path, M));
                        {ok, #file_info{mtime = M}} ->
                            max(Acc, M);
                        _ ->
                            Acc
                    end
                end,
                DirMtime,
                Entries
            );
        {error, _} ->
            erlang:system_time(second)
    end.

newest_child_mtime(Dir, DirMtime) ->
    case file:list_dir(Dir) of
        {ok, Entries} ->
            lists:foldl(
                fun(E, Acc) ->
                    case file:read_link_info(filename:join(Dir, E), [{time, posix}]) of
                        {ok, #file_info{mtime = M}} -> max(Acc, M);
                        _ -> Acc
                    end
                end,
                DirMtime,
                Entries
            );
        {error, _} ->
            erlang:system_time(second)
    end.

%% True only when no sign of life is found AND the embedded pid is provably
%% gone. See prune_stale_foreground_workspaces/3 item 4.
-spec owner_conclusively_dead(file:filename(), file:filename()) -> boolean().
owner_conclusively_dead(Dir, Name) ->
    %% Cheapest short-circuit first: a live pid keeps the dir without a probe.
    pid_is_gone(Name) andalso port_file_says_dead(filename:join(Dir, "port")).

%% Port file written by beamtalk_repl_server:write_port_file/3 (`PORT\nNONCE`).
%% Absent file => no evidence of life; present => must be a refused connection.
-spec port_file_says_dead(file:filename()) -> boolean().
port_file_says_dead(PortFile) ->
    case file:read_file(PortFile) of
        {error, enoent} ->
            true;
        {ok, Bin} ->
            [First | _] = binary:split(Bin, <<"\n">>),
            try binary_to_integer(string:trim(First)) of
                Port when Port > 0, Port < 65536 ->
                    case gen_tcp:connect({127, 0, 0, 1}, Port, [], 500) of
                        {ok, Sock} ->
                            _ = gen_tcp:close(Sock),
                            false;
                        {error, econnrefused} ->
                            true;
                        {error, _} ->
                            false
                    end;
                _ ->
                    false
            catch
                _:_ -> false
            end;
        {error, _} ->
            false
    end.

%% The id embeds the OS pid of the creating VM (digits only, validated by
%% is_foreground_id/1, so safe to interpolate). POSIX only; pid reuse can only
%% cause a false "alive", which is the safe direction.
-spec pid_is_gone(file:filename()) -> boolean().
pid_is_gone(Name) ->
    case os:type() of
        {unix, _} ->
            [<<"foreground">>, Pid | _] = binary:split(iolist_to_binary(Name), <<"_">>, [global]),
            %% Force the C locale: the "No such process" text below is
            %% locale-dependent (a localized kill would never match, which is
            %% safe but would silently disable pruning).
            Out = os:cmd("LC_ALL=C LANG=C kill -0 " ++ binary_to_list(Pid) ++ " 2>&1"),
            string:find(Out, "No such process") =/= nomatch;
        _ ->
            false
    end.

%% A project root holds a `beamtalk.toml`. The launcher defaults `project_path` to
%% the cwd when started outside a project, which is not one.
-spec is_project_root(binary() | undefined) -> boolean().
is_project_root(undefined) -> false;
is_project_root(Path) -> filelib:is_file(filename:join(Path, "beamtalk.toml")).

-spec set_runtime_project_root(binary() | undefined) -> ok.
set_runtime_project_root(undefined) ->
    application:unset_env(beamtalk_runtime, workspace_project_root);
set_runtime_project_root(ProjectPath) ->
    application:set_env(beamtalk_runtime, workspace_project_root, ProjectPath).

%%% gen_server callbacks

init(InitialMetadata) ->
    beamtalk_logging_config:set_domain(runtime),
    WorkspaceId = maps:get(workspace_id, InitialMetadata),
    ProjectPath = maps:get(project_path, InitialMetadata, undefined),
    %% BT-4940: modules embed package-relative source paths; tell the runtime
    %% which project they are relative to when a module has no .beam on disk
    %% (compiled in memory by the REPL / `load_project`).
    ok = set_runtime_project_root(ProjectPath),
    %% The root package is recorded by the launcher (from the Rust-parsed
    %% manifest) in the `root_package` app env; no toml parsing here (BT-3651).
    PackageName = beamtalk_package:root_package_name(),
    CreatedAt = maps:get(created_at, InitialMetadata),
    ReplPort = maps:get(repl_port, InitialMetadata, undefined),
    Mode = init_mode(InitialMetadata),
    Now = erlang:system_time(second),

    %% Create ETS table for workspace registry (if not already exists)
    case ets:whereis(?WORKSPACE_META_TABLE) of
        undefined ->
            _Tid = ets:new(?WORKSPACE_META_TABLE, [
                named_table, public, set, {read_concurrency, true}
            ]);
        _Tid ->
            % Table already exists
            ok
    end,

    %% Compute metadata path — undefined in run and release modes so no disk
    %% registration (ADR 0125 §1.4: only workspace mode writes artifacts).
    MetadataPath =
        case Mode of
            run ->
                undefined;
            release ->
                undefined;
            workspace ->
                %% BT-3672: anonymous foreground ids are never reused, so a
                %% persisted metadata.json could never be restored — skip it
                %% rather than leaving one more stale dir per run. Only
                %% explicitly named/persistent ids persist and restore.
                case is_foreground_id(WorkspaceId) of
                    true ->
                        %% Off the startup path: pruning may spawn a shell and
                        %% probe ports per stale candidate. Tests and harnesses
                        %% set BEAMTALK_NO_FOREGROUND_PRUNE=1 so they never
                        %% prune the developer's real workspaces dir.
                        case
                            {
                                os:getenv("BEAMTALK_NO_FOREGROUND_PRUNE"),
                                beamtalk_platform:workspaces_base_dir()
                            }
                        of
                            {"1", _} ->
                                ok;
                            {_, undefined} ->
                                ok;
                            {_, BaseDir} ->
                                _ = prune_stale_foreground_workspaces_async(
                                    BaseDir,
                                    ?FOREGROUND_MAX_AGE_SECONDS,
                                    Now
                                )
                        end,
                        undefined;
                    false ->
                        case beamtalk_platform:workspace_dir(WorkspaceId) of
                            undefined -> undefined;
                            WsDir -> filename:join(WsDir, "metadata.json")
                        end
                end
        end,

    State = #state{
        workspace_id = WorkspaceId,
        project_path = ProjectPath,
        package_name = PackageName,
        created_at = CreatedAt,
        last_activity = Now,
        node_name = node(),
        repl_port = ReplPort,
        mode = Mode,
        loaded_modules = #{},
        class_sources = #{},
        protocol_sources = #{},
        file_mtimes = #{},
        settings = #{},
        metadata_path = MetadataPath,
        persist_timer = undefined
    },

    %% Load persisted metadata if exists
    State2 = load_metadata_from_disk(State),

    %% BT-5422: write the file once now, not only on the first debounced
    %% change. This server starts before the REPL listener, so a CLI that
    %% returns after the listener's health check (`workspace create
    %% --background`, `run .`) leaves a metadata.json that already names the
    %% node; `bin/server <id>` reads `node_name` from it straight away.
    %% A no-op in run/release mode (metadata_path = undefined).
    persist_metadata_to_disk(State2),

    %% ADR 0150: workspace_meta learns about spawned actors from the
    %% `ActorSpawned` announcement (the former `actor_spawned_hook` is gone).
    %% Tolerant of an absent bus: the facade skips it.
    ok = beamtalk_repl_subscriptions:subscribe(actors, self()),
    {ok, State2}.

handle_call(get_metadata, _From, State) ->
    Metadata = #{
        workspace_id => State#state.workspace_id,
        project_path => State#state.project_path,
        package_name => State#state.package_name,
        created_at => State#state.created_at,
        last_activity => State#state.last_activity,
        node_name => State#state.node_name,
        repl_port => State#state.repl_port,
        loaded_modules => maps:keys(State#state.loaded_modules)
    },
    {reply, {ok, Metadata}, State};
handle_call(get_package_name, _From, State) ->
    {reply, State#state.package_name, State};
handle_call(get_last_activity, _From, State) ->
    {reply, {ok, State#state.last_activity}, State};
handle_call(loaded_modules, _From, State) ->
    {reply, {ok, maps:to_list(State#state.loaded_modules)}, State};
handle_call({get_class_source, ClassName}, _From, State) ->
    Result = maps:get(ClassName, State#state.class_sources, undefined),
    {reply, Result, State};
handle_call(all_class_sources, _From, State) ->
    {reply, State#state.class_sources, State};
handle_call({set_class_source, ClassName, Source}, _From, State) ->
    Sources = State#state.class_sources,
    State2 = State#state{class_sources = Sources#{ClassName => Source}},
    {reply, ok, schedule_persist(State2)};
handle_call(all_protocol_sources, _From, State) ->
    {reply, maps:values(State#state.protocol_sources), State};
handle_call({replace_protocol_sources, File, ProtocolSources}, _From, State) ->
    %% Not persisted (see replace_protocol_sources/2's doc) — no schedule_persist/1.
    New = #{{Name, P} => S || #{name := Name, package := P} = S <- ProtocolSources},
    {OfFile, Others} = lists:partition(
        fun({_Key, Stored}) -> is_from_file(File, Stored) end,
        maps:to_list(State#state.protocol_sources)
    ),
    Dropped = [Stored || {Key, Stored} <- OfFile, not is_map_key(Key, New)],
    {reply, Dropped, State#state{protocol_sources = maps:merge(maps:from_list(Others), New)}};
handle_call(stale_uses, _From, State) ->
    {reply, State#state.stale_uses, State};
handle_call({sync_started, Project}, _From, State) ->
    #state{protocols_before = Before, protocol_sources = Now} = State,
    Unfinished = changed_names(maps:get(Project, Before, {Now, []}), Now),
    {reply, ok, State#state{protocols_before = Before#{Project => {Now, Unfinished}}}};
handle_call({changed_protocols, Project}, _From, State) ->
    #state{protocols_before = Before, protocol_sources = Now} = State,
    {reply, changed_names(maps:get(Project, Before, {Now, []}), Now), State};
handle_call({put_off_subclasses, New}, _From, State) ->
    {reply, true, put_off(New, State)};
handle_call(superclasses_before, _From, State) ->
    {reply, State#state.superclasses_before, State};
handle_call({subclasses_done, Classes}, _From, State) ->
    Before = maps:without(Classes, State#state.superclasses_before),
    {reply, ok, State#state{superclasses_before = Before}};
handle_call({load_file_again, File}, _From, State) ->
    {reply, ok, State#state{file_mtimes = load_again(File, State#state.file_mtimes)}};
handle_call({protocol_removed, {_, File} = Protocol}, _From, State) ->
    Mtimes = load_again(File, State#state.file_mtimes),
    Removed = lists:usort([Protocol | State#state.removed_protocols]),
    {reply, ok, State#state{file_mtimes = Mtimes, removed_protocols = Removed}};
handle_call(removed_protocols, _From, State) ->
    {reply, State#state.removed_protocols, State};
handle_call({forget_removed_protocols, Protocols}, _From, State) ->
    Left = State#state.removed_protocols -- Protocols,
    {reply, ok, State#state{removed_protocols = Left}};
handle_call({sync_finished, Project, Uses}, _From, State) ->
    Before = maps:remove(Project, State#state.protocols_before),
    {reply, ok, State#state{protocols_before = Before, stale_uses = Uses}};
handle_call(get_file_mtimes, _From, State) ->
    {reply, {ok, State#state.file_mtimes}, State};
handle_call({get_setting, Key, Default}, _From, State) ->
    {reply, maps:get(Key, State#state.settings, Default), State};
handle_call({set_project_root_if_not_project, Path}, _From, State) ->
    case is_project_root(State#state.project_path) of
        true ->
            {reply, ok, State};
        false ->
            ok = set_runtime_project_root(Path),
            {reply, ok, schedule_persist(State#state{project_path = Path})}
    end;
handle_call({set_setting, Key, Value}, _From, State) ->
    State2 = State#state{settings = (State#state.settings)#{Key => Value}},
    {reply, ok, schedule_persist(State2)};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({superclass_changed, Class, Before}, State) ->
    {noreply, put_off(#{Class => Before}, State)};
handle_cast(update_activity, State) ->
    Now = erlang:system_time(second),
    State2 = State#state{last_activity = Now},
    {noreply, schedule_persist(State2)};
handle_cast({register_module, Module, NewSource}, State) ->
    Modules = State#state.loaded_modules,
    %% Preserve an existing non-undefined source if the new registration has none.
    EffectiveSource =
        case NewSource of
            undefined -> maps:get(Module, Modules, undefined);
            _ -> NewSource
        end,
    State2 = State#state{loaded_modules = Modules#{Module => EffectiveSource}},
    {noreply, schedule_persist(State2)};
handle_cast({unregister_module, Module}, State) ->
    %% Remove a module when removeFromSystem is called.
    Modules = State#state.loaded_modules,
    State2 = State#state{
        loaded_modules = maps:remove(Module, Modules),
        protocol_sources = without_module(Module, State#state.protocol_sources)
    },
    {noreply, schedule_persist(State2)};
handle_cast({remove_class_source, ClassName}, State) ->
    %% Remove a class's stored source when removeFromSystem is called.
    Sources = State#state.class_sources,
    State2 = State#state{class_sources = maps:remove(ClassName, Sources)},
    {noreply, schedule_persist(State2)};
handle_cast({remove_protocol_sources, Module}, State) ->
    %% Not persisted — no schedule_persist/1, see replace_protocol_sources/2's doc.
    Sources = without_module(Module, State#state.protocol_sources),
    {noreply, State#state{protocol_sources = Sources}};
handle_cast({set_file_mtime, FilePath, Mtime}, State) ->
    Mtimes = State#state.file_mtimes,
    State2 = State#state{file_mtimes = Mtimes#{FilePath => Mtime}},
    {noreply, State2};
handle_cast(clear_file_mtimes, State) ->
    State2 = State#state{file_mtimes = #{}},
    {noreply, State2};
handle_cast({remove_file_mtime, FilePath}, State) ->
    Mtimes = State#state.file_mtimes,
    State2 = State#state{file_mtimes = maps:remove(FilePath, Mtimes)},
    {noreply, State2};
handle_cast({set_git_prefix, ProjectPath, Prefix}, State) ->
    %% cache the resolved prefix in its own ETS row (single entry,
    %% overwritten on project switch). Derived state — not persisted to disk, and
    %% it dies with the table when the server stops, so it is never restored stale
    %% across restarts (or across machines, where the path would not exist).
    case ets:whereis(?WORKSPACE_META_TABLE) of
        undefined -> ok;
        _ -> ets:insert(?WORKSPACE_META_TABLE, {?GIT_PREFIX_KEY, ProjectPath, Prefix})
    end,
    {noreply, State};
handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(persist_to_disk, State) ->
    persist_metadata_to_disk(State),
    {noreply, State#state{persist_timer = undefined}};
handle_info(
    {beamtalk_announcement, _SubRef, 'ActorSpawned', _Handler, #{pid := Pid}}, State
) when is_pid(Pid) ->
    %% A spawn counts as workspace activity. The live actor set is not tracked
    %% here: it comes from the actor scan (`beamtalk_workspace_actors:list/0`).
    handle_cast(update_activity, State);
handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, State) ->
    %% Cancel any pending persist timer before shutdown
    case State#state.persist_timer of
        undefined -> ok;
        Ref -> erlang:cancel_timer(Ref)
    end,
    %% Persist final state before shutting down
    persist_metadata_to_disk(State),
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%% Internal functions

%% A live edit of a protocol is another module of the same file. Two packages' live edits
%% can have the same module name, so the package counts too.
-spec is_from_file(protocol_file(), protocol_source()) -> boolean().
is_from_file(#{package := Package, module := Module} = File, #{package := Package} = Stored) ->
    maps:get(module, Stored) =:= Module orelse
        (is_map_key(path, File) andalso maps:find(path, File) =:= maps:find(path, Stored));
is_from_file(_File, _Stored) ->
    false.

-doc "`Sources` without those of the protocols that `Module` defines.".
without_module(Module, Sources) ->
    maps:filter(fun(_Key, #{module := Defining}) -> Defining =/= Module end, Sources).

-doc """
Schedule a debounced persist to disk.
Cancels any pending timer and resets the debounce window.
No-op in run mode (metadata_path = undefined).
""".
schedule_persist(#state{metadata_path = undefined} = State) ->
    State;
schedule_persist(#state{persist_timer = OldTimer} = State) ->
    case OldTimer of
        undefined -> ok;
        Ref -> erlang:cancel_timer(Ref)
    end,
    NewRef = erlang:send_after(?PERSIST_DELAY_MS, self(), persist_to_disk),
    State#state{persist_timer = NewRef}.

-doc """
Load metadata from disk if available.
Skipped in run mode (metadata_path = undefined).
""".
load_metadata_from_disk(#state{metadata_path = undefined} = State) ->
    State;
load_metadata_from_disk(State) ->
    Path = State#state.metadata_path,
    %% the mtime of metadata.json itself stands in for "the persisted
    %% snapshot" moment — the last time class_sources/loaded_modules were
    %% written to disk. A .bt source file whose own mtime is newer than this
    %% was edited after that snapshot (e.g. externally, while the workspace
    %% was down) and is therefore stale relative to it. Read just before
    %% `file:read_file/1` below, so the only way this is `0` (file missing)
    %% is a race where the file is deleted between the two calls — in which
    %% case `file:read_file/1` itself hits `enoent` and this value goes
    %% unused. `0` sorts below every real `calendar:datetime()` regardless,
    %% so the newer-than check would degrade to "keep" even then.
    SnapshotMtime = filelib:last_modified(Path),
    case file:read_file(Path) of
        {ok, Binary} ->
            try json:decode(Binary) of
                Map ->
                    %% Restore loaded_modules with source paths (atoms persist across restarts).
                    %% Handles both old format ([binary()]) and new format ([#{name,source}]).
                    %% an entry survives only if its module is
                    %% *currently* loaded in the code server — an atom that
                    %% merely still exists proves nothing (the module behind
                    %% it may never load again this session, e.g. after a
                    %% true VM restart rather than an in-process gen_server
                    %% restart). Dropping it here is safe: load-project's
                    %% separate file_mtimes reset (below) already forces a
                    %% fresh mtime check for every file on the next load, so
                    %% an under-restored entry just means "treat as unloaded",
                    %% never "serve stale content".
                    ModulesRaw = maps:get(<<"loaded_modules">>, Map, []),
                    Modules =
                        case ModulesRaw of
                            ModList when is_list(ModList) -> ModList;
                            _ -> []
                        end,
                    ModuleAtoms = lists:filtermap(
                        fun
                            (Bin) when is_binary(Bin) ->
                                %% Old format: just the module name
                                case safe_existing_atom(Bin) of
                                    undefined -> false;
                                    Atom -> keep_if_module_loaded(Atom, undefined)
                                end;
                            (#{<<"name">> := NameBin} = Entry) ->
                                %% New format: #{name, source}
                                case safe_existing_atom(NameBin) of
                                    undefined ->
                                        false;
                                    Atom ->
                                        RawSource = maps:get(<<"source">>, Entry, null),
                                        Source =
                                            case RawSource of
                                                null -> undefined;
                                                _ -> normalize_source_path(RawSource)
                                            end,
                                        keep_if_module_loaded(Atom, Source)
                                end;
                            (_) ->
                                false
                        end,
                        Modules
                    ),
                    ValidatedModules = maps:from_list(ModuleAtoms),

                    %% Restore timestamps if present
                    CreatedAt =
                        case maps:get(<<"created_at">>, Map, State#state.created_at) of
                            CreatedAtValue when is_integer(CreatedAtValue) -> CreatedAtValue;
                            _ -> State#state.created_at
                        end,
                    LastActive =
                        case maps:get(<<"last_active">>, Map, State#state.last_activity) of
                            LastActiveValue when is_integer(LastActiveValue) -> LastActiveValue;
                            _ -> State#state.last_activity
                        end,
                    %% BT-3664: `project_path' is deliberately NOT restored from
                    %% disk. It is a runtime fact supplied by the launcher
                    %% (ADR 0129: no image mechanics), and a named workspace's id
                    %% is reused across runs, so a stale metadata.json from an
                    %% unrelated run must never override it (it made `sync`
                    %% name project modules `bt@lib_thing` instead of
                    %% `bt@<pkg>@lib_thing`). The launcher's value stays in
                    %% State#state.project_path.

                    %% Restore class sources map (binary class name → source string).
                    %% an entry survives only if (a) the class it
                    %% names currently resolves to a *loaded* module — no live
                    %% class means no `>>`-patch target and no guarantee the
                    %% text describes what this VM actually compiled — and
                    %% (b) that module's on-disk source file (if known) is not
                    %% newer than SnapshotMtime, i.e. it wasn't edited after
                    %% the source text was last persisted. Either failure
                    %% mirrors the file_mtimes reset just below: drop rather
                    %% than risk serving stale text to method patching or
                    %% re-check compiles.
                    ClassSourcesRaw = maps:get(<<"class_sources">>, Map, #{}),
                    ClassSources =
                        case is_map(ClassSourcesRaw) of
                            true ->
                                maps:fold(
                                    fun
                                        (K, V, Acc) when is_binary(K), is_binary(V) ->
                                            keep_if_class_source_fresh(
                                                K,
                                                beamtalk_repl_loader_support:source_text(V),
                                                ValidatedModules,
                                                SnapshotMtime,
                                                Acc
                                            );
                                        (_, _, Acc) ->
                                            Acc
                                    end,
                                    #{},
                                    ClassSourcesRaw
                                );
                            false ->
                                #{}
                        end,

                    %% ADR 0082 Phase 4: restore workspace-scoped
                    %% settings (autoflush etc.). `restore_settings/1` drops
                    %% setting keys whose name does not resolve to an
                    %% existing atom in this build, so unknown keys from a
                    %% newer build are silently discarded on
                    %% downgrade-then-upgrade. Known atom-keyed settings
                    %% round-trip cleanly.
                    Settings = restore_settings(maps:get(<<"settings">>, Map, #{})),

                    State#state{
                        created_at = CreatedAt,
                        last_activity = LastActive,
                        loaded_modules = ValidatedModules,
                        class_sources = ClassSources,
                        %% File mtimes always start fresh — files may
                        %% have changed between sessions, so first load-project
                        %% after restart always does a full load.
                        file_mtimes = #{},
                        settings = Settings
                    }
            catch
                Class:Reason ->
                    %% BT-5017: not silent. Falling back to defaults drops
                    %% created_at, loaded modules, class sources and settings
                    %% (e.g. autoflush), so say which file and why.
                    ?LOG_WARNING(
                        "Could not parse workspace metadata.json at ~ts (~p:~p); "
                        "starting from defaults",
                        [Path, Class, Reason],
                        #{domain => [beamtalk, runtime]}
                    ),
                    State
            end;
        {error, enoent} ->
            % No metadata file yet
            State;
        {error, ReadReason} ->
            ?LOG_WARNING(
                "Could not read workspace metadata.json at ~ts (~p); starting from defaults",
                [Path, ReadReason],
                #{domain => [beamtalk, runtime]}
            ),
            State
    end.

-doc """
Persist metadata to disk in JSON format.
Skipped in run mode (metadata_path = undefined — no workspace registration).
""".
persist_metadata_to_disk(#state{metadata_path = undefined}) ->
    ok;
persist_metadata_to_disk(State) ->
    Path = State#state.metadata_path,
    %% Ensure directory exists
    Dir = filename:dirname(Path),
    _ = beamtalk_workspace_file:ensure_private_dir(Dir),

    %% Build JSON metadata (PIDs as strings, atoms as strings)
    Owned = #{
        <<"workspace_id">> => State#state.workspace_id,
        <<"created_at">> => State#state.created_at,
        <<"last_active">> => State#state.last_activity,
        <<"node_name">> => atom_to_binary(State#state.node_name, utf8),
        <<"repl_port">> =>
            case State#state.repl_port of
                undefined -> null;
                Port -> Port
            end,
        <<"loaded_modules">> => [
            #{
                <<"name">> => atom_to_binary(M, utf8),
                <<"source">> =>
                    case S of
                        undefined ->
                            null;
                        _ ->
                            case unicode:characters_to_binary(S) of
                                Bin when is_binary(Bin) -> Bin;
                                _ -> null
                            end
                    end
            }
         || M := S <- State#state.loaded_modules
        ],
        <<"class_sources">> => maps:fold(
            fun(ClassName, Source, Acc) ->
                SourceBin =
                    case unicode:characters_to_binary(Source) of
                        Bin when is_binary(Bin) -> Bin;
                        _ -> null
                    end,
                case SourceBin of
                    null -> Acc;
                    _ -> Acc#{ClassName => SourceBin}
                end
            end,
            #{},
            State#state.class_sources
        ),
        %% ADR 0082 Phase 4: persist workspace-scoped settings so
        %% e.g. `autoflush` survives workspace restart.
        <<"settings">> => persist_settings(State#state.settings)
    },
    %% BT-5014: the Rust CLI writes this file too (`project_fingerprint`, and
    %% keys future writers add). Read-merge-write so every key this writer
    %% does not own survives; `project_path` is only written when known, so an
    %% unknown path never erases the one the CLI recorded.
    Owned1 =
        case State#state.project_path of
            undefined -> Owned;
            PP -> Owned#{<<"project_path">> => PP}
        end,
    Metadata = maps:merge(read_existing_metadata(Path), Owned1),

    %% Write to disk
    Json = beamtalk_json:prettify_term(Metadata),
    %% BT-5017: stage + fsync + rename (`beamtalk_workspace_file:atomic_write/3`),
    %% so the broker, CLI and a restarting node always read a whole file. An
    %% in-place `file:write_file/2` left a window where a crash or a concurrent
    %% reader saw a truncated file, which `load_metadata_from_disk/1` then
    %% treated as "use defaults".
    case beamtalk_workspace_file:atomic_write(Path, Json, undefined, #{private => true}) of
        ok ->
            ok;
        {error, {_Step, Reason}} ->
            ?LOG_WARNING(
                "Failed to persist workspace metadata to ~ts: ~p",
                [Path, Reason],
                #{domain => [beamtalk, runtime]}
            ),
            {error, Reason}
    end.

-doc """
Read the JSON object currently in `metadata.json` so `persist_metadata_to_disk/1`
can preserve keys it does not own. Anything unreadable or non-object yields `#{}`.
""".
-spec read_existing_metadata(string()) -> map().
read_existing_metadata(Path) ->
    case file:read_file(Path) of
        {ok, Bin} ->
            try json:decode(Bin) of
                Map when is_map(Map) -> Map;
                _ -> #{}
            catch
                _:_ -> #{}
            end;
        {error, _} ->
            #{}
    end.

-doc """
Normalise a source path value to a string (list).
Accepts binary, list, or undefined. Returns undefined on any conversion failure.
""".
-spec normalize_source_path(term()) -> string() | undefined.
normalize_source_path(undefined) ->
    undefined;
normalize_source_path(B) when is_binary(B) ->
    case beamtalk_primitive:is_utf8(B) of
        true -> beamtalk_native_text:to_native(B);
        false -> undefined
    end;
normalize_source_path(S) when is_list(S) ->
    S;
normalize_source_path(_) ->
    undefined.

safe_existing_atom(Binary) ->
    case beamtalk_text:to_existing_atom(Binary) of
        {ok, Atom} -> Atom;
        error -> undefined
    end.

-doc """
Keep a restored `loaded_modules` entry only if `Atom`'s module is
currently loaded in the code server. Returns the `lists:filtermap/2` shape
directly so restore call sites stay a one-liner.
""".
-spec keep_if_module_loaded(atom(), string() | undefined) ->
    {true, {atom(), string() | undefined}} | false.
keep_if_module_loaded(Atom, Source) ->
    case code:is_loaded(Atom) of
        false -> false;
        {file, _} -> {true, {Atom, Source}}
    end.

-doc """
Fold step for restoring a single `class_sources` entry. Adds
`ClassNameBin => Source` to `Acc` only if the class is currently backed by a
loaded module (per `ValidatedModules`, itself already filtered to
`code:is_loaded`) and — when that module has a known on-disk source path —
that file's mtime is not newer than `SnapshotMtime` (the metadata.json
snapshot the text was captured into). A class name that never became an atom
in this VM, or whose module resolves to neither naming convention
`class_module_loaded/2` checks, fails the loaded-module check and is
conservatively dropped rather than risk serving stale text.
""".
-spec keep_if_class_source_fresh(
    binary(),
    string(),
    #{atom() => string() | undefined},
    calendar:datetime() | 0,
    #{binary() => string()}
) -> #{binary() => string()}.
keep_if_class_source_fresh(ClassNameBin, Source, ValidatedModules, SnapshotMtime, Acc) ->
    case class_module_loaded(ClassNameBin, ValidatedModules) of
        {true, SourcePath} ->
            case source_file_newer_than(SourcePath, SnapshotMtime) of
                true -> Acc;
                false -> Acc#{ClassNameBin => Source}
            end;
        false ->
            Acc
    end.

-doc """
Whether `ClassNameBin` currently resolves to a module present in
`ValidatedModules` — i.e. a module `code:is_loaded/1` confirmed loaded during
this same restore pass. The class's module is read from the live class
metadata (`beamtalk_class_metadata:lookup_module/1`, a pure ETS read): the
module the class was actually compiled under, whatever path-based name
(`bt@{pkg}@{path}`, `bt@{pkg}@test@{path}`, `bt@{stem}`) the loader's naming
rule gave it (BT-4868). This function derives no module name from a path or a
package, so it cannot drift from that rule. A class with no metadata row falls
back to the static class-name convention `bt@{snake_case}` (ADR 0016,
`beamtalk_module_name:to_module_atom/1`). A packaged class whose module is
loaded but that has no metadata row (rows survive a workspace restart within
the same VM, so this is rare) is therefore dropped, not guessed.

Returns `{true, SourcePath}` (SourcePath possibly `undefined`, e.g. a
REPL-typed class with no backing file) on success.
""".
-spec class_module_loaded(binary(), #{atom() => string() | undefined}) ->
    {true, string() | undefined} | false.
class_module_loaded(ClassNameBin, ValidatedModules) ->
    case safe_existing_atom(ClassNameBin) of
        undefined ->
            false;
        ClassAtom ->
            Candidates =
                case beamtalk_class_metadata:lookup_module(ClassAtom) of
                    %% The name's own module may be another class's (a renamed one).
                    {ok, LiveModule} -> [LiveModule];
                    not_found -> [beamtalk_module_name:to_module_atom(ClassAtom)]
                end,
            first_validated_module(Candidates, ValidatedModules)
    end.

-spec first_validated_module([atom()], #{atom() => string() | undefined}) ->
    {true, string() | undefined} | false.
first_validated_module([], _ValidatedModules) ->
    false;
first_validated_module([Module | Rest], ValidatedModules) ->
    case maps:find(Module, ValidatedModules) of
        {ok, SourcePath} -> {true, SourcePath};
        error -> first_validated_module(Rest, ValidatedModules)
    end.

-doc """
Whether `SourcePath`'s current on-disk mtime is strictly newer than
`SnapshotMtime`. No signal (`SourcePath` undefined, or the file no longer
exists on disk) is treated as "not stale" — there is nothing to compare
against, so `class_module_loaded/2` is the only gate in that case.
""".
-spec source_file_newer_than(string() | undefined, calendar:datetime() | 0) -> boolean().
source_file_newer_than(undefined, _SnapshotMtime) ->
    false;
source_file_newer_than(SourcePath, SnapshotMtime) when is_list(SourcePath) ->
    case filelib:last_modified(SourcePath) of
        0 -> false;
        Mtime -> Mtime > SnapshotMtime
    end.

-doc """
Read the workspace `mode` (ADR 0125 §1.4) from the start_link/1 map,
defaulting to `workspace`. The removed `repl => boolean()` key fails loudly
rather than being silently ignored — a stale `repl => false` caller would
otherwise get workspace mode and write metadata to disk.
""".
-spec init_mode(map()) -> beamtalk_capability:mode().
init_mode(#{repl := _}) ->
    erlang:error({bad_config, {removed_key, repl, use_mode}});
init_mode(InitialMetadata) ->
    case maps:get(mode, InitialMetadata, workspace) of
        Mode when Mode =:= run; Mode =:= workspace; Mode =:= release -> Mode;
        Other -> erlang:error({bad_config, {invalid_mode, Other}})
    end.

%% ADR 0082 Phase 4: persist/restore opaque workspace settings via
%% the JSON metadata blob. Keys are stored as atom strings (so they round-trip
%% to/from the existing atom-keyed map without intern leaks — we restore only
%% atoms that already exist in this beam).
-spec persist_settings(#{atom() => term()}) -> #{binary() => term()}.
persist_settings(Settings) ->
    maps:fold(
        fun(K, V, Acc) ->
            case persistable_setting_value(V) of
                {ok, Encoded} -> Acc#{atom_to_binary(K, utf8) => Encoded};
                skip -> Acc
            end
        end,
        #{},
        Settings
    ).

%% Whitelist of JSON-safe primitive types we are willing to round-trip:
%% booleans (autoflush — the only setting today), plus integers and binaries
%% to leave headroom for future settings without forcing another whitelist
%% edit. Other types (lists/maps/atoms/floats) are silently dropped from
%% persistence rather than risk a JSON-encode crash bringing down the
%% gen_server.
-spec persistable_setting_value(term()) -> {ok, term()} | skip.
persistable_setting_value(V) when is_boolean(V) -> {ok, V};
persistable_setting_value(V) when is_integer(V) -> {ok, V};
persistable_setting_value(V) when is_binary(V) -> {ok, V};
persistable_setting_value(_) -> skip.

-spec restore_settings(term()) -> #{atom() => term()}.
restore_settings(Map) when is_map(Map) ->
    maps:fold(
        fun
            (K, V, Acc) when is_binary(K) ->
                case safe_existing_atom(K) of
                    undefined -> Acc;
                    Atom -> Acc#{Atom => V}
                end;
            (_, _, Acc) ->
                Acc
        end,
        #{},
        Map
    );
restore_settings(_) ->
    #{}.
