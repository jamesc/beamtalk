%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_node).

%%% **DDD Context:** Runtime Context

-moduledoc """
`Node` class implementation — the `native:` backing module for
`stdlib/src/node.bt` (ADR 0126 §2, Phase 1).

A `Node` is a **value, not a proxy**: a tagged map wrapping the node atom,

```
#{'\$beamtalk_class' => 'Node', name => 'worker@localhost'}
```

`name` must stay the map's only payload key — two `Node`s are equal iff their
names are equal, and the inherited `Value` `=`/`hash` (raw term comparison)
give exactly that. Creating one never touches the network; every effectful
operation (`connect`, `disconnect`, `ping`) routes to `net_kernel`/`erlang`
from the calling process, so there is no per-node process to crash or leak.
Membership changes are observed through `beamtalk_node_monitor`'s
`NodeUp`/`NodeDown` announcements, not through a method here (ADR 0126 §8).

## Connect policy (ADR 0126 §9 item 2)

`connect` (and `ping`, which auto-connects) to a host that is not this host
succeeds only when this node runs TLS distribution with peer verification
(`-proto_dist inet_tls` or `inet6_tls`, with options that pass
`beamtalk_dist_tls`'s check: `{verify, verify_peer}` and a CA on both sides,
`{fail_if_no_peer_cert, true}` on the server side, host-name checking left
on and TLS 1.2 or later; ADR 0126 amendment D2, BT-5730,
`beamtalk_dist_tls:enabled/0`); otherwise it answers
`#beamtalk_error{kind = insecure_distribution}`. "This host" means the host
part names `localhost` or this machine's own hostname, or every address it
resolves to is a loopback address or one of this machine's interface
addresses — i.e. the connection cannot leave the box. The guard is advisory
for the language surface, not an enforcement boundary (§9 item 4): raw
`net_kernel` via FFI, and Erlang's auto-connect on a send to a remote pid,
bypass it. `connect_policy/2` is exported so the later remote spawn/lookup
selectors (ADR 0126 Phase 2) apply the same rule rather than re-deriving it.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% Class methods (`self delegate` calls the first keyword, colon stripped)
-export([current/0, named/1, connected/0]).

%% Instance methods
-export([
    connect/1,
    disconnect/1,
    isConnected/1,
    isCurrent/1,
    ping/1,
    printString/1,
    shapeManifest/1,
    actors/1,
    actorAt/2,
    supervisors/1,
    shapeSkew/1
]).

%% Executed on the *target* node by the erpc-backed introspection queries
%% (`actors/1`, `actorAt/2`, `supervisors/1`). Exported so `erpc:call/5` can
%% reach them; not part of the Beamtalk surface.
-export([local_actors/0, local_actor_at/1, local_supervisors/0]).

%% Runtime helpers (Pid>>node, beamtalk_node_monitor, §9 policy)
-export([
    from_atom/1,
    ofPid/1,
    name/1,
    connect_policy/2,
    tls_distribution/0,
    remote_shape_manifest/1
]).

%% Exported for EUnit only (BT-5173); not part of the runtime surface.
-export([bounded_sync/2]).

-type t() :: #{?BT_CLASS_TAG_KEY := 'Node', name := node()}.
-export_type([t/0]).

%% Upper bound on the `global:sync/0` every successful `connect` waits for (BT-5173, BT-5179).
-define(GLOBAL_SYNC_TIMEOUT_MS, 5000).

%% Default upper bound on each address family's host lookup `connect_policy/2`
%% makes (BT-5192); `node_resolve_timeout_ms` (application env) overrides it.
-define(HOST_RESOLVE_TIMEOUT_MS, 2000).
-define(INVALID_NAME_HINT, <<"expected name@host">>).
-define(INSECURE_HINT,
    <<"configure TLS distribution with peer verification (ADR 0126 §9) or use a tunnel"/utf8>>
).

%%% ============================================================================
%%% Class Methods
%%% ============================================================================

-doc "The node this code is running on (`nonode@nohost` when not distributed).".
-spec current() -> t().
current() ->
    from_atom(node()).

-doc """
A `Node` value for `Name`. Pure: validates the `name@host` shape only (a
non-empty alphanumeric/`_`/`-` name part, exactly one `@`, and a non-empty
host part with no whitespace) and never touches the network. A malformed
name answers `Result error:` with `kind = invalid_node_name`.
""".
-spec named(atom()) -> beamtalk_result:t().
named(Name) when is_atom(Name), Name =/= nil, not is_boolean(Name) ->
    case valid_node_name(Name) of
        true ->
            beamtalk_result:from_tagged_tuple({ok, from_atom(Name)});
        false ->
            Error0 = beamtalk_error:new(invalid_node_name, 'Node', 'named:', ?INVALID_NAME_HINT),
            Error1 = beamtalk_error:with_message(
                Error0,
                iolist_to_binary([<<"Invalid node name: ">>, atom_to_binary(Name, utf8)])
            ),
            Error2 = beamtalk_error:with_details(Error1, #{name => Name}),
            beamtalk_result:from_tagged_tuple({error, Error2})
    end;
named(_) ->
    beamtalk_error:raise_type_error('Node', 'named:', <<"Argument must be a Symbol">>).

-doc """
Visible nodes this node is connected to. Hidden nodes (tooling, ADR 0126 §9
item 5) are excluded — `erlang:nodes/0` already omits them.
""".
-spec connected() -> [t()].
connected() ->
    [from_atom(N) || N <- lists:sort(nodes())].

%%% ============================================================================
%%% Instance Methods
%%% ============================================================================

-doc """
Establish a connection to this node, applying the §9 host policy first
(see the moduledoc). Answers `Result ok: self` on success. A refused
connection answers `Result error:` with `kind = insecure_distribution`; an
unreachable node (or a local node that is not itself distributed) answers
`kind = node_down`. Connecting to the current node is a no-op success.
Every successful `connect` answers only after OTP `global` has synced names
with the peer (so a `scope: #global` name registered on it is visible at
once, BT-5156), including when the node was already connected by `ping`,
Erlang's auto-connect or raw `net_kernel` (BT-5179). The wait is bounded at
5 seconds: on timeout a warning is logged and `connect` still answers ok
(BT-5173). `ping` never syncs: it is a liveness probe. Callers that call
`connect` in a tight loop can check `isConnected` first to skip the sync.
""".
-spec connect(t()) -> beamtalk_result:t().
connect(#{?BT_CLASS_TAG_KEY := 'Node', name := Name} = Self) ->
    Result =
        case Name =:= node() of
            true ->
                {ok, Self};
            false ->
                case connect_policy(Name, tls_distribution()) of
                    ok -> do_connect(Self, Name);
                    {error, _} = Refused -> Refused
                end
        end,
    beamtalk_result:from_tagged_tuple(Result).

-doc """
Close the connection to this node (`erlang:disconnect_node/1`). Answers
`true` if a connection was closed, `false` otherwise (including when this
node is not distributed, or for the current node).
""".
-spec disconnect(t()) -> boolean().
disconnect(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    case Name =:= node() of
        true -> false;
        false -> erlang:disconnect_node(Name) =:= true
    end.

-doc """
Whether this node currently has a connection to `self` (visible or hidden).
The current node is trivially connected to itself.
""".
-spec isConnected(t()) -> boolean().
isConnected(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    Name =:= node() orelse lists:member(Name, nodes(connected)).

-doc "Whether `self` is the node this code is running on.".
-spec isCurrent(t()) -> boolean().
isCurrent(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    Name =:= node().

-doc """
`net_adm:ping/1` — `true` iff the node answered (and is now connected). The
current node always answers. Because a ping auto-connects, it applies the
same §9 host policy as `connect`: an off-host node without TLS distribution
answers `false` without touching the network. It does not wait for
`global` to sync names (unlike `connect`, BT-5173).
""".
-spec ping(t()) -> boolean().
ping(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    case Name =:= node() of
        true ->
            true;
        false ->
            case connect_policy(Name, tls_distribution()) of
                ok -> net_adm:ping(Name) =:= pong;
                {error, _} -> false
            end
    end.

-doc "Human-readable representation: `Node(name@host)` (ADR 0126 §2).".
-spec printString(t()) -> beamtalk_string:t().
printString(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    %% BT-4173: printString answers a String.
    beamtalk_primitive:string_from_binary(
        iolist_to_binary([<<"Node(">>, atom_to_binary(Name, utf8), <<")">>])
    ).

-doc """
`self`'s shape manifest (ADR 0126 §5.3/Phase 4): `className -> #{version,
fields, migrations}` for every registered project/dependency class on that
node, fetched via `erpc:call/5` to `beamtalk_release:shape_manifest/0` — the
exact BT-3575 projection `Beamtalk shapeManifest` exposes locally, never
re-derived (AGENTS.md's no-duplicate-implementations rule). The current
node is special-cased to a direct local call — same as `connect/1` — both
because it is always allowed (no host policy or network round trip makes
sense against `self`) and because `erpc:call/5` against `node()` on a
*non*-distributed VM (`nonode@nohost`) is not guaranteed to behave like an
ordinary local call. Otherwise applies the same §9 host policy as
`connect/1`: an off-host node without TLS distribution answers
`insecure_distribution` without an erpc attempt.

Answers `Result error:` with `kind = node_down` if the node cannot be
reached, or `kind = timeout` if it does not answer within the bounded
`?BT_REMOTE_CALL_TIMEOUT`.
""".
-spec shapeManifest(t()) -> beamtalk_result:t().
shapeManifest(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    Result =
        case Name =:= node() of
            true ->
                {ok, beamtalk_release:shape_manifest()};
            false ->
                case connect_policy(Name, tls_distribution()) of
                    {error, #beamtalk_error{} = Refused} ->
                        {error, Refused#beamtalk_error{class = 'Node', selector = shapeManifest}};
                    ok ->
                        remote_shape_manifest(Name)
                end
        end,
    beamtalk_result:from_tagged_tuple(Result).

-doc """
Every live actor on this node (`Node current actors`) or on a peer via `erpc`
(ADR 0126 §5.1: the returned object references cross the wire as pids), as
`Result ok: List(Actor)`. Reads the process scan (`beamtalk_actor_scan`, ADR 0150).
Distinct from `Actor allRegisteredOn:`, which lists only *name-registered*
actors. Failures answer `Result error:` (`node_down`, `timeout`,
`insecure_distribution`, `remote_code_mismatch`), never a raise.
""".
-spec actors(t()) -> beamtalk_result:t().
actors(Self) ->
    introspect(Self, actors, local_actors, []).

-doc "`Node>>actorAt:` — the live actor with pid string `PidString`, or `Result ok: nil`.".
-spec actorAt(t(), term()) -> beamtalk_result:t().
actorAt(Self, PidString) ->
    introspect(Self, 'actorAt:', local_actor_at, [PidString]).

-doc """
Supervisors visible on the node: the registered root application supervisor (if
any) plus those attached to a running workspace via `Workspace startSupervisor:`.
""".
-spec supervisors(t()) -> beamtalk_result:t().
supervisors(Self) ->
    introspect(Self, supervisors, local_supervisors, []).

-doc """
The number of classes currently shape-skewed between this VM and `Self`
(ADR 0126 §8), from `beamtalk_node_monitor`'s tally. `Result ok: 0` for the
current node; `Result error:` with `kind = node_down` for a peer this VM is not
connected to.
""".
-spec shapeSkew(t()) -> beamtalk_result:t().
shapeSkew(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    Result =
        case Name =:= node() of
            true ->
                {ok, 0};
            false ->
                case lists:member(Name, nodes()) of
                    true -> {ok, beamtalk_node_monitor:skew_count(Name)};
                    false -> {error, introspection_error(node_down, shapeSkew, Name, <<>>)}
                end
        end,
    beamtalk_result:from_tagged_tuple(Result).

%%% ============================================================================
%%% Introspection targets (run on the queried node)
%%% ============================================================================

-doc """
Target of `actors/1`: every live actor on *this* node, by the process scan
(`beamtalk_actor_scan`, ADR 0150), each pid once. Includes `native:` actors and
the runtime's own (`TranscriptStream`): the same set the workspace `actors` op
lists (BT-4960). A pid whose backing module is shared by several classes is
shown under the alphabetically first.
""".
-spec local_actors() -> [tuple()].
local_actors() ->
    lists:filtermap(
        fun({Pid, Class, _}) -> actor_object(Pid, Class) end,
        beamtalk_actor_scan:scan_actors_by_pid()
    ).

-doc "Target of `actorAt/2`: `info/1` on the one pid, no scan; `nil` for a non-actor, dead or unparsable pid.".
-spec local_actor_at(term()) -> tuple() | nil.
local_actor_at({beamtalk_string, PidStr}) when is_binary(PidStr) ->
    local_actor_at(PidStr);
local_actor_at(PidStr) when is_binary(PidStr) ->
    local_actor_at(binary_to_list(PidStr));
local_actor_at(PidStr) when is_list(PidStr) ->
    try list_to_pid(PidStr) of
        Pid when node(Pid) =:= node() ->
            case beamtalk_actor_scan:one_per_pid(beamtalk_actor_scan:info(Pid)) of
                [{Pid, Class, _StartedAt}] ->
                    case actor_object(Pid, Class) of
                        {true, Obj} -> Obj;
                        false -> nil
                    end;
                [] ->
                    nil
            end;
        _RemotePid ->
            nil
    catch
        error:badarg -> nil
    end;
local_actor_at(_) ->
    nil.

%% The `#beamtalk_object{}` for a scanned actor; `false` when its class has no
%% loaded module or it died since the scan.
-spec actor_object(pid(), atom()) -> {true, tuple()} | false.
actor_object(Pid, Class) ->
    Module = beamtalk_class_registry:backing_module(Class),
    case Module =/= undefined andalso is_process_alive(Pid) of
        true -> {true, {beamtalk_object, Class, Module, Pid}};
        false -> false
    end.

-doc """
Target of `supervisors/1`: root application supervisor, workspace-attached
ones, and running top-level spawn-family instances (ADR 0135 §1), each once.
""".
-spec local_supervisors() -> [tuple()].
local_supervisors() ->
    Root =
        case beamtalk_supervisor:get_root() of
            nil -> [];
            RootSup -> [RootSup]
        end,
    Attached =
        case erlang:whereis(beamtalk_workspace_sup) of
            undefined ->
                [];
            _ ->
                lists:filtermap(
                    fun
                        ({{user_supervisor, ClassName}, Pid, supervisor, [Module]}) when
                            is_pid(Pid)
                        ->
                            {true, {beamtalk_supervisor, ClassName, Module, Pid}};
                        (_) ->
                            false
                    end,
                    supervisor:which_children(beamtalk_workspace_sup)
                )
        end,
    Known = Root ++ Attached,
    KnownPids = [element(4, S) || S <- Known],
    Known ++
        [S || S <- beamtalk_supervisor:instances(), not lists:member(element(4, S), KnownPids)].

%%% ============================================================================
%%% Runtime helpers
%%% ============================================================================

-doc """
Run `?MODULE:Fun(Args)` on `Self`'s node and answer a `Result`. The current node
is a direct local call (as in `shapeManifest/1`); a peer is reached via
`erpc:call/5` after the §9 host policy. `erpc` failures map to `node_down`,
`timeout`, or — when the peer lacks the target function (mismatched runtime
versions) — `remote_code_mismatch` (ADR 0126 §7); nothing is raised.
""".
-spec introspect(t(), atom(), atom(), list()) -> beamtalk_result:t().
introspect(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}, Selector, Fun, Args) ->
    Result =
        case Name =:= node() of
            true ->
                {ok, erlang:apply(?MODULE, Fun, Args)};
            false ->
                case connect_policy(Name, tls_distribution()) of
                    {error, #beamtalk_error{} = Refused} ->
                        {error, Refused#beamtalk_error{class = 'Node', selector = Selector}};
                    ok ->
                        remote_introspect(Name, Selector, Fun, Args)
                end
        end,
    beamtalk_result:from_tagged_tuple(Result).

-spec remote_introspect(node(), atom(), atom(), list()) ->
    {ok, term()} | {error, #beamtalk_error{}}.
remote_introspect(Name, Selector, Fun, Args) ->
    case beamtalk_call_failure:erpc(Name, ?MODULE, Fun, Args, ?BT_REMOTE_CALL_TIMEOUT) of
        {ok, _} = Ok ->
            Ok;
        {error, {node_down, _}} ->
            {error, introspection_error(node_down, Selector, Name, <<>>)};
        {error, timeout} ->
            {error, introspection_error(timeout, Selector, Name, <<>>)};
        {error, {other, undef}} ->
            {error,
                introspection_error(
                    remote_code_mismatch,
                    Selector,
                    Name,
                    <<"the peer runs a different beamtalk_runtime version">>
                )};
        {error, {other, Reason}} ->
            {error, introspection_error(runtime_error, Selector, Name, format_reason(Reason))}
    end.

-spec format_reason(term()) -> binary().
format_reason(Reason) ->
    beamtalk_error:format_text("remote query failed: ~tp", [Reason]).

-spec introspection_error(atom(), atom(), node(), binary()) -> #beamtalk_error{}.
introspection_error(Kind, Selector, Name, Hint) ->
    Error0 = beamtalk_error:new(Kind, 'Node', Selector),
    Error1 =
        case Hint of
            <<>> -> Error0;
            _ -> beamtalk_error:with_hint(Error0, Hint)
        end,
    beamtalk_error:with_details(Error1, #{node => Name}).

-doc "Build a `Node` value for a node atom (no validation — the atom came from the VM).".
-spec from_atom(node()) -> t().
from_atom(Name) when is_atom(Name) ->
    #{?BT_CLASS_TAG_KEY => 'Node', name => Name}.

-doc "The `Node` a pid lives on (`erlang:node/1`) — backs `Pid>>node`.".
-spec ofPid(pid()) -> t().
ofPid(Pid) when is_pid(Pid) ->
    from_atom(node(Pid)).

-doc "The node atom a `Node` value wraps.".
-spec name(t()) -> node().
name(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) ->
    Name.

-doc """
Low-level `erpc:call/5` fetch of `Name`'s `beamtalk_release:shape_manifest/0`
(ADR 0126 §5.3/Phase 4), with `erpc`/connection failures mapped to
`#beamtalk_error{}`. No §9 host policy check here — shared by two callers
with different policy needs:

- The public `shapeManifest/1` above, which checks the policy itself first
  (a user-initiated call against a possibly not-yet-connected, arbitrary
  `Node`).
- `beamtalk_node_monitor`'s connect-/reload-time shape-skew comparison,
  which never applies the policy: it only ever erpc's a peer that
  `net_kernel:monitor_nodes/2` already reported as connected, so there is no
  new connection to gate.

Both share this one erpc-and-catch implementation rather than a second copy
(AGENTS.md's no-duplicate-implementations rule).
""".
-spec remote_shape_manifest(node()) -> {ok, map()} | {error, #beamtalk_error{}}.
remote_shape_manifest(Name) ->
    case
        beamtalk_call_failure:erpc(
            Name, beamtalk_release, shape_manifest, [], ?BT_REMOTE_CALL_TIMEOUT, fun is_map/1
        )
    of
        {ok, Manifest} when is_map(Manifest) ->
            {ok, Manifest};
        {error, {node_down, _}} ->
            {error, remote_manifest_node_down_error(Name)};
        {error, timeout} ->
            {error, remote_manifest_timeout_error(Name)};
        {error, {other, Reason} = Failure} ->
            case beamtalk_call_failure:no_room(Failure) of
                true -> {error, remote_manifest_no_room_error(Name)};
                false -> {error, remote_manifest_error(Name, Reason)}
            end
    end.

-doc """
The ADR 0126 §9 item 2 connect guard, as a pure-ish decision: `ok` if a
connection to `Node` may be attempted, or `{error, #beamtalk_error{kind =
insecure_distribution}}` if `Node`'s host is not this host and `TlsEnabled`
is false. Host resolution uses `inet:getaddrs/2`, bounded per address
family (`resolve/2`, BT-5192); an IP-literal host, and a name under the
RFC 6761 `invalid` TLD, are decided without any lookup. A host that does not
resolve at all, or not in time, cannot be proven local, so it falls under the
policy too.
""".
-spec connect_policy(node(), boolean()) -> ok | {error, #beamtalk_error{}}.
connect_policy(_Node, true) ->
    ok;
connect_policy(Node, false) ->
    Host = host_part(Node),
    case is_this_host(Host) of
        true ->
            ok;
        false ->
            Error0 = beamtalk_error:new(insecure_distribution, 'Node', connect, ?INSECURE_HINT),
            Error1 = beamtalk_error:with_message(
                Error0,
                iolist_to_binary([
                    <<"Refusing to connect to off-host node ">>,
                    atom_to_binary(Node, utf8),
                    <<" without TLS distribution">>
                ])
            ),
            {error,
                beamtalk_error:with_details(Error1, #{
                    node => Node,
                    %% BT-4229: the host part is a charlist; record it as a String.
                    host => beamtalk_primitive:string_from_binary(
                        unicode:characters_to_binary(Host)
                    )
                })}
    end.

-doc """
Whether this node runs TLS distribution with peer verification: `-proto_dist
inet_tls` (or `inet6_tls`), and TLS options that pass the check in
`beamtalk_dist_tls` (peer verification and a CA on both sides,
`{fail_if_no_peer_cert, true}` on the server side, host-name checking left on,
TLS 1.2 or later; ADR 0126 amendment D2, BT-5233, BT-5730). `-proto_dist
inet_tls` alone authenticates nothing, so it does not count. See
`beamtalk_dist_tls:enabled/0`.
""".
-spec tls_distribution() -> boolean().
tls_distribution() ->
    beamtalk_dist_tls:enabled().

%%% ============================================================================
%%% Internal
%%% ============================================================================

-spec do_connect(t(), node()) -> {ok, t()} | {error, #beamtalk_error{}}.
do_connect(Self, Name) ->
    case net_kernel:connect_node(Name) of
        true ->
            %% OTP `global` shares names with a new peer in the background;
            %% wait for that (bounded) so a `scope: #global` name is visible
            %% from the peer as soon as `connect` answers (BT-5156, BT-5173).
            %% Always run, even when already connected (BT-5179): a connection
            %% made by `ping`/auto-connect/FFI did not wait for the sync.
            %% A sync failure or timeout does not undo the connection, so
            %% still answer ok.
            bounded_sync(fun global:sync/0, ?GLOBAL_SYNC_TIMEOUT_MS),
            {ok, Self};
        false ->
            {error,
                node_down_error(
                    Name,
                    <<"The node did not answer; check that it is running and shares this cookie">>
                )};
        ignored ->
            {error,
                node_down_error(
                    Name,
                    <<"This node is not distributed; start it with a node name (--sname/--name)">>
                )}
    end.

-doc """
Run `SyncFun` in a monitored process and wait at most `TimeoutMs` for it.
On timeout the process is killed and a warning logged; on a crash a warning
is logged. Always answers `ok` — a failed sync never fails `connect`.
""".
-spec bounded_sync(fun(() -> term()), non_neg_integer()) -> ok.
bounded_sync(SyncFun, TimeoutMs) ->
    case beamtalk_bounded:run(SyncFun, TimeoutMs) of
        {ok, _} ->
            ok;
        timeout ->
            ?LOG_WARNING(
                "Node connect: global:sync() did not finish; answering ok anyway",
                #{timeout_ms => TimeoutMs, domain => [beamtalk, runtime]}
            ),
            ok;
        Failed ->
            ?LOG_WARNING(
                "Node connect: global:sync() failed",
                #{reason => Failed, domain => [beamtalk, runtime]}
            ),
            ok
    end.

-spec node_down_error(node(), binary()) -> #beamtalk_error{}.
node_down_error(Name, Hint) ->
    Error0 = beamtalk_error:new(node_down, 'Node', connect, Hint),
    Error1 = beamtalk_error:with_message(
        Error0, iolist_to_binary([<<"Could not connect to node ">>, atom_to_binary(Name, utf8)])
    ),
    beamtalk_error:with_details(Error1, #{node => Name}).

-doc "`remote_shape_manifest/1`'s `noconnection` mapping — `shapeManifest`'s own selector, distinct from `connect`'s `node_down_error/2` above.".
-spec remote_manifest_node_down_error(node()) -> #beamtalk_error{}.
remote_manifest_node_down_error(Name) ->
    beamtalk_error:node_down('Node', shapeManifest, Name).

-doc "`remote_shape_manifest/1`'s `erpc` timeout mapping.".
-spec remote_manifest_timeout_error(node()) -> #beamtalk_error{}.
remote_manifest_timeout_error(Name) ->
    Error0 = beamtalk_error:new(
        timeout,
        'Node',
        shapeManifest,
        <<"Remote shapeManifest fetch did not complete within the timeout">>
    ),
    beamtalk_error:with_details(Error0, #{node => Name}).

-spec remote_manifest_no_room_error(node()) -> #beamtalk_error{}.
remote_manifest_no_room_error(Name) ->
    Error = beamtalk_error:with_message(
        beamtalk_late_spawn:no_room_error('Node', shapeManifest),
        <<"the peer node is at its process limit">>
    ),
    beamtalk_error:with_details(Error, #{node => Name, reason => system_limit}).

-doc "`remote_shape_manifest/1`'s catch-all for any other `erpc`/remote-side failure.".
-spec remote_manifest_error(node(), term()) -> #beamtalk_error{}.
remote_manifest_error(Name, Reason) ->
    Error0 = beamtalk_error:with_hint(
        beamtalk_error:new(runtime_error, 'Node', shapeManifest),
        beamtalk_error:format_text("shapeManifest fetch failed: ~tp", [
            Reason
        ])
    ),
    beamtalk_error:with_details(Error0, #{node => Name}).

-spec valid_node_name(atom()) -> boolean().
valid_node_name(Name) ->
    case string:split(atom_to_list(Name), "@", all) of
        [Local, Host] when Local =/= [], Host =/= [] ->
            lists:all(fun is_name_char/1, Local) andalso
                not lists:any(fun is_space/1, Host);
        _ ->
            false
    end.

is_name_char(C) when C >= $a, C =< $z -> true;
is_name_char(C) when C >= $A, C =< $Z -> true;
is_name_char(C) when C >= $0, C =< $9 -> true;
is_name_char($_) -> true;
is_name_char($-) -> true;
is_name_char(_) -> false.

is_space(C) -> C =:= $\s orelse C =:= $\t orelse C =:= $\n orelse C =:= $\r.

-spec host_part(node()) -> string().
host_part(Node) ->
    case string:split(atom_to_list(Node), "@") of
        [_Local, Host] -> Host;
        _ -> ""
    end.

-spec is_this_host(string()) -> boolean().
is_this_host("") ->
    false;
is_this_host(Host) ->
    Lower = string:lowercase(Host),
    lists:member(Lower, own_host_names()) orelse resolves_locally(Host).

-spec own_host_names() -> [string()].
own_host_names() ->
    {ok, Hostname} = inet:gethostname(),
    %% `nonode@nohost`'s "nohost" is not a real host name — only count this
    %% node's own host part once distribution is actually up.
    OwnNodeHost =
        case is_alive() of
            true -> [string:lowercase(host_part(node()))];
            false -> []
        end,
    ["localhost", string:lowercase(Hostname) | OwnNodeHost].

-doc """
Whether every address `Host` resolves to is on this machine. Two host forms
are answered without touching a resolver: an IP literal is its own (single)
address, and a name under the RFC 6761 special-use `invalid` TLD never
resolves (RFC 6761 §6.4 asks resolver libraries to answer such names
negatively at once; doing it here keeps a guaranteed-negative answer from
waiting on a DNS round trip, which can stall past a caller's timeout —
BT-3829). Any other name goes through `inet:getaddrs/2`.
""".
-spec resolves_locally(string()) -> boolean().
resolves_locally(Host) ->
    Addrs = host_addrs(Host),
    Addrs =/= [] andalso lists:all(fun is_local_addr/1, Addrs).

-spec host_addrs(string()) -> [inet:ip_address()].
host_addrs(Host) ->
    case inet:parse_address(Host) of
        {ok, Addr} ->
            [Addr];
        {error, einval} ->
            case is_special_use_invalid(Host) of
                true -> [];
                false -> resolve(Host, inet) ++ resolve(Host, inet6)
            end
    end.

-doc "Whether `Host` is `invalid` or a name under it (a trailing root dot allowed).".
-spec is_special_use_invalid(string()) -> boolean().
is_special_use_invalid(Host) ->
    Labels = string:lexemes(string:lowercase(Host), "."),
    Labels =/= [] andalso lists:last(Labels) =:= "invalid".

-doc """
`Host`'s addresses in `Family`, or `[]` when it has none or the lookup fails.

Bounded per family (BT-5192): `inet:getaddrs/2` has no timeout of its own, and
an unresponsive resolver stalled `connect` (and every `connect_policy/2`
caller: `spawnOn:`, `named:on:`, `ping`) for as long as it kept retrying. Each
family's lookup gets `node_resolve_timeout_ms` (application env, default
`?HOST_RESOLVE_TIMEOUT_MS`) through `beamtalk_bounded:run/2`, whichever
resolver is configured. A family that has not answered by then contributes no
addresses, as a failed lookup always did, so a slow IPv6 lookup does not throw
away a host's IPv4 answer. A host left with no addresses cannot be proven
local, so the policy refuses it without TLS.
""".
-spec resolve(string(), inet | inet6) -> [inet:ip_address()].
resolve(Host, Family) ->
    Timeout = application:get_env(
        beamtalk_runtime, node_resolve_timeout_ms, ?HOST_RESOLVE_TIMEOUT_MS
    ),
    case beamtalk_bounded:run(fun() -> inet:getaddrs(Host, Family) end, Timeout) of
        {ok, {ok, Addrs}} ->
            Addrs;
        {ok, {error, _}} ->
            [];
        timeout ->
            ?LOG_WARNING("Node connect: host lookup did not finish in time", #{
                host => Host, family => Family, timeout_ms => Timeout, domain => [beamtalk, runtime]
            }),
            [];
        Failed ->
            ?LOG_WARNING("Node connect: host lookup failed", #{
                host => Host, family => Family, reason => Failed, domain => [beamtalk, runtime]
            }),
            []
    end.

-spec is_local_addr(inet:ip_address()) -> boolean().
is_local_addr({127, _, _, _}) -> true;
is_local_addr({0, 0, 0, 0, 0, 0, 0, 1}) -> true;
is_local_addr(Addr) -> lists:member(Addr, interface_addrs()).

-spec interface_addrs() -> [inet:ip_address()].
interface_addrs() ->
    case inet:getifaddrs() of
        {ok, Ifs} -> [A || {_Name, Opts} <- Ifs, {addr, A} <- Opts];
        {error, _} -> []
    end.
