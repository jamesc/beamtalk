%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_process).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for process navigation: `children` and `process-info` (BT-5205),
and the supervision-tree and node-list reads `process-tree`,
`process-tree-system` and `nodes` (BT-5728).

They are the one implementation of reads the LiveView Inspector used to make
by calling `beamtalk_process_navigation:child_handles/1` and
`erlang:process_info/2` on the workspace node itself, and that LiveView and MCP
used to make by evaluating a fixed Beamtalk expression.

| Op | Chokepoint |
|----|------------|
| `children` | `beamtalk_process_navigation:child_handles/2` |
| `process-info` | `erlang:process_info/2` |
| `process-tree` | `ProcessNavigation default tree asDictionariesUpTo:` |
| `process-tree-system` | `ProcessNavigation system tree asDictionariesUpTo:` |
| `nodes` | `beamtalk_node:connected/0`, `beamtalk_node:shapeSkew/1` |

Both take a pid as the node-local text (`<0.123.0>`) or, from a client
attached over Erlang distribution, as the live pid, so the client never has to
format a remote pid. Neither needs the pid to be an actor: the first lists a
supervisor's children, the second reads the same few facts for any local
process (a future, a bare pid).

## `children`

Param `supervisor`. `{children, #{<<"children">> => [Row], <<"truncated">> => boolean()}}`, in `which_children`
order, at most 500 rows (`truncated` says whether it cut; only the kept rows
are built). A row is
`label`, `className`, `kind`, `pid`, `registeredName`, `childCount`,
`isSupervisor` and `handle`. `handle` is the live
`{beamtalk_supervisor | beamtalk_object, Class, Module, Pid}` term the
Inspector follows into the child, or `null` for a foreign or restarting child
(shown, not drillable). On the wire (`beamtalk_repl_ops:encode/2`) a handle is a stable id:
`#{<<"kind">>, <<"class">>, <<"pid">>}`, with `pid` the node-local text. A
dead supervisor is `{error, #beamtalk_error{}}` (`stale_handle`).

## `process-info`

Param `pid`. `{value, Map}` with `pid`, `alive`, and for a live process
`status`, `message_queue_len`, `memory` and `reductions`. A dead process is
`alive: false` and nothing else, never an error: the term is a handle that
was live a moment ago.

With `supervision: true` a live process also has `registeredName`, `supervisor`
and `startsAgain` (`beamtalk_process_navigation:supervision/1`): what a client
says before it stops the process. That asks the supervisor, so it is not the
default.

## `process-tree` and `process-tree-system`

No params. `{value, #{<<"nodes">> => [Row], <<"truncated">> => boolean()}}`:
the snapshot as `SupervisionTree>>asDictionariesUpTo:` builds it (the
messages are sent, not re-implemented), in the wire shape
(`beamtalk_repl_wire:project/1`: binary keys, `null` for `nil`, symbols as
text): one row per node with `pid`, `registeredName`, `kind`, `class`, `childCount`,
`isSupervisor` and `parentPid` (`pid` and `parentPid` are the node-local pid text
`<0.123.0>`, as `children` and `process-info` use, not the `#Pid<0.123.0>` a
`SupervisionTree` dictionary holds; BT-6921), at most 500 rows, as `children` (`truncated`
says whether it cut; BT-5821). Only the kept rows are built, but the snapshot
the rows come from still walks every process in scope. `process-tree` is
the `default` scope (runtime plumbing filtered); `process-tree-system` is the
`system` scope, everything on the node, so its access class is `change`, not
`read` (ADR 0092). A `#beamtalk_error{}` raised by the walk is the answer; any
other raise (an unexpected crash, such as a helper bug; the walk itself
gives a partial tree, never a raise, when a supervisor exits mid-walk) is
logged and answered as a structured error, as the refactor ops do.

## `nodes`

No params. `{value, [#{<<"name">> => _, <<"skewCount">> => _}]}`: one row per
visible connected node (`Node connected`), with `Node>>shapeSkew`'s count, or
0 for a node that dropped in between.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, describe_ops/0, wire_children/1]).

-ifdef(TEST).
-export([process_tree/2]).
-endif.

%% Most rows one `children` or process-tree reply builds.
-define(MAX_ROWS, 500).

-doc """
WebSocket-edge wrapper: encodes the term result to JSON. A `children` result's
live child `handles` become stable ids inside `beamtalk_repl_ops:encode/2`.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc "Term-returning handler for the process-navigation and node-list ops.".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"children">>, Params, _Msg, _SessionPid) ->
    case beamtalk_repl_params:process_pid(Params, <<"supervisor">>) of
        {ok, _Pid, PidBin} ->
            case beamtalk_process_navigation:child_handles(PidBin, ?MAX_ROWS) of
                {ok, Rows, Truncated} ->
                    {children, #{<<"children">> => Rows, <<"truncated">> => Truncated}};
                {error, Reason} ->
                    {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
            end;
        {error, _} = Err ->
            Err
    end;
handle_term(<<"process-info">>, Params, _Msg, _SessionPid) ->
    case beamtalk_repl_params:process_pid(Params, <<"pid">>) of
        {ok, Pid, PidBin} ->
            case maps:get(<<"supervision">>, Params, false) of
                false ->
                    {value, read_process_info(Pid, PidBin)};
                true ->
                    {value, with_supervision(Pid, read_process_info(Pid, PidBin))};
                _ ->
                    {error,
                        beamtalk_repl_errors:make(
                            invalid_argument,
                            'Workspace',
                            <<"process-info: supervision must be a Boolean">>,
                            <<"Pass true to be told its supervisor, or omit it.">>
                        )}
            end;
        {error, _} = Err ->
            Err
    end;
handle_term(<<"process-tree">>, _Params, _Msg, _SessionPid) ->
    process_tree(default);
handle_term(<<"process-tree-system">>, _Params, _Msg, _SessionPid) ->
    process_tree(system);
handle_term(<<"nodes">>, _Params, _Msg, _SessionPid) ->
    {value, [node_row(Node) || Node <- beamtalk_node:connected()]}.

%%====================================================================
%% Results
%%====================================================================

%% `ProcessNavigation <Scope> tree asDictionariesUpTo: ?MAX_ROWS`, sent as
%% messages so the row shape stays `SupervisionTree>>asDictionaries`'s own.
-spec process_tree(default | system) -> beamtalk_repl_ops:op_result().
process_tree(Scope) ->
    process_tree(Scope, ?MAX_ROWS).

-spec process_tree(default | system, pos_integer()) -> beamtalk_repl_ops:op_result().
process_tree(Scope, MaxRows) ->
    case beamtalk_class_registry:resolve_class_object('ProcessNavigation') of
        undefined ->
            {error, beamtalk_repl_errors:class_not_found('ProcessNavigation', repl)};
        Navigation ->
            try
                Nav = beamtalk_message_dispatch:send(Navigation, Scope, []),
                Tree = beamtalk_message_dispatch:send(Nav, tree, []),
                Size = beamtalk_message_dispatch:send(Tree, size, []),
                Rows = beamtalk_message_dispatch:send(Tree, 'asDictionariesUpTo:', [MaxRows]),
                {value, #{
                    <<"nodes">> => [wire_tree_row(R) || R <- beamtalk_repl_wire:project(Rows)],
                    <<"truncated">> => Size > MaxRows
                }}
            catch
                %% BT-5821: a `#beamtalk_error{}` is the answer; anything else
                %% (an unexpected crash; the walk itself never raises on a
                %% vanishing supervisor) is logged and answered as a structured
                %% error, as the refactor ops do.
                Kind:Reason:Stack ->
                    {error,
                        beamtalk_repl_errors:from_raise(Kind, Reason, Stack, #{
                            msg => "process-tree op failed", scope => Scope
                        })}
            end
    end.

%% A projected `asDictionaries` row with its pids in the form the process ops
%% take (BT-6921).
-spec wire_tree_row(map()) -> map().
wire_tree_row(#{<<"pid">> := Pid, <<"parentPid">> := Parent} = Row) ->
    Row#{<<"pid">> := wire_pid(Pid), <<"parentPid">> := wire_pid(Parent)}.

-spec wire_pid(binary() | null) -> binary() | null.
wire_pid(null) -> null;
wire_pid(<<"#Pid", Text/binary>>) -> Text.

%% `#{#name => n name, #skewCount => (n shapeSkew ifOk: [:c | c] ifError: [:e | 0])}`.
-spec node_row(beamtalk_node:t()) -> map().
node_row(Node) ->
    Skew =
        case beamtalk_result:to_tagged_tuple(beamtalk_node:shapeSkew(Node)) of
            {ok, Count} -> Count;
            {error, _} -> 0
        end,
    #{<<"name">> => atom_to_binary(beamtalk_node:name(Node), utf8), <<"skewCount">> => Skew}.

%% `process_info/2` answers `undefined` for a pid that has exited, and raises
%% `badarg` for a pid that is not on this node: both read as not alive.
-spec read_process_info(pid(), binary()) -> map().
read_process_info(Pid, PidBin) ->
    Keys = [status, message_queue_len, memory, reductions],
    Info =
        try
            erlang:process_info(Pid, Keys)
        catch
            error:badarg -> undefined
        end,
    case Info of
        undefined ->
            #{<<"pid">> => PidBin, <<"alive">> => false};
        Facts when is_list(Facts) ->
            #{
                <<"pid">> => PidBin,
                <<"alive">> => true,
                <<"status">> => atom_to_binary(proplists:get_value(status, Facts), utf8),
                <<"message_queue_len">> => proplists:get_value(message_queue_len, Facts),
                <<"memory">> => proplists:get_value(memory, Facts),
                <<"reductions">> => proplists:get_value(reductions, Facts)
            }
    end.

-spec with_supervision(pid(), map()) -> map().
with_supervision(Pid, #{<<"alive">> := true} = Info) ->
    maps:merge(Info, beamtalk_process_navigation:supervision(Pid));
with_supervision(_Pid, Info) ->
    Info.

%% The wire form of a `children` result: each live handle becomes its stable
%% id, since JSON cannot carry a tuple holding a pid. Called by
%% `beamtalk_repl_ops:encode/2`.
-doc false.
-spec wire_children(map()) -> map().
wire_children(#{<<"children">> := Rows} = Result) ->
    Result#{<<"children">> := [wire_row(Row) || Row <- Rows]}.

-spec wire_row(map()) -> map().
wire_row(#{<<"handle">> := {Tag, Class, _Module, Pid}} = Row) when is_pid(Pid) ->
    Row#{
        <<"handle">> := #{
            <<"kind">> => handle_kind(Tag),
            <<"class">> => atom_to_binary(Class, utf8),
            <<"pid">> => list_to_binary(pid_to_list(Pid))
        }
    };
wire_row(Row) ->
    Row.

-spec handle_kind(beamtalk_supervisor | beamtalk_object) -> binary().
handle_kind(beamtalk_supervisor) -> <<"supervisor">>;
handle_kind(beamtalk_object) -> <<"actor">>.

%%====================================================================
%% Op descriptors for dynamic describe
%%====================================================================

-doc "Return op descriptors for the process-navigation ops.".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe_for(?MODULE).
