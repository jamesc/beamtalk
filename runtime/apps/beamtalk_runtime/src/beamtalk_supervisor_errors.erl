%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_supervisor_errors).

%%% **DDD Context:** Runtime Context

-moduledoc """
Structured `#beamtalk_error{}` builders for supervisor handle operations (start
failures, child lookups, stop timeouts, an unavailable supervisor).

Split out of `beamtalk_supervisor` (BT-5047); the entry points generated code and
recorded child MFAs call keep their module and name there.
""".

-include("beamtalk.hrl").
-include("beamtalk_supervisor_capacity.hrl").
-include_lib("kernel/include/logger.hrl").
-include("beamtalk_supervisor_internal.hrl").
-export([
    ambiguous_child_error/3,
    child_not_found_error/3,
    child_running_error/4,
    delete_failed_error/3,
    global_name_held_error/5,
    reason_details/1,
    start_failed_error/4,
    start_reason/1,
    stop_timeout_error/2,
    supervisor_unavailable_error/3
]).

-doc """
Build the `Kind` error (`supervisor_start_failed` for `supervise`,
`child_start_failed` for `startChild`) for a failed start.

A configuration failure raised inside a supervisor's `init/1`
(`static_init/3`, `dynamic_init/3`) exits with a `#beamtalk_error{}`
(ADR 0135 §2): for `supervise` that is the start reason, and for a
DynamicSupervisor whose child class is a supervisor it is the child's start
reason; for a static parent whose nested supervisor child failed it is
wrapped in OTP's `{shutdown, {failed_to_start_child, Id, _}}`. Its hint (the
validator's message, or the `calling_self` hint) — or, when it has none, its
message — becomes the hint of the start error, with the original error in
`details` under `cause`. Any other reason is formatted into the hint, and is in
`details` under `reason` (BT-6884), so a caller can tell a node at its process
limit (`system_limit`) from a child that failed: `start_reason/1`.
Either way `Exception>>reason` answers the original error.
""".
-spec start_failed_error(atom(), atom(), atom(), term()) -> #beamtalk_error{}.
start_failed_error(Kind, ClassName, Selector, #beamtalk_error{} = Cause) ->
    caused_error(Kind, ClassName, Selector, Cause, Cause);
start_failed_error(Kind, ClassName, Selector, {initialize_failed, #beamtalk_error{} = Cause}) ->
    %% BT-4033: an actor child whose `initialize` failed (start_actor_child/3).
    caused_error(Kind, ClassName, Selector, Cause, Cause);
start_failed_error(
    Kind,
    ClassName,
    Selector,
    {initialize_failed, #{error := #beamtalk_error{} = Cause} = Exception}
) ->
    %% BT-7058: the same, with the frames of the raise.
    caused_error(Kind, ClassName, Selector, Cause, Exception);
start_failed_error(
    Kind, ClassName, Selector, {shutdown, {failed_to_start_child, _Id, _Inner}} = Reason
) ->
    case nested_start_cause(Reason) of
        {ok, Inner} -> start_failed_error(Kind, ClassName, Selector, Inner);
        none -> format_start_failed_error(Kind, ClassName, Selector, Reason)
    end;
start_failed_error(Kind, ClassName, Selector, Reason) ->
    format_start_failed_error(Kind, ClassName, Selector, Reason).

%% The error of a start whose cause is `Cause`; `StartReason` is that error, or the
%% exception object that holds it with its frames, for `Exception>>reason`.
-spec caused_error(atom(), atom(), atom(), #beamtalk_error{}, #beamtalk_error{} | map()) ->
    #beamtalk_error{}.
caused_error(Kind, ClassName, Selector, Cause, StartReason) ->
    Error = beamtalk_error:new(Kind, ClassName, Selector, cause_hint(Cause)),
    beamtalk_error:with_start_cause(
        beamtalk_error:with_details(Error, #{cause => Cause}), StartReason
    ).

%% The reason at the bottom of any depth of nested `failed_to_start_child`
%% wrappers (Root -> MidSup -> Pool), if it holds a `#beamtalk_error{}`.
-spec nested_start_cause(term()) ->
    {ok, #beamtalk_error{} | {initialize_failed, #beamtalk_error{} | map()}} | none.

nested_start_cause(Reason) ->
    case innermost_reason(Reason) of
        #beamtalk_error{} = Cause -> {ok, Cause};
        {initialize_failed, #beamtalk_error{}} = Failed -> {ok, Failed};
        {initialize_failed, #{error := #beamtalk_error{}}} = Failed -> {ok, Failed};
        _ -> none
    end.

-spec format_start_failed_error(atom(), atom(), atom(), term()) -> #beamtalk_error{}.

format_start_failed_error(Kind, ClassName, Selector, Reason) ->
    Verb =
        case Kind of
            child_start_failed -> "start_child";
            _ -> "start_link"
        end,
    Error = beamtalk_error:new_fmt(
        Kind, ClassName, Selector, "supervisor ~ts failed: ~tp", [Verb, Reason]
    ),
    beamtalk_error:with_start_cause(
        beamtalk_error:with_details(Error, reason_details(Reason)), innermost_reason(Reason)
    ).

-doc "The `details` of an error for a process that did not start because of `Reason`.".
-spec reason_details(term()) -> #{reason := term()}.
reason_details(Reason) ->
    #{reason => beamtalk_value_redaction:redact(start_reason(Reason))}.

-doc """
The reason at the bottom of any depth of nested `failed_to_start_child` wrappers,
without the stack OTP pairs with a caught error: `{system_limit, Stack}` is
`system_limit`.
""".
-spec start_reason(term()) -> term().
start_reason(Reason) ->
    case innermost_reason(Reason) of
        {'EXIT', Caught} ->
            start_reason(Caught);
        {Error, [Frame | _]} when
            tuple_size(Frame) =:= 4, is_atom(element(1, Frame)), is_atom(element(2, Frame))
        ->
            Error;
        Innermost ->
            Innermost
    end.

%% The reason at the bottom of any depth of nested `failed_to_start_child` wrappers.
-spec innermost_reason(term()) -> term().

innermost_reason({shutdown, {failed_to_start_child, _Id, Inner}}) -> innermost_reason(Inner);
innermost_reason(Reason) -> Reason.

%% The text to show for a start failure's cause: its hint, else its message,
%% else its kind.
-spec cause_hint(#beamtalk_error{}) -> binary().

%% BT-4173: message/hint fields are tagged `String`s (see beamtalk.hrl).
cause_hint(#beamtalk_error{hint = {beamtalk_string, Hint}}) when is_binary(Hint), Hint =/= <<>> ->
    Hint;
cause_hint(#beamtalk_error{message = {beamtalk_string, Message}}) when
    is_binary(Message), Message =/= <<>>
->
    Message;
cause_hint(#beamtalk_error{kind = Kind}) ->
    atom_to_binary(Kind, utf8).

-spec child_not_found_error(atom(), atom(), atom() | integer()) -> #beamtalk_error{}.

child_not_found_error(SupClass, Selector, Id) ->
    Error0 = beamtalk_error:new(child_not_found, SupClass, Selector),
    Error1 = beamtalk_error:with_message_fmt(Error0, "No child with id ~tp", [Id]),
    beamtalk_error:with_details(Error1, #{id => Id}).

-spec child_running_error(atom(), atom(), atom() | integer(), running | restarting) ->
    #beamtalk_error{}.

child_running_error(SupClass, Selector, Id, Status) ->
    Error0 = beamtalk_error:new(
        child_running,
        SupClass,
        Selector,
        <<"Terminate the child with terminateChild: first">>
    ),
    Error1 = beamtalk_error:with_message_fmt(Error0, "Child ~tp is ~ts", [Id, Status]),
    beamtalk_error:with_details(Error1, #{id => Id, status => Status}).

-spec ambiguous_child_error(atom(), atom(), [beamtalk_supervisor:which_child()]) ->
    #beamtalk_error{}.

ambiguous_child_error(SupClass, Selector, Matches) ->
    %% Declaration order, as `whichChildren` lists them.
    Ids = lists:reverse([Id || {Id, _, _, _} <- Matches]),
    Error0 = beamtalk_error:new(
        ambiguous_child,
        SupClass,
        Selector,
        <<"Several children share this class; use childWithId: / terminateChild: with an id">>
    ),
    Error1 = beamtalk_error:with_message_fmt(Error0, "Several children share this class: ~tp", [Ids]),
    beamtalk_error:with_details(Error1, #{ids => Ids}).

-doc """
The `name_registered` error `restartChild:` answers for a `scope: #global`
child that did not start because `HolderNode` holds its `Name` (BT-5729, ADR
0126 BT-5193 amendment D1): details `#{id, name, node}`, where `node` is a
`Node` value (`beamtalk_node:from_atom/1`), the same value the
`SupervisionChildNameHeld` announcement's `holderNode` carries.
""".
-spec global_name_held_error(atom(), atom(), atom() | integer(), atom(), node()) ->
    #beamtalk_error{}.
global_name_held_error(SupClass, Selector, Id, Name, HolderNode) ->
    Error0 = beamtalk_error:with_hint(
        beamtalk_error:name_registered(SupClass, Selector, Name),
        <<
            "The child stays down while another node holds the name; "
            "restartChild: again once it is free (see SupervisionChildNameHeld)"
        >>
    ),
    Error1 = beamtalk_error:with_message_fmt(
        Error0,
        "Child ~tp not started: global name '~ts' is held on node ~ts",
        [Id, Name, HolderNode]
    ),
    beamtalk_error:with_details(Error1, #{
        id => Id, name => Name, node => beamtalk_node:from_atom(HolderNode)
    }).

-spec delete_failed_error(atom(), atom(), term()) -> #beamtalk_error{}.

delete_failed_error(SupClass, Selector, Reason) ->
    beamtalk_error:new_fmt(delete_failed, SupClass, Selector, "~tp", [Reason]).

-doc """
The `{error, #beamtalk_error{}}` for a `stopWithin:` wait the shutdown
overran (BT-4047): `kind = timeout`, naming the wait in the hint and
`details`, since the supervisor keeps shutting down in the background.
""".
-spec stop_timeout_error(atom(), non_neg_integer() | infinity) -> #beamtalk_error{}.
stop_timeout_error(ClassName, Ms) ->
    Error0 = beamtalk_error:new_fmt(
        timeout,
        ClassName,
        'stopWithin:',
        "Supervisor did not stop within ~tp ms; it keeps shutting down in the background",
        [Ms]
    ),
    beamtalk_error:as_unanswered(
        beamtalk_error:with_details(Error0, #{timeout_ms => Ms})
    ).

-doc """
The `{error, #beamtalk_error{}}` for a supervisor the handle `Self` could not
reach: `stale_handle` (`stale_handle_error/3`) for `dead`, and for
`{exited, Why}` (it exited while the call was under way, BT-6778); for
`{unreachable, Why}`, `node_down` (the kind a remote actor send reports for
the same condition, ADR 0126 §7.1) with `details => #{node => Node, reason =>
Why}`; for `no_room`, the `resource_error` of a node at its process limit.
""".
-spec supervisor_unavailable_error(tuple(), atom(), beamtalk_supervisor:supervisor_unavailable()) ->
    {error, #beamtalk_error{}}.
supervisor_unavailable_error(Self, Selector, dead) ->
    ClassName = element(2, Self),
    {error, Stale} = beamtalk_supervisor_pool:stale_handle_error(ClassName, Selector),
    {error, beamtalk_error:with_message_fmt(Stale, "Supervisor ~ts is not running", [ClassName])};
supervisor_unavailable_error(Self, Selector, {exited, Why}) ->
    ClassName = element(2, Self),
    {error, Stale} = beamtalk_supervisor_pool:stale_handle_error(ClassName, Selector, Why),
    {error,
        beamtalk_error:with_message_fmt(
            Stale, "Supervisor ~ts exited during the call: ~tp", [ClassName, Why]
        )};
supervisor_unavailable_error(Self, Selector, no_room) ->
    Node = node(element(4, Self)),
    {error, beamtalk_call_failure:no_room_error(element(2, Self), Selector, Node)};
supervisor_unavailable_error(Self, Selector, {unreachable, Why}) ->
    ClassName = element(2, Self),
    Node = node(element(4, Self)),
    ?LOG_WARNING("Supervisor node unreachable", #{
        supervisor => ClassName,
        selector => Selector,
        node => Node,
        reason => Why,
        domain => [beamtalk, runtime]
    }),
    Error0 = beamtalk_error:new(
        node_down,
        ClassName,
        Selector,
        <<"The supervisor may still be running; retry when its node is reachable">>
    ),
    Error1 = beamtalk_error:with_message_fmt(
        Error0, "Supervisor's node ~ts is unreachable (~ts)", [Node, Why]
    ),
    {error, beamtalk_error:with_details(Error1, #{node => Node, reason => Why})}.
