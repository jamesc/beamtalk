%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_pending_call).

%%% **DDD Context:** Actor System Context

-moduledoc """
Backing module of `PendingCall` (ADR 0168): a request to an actor whose answer
arrives as a message.

`send/2,3` is `gen_server:send_request/2` with the request a sync send makes
(`beamtalk_actor_send:call_request/4`), and `'answerIn'/2` reads the answer as a
sync send does (`beamtalk_actor_send:read_reply/4`). This module knows no request
or reply format of its own.

The handle is a tagged map made by the runtime:
```
#{'$beamtalk_class' => 'PendingCall',
  request  => gen_server:request_id(),
  owner    => pid(),                             %% the process that made it
  selector => atom(),
  class    => atom(),                            %% the receiver's, for errors
  receiver => pid() | {Name, Node} | undefined,  %% undefined: nobody held the name
  name     => atom() | undefined}                %% the name a `noproc` is about
```
It never holds the arguments: the maker's state, its crash log and `inspect` would
show them.

The request id monitors the receiver, and the reply address ends with that
monitor. So an answer sent after `cancel/1`, or after the owner has ended, is dropped
by the VM.
""".

%% Class methods
-export([send/2, send/3]).
%% Instance methods
-export(['answerIn'/2, cancel/1, 'timeoutError'/1, 'printString'/1]).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% A name that is never registered. A request to it is answered with a death
%% notice (`noproc`), like one to a receiver that has just died, so a receiver that
%% is already gone is reported in the same place.
-define(NOBODY, '$beamtalk_pending_call_nobody').

-type t() :: #{?BT_CLASS_TAG_KEY := 'PendingCall', atom() => term()}.
-export_type([t/0]).

%%% ============================================================================
%%% Class methods
%%% ============================================================================

-doc "`PendingCall send:to:`: `send/3` without arguments.".
-spec send(atom(), term()) -> t().
send(Selector, Actor) ->
    request(Selector, Actor, [], 'send:to:').

-doc """
`PendingCall send:to:withArguments:`: send `Selector` to `Actor` and return at
once. Raises only for a mistake in the call itself; a receiver that is gone is
reported by the answer.
""".
-spec send(atom(), term(), list()) -> t().
send(Selector, Actor, Args) ->
    request(Selector, Actor, Args, 'send:to:withArguments:').

-spec request(term(), term(), term(), atom()) -> t().
request(Selector, _Actor, _Args, Method) when not is_atom(Selector) ->
    beamtalk_error:raise_type_error('PendingCall', Method, <<"The selector must be a Symbol">>);
request(_Selector, _Actor, Args, Method) when not is_list(Args) ->
    beamtalk_error:raise_type_error('PendingCall', Method, <<"The arguments must be a List">>);
request(Selector, Actor, Args, Method) ->
    case beamtalk_message_dispatch:classify_receiver(Actor) of
        {actor, Ref, Class} ->
            check_selector(Actor, Selector, Args, Method),
            {Receiver, Name} = resolve(Ref),
            Receiver =:= self() andalso raise_to_self(Selector, Method),
            send_request(Receiver, Name, Class, Selector, Args);
        {dead, Class} ->
            check_selector(Actor, Selector, Args, Method),
            send_request(undefined, undefined, Class, Selector, Args);
        _NotAnActor ->
            beamtalk_error:raise_type_error(
                'PendingCall',
                Method,
                <<
                    "The receiver must be an actor. Any other object, a class included, "
                    "answers in the caller, so there is nothing to wait for: use an ordinary send"
                >>
            )
    end.

%% A selector a sync send answers in the caller, without a message to the actor.
-spec check_selector(term(), atom(), list(), atom()) -> ok.
check_selector(Actor, Selector, Args, Method) ->
    InCaller =
        beamtalk_actor_send:needs_resolved_pid(Selector) orelse
            beamtalk_message_dispatch:from_reference(Actor, Selector, Args) =/= ask_actor,
    case InCaller of
        false ->
            ok;
        true ->
            Error = beamtalk_error:new(unsupported_operation, 'PendingCall', Method),
            beamtalk_error:raise(
                beamtalk_error:with_hint(
                    beamtalk_error:with_message(
                        Error,
                        iolist_to_binary([
                            "'",
                            atom_to_binary(Selector),
                            "' is answered in the caller, not by a message to the actor, "
                            "so it can't be a pending call"
                        ])
                    ),
                    <<"Use an ordinary send">>
                )
            )
    end.

%% Where the request goes, and the name a `noproc` from there is about. A name on
%% another node is not looked up first, so this never waits for that node.
-spec resolve(pid() | tuple()) -> {pid() | {atom(), node()} | undefined, atom() | undefined}.
resolve(Pid) when is_pid(Pid) ->
    {Pid, undefined};
resolve({registered, Name, Node}) when Node =/= node() ->
    {{Name, Node}, Name};
resolve(Ref) ->
    case beamtalk_actor_send:resolve_proxy(Ref) of
        {ok, Pid} -> {Pid, undefined};
        _NobodyHoldsIt -> {undefined, element(2, Ref)}
    end.

-spec send_request(
    pid() | {atom(), node()} | undefined, atom() | undefined, atom(), atom(), list()
) -> t().
send_request(Receiver, Name, Class, Selector, Args) ->
    Request =
        case Receiver of
            undefined ->
                gen_server:send_request(?NOBODY, nothing);
            _ ->
                %% A cast's context, without the call chain a sync send adds: this
                %% process does not wait, so the receiver may call it back.
                Span = fun() ->
                    Ctx = beamtalk_actor_send:get_propagated_ctx(),
                    Msg = beamtalk_actor_send:call_request(Receiver, Selector, Args, Ctx),
                    %% The span covers the send only: the answer is read long after it.
                    {gen_server:send_request(Receiver, Msg), cast}
                end,
                beamtalk_telemetry:dispatch_span(Receiver, Class, Selector, cast, Span)
        end,
    #{
        ?BT_CLASS_TAG_KEY => 'PendingCall',
        request => Request,
        owner => self(),
        selector => Selector,
        class => Class,
        receiver => Receiver,
        name => Name
    }.

%%% ============================================================================
%%% Instance methods
%%% ============================================================================

-doc """
`answerIn:`: the answer in the message `Msg` as a `Result`, or `nil` if `Msg` is not
this call's answer. The error of a failed call is the exception that a sync send
would have raised.
""".
-spec 'answerIn'(t(), term()) -> beamtalk_result:t() | nil.
'answerIn'(#{?BT_CLASS_TAG_KEY := 'PendingCall', request := Request} = Self, Msg) ->
    check_owner(Self, 'answerIn:'),
    case gen_server:check_response(Msg, Request) of
        no_reply -> nil;
        Response -> read(Self, Response)
    end.

-spec read(t(), {reply, term()} | {error, {term(), term()}}) -> beamtalk_result:t().
read(Self, Response) ->
    try
        beamtalk_result:from_tagged_tuple({ok, value_or_raise(Self, Response)})
    catch
        throw:Nlr when ?IS_NLR(Nlr) ->
            beamtalk_result:from_tagged_tuple({error, returned_error()});
        Kind:Reason:Stack ->
            Exception = beamtalk_exception_handler:ensure_wrapped(Kind, Reason, Stack),
            beamtalk_result:from_tagged_tuple({error, Exception})
    end.

-spec value_or_raise(t(), {reply, term()} | {error, {term(), term()}}) -> term().
value_or_raise(#{receiver := Receiver, selector := Selector, class := Class}, {reply, Reply}) ->
    beamtalk_actor_send:read_reply(Receiver, Reply, Selector, Class);
value_or_raise(Self, {error, {Reason, _Dest}}) ->
    raise_down(Self, Reason).

-spec raise_down(t(), term()) -> no_return().
raise_down(#{receiver := Receiver, selector := Selector, name := Name}, Reason) ->
    NoProc =
        case Name of
            undefined -> actor_dead;
            _ -> {no_such_process, Name}
        end,
    Dest =
        case Receiver of
            undefined -> {?NOBODY, node()};
            _ -> Receiver
        end,
    beamtalk_actor_send:raise_receiver_down(Reason, Dest, Selector, NoProc).

-doc """
`cancel`: stop waiting. `true` if the call was still waiting, `false` if its answer
had already arrived. An answer that is in the mailbox is removed, and one that is sent
later is dropped.
""".
%% `gen_server:request_id()` is opaque, but only its monitor tells whether the call waits.
-dialyzer({no_opaque, cancel/1}).
-spec cancel(t()) -> boolean().
cancel(#{?BT_CLASS_TAG_KEY := 'PendingCall', request := Request} = Self) ->
    check_owner(Self, cancel),
    %% The request id is the monitor. Once an answer was read or the call was
    %% cancelled the monitor is gone, which `receive_response/2` alone can't tell
    %% from a call still waiting.
    Waiting = erlang:demonitor(Request, [info]),
    Response = gen_server:receive_response(Request, 0),
    Waiting andalso Response =:= timeout.

-doc """
`timeoutError`: the `timeout` error a sync send to this receiver would raise now. It
says so if the receiver is suspended by a failed migration. Asks the receiver's
node, for a short time only, and leaves the call waiting.
""".
-spec 'timeoutError'(t()) -> beamtalk_error:t().
'timeoutError'(#{?BT_CLASS_TAG_KEY := 'PendingCall', receiver := Receiver, selector := Selector}) ->
    Error =
        case Receiver of
            undefined -> beamtalk_error:actor_timeout(Selector);
            _ -> beamtalk_migration_status:timeout_error(Receiver, Selector)
        end,
    beamtalk_exception_handler:ensure_wrapped(Error).

-doc "`printString`: names the selector, never the arguments, which the handle does not hold.".
-spec 'printString'(t()) -> beamtalk_string:t().
'printString'(#{?BT_CLASS_TAG_KEY := 'PendingCall', selector := Selector}) ->
    beamtalk_primitive:string_from_binary(
        iolist_to_binary(["PendingCall(", beamtalk_primitive:print_string(Selector), ")"])
    ).

%%% ============================================================================
%%% Errors
%%% ============================================================================

%% In another process `cancel` would look successful and the answer still arrive.
-spec check_owner(t(), atom()) -> ok.
check_owner(#{owner := Owner}, _Method) when Owner =:= self() ->
    ok;
check_owner(_Self, Method) ->
    raise_invalid(
        Method,
        <<"A PendingCall can only be used by the process that made it">>,
        <<"Its answer goes to that process. Ask that actor to look at the answer or to cancel">>
    ).

%% The reply address of a request to oneself is never active, so it would never be
%% answered.
-spec raise_to_self(atom(), atom()) -> no_return().
raise_to_self(Selector, Method) ->
    raise_invalid(
        Method,
        iolist_to_binary([
            "An actor can't make a pending call to itself ('", atom_to_binary(Selector), "')"
        ]),
        <<"Use a cast (`self foo!`), or `self continueWith:` for a next step">>
    ).

-spec raise_invalid(atom(), binary(), binary()) -> no_return().
raise_invalid(Method, Message, Hint) ->
    beamtalk_error:raise(invalid_error(Method, Message, Hint)).

%% A block argument ran `^`. A sync send would unwind the method that wrote the
%% block, but here that method has returned.
-spec returned_error() -> #beamtalk_error{}.
returned_error() ->
    invalid_error(
        'answerIn:',
        <<"A block passed as an argument ran `^`, but the method it returns from has already returned">>,
        <<"Pass data instead of a block, or end the block with a value">>
    ).

-spec invalid_error(atom(), binary(), binary()) -> #beamtalk_error{}.
invalid_error(Method, Message, Hint) ->
    Error = beamtalk_error:new(invalid_pending_call, 'PendingCall', Method),
    beamtalk_error:with_hint(beamtalk_error:with_message(Error, Message), Hint).
