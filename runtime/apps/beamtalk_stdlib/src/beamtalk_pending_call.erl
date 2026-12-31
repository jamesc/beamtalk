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
  name     => atom() | undefined,                %% the name a `noproc` is about
  asked    => reference()}                       %% only `ask/6`
```
It never holds the arguments: the maker's state, its crash log and `inspect` would
show them.

`(self ask: actor then: selector) message` in an actor (ADR 0172 §4) is `ask/6`. Its
handle has `asked`, the key in the actor's table of messages to come
(`beamtalk_actor_waits`). That module takes the answer in and reads it with
`result/3`, so such a call never reaches `'answerIn'/2`.

The request id monitors the receiver, and the reply address ends with that
monitor. So an answer sent after `cancel/1`, or after the owner has ended, is dropped
by the VM.
""".

%% Class methods
-export([send/2, send/3]).
%% `(self ask: actor then: selector) message` in an actor (ADR 0172)
-export([ask/6, 'askOnlyForSelf'/1, result/3]).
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

-doc """
`(Self ask: Actor then: Answer withArguments: Extra) Selector Args`: send the message
to `Actor`, and `Answer` to the calling actor when the answer is here. The compiler
turns the two sends into this call (`core_erlang/later_sends.rs`).

A `perform:` is unwrapped here, as for `beamtalk_timer:later/4`. Everything that can
be wrong with the answer's method is raised before anything is sent.
""".
-spec ask(#beamtalk_object{}, term(), term(), term(), atom(), list()) -> t().
ask(Self, Actor, Answer, Extra, Selector0, Args0) ->
    ok = beamtalk_actor_waits:check_self(Self, 'ask:then:'),
    is_list(Extra) orelse
        beamtalk_error:raise_type_error(
            'Actor', 'ask:then:withArguments:', <<"The arguments must be a List">>, #{got => Extra}
        ),
    ok = beamtalk_actor_waits:check_answer_selector(Answer, length(Extra)),
    ok = check_no_limit(Selector0),
    {Selector, Args} = beamtalk_actor:performed_send(Selector0, Args0),
    ok = check_question(Selector, Args),
    Call = #{request := Request} = request(Selector, Actor, Args, 'ask:then:'),
    Call#{asked => beamtalk_actor_waits:asked(Request, Answer, Extra, Call)}.

%% `performed_send/2` would drop the limit, and a question has none of its own.
-spec check_no_limit(term()) -> ok.
check_no_limit('perform:withArguments:timeout:') ->
    Error = beamtalk_error:new(unsupported_operation, 'Actor', 'ask:then:'),
    beamtalk_error:raise(
        beamtalk_error:with_hint(
            beamtalk_error:with_message(
                Error, <<"A question has no time limit of its own, so `timeout:` would do nothing">>
            ),
            <<"Use `perform:withArguments:`, and `(self after: ms) tooSlow` for the limit">>
        )
    );
check_no_limit(_Selector) ->
    ok.

%% What `request/4` lets through, because `PendingCall send:` answers it with the
%% receiver's error: a message that an actor only takes from itself, and a performed
%% name with the wrong number of arguments.
-spec check_question(term(), term()) -> ok.
%% A `perform:` that is left after unwrapping has a name that is no Symbol, or none at
%% all, as in `perform: #perform:`.
check_question(Selector, Args) when
    Selector =:= 'perform:';
    Selector =:= 'perform:withArguments:';
    Selector =:= 'perform:withArguments:timeout:'
->
    Details =
        case Args of
            [Name | _] -> #{got => Name};
            _ -> #{}
        end,
    beamtalk_error:raise_type_error(
        'Actor', 'ask:then:', <<"The message to ask with must be named by a Symbol">>, Details
    );
check_question(Selector, Args) when is_atom(Selector), is_list(Args) ->
    Expected = beamtalk_class_builder:selector_arity(Selector),
    case length(Args) of
        Expected ->
            case beamtalk_actor_waits:never_reaches_an_actor(Selector) of
                true -> raise_in_caller(Selector, 'ask:then:');
                false -> ok
            end;
        Actual ->
            Error = beamtalk_error:new(arity_mismatch, 'Actor', 'ask:then:'),
            beamtalk_error:raise(
                beamtalk_error:with_message(
                    Error,
                    beamtalk_error:format_text("#~ts takes ~B argument(s), not ~B", [
                        Selector, Expected, Actual
                    ])
                )
            )
    end;
check_question(_Selector, _Args) ->
    ok.

-doc """
The body of `Actor >> ask:then:` and `ask:then:withArguments:`. Only a send that is
not the form gets here: to another actor, through `perform:`, or from a script.
""".
-spec 'askOnlyForSelf'(term()) -> no_return().
'askOnlyForSelf'(_Actor) ->
    beamtalk_error:raise(beamtalk_actor_waits:only_for_self_error('ask:then:')).

-spec request(term(), term(), term(), atom()) -> t().
request(Selector, _Actor, _Args, Method) when not is_atom(Selector) ->
    beamtalk_error:raise_type_error(
        class_of_method(Method), Method, <<"The selector must be a Symbol">>, #{got => Selector}
    );
request(_Selector, _Actor, Args, Method) when not is_list(Args) ->
    beamtalk_error:raise_type_error(
        class_of_method(Method), Method, <<"The arguments must be a List">>, #{got => Args}
    );
request(Selector, Actor, Args, Method) ->
    case beamtalk_actor_send:receiver_process(Actor) of
        {ok, Receiver, Class, Name} ->
            check_selector(Actor, Selector, Args, Method),
            Receiver =:= self() andalso raise_to_self(Selector, Method),
            send_request(Receiver, Name, Class, Selector, Args);
        {nobody, Class, Name} ->
            check_selector(Actor, Selector, Args, Method),
            send_request(undefined, Name, Class, Selector, Args);
        not_an_actor ->
            beamtalk_error:raise_type_error(
                class_of_method(Method),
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
            raise_in_caller(Selector, Method)
    end.

-spec raise_in_caller(atom(), atom()) -> no_return().
raise_in_caller(Selector, Method) ->
    Error = beamtalk_error:new(unsupported_operation, class_of_method(Method), Method),
    beamtalk_error:raise(
        beamtalk_error:with_hint(
            beamtalk_error:with_message(
                Error,
                beamtalk_error:format_text(
                    "'~ts' is not answered by a message to the actor, so ~ts",
                    [
                        Selector,
                        case Method of
                            'ask:then:' -> "it can't be asked for";
                            _ -> "it can't be a pending call"
                        end
                    ]
                )
            ),
            <<"Use an ordinary send">>
        )
    ).

-spec class_of_method(atom()) -> atom().
class_of_method('ask:then:') -> 'Actor';
class_of_method(_Send) -> 'PendingCall'.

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
        Response -> result(Self, Response, 'answerIn:')
    end.

-doc """
What `gen_server:check_response/2,3` answered for this call, as a `Result`. `Method`
is the one that an error about the call itself names: `answerIn:` or `ask:then:`.
""".
-spec result(t(), {reply, term()} | {error, {term(), term()}}, atom()) -> beamtalk_result:t().
result(Self, Response, Method) ->
    try
        beamtalk_result:from_tagged_tuple({ok, value_or_raise(Self, Response)})
    catch
        throw:Nlr when ?IS_NLR(Nlr) ->
            beamtalk_result:from_tagged_tuple({error, returned_error(Method)});
        Kind:Reason:Stack ->
            Exception = beamtalk_exception_handler:ensure_wrapped(Kind, Reason, Stack),
            beamtalk_result:from_tagged_tuple({error, Exception})
    end.

-spec value_or_raise(t(), {reply, term()} | {error, {term(), term()}}) -> term().
value_or_raise(#{receiver := Receiver, selector := Selector, class := Class}, {reply, Reply}) ->
    beamtalk_actor_send:read_reply(Receiver, Reply, Selector, Class);
value_or_raise(Self, {error, {Reason, _Dest}}) ->
    down(Self, Reason).

-spec down(t(), term()) -> term().
down(#{receiver := Receiver, selector := Selector, class := Class, name := Name}, Reason) ->
    NoProc =
        case Name of
            undefined -> actor_dead;
            _ -> {no_such_process, Name}
        end,
    Dest =
        case Receiver of
            undefined -> undefined;
            _ -> Receiver
        end,
    beamtalk_actor_send:receiver_down(Reason, Dest, Selector, Class, NoProc).

-doc """
`cancel`: stop waiting. `true` if the call was still waiting, `false` if its answer
had already arrived. An answer that is in the mailbox is removed, and one that is sent
later is dropped.

For a question of `ask/6` it is `true` also with the answer in the mailbox: its method
will not run because of this call.
""".
%% `gen_server:request_id()` is opaque, but only its monitor tells whether the call waits.
-dialyzer({no_opaque, cancel/1}).
-spec cancel(t()) -> boolean().
cancel(#{?BT_CLASS_TAG_KEY := 'PendingCall', asked := Ref, request := Request} = Self) ->
    check_owner(Self, cancel),
    beamtalk_actor_waits:withdraw(Ref, Request);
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
'timeoutError'(#{
    ?BT_CLASS_TAG_KEY := 'PendingCall',
    receiver := Receiver,
    selector := Selector,
    class := Class
}) ->
    Error =
        case Receiver of
            undefined -> beamtalk_error:actor_timeout(Class, Selector, undefined);
            _ -> beamtalk_migration_status:timeout_error(Receiver, Selector, Class)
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
raise_to_self(Selector, 'ask:then:') ->
    Error = beamtalk_error:new(unsupported_operation, 'Actor', 'ask:then:'),
    beamtalk_error:raise(
        beamtalk_error:with_hint(
            beamtalk_error:with_message(
                Error,
                beamtalk_error:format_text("An actor can't ask itself ('~ts')", [Selector])
            ),
            <<"Use an ordinary send, or `self continueWith:` for a next step">>
        )
    );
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
    beamtalk_error:raise(invalid_error('PendingCall', Method, Message, Hint)).

%% A block argument ran `^`. A sync send would unwind the method that wrote the
%% block, but here that method has returned.
-spec returned_error(atom()) -> #beamtalk_error{}.
returned_error(Method) ->
    Class =
        case Method of
            'ask:then:' -> 'Actor';
            'answerIn:' -> 'PendingCall'
        end,
    invalid_error(
        Class,
        Method,
        <<"A block passed as an argument ran `^`, but the method it returns from has already returned">>,
        <<"Pass data instead of a block, or end the block with a value">>
    ).

-spec invalid_error(atom(), atom(), binary(), binary()) -> #beamtalk_error{}.
invalid_error(Class, Method, Message, Hint) ->
    Error = beamtalk_error:new(invalid_pending_call, Class, Method),
    beamtalk_error:with_hint(beamtalk_error:with_message(Error, Message), Hint).
