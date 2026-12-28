%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_waits).

%%% **DDD Context:** Actor System Context

-moduledoc """
What an actor waits for, and the messages that arrive for it (ADR 0172 §7).

`(self after: 500) look: x` sends a message to the actor itself, later, and
`self watch: job then: #ended:reason:` one when another actor has ended.
`(self ask: agent then: #reviewed:) run: prompt` sends one when another actor has
answered. The actor keeps a table of such messages in its process dictionary, next
to the steps of `continueWith:`:

| What is sent | Entry |
|---|---|
| `{'$bt_later', Ref, Selector}`, by `erlang:send_after/3` | `Ref => {Selector, Args}` |
| `{{'$bt_ended', Selector}, Ref, process, _, Reason}`, by `erlang:monitor/3` | `Ref => {Selector, [Actor]}` |
| the answer to a `gen_server:send_request/2` | `Ref => {Selector, ExtraArgs}` |

An answer doesn't name the entry. The request is in a second record, a request
collection of OTP, whose label holds `Ref` and what was asked (`asked/4`).

The message holds no code, no arguments of the actor's and no trace context. So it
can wait through any number of reloads and state migrations,
and the arguments never leave the process.

- **It arrives** in the actor's `handle_info/2`, which asks `intercept/3` (a
  `Server`) or `arrived/2` (any other actor, through
  `beamtalk_actor:handle_info/2`). The entry is taken out and the class's own
  `handle_cast/2` is called: the method runs exactly as for a cast. The call
  names the module, so it is the newest version of the class that runs. A
  watch's method gets the actor and an `ExitReason` (`beamtalk_exit_reason`), a
  question's the `Result` that `beamtalk_pending_call:result/2` makes.
- **It was cancelled**: `cancel/1` takes the entry out, so cancelling is final
  also for a message that is in the mailbox already. `demonitor/1` does so for a
  watch and `withdraw/2` for a question. A message without an entry is dropped, but
  an answer without one goes on: it may belong to a `Server`'s own `PendingCall`.

An actor that never uses this has no table and pays nothing.

The table is in the process dictionary, which `beamtalk_actor_redaction` shows
in a crash report with the arguments of secret selectors redacted. The raw
dictionary (`sys:get_status/1`, `process_info/2`) shows them.
""".

-include("beamtalk.hrl").

-export([later/3, cancel/1, is_waiting/1]).
%% `watch:then:` and `Reference >> demonitor`: called from the class modules.
-export([watch/3, demonitor/1]).
%% `(self ask: actor then: selector) message`: called from `beamtalk_pending_call`.
-export([asked/4, withdraw/2, check_answer_selector/2]).
-export([check_self/2, only_for_self_error/1, never_reaches_an_actor/1]).
-export([selectors/1, without_method/2]).
-export([arrived/2, ended/3, answered/2, intercept/3, arriving/0]).

%% Runs for every raw message to a `Server`, and nearly always finds nothing to do.
-compile({inline, [answered/2]}).

%% Set to the `source()` while the method of such a message runs.
-define(ARRIVING_KEY, '$bt_arriving').

%% A message to come: the entry's key, the selector and its arguments.
-type table() :: #{reference() => {Selector :: atom(), Args :: list()}}.
%% What sent the message that an actor handles: a timer, the end of an actor of
%% this class, its answer to the message `Asked`, or somebody with `!`.
-type source() ::
    later | {ended, Class :: atom()} | {answered, Class :: atom(), Asked :: atom()} | cast.
-export_type([table/0, source/0]).

-doc """
The selectors of the messages to come, sorted and each once, from another process's dictionary.
""".
-spec selectors([term()]) -> [atom()].
selectors(ProcDict) ->
    case lists:keyfind(?BT_WAITED_SELECTORS_KEY, 1, ProcDict) of
        {_, Counts} -> selectors_of(Counts);
        false -> []
    end.

-doc """
The actors of `Pids`, all of class `ClassName`, that wait for a message which the
class has no method for, each with those selectors. For a reload that removed the
method: the message will only be logged. None, if the class has a
`doesNotUnderstand:args:` of its own that gets it: an actor's dispatch runs no
inherited one. Reads one entry of each actor's dictionary, and asks no actor.
""".
-spec without_method(beamtalk_object_class:class_name(), [pid()]) -> [{pid(), [atom(), ...]}].
without_method(ClassName, Pids) ->
    Waiting = [
        {Pid, Missing}
     || Pid <- Pids,
        {ok, Counts} <- [beamtalk_process_dictionary:read(Pid, ?BT_WAITED_SELECTORS_KEY)],
        Missing <- [
            [
                Selector
             || Selector <- selectors_of(Counts),
                not beamtalk_dispatch:responds_to(Selector, ClassName)
            ]
        ],
        Missing =/= []
    ],
    case
        Waiting =/= [] andalso
            beamtalk_object_class:has_method_local(ClassName, 'doesNotUnderstand:args:')
    of
        true -> [];
        false -> Waiting
    end.

-spec selectors_of(#{atom() => pos_integer()}) -> [atom()].
selectors_of(Counts) -> lists:sort(maps:keys(Counts)).

-doc """
Send `Selector` with `Args` to the calling actor in `Ms` milliseconds. Answers
the entry's key, for `cancel/1`, and the Erlang timer. The caller has checked
that it runs in the actor (`beamtalk_timer:later/4`).
""".
-spec later(non_neg_integer(), atom(), list()) -> {reference(), TRef :: reference()}.
later(Ms, Selector, Args) ->
    Ref = make_ref(),
    TRef = erlang:send_after(Ms, self(), {?BT_LATER_TAG, Ref, Selector}),
    ok = add(Ref, Selector, Args),
    {Ref, TRef}.

-doc """
Take the entry `Ref` out, so that its message has no effect any more. `false`
if there was none: the message has come, or was cancelled before.
""".
-spec cancel(reference()) -> boolean().
cancel(Ref) ->
    take(Ref) =/= none.

-doc "Whether the message of the entry `Ref` is still to come.".
-spec is_waiting(reference()) -> boolean().
is_waiting(Ref) ->
    is_map_key(Ref, table()).

-doc """
`Self watch: Actor then: Selector`: send `Selector` to the calling actor when
`Actor` has ended, with `Actor` and an `ExitReason`. Answers the watch, for
`demonitor/1`.

The watch is on the process that `Actor` names now. If there is none, the
message comes at once. A name on another node is not looked up first, so this
never waits for that node. For an actor on this node an end from now on comes
with its real reason (`beamtalk_pid:monitor_established/2`).
""".
-spec watch(#beamtalk_object{}, term(), term()) -> reference().
watch(Self, Actor, Selector) ->
    ok = check_self(Self, 'watch:then:'),
    ok = check_ended_selector(Selector),
    Tag = {?BT_ENDED_TAG, Selector},
    Ref =
        case beamtalk_actor_send:receiver_process(Actor) of
            {ok, Pid, _Class, _Name} when Pid =:= self() ->
                form_error(
                    'watch:then:',
                    unsupported_operation,
                    <<"An actor can't watch itself: when it has ended, no method of it runs">>,
                    <<"Clean up in `terminate:`, or let another actor watch this one">>
                );
            {ok, Process, _Class, _Name} ->
                beamtalk_pid:monitor_established(Process, [{tag, Tag}]);
            {nobody, _Class, _Name} ->
                Gone = make_ref(),
                self() ! {Tag, Gone, process, Actor, noproc},
                Gone;
            not_an_actor ->
                form_error(
                    'watch:then:',
                    type_error,
                    <<"watch:then: takes an actor to watch">>,
                    <<"Give it the actor itself, not its Pid or its class">>
                )
        end,
    ok = add(Ref, Selector, [Actor]),
    Ref.

-spec check_ended_selector(term()) -> ok.
check_ended_selector(Selector) ->
    check_named_method(Selector, 2, #{
        method => 'watch:then:',
        with => <<"the actor that ended and an ExitReason">>,
        example => <<"#ended:reason:">>
    }).

-doc """
`Selector` is to get the answer and `Extra` more arguments: raise unless it is the
name of a method that takes them (`ask:then:`).
""".
-spec check_answer_selector(term(), non_neg_integer()) -> ok.
check_answer_selector(Selector, Extra) ->
    check_named_method(Selector, 1 + Extra, #{
        method => 'ask:then:',
        with =>
            case Extra of
                0 -> <<"the answer, a Result">>;
                _ -> <<"the answer, a Result, and those of `withArguments:`">>
            end,
        example =>
            case Extra of
                0 -> <<"#answered:">>;
                _ -> <<"#answered:for:">>
            end
    }).

%% The method that a message will come to, with `Count` arguments. A send that is
%% no method of the actor's own, such as `perform:withArguments:`, would take them
%% for something else.
-spec check_named_method(term(), pos_integer(), #{
    method := atom(), with := binary(), example := binary()
}) -> ok.
check_named_method(Selector, _Count, #{method := Method, example := Example}) when
    not is_atom(Selector)
->
    form_error(
        Method,
        type_error,
        <<"The message to send must be named by a Symbol">>,
        beamtalk_error:format_text("Name a method of this actor, such as ~ts", [Example])
    );
check_named_method(Selector, Count, #{method := Method, with := With, example := Example}) ->
    case beamtalk_class_builder:selector_arity(Selector) of
        Count ->
            case beamtalk_actor:is_restricted_or_perform(Selector) of
                false ->
                    ok;
                true ->
                    form_error(
                        Method,
                        unsupported_operation,
                        beamtalk_error:format_text("'~ts' can't be sent by `~ts`", [
                            Selector, Method
                        ]),
                        beamtalk_error:format_text(
                            "Name a method of this actor that takes ~ts", [With]
                        )
                    )
            end;
        Arity ->
            form_error(
                Method,
                arity_mismatch,
                beamtalk_error:format_text(
                    "#~ts takes ~B argument(s), but the message comes with ~B: ~ts",
                    [Selector, Arity, Count, With]
                ),
                beamtalk_error:format_text("Name a method that takes them, such as ~ts", [Example])
            )
    end.

-doc """
Whether no message `Selector` can be sent to an actor by name, whatever the actor: it
is only for an actor's own methods, a `perform:`, or compiled in place at a direct
send (`ifNotNil:`).
""".
-spec never_reaches_an_actor(atom()) -> boolean().
never_reaches_an_actor(Selector) ->
    lists:member(Selector, ['ifNotNil:', 'ifNil:ifNotNil:', 'ifNotNil:ifNil:']) orelse
        beamtalk_actor:is_restricted_or_perform(Selector).

-spec form_error(atom(), atom(), binary(), binary()) -> no_return().
form_error(Method, Kind, Message, Hint) ->
    Error = beamtalk_error:new(Kind, 'Actor', Method),
    beamtalk_error:raise(
        beamtalk_error:with_hint(beamtalk_error:with_message(Error, Message), Hint)
    ).

-doc """
The calling actor has sent `Request`, and `Selector` is to get the answer, followed
by `ExtraArgs`. `Call` is what the answer is read with. Answers the entry's key, for
`withdraw/2`.
""".
-spec asked(gen_server:request_id(), atom(), list(), beamtalk_pending_call:t()) -> reference().
asked(Request, Selector, ExtraArgs, Call) ->
    Ref = make_ref(),
    _ = put(?BT_QUESTIONS_KEY, gen_server:reqids_add(Request, {Ref, Call}, questions())),
    ok = add(Ref, Selector, ExtraArgs),
    Ref.

-doc """
Take the question `Request` with the entry `Ref` back. Its answer has no effect any
more, also if it is in the mailbox already. `false` if there was nothing to take
back: the answer has come, or this was called before.
""".
-spec withdraw(reference(), gen_server:request_id()) -> boolean().
withdraw(Ref, Request) ->
    case cancel(Ref) of
        true ->
            Others = [
                Question
             || {_, {Other, _}} = Question <- gen_server:reqids_to_list(questions()), Other =/= Ref
            ],
            ok = put_questions(
                lists:foldl(
                    fun({Id, Label}, Acc) -> gen_server:reqids_add(Id, Label, Acc) end,
                    gen_server:reqids_new(),
                    Others
                )
            ),
            _ = gen_server:receive_response(Request, 0),
            true;
        false ->
            false
    end.

-spec questions() -> gen_server:request_id_collection().
questions() ->
    case get(?BT_QUESTIONS_KEY) of
        undefined -> gen_server:reqids_new();
        Questions -> Questions
    end.

-spec put_questions(gen_server:request_id_collection()) -> ok.
put_questions(Questions) ->
    _ =
        case gen_server:reqids_size(Questions) of
            0 -> erase(?BT_QUESTIONS_KEY);
            _ -> put(?BT_QUESTIONS_KEY, Questions)
        end,
    ok.

-doc """
`Reference >> demonitor`. For a watch of this actor it is final: the entry goes,
and with it a notice that is in the mailbox already. For any other monitor it is
`erlang:demonitor/1`, after which a `'DOWN'` that has arrived still comes.

Only the process that monitors can end it.
""".
-spec demonitor(reference()) -> true.
demonitor(Ref) ->
    case take(Ref) of
        none -> demonitor_own(Ref);
        _Entry -> erlang:demonitor(Ref, [flush])
    end.

-spec demonitor_own(reference()) -> true.
demonitor_own(Ref) ->
    try
        erlang:demonitor(Ref)
    catch
        error:badarg ->
            Error = beamtalk_error:new(unsupported_operation, 'Reference', demonitor),
            beamtalk_error:raise(
                beamtalk_error:with_hint(
                    beamtalk_error:with_message(
                        Error, <<"Only the process that set up a monitor can end it">>
                    ),
                    <<"Send `demonitor` in a method of the actor that monitors">>
                )
            )
    end.

-doc """
Whether the caller is the actor `Self`, in a method of its own. `self` in a block
names the actor that wrote it, but the block may run in another process, whose
table and mailbox are not the actor's.
""".
-spec check_self(#beamtalk_object{}, atom()) -> ok.
check_self(#beamtalk_object{pid = Pid}, Selector) ->
    case Pid =:= self() andalso beamtalk_actor_state:installed() of
        true -> ok;
        false -> beamtalk_error:raise(only_for_self_error(Selector))
    end.

-doc "`Selector` was sent to an actor by somebody else, or outside its methods.".
-spec only_for_self_error(atom()) -> #beamtalk_error{}.
only_for_self_error(Selector) ->
    Error = beamtalk_error:new(unsupported_operation, 'Actor', Selector),
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            Error,
            beamtalk_error:format_text(
                "'~ts' is only for `self`, in a method of the actor itself", [Selector]
            )
        ),
        self_hint(Selector)
    ).

-spec self_hint(atom()) -> binary().
self_hint('after:') ->
    <<"In an actor write `(self after: 500) look`. Elsewhere use `Timer after: 500 do: [...]`">>;
self_hint('watch:then:') ->
    <<
        "In an actor write `self watch: job then: #ended:reason:`. Elsewhere use "
        "`job onExit: [:reason | ...]`"
    >>;
self_hint(_Ask) ->
    <<
        "In an actor write `(self ask: agent then: #answered:) run: prompt`. Elsewhere use "
        "an ordinary send"
    >>.

-doc """
What a `Server`'s `handle_info/2` asks first: the result of a message that this
module sent, or else what `beamtalk_actor_chain:linked_exit/3` answers.
""".
-spec intercept(term(), map(), beamtalk_object_class:class_name()) ->
    {noreply, map()}
    | {noreply, map(), term()}
    | {stop, term(), map()}
    | {hook, term(), term()}
    | pass.
intercept({?BT_LATER_TAG, Ref, _Selector}, State, _Class) when is_reference(Ref) ->
    arrived(Ref, State);
intercept({{?BT_ENDED_TAG, _Selector}, Ref, process, _, Reason}, State, _Class) when
    is_reference(Ref)
->
    ended(Ref, Reason, State);
intercept(Msg, State, Class) ->
    case answered(Msg, State) of
        pass -> beamtalk_actor_chain:linked_exit(Msg, State, Class);
        Result -> Result
    end.

-doc """
The message of the entry `Ref` is here: run its method as for a cast, in the
newest version of the actor's class. Dropped if it was cancelled.
""".
-spec arrived(reference(), map()) ->
    {noreply, map()} | {noreply, map(), term()} | {stop, term(), map()}.
arrived(Ref, State) ->
    case take(Ref) of
        {Selector, Args} -> run(later, Selector, Args, State);
        none -> {noreply, State}
    end.

-doc """
The actor of the watch `Ref` has ended with `Reason`: run the watch's method, as
`arrived/2` does. Dropped after `demonitor/1`.
""".
-spec ended(reference(), term(), map()) ->
    {noreply, map()} | {noreply, map(), term()} | {stop, term(), map()}.
ended(Ref, Reason, State) ->
    case take(Ref) of
        {Selector, [Actor]} ->
            Args = [Actor, beamtalk_exit_reason:from_term(Reason)],
            run({ended, element(2, Actor)}, Selector, Args, State);
        none ->
            {noreply, State}
    end.

-doc """
If `Msg` is the answer to a question of this actor, or the notice that the receiver
is gone: run the question's method with it, as `arrived/2` does. `pass` for any other
message.
""".
-spec answered(term(), map()) ->
    {noreply, map()} | {noreply, map(), term()} | {stop, term(), map()} | pass.
answered(Msg, State) ->
    case get(?BT_QUESTIONS_KEY) of
        undefined -> pass;
        Questions -> run_answer(gen_server:check_response(Msg, Questions, true), State)
    end.

-spec run_answer(term(), map()) ->
    {noreply, map()} | {noreply, map(), term()} | {stop, term(), map()} | pass.
run_answer({Response, {Ref, Call}, Others}, State) ->
    ok = put_questions(Others),
    #{class := Class, selector := Asked} = Call,
    {Selector, ExtraArgs} = take(Ref),
    Args = [beamtalk_pending_call:result(Call, Response) | ExtraArgs],
    run({answered, Class, Asked}, Selector, Args, State);
run_answer(_NoReply, _State) ->
    pass.

%% The empty context: neither a timer, a watch nor an answer carries the trace and the
%% session author of the message that set it. A timer that sets itself again
%% would carry them for ever.
-spec run(source(), atom(), list(), map()) ->
    {noreply, map()} | {noreply, map(), term()} | {stop, term(), map()}.
run(Source, Selector, Args, #{?BT_CLASS_MOD_KEY := Module} = State) ->
    _ = put(?ARRIVING_KEY, Source),
    Result = Module:handle_cast({cast, Selector, Args, #{}}, State),
    _ = erase(?ARRIVING_KEY),
    Result.

-doc "What sent the message that the calling actor handles.".
-spec arriving() -> source().
arriving() ->
    case get(?ARRIVING_KEY) of
        undefined -> cast;
        Source -> Source
    end.

%% Every entry goes in here and comes out in `take/1`, which keep the selectors in step.
-spec add(reference(), atom(), list()) -> ok.
add(Ref, Selector, Args) ->
    _ = put(?BT_WAITS_KEY, (table())#{Ref => {Selector, Args}}),
    _ = put(?BT_WAITED_SELECTORS_KEY, maps:update_with(Selector, fun(N) -> N + 1 end, 1, waited())),
    ok.

-spec take(reference()) -> {atom(), list()} | none.
take(Ref) ->
    case maps:take(Ref, table()) of
        {Entry, Rest} when map_size(Rest) =:= 0 ->
            _ = erase(?BT_WAITS_KEY),
            _ = erase(?BT_WAITED_SELECTORS_KEY),
            Entry;
        {{Selector, _Args} = Entry, Rest} ->
            _ = put(?BT_WAITS_KEY, Rest),
            Counts =
                case waited() of
                    #{Selector := 1} = Counts0 -> maps:remove(Selector, Counts0);
                    #{Selector := N} = Counts0 -> Counts0#{Selector := N - 1}
                end,
            _ = put(?BT_WAITED_SELECTORS_KEY, Counts),
            Entry;
        error ->
            none
    end.

-spec table() -> table().
table() ->
    case get(?BT_WAITS_KEY) of
        undefined -> #{};
        Table -> Table
    end.

-spec waited() -> #{atom() => pos_integer()}.
waited() ->
    case get(?BT_WAITED_SELECTORS_KEY) of
        undefined -> #{};
        Counts -> Counts
    end.
