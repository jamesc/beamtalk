%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(bt7285).
-export([ask/4, watch/2, later/3, cancel/1, route/1, size/0, native/0, init/1, handle_call/3, handle_cast/2, handle_info/2]).
%% table: '$bt_waiting' => #{Ref => {Sel,Args} | {watch,Sel,Actor}}, '$bt_asked' => reqid collection
w() -> case get('$bt_waiting') of undefined -> #{}; M -> M end.
c() -> case get('$bt_asked') of undefined -> gen_server:reqids_new(); C -> C end.
size() -> maps:size(w()) + gen_server:reqids_size(c()).
take(Ref) -> case maps:take(Ref, w()) of error -> none; {E, M} -> put('$bt_waiting', M), E end.
ask(Actor, Sel, Args, {Then, Extra}) ->
    P = pid(Actor), Req = beamtalk_actor_send:call_request(P, Sel, Args, #{}),
    Id = make_ref(),
    put('$bt_asked', gen_server:send_request(P, Req, {Id, Then, Extra, Sel, P}, c())), {ask, Id}.
watch(Actor, Then) ->
    M = erlang:monitor(process, pid(Actor)), put('$bt_waiting', (w())#{M => {watch, Then, Actor}}), {watch, M}.
later(Ms, Sel, Args) ->
    R = make_ref(), put('$bt_waiting', (w())#{R => {Sel, Args}}),
    {later, erlang:send_after(Ms, self(), {'$bt_later', R, Sel}), R}.
cancel({ask, Id}) ->
    {Mine, Rest} = lists:partition(fun({_, L}) -> element(1, L) =:= Id end, gen_server:reqids_to_list(c())),
    put('$bt_asked', lists:foldl(fun({Q, L}, A) -> gen_server:reqids_add(Q, L, A) end, gen_server:reqids_new(), Rest)),
    [gen_server:receive_response(Q, 0) || {Q, _} <- Mine], Mine =/= [];
cancel({watch, M}) -> E = take(M), erlang:demonitor(M, [flush]), E =/= none;
cancel({later, T, R}) -> E = take(R), erlang:cancel_timer(T, [{async, true}, {info, false}]), E =/= none.
route({'$bt_later', R, _}) -> case take(R) of none -> drop; E -> E end;
route({'DOWN', M, process, _, Reason} = Msg) ->
    case take(M) of none -> reply(Msg); {watch, Then, A} -> {Then, [A, Reason]} end;
route(Msg) -> reply(Msg).
reply(Msg) ->
    case gen_server:check_response(Msg, c(), true) of
        no_request -> pass; no_reply -> pass;
        {Resp, {_, Then, Extra, Sel, P}, C} ->
            put('$bt_asked', C),
            V = case Resp of
                {error, {R, _}} -> {error, {died, R}};
                {reply, Reply} -> try {ok, beamtalk_actor_send:read_reply(P, Reply, Sel, 'Actor')}
                    catch K:E:S -> {error, beamtalk_exception_handler:ensure_wrapped(K, E, S)} end
            end,
            {Then, [beamtalk_result:from_tagged_tuple(V) | Extra]}
    end.
pid(P) when is_pid(P) -> P;
pid(O) -> element(4, O).
native() -> {ok, P} = gen_server:start(?MODULE, [], []), P.
init(_) -> {ok, none}.
handle_call({stopping, _, _}, _F, S) -> {stop, normal, {ok, last}, S};
handle_call({slow, _, _}, From, S) -> spawn(fun() -> timer:sleep(50), gen_server:reply(From, {ok, slowly}) end), {noreply, S};
handle_call({Sel, Args, _}, _F, S) -> {reply, {ok, {Sel, Args}}, S}.
handle_cast(_, S) -> {noreply, S}.
handle_info(_, S) -> {noreply, S}.
