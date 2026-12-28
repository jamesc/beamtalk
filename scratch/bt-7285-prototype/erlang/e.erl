%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(e). -behaviour(gen_server).
-export([main/0,init/1,handle_call/3,handle_cast/2,handle_info/2,st/0]).
%% asker and receiver in one module; the asker keeps a labelled request collection
st()->{ok,P}=gen_server:start(?MODULE,r,[]),P.
init(I)->{ok,I}.
handle_call(now,_,S)->{reply,yes,S};
handle_call(stopping,_,S)->{stop,normal,bye,S};
handle_call(twice,F,S)->gen_server:reply(F,one),gen_server:reply(F,two),{noreply,S};
handle_call(park,F,_)->{noreply,F};
handle_call(got,_,S)->{reply,{lists:reverse(erase(l())),gen_server:reqids_size(c())},S};
handle_call({ask,P,Q,L},_,S)->put(c,gen_server:send_request(P,Q,L,c())),{reply,ok,S,hibernate}.
handle_cast(go,F)->gen_server:reply(F,late),{noreply,F}.
handle_info(M,S)->
 case gen_server:check_response(M,c(),true) of
  {R,L,C}->put(c,C),put(l(),[{L,R}|erlang:get(l())]);
  _->put(l(),[{no_entry}|erlang:get(l())]) end,{noreply,S,hibernate}.
l()->case erlang:get(l) of undefined->put(l,[]);_->ok end,l.
c()->case erlang:get(c) of undefined->gen_server:reqids_new();C->C end.
main()->
 {ok,Pr,N}=peer:start(#{name=>peer:random_name(),connection=>standard_io,args=>["-pa","."]}),
 A=st(),P=rpc:call(N,?MODULE,st,[]),
 T=fun(W,Pid,Q,F)->ok=gen_server:call(A,{ask,Pid,Q,W}),timer:sleep(60),F(),timer:sleep(150),io:format("~p~n",[{W,gen_server:call(A,got)}]) end,
 O=fun()->ok end,
 T(answers,P,now,O),T(twice,P,twice,O),
 T(stopping,rpc:call(N,?MODULE,st,[]),stopping,O),
 T(cut_then_late,P,park,fun()->erlang:disconnect_node(N),timer:sleep(50),pong=net_adm:ping(N),gen_server:cast(P,go) end),
 T(dies,P,park,fun()->exit(P,kill) end),
 T(dead,P,now,O),
 [T({local_twice,I},st(),twice,O)||I<-[1,2]],
 peer:stop(Pr),timer:sleep(100),T(no_node,{x,N},now,O).
