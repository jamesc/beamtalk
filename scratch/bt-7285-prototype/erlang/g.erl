%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(g).
-export([main/0,init/1,handle_call/3,handle_cast/2,handle_info/2]).
init(_)->put(secret,arg),{ok,s}.
handle_call(Q,F,S)->case Q of twice->gen_server:reply(F,a),gen_server:reply(F,b);_->ok end,{noreply,S}.
handle_cast(_,S)->{noreply,S}. handle_info(_,S)->{noreply,S}.
fl()->receive X->[X|fl()] after 100->[] end.
main()->{ok,P}=gen_server:start(?MODULE,[],[]),
 {status,_,_,[PD|_]}=sys:get_status(P),io:format("status pdict secret: ~p~n",[lists:keyfind(secret,1,PD)]),
 Id=gen_server:send_request(P,twice),C=gen_server:reqids_add(Id,lbl,gen_server:reqids_new()),
 receive M->io:format("1st ~p~n",[element(1,gen_server:check_response(M,C,true))]) end,io:format("then ~p~n",[fl()]),
 I2=gen_server:send_request(P,twice),timer:sleep(50),io:format("cancel ~p left ~p~n",[gen_server:receive_response(I2,0),fl()]),
 Own=erlang:monitor(process,P),W=erlang:monitor(process,P,[{tag,{'$bt_watch',ended}}]),W2=erlang:monitor(process,P,[{tag,{'$bt_watch',ended}}]),
 exit(P,kill),timer:sleep(50),erlang:demonitor(W2,[flush]),io:format("own ~p watch ~p got ~p~n",[Own,W,fl()]).
