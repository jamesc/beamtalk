%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% Time of a load by its position in the package (`curve`), or an eprof profile (`prof`).
-module(ldp).
-export([main/0]).
now_us()->erlang:monotonic_time(nanosecond)/1000.
%% cost of a load by position, by process, and of the parts
main()->
 [E,NS,Mode]=init:get_plain_arguments(), N=list_to_integer(NS), code:add_patha(E),
 logger:set_primary_config(level,critical),{ok,_}=application:ensure_all_started(beamtalk_stdlib),_=application:load(pk),
 Ms=[list_to_atom("bt@pk@pk"++integer_to_list(I))||I<-lists:seq(0,N-1)],
 case Mode of
  "curve"-> B=N div 10,
    lists:foldl(fun(K,_)->L=lists:sublist(Ms,K*B+1,B),T0=now_us(),[{module,_}=code:ensure_loaded(M)||M<-L],io:format("~6b: ~7.1f us a class~n",[(K+1)*B,(now_us()-T0)/B]) end,0,lists:seq(0,9));
  "prof"-> Pre=list_to_integer(os:getenv("PRE","0")),{A,Rest}=lists:split(Pre,Ms),[code:ensure_loaded(M)||M<-A],
    Reg=whereis(beamtalk_class_registrar), CS=whereis(code_server),
    eprof:start(), {ok,_}=eprof:profile([Reg,CS],fun()->[code:ensure_loaded(M)||M<-Rest] end,{'_','_','_'},[{set_on_spawn,true}]),
    eprof:analyze(total,[{sort,time},{filter,[{time,float(list_to_integer(os:getenv("MINT","20000")))}]}])
 end, halt().
