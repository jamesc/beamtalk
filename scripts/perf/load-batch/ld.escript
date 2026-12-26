#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% Start of the runtime, load of the package, memory and guards.
t(F)->T0=erlang:monotonic_time(nanosecond),F(),(erlang:monotonic_time(nanosecond)-T0)/1.0e6.
main([Libs,E,NS])->N=list_to_integer(NS),
 [code:add_patha(D)||D<-filelib:wildcard(Libs++"/*/ebin")++[E]], logger:set_primary_config(level,error),
 St=t(fun()->{ok,_}=application:ensure_all_started(beamtalk_stdlib) end), M0=erlang:memory(total),C0=erlang:memory(code),
 _=application:load(pk), L=t(fun()->[{module,_}=code:ensure_loaded(list_to_atom("bt@pk@pk"++integer_to_list(I)))||I<-lists:seq(0,N-1)] end),
 [erlang:garbage_collect(P)||P<-processes()], M1=erlang:memory(total),C1=erlang:memory(code),
 G=[X||{X,_}<-code:all_loaded(),lists:prefix("bt_class_guard@",atom_to_list(X))],
 io:format("start ~.1f load ~.1f mem ~.1f code ~.1f guards ~p changed ~p~n",[St,L,(M1-M0)/1048576,(C1-C0)/1048576,length(G),length([X||X<-G,X:changed()])]).
