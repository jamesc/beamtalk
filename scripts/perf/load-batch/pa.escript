#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% `file`: ensure_loaded; `bin`: from memory; `count`: calls of the guard module.
main([Libs,E,NS,How])->N=list_to_integer(NS),[code:add_patha(D)||D<-filelib:wildcard(Libs++"/*/ebin")++[E]],logger:set_primary_config(level,critical),
 T=fun(F)->T0=erlang:monotonic_time(nanosecond),F(),(erlang:monotonic_time(nanosecond)-T0)/1.0e6 end,{ok,_}=application:ensure_all_started(beamtalk_stdlib),_=application:load(pk),
 Ms=[list_to_atom("bt@pk@pk"++integer_to_list(I))||I<-lists:seq(0,N-1)],Bs=[{M,element(2,file:read_file(filename:join(E,atom_to_list(M)++".beam")))}||M<-Ms],
 case How of "count"->code:ensure_loaded(beamtalk_class_guard),[erlang:trace_pattern(P,true,[call_count])||P<-[{code,atomic_load,1},{beamtalk_class_guard,'_','_'}]];_->ok end,
 W=T(fun()->case How of "bin"->[code:load_binary(M,"x",B)||{M,B}<-Bs];_->[code:ensure_loaded(M)||M<-Ms] end end),
 io:format("~s ~.1f ms~n",[How,W]),
 How=:="count" andalso [io:format("  ~p ~p~n",[P,C])||P<-[{code,atomic_load,1}|[{beamtalk_class_guard,F,A}||{F,A}<-beamtalk_class_guard:module_info(functions)]],{call_count,C}<-[erlang:trace_info(P,call_count)],is_integer(C),C>0].
