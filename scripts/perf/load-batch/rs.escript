#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% Calls and own time of the parts of registration.
main([Libs,E,NS])->N=list_to_integer(NS),[code:add_patha(D)||D<-filelib:wildcard(Libs++"/*/ebin")++[E]],logger:set_primary_config(level,critical),
 T=fun(F)->T0=erlang:monotonic_time(nanosecond),F(),(erlang:monotonic_time(nanosecond)-T0)/1.0e6 end,{ok,_}=application:ensure_all_started(beamtalk_stdlib),_=application:load(pk),
 [erlang:trace_pattern({M,F,A},true,[call_time])||{M,F,A}<-[{persistent_term,put,2},{persistent_term,erase,1},{beamtalk_class_assumptions,record,1},{beamtalk_class_builder,register,1},{code,atomic_load,1}]],erlang:trace(all,true,[call]),
 W=T(fun()->[code:ensure_loaded(list_to_atom("bt@pk@pk"++integer_to_list(I)))||I<-lists:seq(0,N-1)] end),
 io:format("total ~.1f ms~n",[W]),[case erlang:trace_info(X,call_time) of {_,L} when is_list(L)->io:format("  ~p: ~p calls, own time ~.1f ms~n",[X,lists:sum([C||{_,C,_,_}<-L]),float(lists:sum([Se*1000+U/1000||{_,_,Se,U}<-L]))]);_->ok end||X<-[{persistent_term,put,2},{persistent_term,erase,1},{beamtalk_class_builder,register,1},{beamtalk_class_assumptions,record,1},{code,atomic_load,1}]].
