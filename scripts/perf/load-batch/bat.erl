%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% The prototype: copies without the hook, one atomic_load, register each, record the facts once.
-module(bat).
-export([main/0,rec/1]).
rec(F)->put(rec,[F|get(rec)]),ok.
re(T) when T=:={extfunc,beamtalk_class_assumptions,record,1}->{extfunc,bat,rec,1};re(T) when is_tuple(T)->list_to_tuple(re(tuple_to_list(T)));re([H|T])->[re(H)|re(T)];re(X)->X.
ms(F)->T0=erlang:monotonic_time(nanosecond),R=F(),{(erlang:monotonic_time(nanosecond)-T0)/1.0e6,R}.
strip(E,M)->{ok,M,{M,Ex,At,Fs,L}}=compile:file(filename:join(E,atom_to_list(M)),[from_core,to_asm,binary,no_copt,inline]),
  [{F,0}]=proplists:get_value(on_load,At),
  Fs1=re([{function,N,A,En,[I||I<-Is,I=/=on_load,element(1,{I})=/={on_load}]}||{function,N,A,En,Is}<-Fs]),
  {ok,M,B}=compile:forms({M,lists:usort([{F,0}|Ex]),lists:keydelete(on_load,1,At),Fs1,L},[from_asm,binary]),{M,B,F}.
main()->[E,NS,How]=init:get_plain_arguments(),N=list_to_integer(NS),code:add_patha(E),logger:set_primary_config(level,critical),
 {ok,_}=application:ensure_all_started(beamtalk_stdlib),_=application:load(pk),
 Ms=[list_to_atom("bt@pk@pk"++integer_to_list(I))||I<-lists:seq(0,N-1)],
 case How of
  "batch"->C=E++"/../nohook2.term",
   L=case file:read_file(C) of {ok,Bn}->binary_to_term(Bn);_->X=[strip(E,M)||M<-Ms],ok=file:write_file(C,term_to_binary(X)),X end,
   {T1,ok}=ms(fun()->code:atomic_load([{M,atom_to_list(M),B}||{M,B,_}<-L]) end),
   put(rec,[]),{T2,_}=ms(fun()->[M:F()||{M,_,F}<-L] end),{T3,_}=ms(fun()->beamtalk_class_assumptions:record(lists:append(lists:reverse(get(rec)))) end),
   G=[X||{X,_}<-code:all_loaded(),lists:prefix("bt_class_guard@",atom_to_list(X))],
   {ok,Row}=beamtalk_class_metadata:lookup_module(list_to_atom("Pk"++integer_to_list(N-1))),
   io:format("batch load ~.1f register ~.1f facts ~.1f total ~.1f guards ~p changed ~p ~p~n",[T1,T2,T3,T1+T2+T3,length(G),length([X||X<-G,X:changed()]),Row]);
  "single"->{T,_}=ms(fun()->[{module,_}=code:ensure_loaded(M)||M<-Ms] end),io:format("single total ~.1f~n",[T]);
  "read"->{T,_}=ms(fun()->[{ok,_}=file:read_file(filename:join(E,atom_to_list(M)++".beam"))||M<-Ms] end),{P,_}=ms(fun()->code:prepare_loading([{M,"x",element(2,file:read_file(filename:join(E,atom_to_list(M)++".beam")))}||M<-lists:sublist(Ms,1)]) end),io:format("read ~.1f prepare1 ~.1f~n",[T,P])
 end,halt().
