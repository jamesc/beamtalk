%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(ptcost). -export([main/0]).
%% ns per persistent_term:get/2 of the keys the hot path reads, in this node
main() -> logger:set_primary_config(level, error), {ok,_}=application:ensure_all_started(beamtalk_stdlib),
  [code:ensure_loaded(list_to_atom(filename:basename(F, ".beam"))) || F <- lists:sort(filelib:wildcard(os:getenv("LOX_EBIN") ++ "/*.beam"))],
  P=lox_h:send('program:',[lox_h:src(15)]), lox_h:send('walker:',[P]), lox_h:send('vm:',[P]),
  Cs=['BinaryExpr','Token','CallExpr','LocalExpr','LiteralExpr','GlobalExpr','IfStmt','ReturnStmt','FunctionExpr','LoxFunction','LoxCell','Returned','Chunk','Frame','LoxClosure'],
  M=[{moved,C,t(list_to_atom("$bt_superclass_module:"++atom_to_list(C)))}||C<-Cs],
  H=[{chain,C,t({beamtalk_superclass_chain,C})}||C<-Cs],
  S=[{static,C,t(list_to_atom(atom_to_list(C)++" class static calls"))}||C<-['Operators','Frame','ProcessDictionary','Returned','LoxRuntimeError']],
  E=med([e(100000)||_<-lists:seq(1,9)]),
  [io:format("~p ~s~n",[K,[io_lib:format("~s ~.1f  ",[C,(T-E)]) || {_,C,T}<-L]])||{K,L}<-[{moved,M},{chain,H},{static,S}]], io:format("~p~n",[persistent_term:info()]), halt().
med(L)->lists:nth((length(L)+1) div 2,lists:sort(L)).
t(K)->med([begin T=erlang:monotonic_time(),l(100000,K),(erlang:monotonic_time()-T)/100000 end||_<-lists:seq(1,9)]).
e(N)->T=erlang:monotonic_time(),l0(N,x),(erlang:monotonic_time()-T)/N.
l(0,_)->ok; l(N,K)->persistent_term:get(K,undefined),l(N-1,K).
l0(0,_)->ok; l0(N,K)->l0(N-1,K).
