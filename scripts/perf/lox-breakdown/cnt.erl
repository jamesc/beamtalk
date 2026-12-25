%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(cnt). -export([main/0]).
main() ->
    logger:set_primary_config(level, error), {ok,_}=application:ensure_all_started(beamtalk_stdlib),
    [code:ensure_loaded(list_to_atom(filename:basename(F, ".beam"))) || F <- filelib:wildcard(os:getenv("LOX_EBIN") ++ "/*.beam")],
    N=18, C=lox_h:calls(N), P=lox_h:send('program:',[lox_h:src(N)]),
    [begin
       Go=fun()->case W of evm->lox_fib:vm(18.0);ewalker->lox_fib:walker(18.0);_->lox_h:send(W,[P]) end end,
       spawn(Go), timer:sleep(300),
       Pid=spawn(fun()->receive go->Go(),receive stop->ok end end end),
       erlang:trace_pattern({'_','_','_'},true,[call_count]), 
       erlang:trace_pattern({'_','_','_'},true,[call_count,local]),
       erlang:trace(Pid,true,[call]), Pid!go, timer:sleep(3000),
       erlang:trace_pattern({'_','_','_'},pause,[call_count,local]),
       io:format("== ~p~n",[W]),
       R=[{X/C,M,F,A}||{M,_}<-code:all_loaded(),{F,A}<-(catch M:module_info(functions)), {call_count,X}<-[catch erlang:trace_info({M,F,A},call_count)],is_integer(X),X/C>0.3],
       BI=[{X/C,M,F,A}||{M,F,A}<-[{persistent_term,get,2},{persistent_term,get,1},{erlang,get,1},{maps,get,3},{maps,get,2},{erlang,put,2},{erlang,tuple_size,1},{erlang,element,2}],{call_count,X}<-[catch erlang:trace_info({M,F,A},call_count)],is_integer(X),X/C>0.1],
       [io:format("~7.2f ~s:~s/~p~n",[X,M,F,A])||{X,M,F,A}<-lists:reverse(lists:usort(R++BI))],
       erlang:trace_pattern({'_','_','_'},false,[call_count,local]), Pid!stop end
     ||W<-['vm:','walker:',evm,ewalker]], halt().
