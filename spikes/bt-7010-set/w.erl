%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(w).
-compile(export_all).
-define(H(X),erlang:phash2(X,16#100000000)).
%% find X1=/=X2 with the same hash after Prefix, wrapped by F
coll(F,N)->coll(F,N,#{},1000).
coll(_,N,_,I) when I>N->none;
coll(F,N,M,I)->H=?H(F(I)),case M of #{H:=J}->{J,I};_->coll(F,N,M#{H=>I},I+1) end.
%% multicollision on lists / tuples / binaries, by blocks: choose pair P1 so F([P])equal; test extension
multi(Name,Wrap)->
 case coll(fun(I)->Wrap([I]) end,400000) of none->io:format("~s: no pair in 400000~n",[Name]);
 {A,B}->Ok=lists:all(fun(R)->?H(Wrap([A,R]))=:=?H(Wrap([B,R])) end,[1,77,foo]),Ok2=lists:all(fun(R)->?H(Wrap([R,A]))=:=?H(Wrap([R,B])) end,[1,77,foo]),
  io:format("~s: pair ~p, survives a suffix ~p, a prefix ~p~n",[Name,{A,B},Ok,Ok2]) end.
chain(Wrap,Dir,K)->chain(Wrap,Dir,K,[[]]).
chain(_,_,0,Acc)->Acc;
chain(W,Dir,K,[H|_]=Acc)->Ext=fun(L,X)->case Dir of suffix->L++[X];prefix->[X|L] end end,
 case coll(fun(I)->W(Ext(H,I)) end,600000) of {A,B}->chain(W,Dir,K-1,[Ext(L,X)||L<-Acc,X<-[A,B]]);none->Acc end.
tm(F)->{T,R}=timer:tc(F),{T/1000,R}.
main()->
 T=fun list_to_tuple/1,I=fun(L)->L end,Bn=fun(L)->list_to_binary([<<X:64>>||X<-L]) end,
 multi("list",I),multi("tuple",T),multi("binary 64-bit blocks",Bn),
 [begin {Ms,Ls0}=tm(fun()->chain(W,D,12) end),Ls=lists:usort([W(L)||L<-Ls0]),io:format("crafted ~s ~s: ~p elements, ~p distinct hashes, biggest group ~p, found in ~.1f ms~n",[Nm,D,length(Ls),length(lists:usort([?H(X)||X<-Ls])),lists:max(maps:values(lists:foldl(fun(X,M)->maps:update_with(?H(X),fun(V)->V+1 end,1,M) end,#{},Ls))),Ms]),
   case length(Ls)>500 of true->S=treap_r:from_list(Ls),Mx=hyb_32:from_list(Ls),io:format("  treap depth ~p (balanced random ~p); includes ~.2f us, add ~.2f us, map includes ~.3f us~n",[treap_r:depth(S),treap_r:depth(treap_r:from_list(lists:seq(1,length(Ls)))),
     b3:t(fun()->treap_r:includes(S,lists:last(Ls)) end)/1000,b3:t(fun()->treap_r:add(S,{zz,1}) end)/1000,b3:t(fun()->hyb_32:includes(Mx,lists:last(Ls)) end)/1000]);_->ok end end||{Nm,W}<-[{"list",I},{"tuple",T}],D<-[suffix,prefix]],
 N=100000,E=bench:shuffle(b3:el(atom,N)),L=lists:seq(1,N),
 [begin {TB,S}=tm(fun()->M:from_list(E) end),{TD,_}=tm(fun()->M:do(S,fun(_)->ok end) end),{TI,_}=tm(fun()->M:union(S,M:from_list(L)) end),
  io:format("100000 atoms ~w: withAll ~.1f ms, do ~.2f ms, union(+build) ~.1f ms, includes ~.2f us, add ~.2f us, words ~p, depth ~p~n",[M,TB,TD,TI,b3:t(fun()->M:includes(S,hd(E)) end)/1000,b3:t(fun()->M:add(S,zzz) end)/1000,erts_debug:flat_size(S),try M:depth(S) catch _:_->'-' end]) end||M<-[beamtalk_set,hyb_32,treap_s,treap_r]],
 {T3,B}=tm(fun()->treap_bad:from_list(L) end),{T4,_}=tm(fun()->treap_bad:do(B,fun(_)->ok end) end),{T5,_}=tm(fun()->treap_bad:add(B,N+1) end),{T6,_}=tm(fun()->[treap_bad:union(B,B),term_to_binary(B),B=:=treap_bad:from_list(L),erlang:phash2(B)] end),
 io:format("all hashes equal, 100000: depth ~p build ~.1f do ~.1f add last ~.1f union+ext+eq+hash ~.1f ms; heap ~p MB~n",[treap_bad:depth(B),T3,T4,T5,T6,element(2,process_info(self(),total_heap_size))*8 div 1000000]),
 P=self(),R=make_ref(),{H1,H2}={?H(P),?H(R)},
 {ok,_,Nd}=(fun()->os:cmd("epmd -daemon"),{ok,_}=net_kernel:start([w1,shortnames]),peer:start(#{name=>w2}) end)(),
 F=fun(X)->erlang:phash2(X,16#100000000) end,_=F,
 io:format("pid/ref hash: before distribution ~p, now ~p, on another node ~p~n",[{H1,H2},{?H(P),?H(R)},{rpc:call(Nd,erlang,phash2,[P,16#100000000]),rpc:call(Nd,erlang,phash2,[R,16#100000000])}]),
 [io:format("~w: ~0p~n",[M,M:from_list([c,a,b,d])])||M<-[beamtalk_set,hyb_0,treap_s,treap_r]],
 [io:format("~w ~~p of 100: ~p bytes~n",[M,iolist_size(io_lib:format("~p",[M:from_list(lists:sublist(E,100))]))])||M<-[beamtalk_set,hyb_0,treap_s,treap_r]].
