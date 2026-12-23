%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(bench2).
-compile(export_all).
main([K0,N0]) -> K=list_to_atom(K0), N=list_to_integer(N0), rand:seed(exsss,{1,2,3}),
  E=bench:elems(K,N), Old=beamtalk_set:from_list(E), New=proto:from_list(E), M=maps:get(elements,New),
  R=max(1,min(100000,400000 div N)), G=fun(F)->bench:t(F,R) end,
  Nop=fun(_)->ok end,
  Work=fun(X)-> put(acc, erlang:phash2(X) bxor get(acc)), erlang:iolist_size(io_lib:write(X)) end, put(acc,0),
  Uns=fun(B)-> maps:foreach(fun(X,_)->B(X) end, M) end,
  Q=lists:sublist(E,16),
  io:format("~-5s ~7w | noop old ~10.2f sorted ~10.2f unsorted ~10.2f | work old ~10.2f sorted ~10.2f unsorted ~10.2f | includes old ~8.3f map ~6.3f | add old ~8.2f map ~6.2f (us)~n",
   [K,N|[X/1000||X<-[G(fun()->beamtalk_set:do(Old,Nop) end),G(fun()->proto:do(New,Nop) end),G(fun()->Uns(Nop) end),
    G(fun()->beamtalk_set:do(Old,Work) end),G(fun()->proto:do(New,Work) end),G(fun()->Uns(Work) end),
    G(fun()->[beamtalk_set:includes(Old,X)||X<-Q] end)/length(Q),G(fun()->[proto:includes(New,X)||X<-Q] end)/length(Q),
    G(fun()->beamtalk_set:add(Old,zzz) end),G(fun()->proto:add(New,zzz) end)]]]).
