%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_registrations).

%%% **DDD Context:** Test Support Context

-moduledoc """
Counts how often a class or a protocol is registered, in whichever process it
happens: a module's `-on_load` runs in a process of the code server.
""".

-export([count/2]).

-doc """
Run `Fun`. Answers its result and how many times the class or protocol `Name` was
registered meanwhile (`beamtalk_class_builder:register/1`,
`beamtalk_protocol_registry:register_protocol/1`).
""".
-spec count(atom(), fun(() -> Result)) -> {Result, non_neg_integer()}.
count(Name, Fun) ->
    Collector = spawn_link(fun() -> collect(0) end),
    Session = trace:session_create(?MODULE, Collector, []),
    try
        _ = trace:process(Session, all, true, [call]),
        trace_calls(Session, beamtalk_class_builder, register, #{className => Name}),
        trace_calls(Session, beamtalk_protocol_registry, register_protocol, #{name => Name}),
        Result = Fun(),
        Delivered = trace:delivered(Session, all),
        receive
            {trace_delivered, all, Delivered} -> ok
        end,
        Collector ! {report, self()},
        receive
            {Collector, Count} -> {Result, Count}
        end
    after
        true = trace:session_destroy(Session)
    end.

-spec trace_calls(trace:session(), module(), atom(), map()) -> ok.
trace_calls(Session, Module, Function, #{} = Match) ->
    {module, Module} = code:ensure_loaded(Module),
    [{Key, Name}] = maps:to_list(Match),
    Spec = [{['$1'], [{'=:=', {map_get, Key, '$1'}, {const, Name}}], []}],
    1 = trace:function(Session, {Module, Function, 1}, Spec, [local]),
    ok.

-spec collect(non_neg_integer()) -> ok.
collect(Count) ->
    receive
        {trace, _Pid, call, _MFA} ->
            collect(Count + 1);
        {report, Caller} ->
            Caller ! {self(), Count},
            ok
    end.
