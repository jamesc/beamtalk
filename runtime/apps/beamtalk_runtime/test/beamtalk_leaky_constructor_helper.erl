%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_leaky_constructor_helper).

%%% **DDD Context:** Object System Context

-moduledoc """
A compiled class module for the tests of the constructor check (ADR 0167 §4): `new/0` leaves
one resource of each kind with the process that runs it, and is checked as codegen checks a
constructor. Answers that process.
""".

-export([new/0]).

new() ->
    Before = beamtalk_constructor_check:snapshot(),
    _ = ets:new(?MODULE, []),
    {ok, _} = gen_udp:open(0),
    _ = erlang:monitor(process, whereis(kernel_sup)),
    ok = beamtalk_constructor_check:check(?MODULE, new, Before, nil),
    self().
