%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_sys).
-export([terminate/3]).

%% BT-6415: stand-in for `sys:terminate/3`, used by a *copy* of `beamtalk_stop` (see
%% build_stop.sh). The real one goes through `gen:call/4`, which uses `erlang:monitor/3`
%% (alias), a call Concuerror does not support for a finite timeout. This keeps the
%% shape that matters to `beamtalk_stop`: a monitor, a request, then the reply, the
%% target's death or the timeout, whichever comes first, with the same exit reasons.
%% It also records the reply tag so a test can tell a late reply (which the real call
%% drops, through its alias) from a stray one.
terminate(Pid, Reason, Timeout) ->
    Mref = erlang:monitor(process, Pid),
    Tag = make_ref(),
    put(cc_reply_tag, Tag),
    Pid ! {system, {self(), Tag}, {terminate, Reason}},
    receive
        {Tag, Reply} ->
            erlang:demonitor(Mref, [flush]),
            Reply;
        {'DOWN', Mref, _, _, Why} ->
            exit({Why, {sys, terminate, [Pid, Reason, Timeout]}})
    after Timeout ->
        erlang:demonitor(Mref, [flush]),
        exit({timeout, {sys, terminate, [Pid, Reason, Timeout]}})
    end.
