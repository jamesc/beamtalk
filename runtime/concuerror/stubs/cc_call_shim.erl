%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_call_shim).
%% gen_server:call/2 minus erlang:monitor/3 (unsupported by Concuerror): the same
%% monitor / request / reply-or-DOWN protocol on a plain tag.
-export([call/2]).
call(Name, Req) ->
    case whereis(Name) of
        undefined ->
            exit({noproc, {gen_server, call, [Name, Req]}});
        Pid ->
            Mon = monitor(process, Pid),
            Tag = make_ref(),
            Pid ! {'$gen_call', {self(), Tag}, Req},
            receive
                {Tag, Reply} ->
                    demonitor(Mon, [flush]),
                    Reply;
                {'DOWN', Mon, process, Pid, Reason} ->
                    exit({Reason, {gen_server, call, [Name, Req]}})
            end
    end.
