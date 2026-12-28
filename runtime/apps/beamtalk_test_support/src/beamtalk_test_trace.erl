%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_trace).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit fixture: observe which functions a piece of code calls, without
timing.

A process never receives trace messages for its own events, so the code under
test runs in a spawned worker traced by the test process. `calls_during/2`
returns the worker's result and the `{Module, Function}` calls it made to the
watched functions, in call order. The worker's exit is the end marker, so the
list is complete when the call returns: nothing is polled or slept on.

`file_operations/1` observes in the same way what a piece of code asks of the file system,
itself or through the node's file server.
""".

-export([calls_during/2, file_operations/1]).

-doc """
Run `Fun` in a traced worker and return `{Result, Calls}`: `Fun`'s result and
the `{Module, Function, Args}` of each call it made to a function in
`Watched` (a list of `{Module, Function, Arity}`), in order. Trace patterns
are removed before returning. A crash in `Fun` is re-raised in the caller.
""".
-spec calls_during(fun(() -> term()), [{module(), atom(), arity()}]) ->
    {term(), [{module(), atom(), [term()]}]}.
calls_during(Fun, Watched) ->
    {Result, Calls} = calls_during(Fun, Watched, []),
    {Result, [Call || {_Pid, Call} <- Calls]}.

-doc """
Run `Fun` in a traced worker and return `{Result, Operations}`: each file operation that
`Fun` caused, in order, as `{Name, Path, Way}`. `Name` is the operation of `prim_file`, such
as `read_info`, `Path` its first argument that is a name (`undefined` without one), and
`Way` is `server` if it went through the node's one file server, which serves everybody in
turn, else `raw`. Counts too what others ask of the file server meanwhile: leave out paths
that have nothing to do with the test.
""".
-spec file_operations(fun(() -> T)) ->
    {T, [{atom(), file:filename_all() | undefined, raw | server}]}.
file_operations(Fun) ->
    Watched = [
        {prim_file, F, A}
     || {F, A} <- prim_file:module_info(functions), is_file_operation(atom_to_list(F))
    ],
    Server = whereis(file_server_2),
    {Result, Calls} = calls_during(Fun, Watched, [Server]),
    {Result, [
        {
            list_to_atom(lists:sublist(atom_to_list(F), length(atom_to_list(F)) - 4)),
            path_of(Args),
            case Pid of
                Server -> server;
                _ -> raw
            end
        }
     || {Pid, {_, F, Args}} <- Calls
    ]}.

%% What `prim_file` asks of the system: each is a native function.
is_file_operation(Function) ->
    lists:suffix("_nif", Function).

%% A name is encoded for the system, with a zero at its end.
path_of([Name | _]) when is_binary(Name) ->
    Zero =
        case os:type() of
            {win32, _} -> 2;
            _ -> 1
        end,
    prim_file:internal_native2name(binary:part(Name, 0, byte_size(Name) - Zero));
path_of(_) ->
    undefined.

%% `calls_during/2` that also sees the calls of the processes `Others`, and tells whose
%% each call is.
calls_during(Fun, Watched, Others) ->
    Self = self(),
    Worker = spawn(fun() ->
        receive
            go -> ok
        end,
        Result =
            try
                {ok, Fun()}
            catch
                Class:Reason:Stack -> {raised, Class, Reason, Stack}
            end,
        Self ! {?MODULE, self(), Result}
    end),
    Ref = erlang:monitor(process, Worker),
    [1 = erlang:trace(Pid, true, [call, {tracer, Self}]) || Pid <- [Worker | Others]],
    [_ = erlang:trace_pattern(MFA, true, [local]) || MFA <- Watched],
    Worker ! go,
    Result =
        receive
            {?MODULE, Worker, R} -> R
        end,
    receive
        {'DOWN', Ref, process, Worker, _} -> ok
    end,
    [_ = erlang:trace_pattern(MFA, false, [local]) || MFA <- Watched],
    [ok = untrace(Pid) || Pid <- Others],
    Calls = drain([]),
    case Result of
        {ok, Value} -> {Value, Calls};
        {raised, C, Rs, St} -> erlang:raise(C, Rs, St)
    end.

%% Returns when all trace messages of `Pid` have been delivered.
untrace(Pid) ->
    1 = erlang:trace(Pid, false, [call]),
    Ref = erlang:trace_delivered(Pid),
    receive
        {trace_delivered, Pid, Ref} -> ok
    end.

%% All trace messages are already in the mailbox: the worker is dead, and trace
%% delivery from one process is ordered ahead of its exit.
drain(Acc) ->
    receive
        {trace, Pid, call, {M, F, Args}} -> drain([{Pid, {M, F, Args}} | Acc])
    after 0 -> lists:reverse(Acc)
    end.
