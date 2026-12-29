%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_test_load).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
The load of the project's tests that belongs to the workspace, and not to the one who asked for it
(BT-7374): it goes on when the page that started it is closed, and every page can see how far it is
and stop it. There is one at a time.

It is a sync with tests like any other (`beamtalk_workspace_project_sync`). It runs in a process of
its own, which asks this one before each file. `stop/1` lets the file that is being loaded finish
and leaves the others, which the next load takes up. So what is loaded is always a whole class.

`start/3` answers what is known of the load at once. `known/0` has it later, also after the end,
until the next one starts.
""".

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, start/3, stop/1, known/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).
%% Run by the process that loads
-export([work/1]).

-export_type([load/0]).

-type load() :: #{
    %% The id that the client gave it.
    run := binary(),
    %% What is loaded: all tests, or what one test class needs.
    'of' := all | binary(),
    %% `stopped` when files were left because of `stop/1`, `failed` when nothing was loaded
    %% because of `result`, or it broke off because of `reason`.
    state := starting | compiling | loading | finished | stopped | failed,
    %% Of the files that are to be compiled, or loaded, now.
    done := non_neg_integer(),
    total := non_neg_integer(),
    %% `stop/1` was called, and it is not over yet.
    stopping := boolean(),
    result => beamtalk_repl_ops:op_result(),
    reason => term()
}.

-type work() :: fun(
    (beamtalk_workspace_project_sync:progress()) -> {
        beamtalk_repl_ops:op_result(), Left :: non_neg_integer()
    }
).

-record(state, {
    load = none :: none | load(),
    worker = none :: none | {pid(), reference()}
}).

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Start `Work` as the load of `Of` with the id `Run`, unless one is under way. Answers that one, or the
new one. `stopped` when `cancel-tests` came first: it records its stop before it calls `stop/1`, so
one of the two sees the other (`beamtalk_repl_test_runs`, "Stop before start").
""".
-spec start(binary(), all | binary(), work()) -> load() | stopped.
start(Run, Of, Work) ->
    Marked = beamtalk_refactor_support:keep_save_mark(fun() -> Work(fun progress/3) end),
    gen_server:call(?MODULE, {start, Run, Of, Marked}).

-doc "Stop the load with this id after the file it is at. Answers whether it is under way.".
-spec stop(binary()) -> boolean().
stop(Run) ->
    try
        gen_server:call(?MODULE, {stop, Run})
    catch
        exit:{noproc, _} -> false
    end.

-doc "The load that is under way, or else the last one.".
-spec known() -> none | load().
known() ->
    gen_server:call(?MODULE, known).

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    {ok, #state{}}.

handle_call({start, Run, Of, Work}, _From, #state{worker = none} = State) ->
    case beamtalk_repl_test_stops:consume(Run) of
        true ->
            {reply, stopped, State};
        false ->
            Load = #{
                run => Run, 'of' => Of, state => starting, done => 0, total => 0, stopping => false
            },
            Worker = spawn_monitor(?MODULE, work, [Work]),
            {reply, Load, State#state{load = Load, worker = Worker}}
    end;
handle_call({start, _Run, _Of, _Work}, _From, #state{load = Load} = State) ->
    {reply, Load, State};
handle_call({stop, Run}, _From, #state{load = #{run := Run} = Load, worker = {_, _}} = State) ->
    {reply, true, State#state{load = Load#{stopping := true}}};
handle_call({stop, _Run}, _From, State) ->
    {reply, false, State};
handle_call({progress, What, Done, Total}, {Pid, _}, #state{worker = {Pid, _}} = State) ->
    #state{load = #{stopping := Stopping} = Load} = State,
    Answer =
        case Stopping of
            true -> stop;
            false -> continue
        end,
    {reply, Answer, State#state{load = Load#{state := What, done := Done, total := Total}}};
handle_call(known, _From, #state{load = Load} = State) ->
    {reply, Load, State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({'DOWN', Ref, process, Pid, Reason}, #state{worker = {Pid, Ref}, load = Load} = State) ->
    Ended =
        case Reason of
            {answer, {error, _} = Error, _} ->
                Load#{state := failed, result => Error};
            {answer, Result, Left} when Left > 0 ->
                Load#{state := stopped, result => Result};
            {answer, Result, 0} ->
                Load#{state := finished, result => Result};
            _ ->
                ?LOG_ERROR(
                    "Loading the project's tests failed: ~ts",
                    [beamtalk_error:format_text("~0tp", [Reason])]
                ),
                Load#{state := failed, reason => Reason}
        end,
    {noreply, State#state{load = Ended#{stopping := false}, worker = none}};
handle_info(_Info, State) ->
    {noreply, State}.

%%====================================================================
%% The process of the load
%%====================================================================

-doc false.
%% Its answer is the reason it ends with. When this server is gone it ends before the next file.
-spec work(fun(() -> {beamtalk_repl_ops:op_result(), non_neg_integer()})) -> no_return().
work(Work) ->
    beamtalk_logging_config:set_domain(runtime),
    {Result, Left} = Work(),
    exit({answer, Result, Left}).

-spec progress(compiling | loading, non_neg_integer(), pos_integer()) -> continue | stop.
progress(What, Done, Total) ->
    gen_server:call(?MODULE, {progress, What, Done, Total}).
