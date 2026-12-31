%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_test_runs).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
The test runs that belong to the workspace, and not to the one who asked for them (BT-7497). A run
goes on when nobody waits for it, tells how far it is, and its result stays: that of the last
`?MAX_RUNS` can be asked for, by any client, by the run's number.

What runs the tests is not known here. `start/1` gets `work`, which a process of its own runs, and
which tells what is done through the listener it is given (`beamtalk_test_case:listener()`). It runs
under a client's `run` id (`beamtalk_repl_test_runs`), so `cancel-tests` stops it as it does any
other run.

Several requests can want the same run. Each can have an owner, the process that serves the client's
connection. The run is stopped when the last request has left it (`leave/1`) or lost its owner. A
request without an owner wants the run to go on: then nobody's leaving stops it, but `cancel-tests`
does. Classes that run already are not started a second time: who asks for the same gets the run that
goes on, and who asks for them with other options is refused. A run ends with this server too, as
nobody could stop it or read its result then.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([start_link/0, start/1, leave/1, wait/2, known/0, subscribe/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-export_type([run/0, plan/0, program/0, work/0]).

-define(MAX_RUNS, 10).
%% Nobody waits longer for one answer.
-define(MAX_WAIT_MS, 3_600_000).

%% The tests that are to run, by class.
-type plan() :: #{Class :: binary() => [Selector :: binary()]}.
%% Where the tests run: in the workspace, or in a program of their own (`beamtalk_workspace_test_node`).
-type program() :: running | own.
-type work() :: fun((beamtalk_test_case:listener()) -> beamtalk_repl_ops:op_result()).

-type run() :: #{
    number := pos_integer(),
    %% The id that the client gave it.
    run := binary(),
    'of' := all | [binary()],
    program := program(),
    planned := non_neg_integer(),
    state := running | finished | stopped | failed,
    %% Milliseconds so far, or that it took.
    elapsed := non_neg_integer(),
    %% What is known of it: all of the result, or the tests that ended until now.
    result := beamtalk_test_runner:test_result(),
    %% The classes of which all tests have ended, in this order.
    classes_ended := [binary()],
    error => #beamtalk_error{}
}.

%% A request with an owner: its name, and the monitor of that process. One process can have several.
-type owner() :: {Name :: binary(), Monitor :: reference()}.

-record(run, {
    number :: pos_integer(),
    run :: binary(),
    'of' :: all | [binary()],
    plan :: plan(),
    options :: map(),
    program :: program(),
    began :: integer(),
    state = running :: running | finished | stopped | failed,
    worker :: undefined | {pid(), reference()},
    %% Under which names clients asked for it: `run`, and that of each who joined.
    names :: [binary()],
    owners = [] :: [owner()],
    %% Somebody asked for it without an owner.
    stays = false :: boolean(),
    waiting = [] :: [{gen_server:from(), reference()}],
    %% The tests that ended, by class, the newest first. Not used after the end.
    ended = #{} :: #{binary() => [map()]},
    %% The newest first.
    classes_ended = [] :: [binary()],
    elapsed = 0 :: non_neg_integer(),
    result :: undefined | beamtalk_test_runner:test_result(),
    error :: undefined | #beamtalk_error{}
}).

%% The runs, the newest first.
-record(state, {
    next = 1 :: pos_integer(),
    runs = [] :: [#run{}],
    subscribers = #{} :: #{pid() => reference()}
}).

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Start a run, and answer it at once. `already` with the one that is under way when it has the same
classes, `options` and `program`, and `refused` when it differs in one of the last two. `owner` is the process it ends with,
unless others want it too.
""".
-spec start(#{
    run := binary(),
    'of' := all | [binary()],
    plan := plan(),
    work := work(),
    options => map(),
    %% `running` if it isn't given.
    program => program(),
    owner => pid()
}) -> {started | already, run()} | {refused, #beamtalk_error{}}.
start(#{work := Work, run := Run} = Asked) ->
    Server = whereis(?MODULE),
    %% The caller's marks go with it (`beamtalk_repl_test_runs`).
    Marked = beamtalk_refactor_support:keep_save_mark(fun() ->
        Worker = self(),
        ok = beamtalk_repl_test_runs:end_with(Server),
        Listener = fun(News) -> Server ! {news, Worker, News} end,
        Server ! {answer, Worker, beamtalk_repl_test_runs:run(Run, fun() -> Work(Listener) end)},
        ok
    end),
    gen_server:call(?MODULE, {start, Asked#{work := Marked}}).

-doc """
The request with the name `Name` doesn't want its run any more. `{left, true}` when that stops the
run, and `unknown` when there is none with this name.
""".
-spec leave(binary()) -> {left, boolean()} | unknown.
leave(Name) ->
    case whereis(?MODULE) of
        undefined -> unknown;
        Server -> gen_server:call(Server, {leave, Name})
    end.

-doc "The run with this number when it is over, or as it is after `Ms` milliseconds.".
-spec wait(pos_integer(), non_neg_integer()) -> none | run().
wait(Number, Ms) ->
    gen_server:call(?MODULE, {wait, Number, min(Ms, ?MAX_WAIT_MS)}, infinity).

-doc "The last runs, the newest first.".
-spec known() -> [run()].
known() ->
    gen_server:call(?MODULE, known).

-doc """
Send `Subscriber` the message `{beamtalk_test_run_started, Number}` for each run that starts. To
subscribe again changes nothing. The subscription ends with the subscriber, and without a word when
this process ends, as the runs do.
""".
-spec subscribe(pid()) -> ok.
subscribe(Subscriber) when is_pid(Subscriber) ->
    gen_server:cast(?MODULE, {subscribe, Subscriber}).

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    {ok, #state{}}.

handle_call({start, #{plan := Plan} = Asked}, _From, #state{runs = Runs} = State) ->
    Options = maps:get(options, Asked, #{}),
    Program = maps:get(program, Asked, running),
    case [Run || #run{state = running, plan = P} = Run <- Runs, same_classes(P, Plan)] of
        [#run{options = Options, program = Program} = Run | _] ->
            Joined = joined(Asked, Run),
            {reply, {already, told(Joined)}, put_run(Joined, State)};
        [#run{number = Number} | _] ->
            {reply, {refused, other_options_error(Number)}, State};
        [] ->
            #{work := Work} = Asked,
            case beamtalk_late_spawn:attempt(fun() -> spawn_monitor(Work) end) of
                {ok, Worker} ->
                    {Run, Added} = add_run(Asked, Options, Worker, State),
                    Started = {beamtalk_test_run_started, Run#run.number},
                    _ = [Pid ! Started || Pid <- maps:keys(State#state.subscribers)],
                    {reply, {started, told(Run)}, Added};
                system_limit ->
                    NoRoom = beamtalk_late_spawn:no_room_error('TestRunner', test),
                    {reply, {refused, NoRoom}, State}
            end
    end;
handle_call({leave, Name}, _From, #state{runs = Runs} = State) ->
    case [Run || #run{names = Names} = Run <- Runs, lists:member(Name, Names)] of
        [Run | _] ->
            {Stopped, Left} = without(named(Name, Run), Run),
            {reply, {left, Stopped}, put_run(Left, State)};
        [] ->
            {reply, unknown, State}
    end;
handle_call({wait, Number, Ms}, From, #state{runs = Runs} = State) ->
    case lists:keyfind(Number, #run.number, Runs) of
        false ->
            {reply, none, State};
        #run{state = running, waiting = Waiting} = Run when Ms > 0 ->
            Timer = erlang:start_timer(Ms, self(), {waited, Number}),
            {noreply, put_run(Run#run{waiting = [{From, Timer} | Waiting]}, State)};
        Run ->
            {reply, told(Run), State}
    end;
handle_call(known, _From, #state{runs = Runs} = State) ->
    {reply, [told(Run) || Run <- Runs], State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({subscribe, Pid}, #state{subscribers = Subscribers} = State) when
    not is_map_key(Pid, Subscribers)
->
    {noreply, State#state{subscribers = Subscribers#{Pid => monitor(process, Pid)}}};
handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({news, Worker, News}, #state{runs = Runs} = State) ->
    case [Run || #run{worker = {Pid, _}} = Run <- Runs, Pid =:= Worker] of
        [Run] -> {noreply, put_run(heard(News, Run), State)};
        [] -> {noreply, State}
    end;
handle_info({answer, Worker, Answer}, #state{runs = Runs} = State) ->
    case [Run || #run{state = running, worker = {Pid, _}} = Run <- Runs, Pid =:= Worker] of
        [Run] -> {noreply, put_run(over({answer, Answer}, Run), State)};
        [] -> {noreply, State}
    end;
handle_info({timeout, Timer, {waited, Number}}, #state{runs = Runs} = State) ->
    case lists:keyfind(Number, #run.number, Runs) of
        #run{waiting = Waiting} = Run ->
            {Now, Later} = lists:partition(fun({_From, T}) -> T =:= Timer end, Waiting),
            _ = [gen_server:reply(From, told(Run)) || {From, _} <- Now],
            {noreply, put_run(Run#run{waiting = Later}, State)};
        false ->
            {noreply, State}
    end;
handle_info({'DOWN', Ref, process, Pid, _Reason}, #state{subscribers = Subscribers} = State) when
    map_get(Pid, Subscribers) =:= Ref
->
    {noreply, State#state{subscribers = maps:remove(Pid, Subscribers)}};
handle_info({'DOWN', Ref, process, Pid, Reason}, #state{runs = Runs} = State) ->
    case [Run || #run{state = running} = Run <- Runs, concerns(Ref, Run)] of
        [#run{worker = {Pid, Ref}} = Run] ->
            {noreply, put_run(over(Reason, Run), State)};
        [Run] ->
            {_, Left} = without([lists:keyfind(Ref, 2, Run#run.owners)], Run),
            {noreply, put_run(Left, State)};
        [] ->
            {noreply, State}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

%%====================================================================
%% Internals
%%====================================================================

-spec add_run(map(), map(), {pid(), reference()}, #state{}) -> {#run{}, #state{}}.
add_run(Asked, Options, Worker, #state{runs = Runs, next = Next} = State) ->
    #{run := Id, 'of' := Of, plan := Plan} = Asked,
    Run = #run{
        number = Next,
        run = Id,
        names = [Id],
        'of' = Of,
        plan = Plan,
        options = Options,
        program = maps:get(program, Asked, running),
        began = now_ms(),
        worker = Worker
    },
    Owned = with_owner(Asked, Run),
    {Owned, State#state{next = Next + 1, runs = kept([Owned | Runs])}}.

%% A client asks for a run that goes on. It may have left again already: its `cancel-tests` can come
%% first, as it does for a run that starts (`beamtalk_repl_test_runs`, "Stop before start").
-spec joined(map(), #run{}) -> #run{}.
joined(#{run := Name} = Asked, #run{names = Names} = Run) ->
    Joined = with_owner(Asked, Run#run{names = [Name | Names]}),
    case beamtalk_repl_test_stops:consume(Name) of
        true -> element(2, without(named(Name, Joined), Joined));
        false -> Joined
    end.

-spec with_owner(map(), #run{}) -> #run{}.
with_owner(#{owner := Owner, run := Name}, #run{owners = Owners} = Run) ->
    Run#run{owners = [{Name, monitor(process, Owner)} | Owners]};
with_owner(#{}, Run) ->
    Run#run{stays = true}.

%% The run without these owners. When they were the last ones, that stops the run.
-spec without([owner()], #run{}) -> {boolean(), #run{}}.
without([], Run) ->
    {false, Run};
without(Gone, #run{owners = Owners, stays = Stays, worker = Worker} = Run) ->
    _ = [demonitor(Ref, [flush]) || {_, Ref} <- Gone],
    Left = Run#run{owners = Owners -- Gone},
    case Left#run.owners =:= [] andalso not Stays of
        true ->
            {Pid, Monitor} = Worker,
            demonitor(Monitor, [flush]),
            %% What it runs ends with it (`beamtalk_repl_test_runs`, "Not orphaned").
            exit(Pid, kill),
            {true, over(killed, Left)};
        false ->
            {false, Left}
    end.

-spec named(binary(), #run{}) -> [owner()].
named(Name, #run{owners = Owners}) ->
    [Owner || {Of, _} = Owner <- Owners, Of =:= Name].

-spec other_options_error(pos_integer()) -> #beamtalk_error{}.
other_options_error(Number) ->
    Text = integer_to_binary(Number),
    beamtalk_repl_errors:make(
        tests_running,
        'TestRunner',
        <<"These tests are running with other options, as run ", Text/binary>>,
        <<"Wait for its end, or stop it.">>
    ).

-spec concerns(reference(), #run{}) -> boolean().
concerns(Ref, #run{owners = Owners, worker = {_, Worker}}) ->
    Ref =:= Worker orelse lists:keymember(Ref, 2, Owners).

%% All that run, and the last ones.
-spec kept([#run{}]) -> [#run{}].
kept(Runs) ->
    {First, Rest} = lists:split(min(?MAX_RUNS, length(Runs)), Runs),
    First ++ [Run || #run{state = running} = Run <- Rest].

-spec put_run(#run{}, #state{}) -> #state{}.
put_run(#run{number = Number} = Run, #state{runs = Runs} = State) ->
    State#state{runs = lists:keyreplace(Number, #run.number, Runs, Run)}.

%% Without classes there is nothing that could run twice.
-spec same_classes(plan(), plan()) -> boolean().
same_classes(One, _Other) when map_size(One) =:= 0 -> false;
same_classes(One, Other) -> lists:sort(maps:keys(One)) =:= lists:sort(maps:keys(Other)).

-spec heard(beamtalk_test_case:news(), #run{}) -> #run{}.
heard({test, Test}, #run{ended = Ended} = Run) ->
    Class = class_of(Test),
    Run#run{ended = Ended#{Class => [Test | maps:get(Class, Ended, [])]}};
heard({class, Name, Tests}, #run{ended = Ended, classes_ended = Classes} = Run) ->
    Class = atom_to_binary(Name),
    Run#run{ended = Ended#{Class => lists:reverse(Tests)}, classes_ended = [Class | Classes]}.

-spec class_of(map()) -> binary().
class_of(#{class := Class}) -> atom_to_binary(Class).

%% The worker has ended because of `Reason`.
-spec over(term(), #run{}) -> #run{}.
over(Reason, #run{owners = Owners, waiting = Waiting, run = Id} = Run) ->
    _ = [demonitor(Ref, [flush]) || {_, Ref} <- Owners],
    Partly = Run#run{elapsed = elapsed(Run), result = so_far(Run)},
    Over =
        case Reason of
            {answer, {test_results, Result}} ->
                Partly#run{state = finished, result = Result};
            {answer, {error, #beamtalk_error{kind = interrupted}}} ->
                Partly#run{state = stopped};
            {answer, {error, #beamtalk_error{} = Error}} ->
                Partly#run{state = failed, error = Error};
            killed ->
                Partly#run{state = stopped};
            _ ->
                Text = beamtalk_error:format_text("Test run failed: ~tp", [Reason]),
                ?LOG_ERROR("test run ~ts: ~ts", [Id, Text]),
                Error = beamtalk_repl_errors:make(runtime_error, 'TestRunner', Text),
                Partly#run{state = failed, error = Error}
        end,
    _ = [
        begin
            _ = erlang:cancel_timer(Timer),
            gen_server:reply(From, told(Over))
        end
     || {From, Timer} <- Waiting
    ],
    Over#run{worker = undefined, owners = [], waiting = [], ended = #{}}.

-spec told(#run{}) -> run().
told(#run{number = Number, run = Id, 'of' = Of, plan = Plan, state = State} = Run) ->
    Told = #{
        program => Run#run.program,
        number => Number,
        run => Id,
        'of' => Of,
        planned => lists:sum([length(Tests) || Tests <- maps:values(Plan)]),
        state => State,
        elapsed => elapsed(Run),
        result => so_far(Run),
        classes_ended => lists:reverse(Run#run.classes_ended)
    },
    case Run#run.error of
        undefined -> Told;
        Error -> Told#{error => Error}
    end.

-spec elapsed(#run{}) -> non_neg_integer().
elapsed(#run{worker = undefined, elapsed = Elapsed}) -> Elapsed;
elapsed(#run{began = Began}) -> now_ms() - Began.

-spec so_far(#run{}) -> beamtalk_test_runner:test_result().
so_far(#run{result = undefined, ended = Ended} = Run) ->
    Tests = lists:append([lists:reverse(T) || {_Class, T} <- lists:sort(maps:to_list(Ended))]),
    beamtalk_test_runner:result_of(Tests, elapsed(Run) / 1000);
so_far(#run{result = Result}) ->
    Result.

-spec now_ms() -> integer().
now_ms() -> erlang:monotonic_time(millisecond).
