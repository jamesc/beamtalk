%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_running).

%%% **DDD Context:** Workspace Context

-moduledoc """
What runs in this workspace, for the list and the overview of the IDE's Inspector (BT-7572):
the actors, the supervisors above them, and which of them need a look.

## Nobody is asked

One reading goes over the processes of the node with `erlang:process_info/2`. Whose child a
process is stands in its own dictionary: `proc_lib` puts the one that started it first in
`'$ancestors'`. So no supervisor gets a message, unlike in a snapshot of
`beamtalk_process_navigation`, which waits for each of them and leaves out the children of one
that has many. A child that is between two starts has no process and is not listed, nor is a
worker that wasn't started through `proc_lib` and is no actor.

The runtime does this work only when it is asked.

## Rows

With the scope `default`: the project's actors, the project's supervisors with all that is
below them, and every other supervisor that stands above one of these. With `system`: every
actor, every supervisor and every child of one, the runtime's own too.

A row's `parent` is the supervisor that started it, as `pid_text`, and `null` if none did. The
order of the rows means nothing.

## What needs a look

An actor that has messages waiting (`waits`), and one that answers the same call for longer than
`?LONG_CALL_MS` (`long`): that is when a send gives up that sets no limit of its own.

An actor that takes its messages as they come has one for a moment as well, so it is looked at
twice, `?LOOK_AGAIN_MS` apart. What an actor does while nothing waits for it, such as to wait for
a connection, a port or a timer, is no sign of anything.

`doing` and `place` say what an actor does that isn't waiting for a message. `place` is the
innermost method of the project in its stack, and `null` if there is none.

## From one reading to the next

How long something takes, and who works the most, is known from two readings. Nothing is kept
here in between: a reading answers with `seen`, and who reads again hands it back (`read/2`).
So nothing is measured while nobody looks.

`for_ms` says for how long the actor has been in the same call as far as was seen, and
`at_least` that it was in it already at the first reading. It is the same call if the actor still
answers the same one, and in a cast or a timer if it is in the same method and has not run since.
One that runs all the while in a cast can't be told from one that takes a cast after the other,
nor can one that is woken by many messages, so for these the time begins anew.

`busiest` has the actors that worked the most since the last reading, each with its share of all
the reductions of the node. What native code does, and what other programs do for an actor, is
no work of it.
""".

-export([read/1, read/2, with_process/1]).
-export_type([running/0, row/0, seen/0]).

-define(LOOK_AGAIN_MS, 50).
-define(MOST, 5).
%% What `gen_server:call/2`, and so a send, waits for an answer.
-define(LONG_CALL_MS, 5000).
%% The work is measured over no less than this, and not over a pause in which nobody looked.
-define(SHORTEST_MS, 1000).
-define(LONGEST_MS, 90000).
%% What an actor that stands still does all the same, in reductions: one each time that it is
%% looked at, and up to nine for a message that arrives, as that wakes it. All of it has to stay
%% well below what the shortest method of an actor takes with its cast, which is about 48.
-define(LOOKED_AT, 8).
-define(WOKEN, 9).
-define(WOKEN_AT_MOST, 27).

-type row() :: #{
    pid := pid(),
    pid_text := binary(),
    kind := actor | supervisor | process,
    parent := binary() | null,
    %% The class, or `null` for what is not Beamtalk's; `module` says then what it runs.
    class := atom() | null,
    module := atom(),
    %% What it is registered as, unless that is only its module.
    name := binary() | null,
    %% Only of an actor.
    system => boolean(),
    spawned_at => integer() | null,
    queue_depth => non_neg_integer(),
    doing => binary() | null,
    place => beamtalk_actor_crash:place() | null,
    memory => non_neg_integer(),
    waits => boolean(),
    for_ms => non_neg_integer() | null,
    at_least => boolean(),
    long => boolean()
}.
-type running() :: #{
    rows := [row()],
    %% Of the project's actors, whatever the scope: how many, their memory in bytes, and
    %% the `pid_text` of those that need a look and of those that use the most memory.
    actors := non_neg_integer(),
    memory := non_neg_integer(),
    look := [binary()],
    most_memory := [binary()],
    %% Of the project's actors those that worked the most in the last `over_ms`, which is
    %% `null` at a first reading.
    busiest := [#{pid_text := binary(), percent := pos_integer()}],
    over_ms := pos_integer() | null,
    seen := seen()
}.

-type call() :: #{
    %% The call that it answers, or else where it is and what it had done and got by then.
    in := {call, integer()} | {at, term(), non_neg_integer(), non_neg_integer()},
    since := integer(),
    at_least := boolean()
}.
-type work() :: #{
    at := integer(),
    all := non_neg_integer(),
    of_actor := #{pid() => non_neg_integer()}
}.
%% What a reading leaves for the next one. Of use to this node only.
-opaque seen() :: #{
    node := term(),
    calls := #{pid() => call()},
    work := work(),
    busiest := [map()],
    over_ms := pos_integer() | null
}.

%% What is read of every process of the node.
-type process() :: #{
    parent := pid() | undefined,
    initial := term(),
    name := atom() | undefined
}.
-type processes() :: #{pid() => process()}.

-doc "What runs now.".
-spec read(default | system) -> running().
read(Scope) ->
    read(Scope, none).

-doc "What runs now, with what has changed since the reading that answered `Seen0`.".
-spec read(default | system, seen() | none) -> running().
read(Scope, Seen0) ->
    Now = erlang:monotonic_time(millisecond),
    {All0, _} = erlang:statistics(reductions),
    Seen = seen_here(Seen0),
    Processes = scan(),
    All = beamtalk_workspace_actors:list(),
    Measured = look_again([measured(Actor) || #{system := false} = Actor <- All]),
    Calls = calls(Measured, Seen, Now),
    Work = work(Measured, All0, Now, Seen),
    Own = [public(in_call(Actor, Calls, Now)) || Actor <- Measured],
    Actors =
        case Scope of
            default -> Own;
            system -> Own ++ [with_process(Actor) || #{system := true} = Actor <- All]
        end,
    ByPid = #{Pid => Actor || #{pid := Pid} = Actor <- Actors},
    Listed = listed(Scope, maps:keys(ByPid), Processes),
    #{
        rows => [row(Pid, ByPid, Listed, Processes) || Pid <- maps:keys(Listed)],
        actors => length(Own),
        memory => lists:sum([Memory || #{memory := Memory} <- Own]),
        look => [
            text(Pid)
         || #{pid := Pid} <-
                most(queue_depth, [Actor || #{waits := true} = Actor <- Own]) ++
                    most(for_ms, [Actor || #{waits := false, long := true} = Actor <- Own])
        ],
        most_memory => [
            text(Pid)
         || #{pid := Pid} <- lists:sublist(most(memory, Own), ?MOST)
        ],
        busiest => maps:get(busiest, Work),
        over_ms => maps:get(over_ms, Work),
        seen => Work#{node => erlang:system_info(creation), calls => Calls}
    }.

-doc """
An actor with what its process does. `pid_text` is the pid as this node prints it, which a client
attached over distribution can't make of the live pid. `queue_depth` is how many messages wait
for the actor, and `doing` the function that it runs or waits in (`gen:do_call/4`), or `null`
while it only waits for a message.
""".
-spec with_process(map()) -> map().
with_process(#{pid := Pid} = Actor) ->
    {Depth, Doing} =
        case erlang:process_info(Pid, [message_queue_len, current_function]) of
            [{message_queue_len, Len}, {current_function, Function}] -> {Len, doing(Function)};
            undefined -> {0, null}
        end,
    Actor#{pid_text => text(Pid), queue_depth => Depth, doing => Doing}.

%% A process's status does not tell: an actor that waits for the answer of another
%% one is `waiting` as well, but takes no message. A `native:` actor may be a
%% `gen_statem`, which waits in `loop_receive` before OTP 28.
-spec doing(term()) -> binary() | null.
doing({Behaviour, Loop, _}) when
    (Behaviour =:= gen_server orelse Behaviour =:= gen_statem) andalso
        (Loop =:= loop orelse Loop =:= loop_receive orelse
            Loop =:= loop_hibernate orelse Loop =:= loop_wakeup)
->
    null;
doing({erlang, hibernate, _}) ->
    null;
doing(Function) ->
    beamtalk_log_format:format_mfa_or(Function, null).

%%% What an actor of the project does and uses

-spec measured(map()) -> map().
measured(#{pid := Pid} = Actor0) ->
    Actor = with_process(Actor0),
    Activity =
        case beamtalk_runtime_api:actor_activity(Pid) of
            gone -> #{memory => 0, reductions => 0, call => none};
            Known -> Known
        end,
    maps:merge(Actor#{place => place(Actor), waits => false}, Activity).

%% Without what only the next reading needs.
-spec public(map()) -> map().
public(Actor) ->
    maps:without([reductions, call], Actor).

%% Nobody needs the stack of an actor that waits for a message.
-spec place(map()) -> beamtalk_actor_crash:place() | null.
place(#{doing := null}) ->
    null;
place(#{pid := Pid}) ->
    case beamtalk_runtime_api:method_in_stack(info(Pid, current_stacktrace, [])) of
        nil -> null;
        Place -> Place
    end.

-spec look_again([map()]) -> [map()].
look_again(Actors) ->
    case [Actor || #{queue_depth := Depth} = Actor <- Actors, Depth > 0] of
        [] ->
            Actors;
        _ ->
            timer:sleep(?LOOK_AGAIN_MS),
            [still(Actor) || Actor <- Actors]
    end.

-spec still(map()) -> map().
still(#{queue_depth := 0} = Actor) ->
    Actor;
still(#{pid := Pid} = Actor) ->
    Depth = info(Pid, message_queue_len, 0),
    Actor#{queue_depth := Depth, waits := Depth > 0}.

%%% From one reading to the next

%% What was seen before this node was started says nothing about it.
-spec seen_here(seen() | none) -> seen() | none.
seen_here(#{node := Node} = Seen) ->
    case erlang:system_info(creation) of
        Node -> Seen;
        _ -> none
    end;
seen_here(none) ->
    none.

-spec calls([map()], seen() | none, integer()) -> #{pid() => call()}.
calls(Actors, Seen, Now) ->
    Before =
        case Seen of
            none -> #{};
            #{calls := Calls} -> Calls
        end,
    #{
        Pid => call(Actor, Before, Seen =:= none, Now)
     || #{pid := Pid} = Actor <- Actors, in(Actor) =/= idle
    }.

-spec call(map(), #{pid() => call()}, boolean(), integer()) -> call().
call(#{pid := Pid} = Actor, Before, First, Now) ->
    In = in(Actor),
    case Before of
        #{Pid := #{in := Was} = Call} ->
            case same(Was, In) of
                true -> Call#{in := In};
                false -> #{in => In, since => Now, at_least => false}
            end;
        _ ->
            #{in => In, since => Now, at_least => First}
    end.

-spec in(map()) -> idle | {call, integer()} | {at, term(), non_neg_integer(), non_neg_integer()}.
in(#{doing := null}) ->
    idle;
in(#{call := none, doing := Doing, place := Place, reductions := Reductions, queue_depth := Depth}) ->
    {at, {Doing, Place}, Reductions, Depth};
in(#{call := Call}) ->
    {call, Call}.

-spec same(term(), term()) -> boolean().
same({at, At, Then, Had}, {at, At, Now, Has}) ->
    Now - Then =< ?LOOKED_AT + min(?WOKEN * max(Has - Had, 0), ?WOKEN_AT_MOST);
same(Was, Is) ->
    Was =:= Is.

-spec in_call(map(), #{pid() => call()}, integer()) -> map().
in_call(#{pid := Pid} = Actor, Calls, Now) ->
    case Calls of
        #{Pid := #{in := In, since := Since, at_least := AtLeast}} ->
            For = Now - Since,
            Actor#{
                for_ms => For,
                at_least => AtLeast,
                long => element(1, In) =:= call andalso For >= ?LONG_CALL_MS
            };
        _ ->
            Actor#{for_ms => null, at_least => false, long => false}
    end.

-spec work([map()], non_neg_integer(), integer(), seen() | none) -> map().
work(Actors, All, Now, Seen) ->
    Work = #{
        at => Now, all => All, of_actor => #{P => R || #{pid := P, reductions := R} <- Actors}
    },
    case Seen of
        #{work := #{at := At}} when Now - At < ?SHORTEST_MS ->
            maps:with([work, busiest, over_ms], Seen);
        #{work := #{at := At, all := AllThen, of_actor := Then}} when Now - At =< ?LONGEST_MS ->
            Whole = max(All - AllThen, 1),
            Shares = [
                #{pid_text => text(Pid), percent => min(100, (Reductions - Before) * 100 div Whole)}
             || #{pid := Pid, reductions := Reductions} <- Actors,
                %% One that was started since has done all of it since.
                Before <- [maps:get(Pid, Then, 0)]
            ],
            Busiest = most(percent, [Share || #{percent := Percent} = Share <- Shares, Percent > 0]),
            #{work => Work, busiest => lists:sublist(Busiest, ?MOST), over_ms => Now - At};
        _ ->
            #{work => Work, busiest => [], over_ms => null}
    end.

-spec most(memory | queue_depth | for_ms | percent, [map()]) -> [map()].
most(Key, Actors) ->
    lists:sort(fun(#{Key := A}, #{Key := B}) -> A >= B end, Actors).

-spec info(pid(), message_queue_len | current_stacktrace, Default) -> term() | Default.
info(Pid, Item, Default) ->
    case erlang:process_info(Pid, Item) of
        {Item, Value} -> Value;
        undefined -> Default
    end.

%%% Who is whose child

-spec scan() -> processes().
scan() ->
    #{Pid => Process || Pid <- erlang:processes(), Process <- [process(Pid)], Process =/= gone}.

-spec process(pid()) -> process() | gone.
process(Pid) ->
    Items = [{dictionary, '$ancestors'}, {dictionary, '$initial_call'}, registered_name],
    case erlang:process_info(Pid, Items) of
        [{_, Ancestors}, {_, Initial}, {registered_name, Name}] ->
            #{
                parent => started_by(Ancestors),
                initial => Initial,
                name =>
                    case Name of
                        [] -> undefined;
                        _ -> Name
                    end
            };
        undefined ->
            gone
    end.

-spec started_by(term()) -> pid() | undefined.
started_by([Pid | _]) when is_pid(Pid), node(Pid) =:= node() -> Pid;
started_by([Name | _]) when is_atom(Name) -> whereis(Name);
started_by(_) -> undefined.

%% The processes to list, each with the supervisor that it is listed below.
-spec listed(default | system, [pid()], processes()) -> #{pid() => pid() | null}.
listed(system, Actors, Processes) ->
    Children =
        #{Pid => Sup || Pid := _ <- Processes, Sup <- [supervisor(Pid, Processes)], Sup =/= null},
    Supervisors = #{Pid => null || Pid := #{initial := {supervisor, _, _}} <- Processes},
    maps:merge(maps:merge(maps:from_keys(Actors, null), Supervisors), Children);
listed(default, Actors, Processes) ->
    Infra = beamtalk_process_navigation:infra_deny_list(),
    Hidden = fun(Pid) ->
        #{name := Name} = maps:get(Pid, Processes),
        sets:is_element(Name, Infra)
    end,
    Own = [
        Pid
     || Pid := #{initial := {supervisor, Module, _}} <- Processes,
        supervisor_class(Module) =/= null,
        not Hidden(Pid)
    ],
    Below = maps:groups_from_list(
        fun({_Pid, Sup}) -> Sup end,
        fun({Pid, _Sup}) -> Pid end,
        [{Pid, Sup} || Pid := _ <- Processes, Sup <- [supervisor(Pid, Processes)], Sup =/= null]
    ),
    Found = above(Actors ++ below(Own, Below, Hidden, #{}), Processes, Hidden, #{}),
    #{
        Pid =>
            case supervisor(Pid, Processes) of
                Sup when is_map_key(Sup, Found) -> Sup;
                _ -> null
            end
     || Pid := _ <- Found
    }.

%% `Pids` and all that is below them.
-spec below([pid()], #{pid() => [pid()]}, fun((pid()) -> boolean()), #{pid() => true}) -> [pid()].
below([], _Below, _Hidden, Seen) ->
    maps:keys(Seen);
below([Pid | Rest], Below, Hidden, Seen) ->
    case is_map_key(Pid, Seen) orelse Hidden(Pid) of
        true -> below(Rest, Below, Hidden, Seen);
        false -> below(maps:get(Pid, Below, []) ++ Rest, Below, Hidden, Seen#{Pid => true})
    end.

%% `Pids` and the supervisors above them, as far as they aren't the runtime's.
-spec above([pid()], processes(), fun((pid()) -> boolean()), #{pid() => true}) -> #{pid() => true}.
above([], _Processes, _Hidden, Seen) ->
    Seen;
above([Pid | Rest], Processes, Hidden, Seen) when is_map_key(Pid, Seen) ->
    above(Rest, Processes, Hidden, Seen);
above([Pid | Rest], Processes, Hidden, Seen) ->
    Up =
        case supervisor(Pid, Processes) of
            null ->
                [];
            Sup ->
                case Hidden(Sup) of
                    true -> [];
                    false -> [Sup]
                end
        end,
    above(Up ++ Rest, Processes, Hidden, Seen#{Pid => true}).

%% The supervisor that started `Pid`. An actor that another actor started has none.
-spec supervisor(pid(), processes()) -> pid() | null.
supervisor(Pid, Processes) ->
    case Processes of
        #{Pid := #{parent := Parent}} ->
            case Processes of
                #{Parent := #{initial := {supervisor, _, _}}} when Parent =/= Pid -> Parent;
                _ -> null
            end;
        _ ->
            null
    end.

%%% Rows

-spec row(pid(), #{pid() => map()}, #{pid() => pid() | null}, processes()) -> row().
row(Pid, Actors, Listed, Processes) ->
    #{initial := Initial, name := Name} = maps:get(
        Pid, Processes, #{initial => undefined, name => undefined}
    ),
    Parent =
        case Listed of
            #{Pid := null} -> null;
            #{Pid := Sup} -> text(Sup)
        end,
    Row =
        case {Actors, Initial} of
            {#{Pid := Actor}, _} ->
                Actor#{kind => actor};
            {_, {supervisor, Module, _}} ->
                #{kind => supervisor, class => supervisor_class(Module), module => Module};
            {_, {Module, _, _}} ->
                #{kind => process, class => null, module => Module};
            _ ->
                #{kind => process, class => null, module => undefined}
        end,
    Row#{pid => Pid, pid_text => text(Pid), parent => Parent, name => name(Name, Row)}.

-spec name(atom() | undefined, map()) -> binary() | null.
name(undefined, _Row) -> null;
name(Module, #{module := Module}) -> null;
name(Name, _Row) -> atom_to_binary(Name).

-spec supervisor_class(module()) -> atom() | null.
supervisor_class(Module) ->
    case beamtalk_process_navigation:supervisor_class(Module) of
        {ok, Class} -> Class;
        error -> null
    end.

-spec text(pid()) -> binary().
text(Pid) ->
    list_to_binary(pid_to_list(Pid)).
