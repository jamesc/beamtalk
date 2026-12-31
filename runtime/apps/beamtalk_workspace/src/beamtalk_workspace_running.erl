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

An actor that has messages waiting (`waits`). One that takes them as they come has one for a
moment as well, so it is looked at twice, `?LOOK_AGAIN_MS` apart. What an actor does while
nothing waits for it, such as to wait for a connection, a port or a timer, is no sign of
anything.

`doing` and `place` say what an actor does that isn't waiting for a message. `place` is the
innermost method of the project in its stack, and `null` if there is none.
""".

-export([read/1, with_process/1]).
-export_type([running/0, row/0]).

-define(LOOK_AGAIN_MS, 50).
-define(MOST, 5).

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
    waits => boolean()
}.
-type running() :: #{
    rows := [row()],
    %% Of the project's actors, whatever the scope: how many, their memory in bytes, and
    %% the `pid_text` of those that need a look and of those that use the most memory.
    actors := non_neg_integer(),
    memory := non_neg_integer(),
    look := [binary()],
    most_memory := [binary()]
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
    Processes = scan(),
    All = beamtalk_workspace_actors:list(),
    Own = look_again([measured(Actor) || #{system := false} = Actor <- All]),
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
         || #{pid := Pid} <- most(queue_depth, [Actor || #{waits := true} = Actor <- Own])
        ],
        most_memory => [
            text(Pid)
         || #{pid := Pid} <- lists:sublist(most(memory, Own), ?MOST)
        ]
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
    Actor#{memory => info(Pid, memory, 0), place => place(Actor), waits => false}.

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

-spec most(memory | queue_depth, [map()]) -> [map()].
most(Key, Actors) ->
    lists:sort(fun(#{Key := A}, #{Key := B}) -> A >= B end, Actors).

-spec info(pid(), memory | message_queue_len | current_stacktrace, Default) -> term() | Default.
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
