%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_application).

%%% **DDD Context:** Workspace Context

-moduledoc """
The project's application in its workspace: the `[application]` of
`beamtalk.toml` and the native packages it needs (BT-7373).

Loading the project's code and starting its application are two steps. The
workspace runs first; `boot/1` then starts the application, and a failure is
noted here instead of ending the node, so that the project can be read, changed
and tested without it. `start/0` tries again.

Only `beamtalk run .` starts it as `required`: there a failure ends the start of
the node, as `beamtalk_boot_report` says.

What is known is in the application environment and, for programs outside the
node (the CLI, the desktop app), in `application.json` beside `startup.log`. The
file names the process that wrote it: one of an earlier run says nothing. A start
that has begun is written down first, so a node that ends in the middle of it
(`erlang:halt/1`) is known to have ended there.

Names of environment variables are kept, never values.
""".

-export([boot/1, start/0, start/1, status/0, runs/0]).
-ifdef(TEST).
-export([is_for_the_node/1]).
-endif.

-define(KEY, project_application).
-define(FILE_NAME, "application.json").
%% The first line of a report, as one reads it in a line of text.
-define(MAX_REASON, 300).

-doc """
How `boot/1` treats the application: `required`, `optional` (a failure is noted),
or not started: `asked` (somebody wants it so) or `ended` (it ended the node when
it was started before).
""".
-type how() :: required | optional | asked | ended.

-type config() :: #{
    app := atom() | undefined,
    %% Native packages, started before it in this order.
    needs := [atom()],
    how := how(),
    %% `startup.log`; none for a node in the foreground.
    log := file:filename_all() | undefined
}.

-type state() :: none | starting | running | stopped | failed | not_started.

-type status() :: #{
    state := state(),
    name := binary() | undefined,
    %% One line, and all that the start reported.
    reason := binary() | undefined,
    report := binary() | undefined,
    %% The words of the report that could name an environment variable, less
    %% those this node has. `HTTP` is one, too, so ask whether there is such a
    %% variable elsewhere.
    unset := [binary()],
    %% Those of them that the report says are missing.
    missing := [binary()]
}.

-export_type([status/0, config/0]).

-doc "Start the application of a workspace that has just started.".
-spec boot(config()) -> ok.
boot(Config) ->
    %% A client may be connected already, and ask for a start of its own.
    alone(fun() -> boot_alone(Config) end).

-spec boot_alone(config()) -> ok.
boot_alone(#{app := undefined, needs := []} = Config) ->
    %% `start/1` may name one later.
    application:set_env(beamtalk_workspace, ?KEY, {Config, state(none)});
boot_alone(#{how := required, app := App, needs := Needs} = Config) ->
    note(Config, state(starting)),
    lists:foreach(fun(Name) -> {ok, _} = application:ensure_all_started(Name) end, Needs),
    ok = start_required(App),
    note(Config, started(App));
boot_alone(#{how := optional, log := undefined} = Config) ->
    beamtalk_boot_report:capture(fun() -> run(Config) end),
    say(status());
boot_alone(#{how := optional} = Config) ->
    run(Config);
boot_alone(#{how := asked} = Config) ->
    note(Config, state(not_started));
boot_alone(#{how := ended} = Config) ->
    Reason = <<"It ended the whole workspace while it started.">>,
    note(Config, (state(failed))#{reason => Reason}).

%% A node in the foreground has no log of its own start. The CLI prints these
%% lines (`read_port_from_child`).
-spec say(status()) -> ok.
say(#{state := failed, name := Name, reason := Reason, report := Report}) ->
    Said =
        case Report of
            undefined -> Reason;
            _ -> Report
        end,
    Subject =
        case Name of
            undefined -> <<"What the project needs">>;
            _ -> <<"The application ", Name/binary>>
        end,
    Lines = string:split([Subject, " isn't running:\n", Said], "\n", all),
    [io:format("BEAMTALK_NOTICE:~ts~n", [Line]) || Line <- Lines],
    ok;
say(_) ->
    ok.

-spec start_required(atom() | undefined) -> ok.
start_required(undefined) ->
    ok;
start_required(App) ->
    {ok, _} = application:ensure_all_started(App),
    ok.

-doc "Start the application if it doesn't run, and say how it is then.".
-spec start() -> status().
start() ->
    to_its_end(fun() ->
        case application:get_env(beamtalk_workspace, ?KEY) of
            {ok, {Config, _}} -> start_again(Config);
            undefined -> status()
        end
    end).

-doc """
`start/0` for a workspace that may not know its application yet: one that was
started before the project had any.
""".
-spec start(atom()) -> {already | started | failed, status()}.
start(App) ->
    to_its_end(fun() ->
        Config =
            case application:get_env(beamtalk_workspace, ?KEY) of
                {ok, {Known, _}} -> Known#{app => App};
                undefined -> #{app => App, needs => [], how => optional, log => undefined}
            end,
        case is_running(App) of
            true ->
                note(Config, state(running)),
                {already, status()};
            false ->
                case start_again(Config) of
                    #{state := running} = Status -> {started, Status};
                    Status -> {failed, Status}
                end
        end
    end).

-doc "How the application is now.".
-spec status() -> status().
status() ->
    case application:get_env(beamtalk_workspace, ?KEY) of
        undefined ->
            describe(#{app => undefined}, state(none));
        {ok, {#{app := App} = Config, #{state := State} = Known}} ->
            case is_running(App) of
                true -> describe(Config, state(running));
                false when State =:= running, App =/= undefined -> describe(Config, state(stopped));
                false -> describe(Config, Known)
            end
    end.

-doc """
Whether the application runs, or is starting: what else uses the names and ports of the project here
meets it.
""".
-spec runs() -> boolean().
runs() ->
    #{state := State} = status(),
    State =:= running orelse State =:= starting.

%%% Internal

%% `alone/1` in a process of its own: a start goes on, and how it went is noted, also
%% when the client that asked for it goes away or interrupts its request.
-spec to_its_end(fun(() -> T)) -> T.
to_its_end(Fun) ->
    Self = self(),
    Tag = make_ref(),
    {_, Monitor} = spawn_monitor(fun() -> Self ! {Tag, alone(Fun)} end),
    receive
        {Tag, Result} ->
            true = erlang:demonitor(Monitor, [flush]),
            Result;
        {'DOWN', Monitor, process, _, Reason} ->
            erlang:error(Reason)
    end.

%% One start at a time. The report's capture is one for the node, too.
-spec alone(fun(() -> T)) -> T.
alone(Fun) ->
    global:trans({?MODULE, self()}, Fun, [node()]).

-spec start_again(config()) -> status().
start_again(#{app := App} = Config) ->
    case is_running(App) of
        true ->
            ok;
        false ->
            ok = make_loadable(App),
            beamtalk_boot_report:capture(fun() -> run(Config) end)
    end,
    status().

%% A workspace that was started before the project was built has neither its
%% application nor its classes. Nothing is loaded over what is there: that may
%% have been changed since.
-spec make_loadable(atom() | undefined) -> ok.
make_loadable(undefined) ->
    ok;
make_loadable(App) ->
    case application:load(App) of
        {error, {"no such file" ++ _, _}} ->
            {ok, Metadata} = beamtalk_workspace_meta:get_metadata(),
            add_built(maps:get(project_path, Metadata, undefined));
        _ ->
            ok
    end.

-spec add_built(binary() | undefined) -> ok.
add_built(undefined) ->
    ok;
add_built(Path) ->
    beamtalk_workspace_bootstrap:activate_project_modules(Path).

%% Start it, and note how that went.
-spec run(config()) -> ok.
run(#{app := App, needs := Needs} = Config) ->
    note(Config, state(starting)),
    case start_each(Needs ++ [App || App =/= undefined]) of
        ok ->
            note(Config, started(App));
        {error, Name, Since, Class, Error, Stack} ->
            #{reason := Reason, lines := Lines, log := Log} =
                beamtalk_boot_report:explain(Class, Error, Stack, Since),
            Said =
                case Name of
                    App ->
                        Reason;
                    _ ->
                        [atom_to_binary(Name), ", which the project needs, did not start: ", Reason]
                end,
            Report = join(Lines),
            write_log(Config, Log),
            note(Config, (state(failed))#{
                reason => first_line(unicode:characters_to_binary(Said)),
                report => said_or_undefined(Report),
                unset => unset_in(Report),
                missing => missing_in(Lines)
            })
    end.

%% A project without an application may still have packages to start.
-spec started(atom() | undefined) -> map().
started(undefined) -> state(none);
started(_App) -> state(running).

%% With an error comes since when its messages count: those before are of another package.
-spec start_each([atom()]) ->
    ok | {error, atom(), integer(), error | exit | throw, term(), list()}.
start_each([]) ->
    ok;
start_each([Name | Rest]) ->
    Since = beamtalk_boot_report:now_logged(),
    try application:ensure_all_started(Name) of
        {ok, _} -> start_each(Rest);
        {error, Reason} -> {error, Name, Since, error, Reason, []}
    catch
        Class:Reason:Stack -> {error, Name, Since, Class, Reason, Stack}
    end.

-spec is_running(atom() | undefined) -> boolean().
is_running(undefined) -> false;
is_running(App) -> lists:keymember(App, 1, application:which_applications(infinity)).

-spec state(state()) -> map().
state(State) ->
    #{state => State, reason => undefined, report => undefined, unset => [], missing => []}.

-spec describe(map(), map()) -> status().
describe(#{app := undefined}, Known) -> Known#{name => undefined};
describe(#{app := App}, Known) -> Known#{name => atom_to_binary(App)}.

-spec note(config(), map()) -> ok.
note(Config, Known) ->
    ok = application:set_env(beamtalk_workspace, ?KEY, {Config, Known}),
    write_file(Config, describe(Config, Known)),
    beamtalk_announcements:system_announce_safe('ApplicationChanged', #{}),
    ok.

-spec write_file(config(), status()) -> ok.
write_file(#{log := undefined}, _Status) ->
    ok;
write_file(#{log := Log}, Status) ->
    Path = filename:join(filename:dirname(Log), ?FILE_NAME),
    Json = json:encode(beamtalk_repl_wire:project(Status#{pid => list_to_integer(os:getpid())})),
    _ = beamtalk_workspace_file:atomic_write(
        unicode:characters_to_list(Path), Json, undefined, #{private => true}
    ),
    ok.

-spec write_log(config(), iodata()) -> ok.
write_log(#{log := undefined}, _Text) ->
    ok;
write_log(#{log := Log}, Text) ->
    _ = file:write_file(Log, Text, [append]),
    ok.

-spec join([unicode:chardata()]) -> binary().
join(Lines) ->
    unicode:characters_to_binary(lists:join("\n", [string:trim(Line) || Line <- Lines])).

-spec said_or_undefined(binary()) -> binary() | undefined.
said_or_undefined(<<>>) -> undefined;
said_or_undefined(Report) -> Report.

-spec first_line(binary()) -> binary().
first_line(Text) ->
    [Line | _] = string:split(string:trim(Text), "\n"),
    case string:length(Line) > ?MAX_REASON of
        true -> <<(string:slice(Line, 0, ?MAX_REASON))/binary, "…"/utf8>>;
        false -> Line
    end.

-spec unset_in(binary()) -> [binary()].
unset_in(Text) ->
    case re:run(Text, "\\b[A-Z][A-Z0-9_]{2,}\\b", [global, {capture, first, binary}]) of
        {match, Found} ->
            [Name || Name <- lists:uniq(lists:append(Found)), not is_set(Name)];
        nomatch ->
            []
    end.

%% `SHOP_DB is not set`, `missing environment variable SHOP_DB`; not the
%% `SQLITE_BUSY` of another report, nor the `HTTP` of the same line.
-spec missing_in([unicode:chardata()]) -> [binary()].
missing_in(Report) ->
    lists:uniq([
        Name
     || Line <- string:split(join(Report), "\n", all),
        re:run(Line, "\\b(set|unset|env|environment|variables?|missing|defined)\\b", [caseless]) =/=
            nomatch,
        Name <- unset_in(Line),
        binary:match(Name, <<"_">>) =/= nomatch,
        not is_for_the_node(Name)
    ]).

%% Whether Beamtalk itself sets the variable for the node, so that `--env` refuses it
%% (`is_for_the_node` in the CLI's `workspace/application.rs`);
%% `tests/conformance/workspace_env_conformance.json` holds both to it.
-doc false.
-spec is_for_the_node(binary()) -> boolean().
is_for_the_node(<<"BEAMTALK_HOME">>) -> true;
is_for_the_node(<<"BEAMTALK_COOKIE_HOME">>) -> true;
is_for_the_node(<<"BEAMTALK_ORIG_", _/binary>>) -> true;
is_for_the_node(<<"ERL_", _/binary>>) -> true;
is_for_the_node(_) -> false.

-spec is_set(binary()) -> boolean().
is_set(Name) -> os:getenv(binary_to_list(Name)) =/= false.
