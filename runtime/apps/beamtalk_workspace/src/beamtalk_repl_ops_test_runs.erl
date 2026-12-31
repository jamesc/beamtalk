%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_test_runs).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for the test runs that the workspace keeps (BT-7497, `beamtalk_workspace_test_runs`):

* `start-tests` starts what `test` runs with the same params, and answers at once.
* `test-runs` with `number` tells of one run, and waits for its end for up to `wait` milliseconds.
  Without `number` it lists the last runs.

Both answer `{value, _}`. A run is `{number, run, of, state, planned, total, passed, failed, skipped,
duration, program}`: `of` has its classes, or is `null` for all; `program` is `own` for tests that run
in a program of their own (`beamtalk_workspace_test_node`) and else `running`; `state` is `running`, `finished`, `stopped`
or `failed`, and a failed one has `error`; the counts are of the tests that have ended, of `planned`.
Where one run is told, `tests` has these tests as `test` answers them, `profile` its report, and
`classes_ended` the classes of which all tests have ended.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4]).

-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"start-tests">>, Params, _Msg, _SessionPid) ->
    maybe
        {ok, Run} ?= beamtalk_repl_test_runs:run_id(maps:get(<<"run">>, Params, undefined)),
        {ok, Program} ?= program(Params),
        {ok, Of, Plan} ?= scope(Params),
        %% Without the `run`: the work is under one already.
        Test = given([
            {<<"class">>, maps:find(<<"class">>, Params)},
            {<<"classes">>, maps:find(<<"classes">>, Params)},
            {<<"file">>, maps:find(<<"file">>, Params)},
            {<<"profile">>, maps:find(<<"profile">>, Params)},
            {<<"propertySeed">>, maps:find(<<"propertySeed">>, Params)},
            {<<"propertyCases">>, maps:find(<<"propertyCases">>, Params)},
            {<<"propertyReplay">>, maps:find(<<"propertyReplay">>, Params)}
        ]),
        Work = fun(Listener) ->
            case Program of
                own ->
                    beamtalk_workspace_test_node:run(Test, Listener);
                running ->
                    beamtalk_test_case:with_listener(Listener, fun() ->
                        beamtalk_repl_ops_dev:run_tests(Test)
                    end)
            end
        end,
        Asked = #{
            run => Run,
            'of' => Of,
            plan => Plan,
            options => options(Test),
            program => Program,
            work => Work
        },
        case beamtalk_workspace_test_runs:start(with_owner(Params, Asked)) of
            {refused, Refusal} -> {error, Refusal};
            {How, Started} -> {value, told(How, Started)}
        end
    else
        none -> invalid(<<"start-tests: 'run' is required">>);
        {error, _} = Error -> Error
    end;
handle_term(<<"test-runs">>, #{<<"number">> := Number} = Params, _Msg, _SessionPid) when
    is_integer(Number)
->
    case maps:get(<<"wait">>, Params, 0) of
        Wait when is_integer(Wait), Wait >= 0 ->
            case beamtalk_workspace_test_runs:wait(Number, Wait) of
                none ->
                    {error,
                        beamtalk_repl_errors:make(
                            not_found,
                            'TestRunner',
                            <<"The workspace has no test run ",
                                (integer_to_binary(Number))/binary>>,
                            <<"It keeps the last 10 runs until it is stopped.">>
                        )};
                Run ->
                    {value, #{<<"test_run">> => row(Run)}}
            end;
        _ ->
            invalid(<<"test-runs: 'wait' must be a number of milliseconds">>)
    end;
handle_term(<<"test-runs">>, #{<<"number">> := _}, _Msg, _SessionPid) ->
    invalid(<<"test-runs: 'number' must be the number of a run">>);
handle_term(<<"test-runs">>, _Params, _Msg, _SessionPid) ->
    Rows = [
        maps:without([<<"tests">>, <<"classes_ended">>], row(Run))
     || Run <- beamtalk_workspace_test_runs:known()
    ],
    {value, #{<<"test_runs">> => Rows}}.

%% Where the tests are to run: without a word from the client, not beside the application.
-spec program(map()) ->
    {ok, beamtalk_workspace_test_runs:program()} | {error, #beamtalk_error{}}.
program(#{<<"program">> := <<"own">>}) ->
    {ok, own};
program(#{<<"program">> := <<"running">>}) ->
    {ok, running};
program(#{<<"program">> := _}) ->
    invalid(<<"start-tests: 'program' must be 'own' or 'running'">>);
program(_Params) ->
    case beamtalk_workspace_application:runs() of
        true -> {ok, own};
        false -> {ok, running}
    end.

-spec given([{binary(), {ok, term()} | error}]) -> map().
given(Params) -> #{Key => Value || {Key, {ok, Value}} <- Params}.

%% What makes two runs of the same classes differ.
-spec options(map()) -> map().
options(Test) ->
    maps:filter(
        fun(Key, Value) -> {Key, Value} =/= {<<"profile">>, false} end,
        maps:without([<<"class">>, <<"classes">>, <<"file">>], Test)
    ).

-spec told(started | already, beamtalk_workspace_test_runs:run()) -> map().
told(How, Run) -> #{<<"test_run">> => row(Run), <<"already">> => How =:= already}.

%% With `stop_with_connection` a run ends when the client's connection does.
-spec with_owner(map(), map()) -> map().
with_owner(#{<<"stop_with_connection">> := true}, Asked) ->
    Asked#{owner => beamtalk_repl_jobs:owner()};
with_owner(_Params, Asked) ->
    Asked.

%% What is to run. What is wrong with the params otherwise says `test` itself, as the run's error.
-spec scope(map()) ->
    {ok, all | [binary()], beamtalk_workspace_test_runs:plan()} | {error, #beamtalk_error{}}.
scope(#{<<"propertyReplay">> := Token}) when is_binary(Token) ->
    case beamtalk_property:decode_token(Token) of
        {ok, {Class, Selector, _}, _} ->
            %% One case of one test: it runs beside a run of its class.
            Test = <<Class/binary, ">>", Selector/binary>>,
            {ok, [Test], #{Test => [Selector]}};
        {error, _} ->
            {ok, [], #{}}
    end;
scope(#{<<"class">> := Class}) when is_binary(Class) ->
    scope(#{<<"classes">> => [Class]});
scope(#{<<"classes">> := Classes}) when is_list(Classes) ->
    case lists:all(fun is_binary/1, Classes) of
        true ->
            maybe
                {ok, Names} ?= beamtalk_repl_errors:existing_classes(Classes),
                {ok, Classes, plan(Names)}
            end;
        false ->
            {ok, [], #{}}
    end;
scope(#{<<"file">> := File}) when is_binary(File) ->
    Plan = plan(beamtalk_test_runner:file_test_classes(File)),
    {ok, lists:sort(maps:keys(Plan)), Plan};
scope(_Params) ->
    {ok, all, plan(beamtalk_test_case:find_tests_to_run())}.

-spec plan([atom()]) -> beamtalk_workspace_test_runs:plan().
plan(Classes) ->
    #{
        Class => Selectors
     || #{class := Class, selectors := Selectors} <- beamtalk_test_runner:tests_of(Classes)
    }.

-spec row(beamtalk_workspace_test_runs:run()) -> map().
row(#{number := Number, run := Id, 'of' := Of, planned := Planned, state := State} = Run) ->
    #{result := Result, program := Program, classes_ended := Ended} = Run,
    Row = (beamtalk_repl_protocol:test_results_json(Result))#{
        <<"number">> => Number,
        <<"run">> => Id,
        <<"of">> =>
            case Of of
                all -> null;
                Classes -> Classes
            end,
        <<"program">> => atom_to_binary(Program),
        <<"classes_ended">> => Ended,
        <<"planned">> => Planned,
        <<"state">> => atom_to_binary(State)
    },
    case Run of
        #{error := #beamtalk_error{message = Message}} ->
            Row#{<<"error">> => beamtalk_text:to_binary(Message)};
        #{} ->
            Row
    end.

-spec invalid(binary()) -> beamtalk_repl_ops:op_result().
invalid(Message) ->
    {error, beamtalk_repl_errors:make(invalid_argument, 'TestRunner', Message)}.
