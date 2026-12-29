%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_test_files).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handler for `project-tests` (BT-7374): what is in the project's test files, whether they are
loaded or not. The files are read, and nothing is compiled, loaded or run
(`beamtalk_workspace_test_index`).

Request: `{"op": "project-tests", "kind": Kind, ...}` with one of these kinds:

* `classes`: the classes of these files that are not loaded, as `browse-classes` has the loaded
  ones as far as a file tells it, with their methods and with the selectors of their tests
  (`tests`, empty when `beamtalk test` would run nothing of the class).
* `senders` with `selector`: the methods of these classes that send it, as the sites of
  `nav-query`.
* `tests-of` with `class`: `tests`, the test classes whose methods name that class, loaded or not,
  and `names`, the classes that it names itself when it is in a test file.
* `class` with `class`: one class that is not loaded, with the text of its methods, or `null`.

* `load`: `load` has the workspace's load of the tests (`load-tests` with `background`), or the last
  one, or `null`: its `run` id, `of` (the class it is for, `null` for all tests), its `state` (`starting`, `compiling`, `loading`, `finished`,
  `stopped` or `failed`), with `done` and `total` the files, `stopping`, and after its end `result`
  as `load-tests` answers it, or `error`.

Every other answer has `state`. While it is `reading`, not every file was read, so what is missing in the
answer may still be there: ask again a moment later. `failed` says that the files can't be read now
because the compiler doesn't answer. `broken` has the files with an error, of which something may
be missing.
""".

-export([handle/4, handle_term/4, load_row/1]).

-type class() :: beamtalk_workspace_test_index:class().
%% The classes of the test files by name.
-type by_name() :: #{binary() => class()}.

-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"project-tests">>, Params, _Msg, _SessionPid) ->
    case {maps:get(<<"kind">>, Params), Params} of
        {<<"load">>, _} ->
            {value, #{<<"load">> => load_row(beamtalk_workspace_test_load:known())}};
        {<<"classes">>, _} ->
            answer(fun classes/2);
        {<<"senders">>, #{<<"selector">> := Selector}} when is_binary(Selector) ->
            answer(fun(Classes, _ByName) -> #{<<"sites">> => senders(Selector, Classes)} end);
        {<<"tests-of">>, #{<<"class">> := Name}} when is_binary(Name) ->
            answer(fun(Classes, ByName) ->
                #{
                    <<"tests">> => tests_of(Name, Classes, ByName),
                    <<"names">> => names(Name, ByName)
                }
            end);
        {<<"class">>, #{<<"class">> := Name}} when is_binary(Name) ->
            answer(fun(_Classes, ByName) -> #{<<"class">> => page(Name, ByName)} end);
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    argument_error,
                    'REPL',
                    <<"project-tests: `kind` must be `classes`, `senders` (with `selector`), `tests-of` or `class` (with `class`), or `load`">>
                )}
    end.

-spec answer(fun(([class()], by_name()) -> map())) -> beamtalk_repl_ops:op_result().
answer(Tell) ->
    #{state := State, classes := Classes, broken := Broken} =
        beamtalk_workspace_test_index:known(),
    ByName = #{Name => Class || #{name := Name} = Class <- Classes},
    {value, (Tell(Classes, ByName))#{
        <<"state">> => atom_to_binary(State, utf8),
        <<"broken">> => Broken
    }}.

%%====================================================================
%% The kinds
%%====================================================================

-spec classes([class()], by_name()) -> map().
classes(Classes, ByName) ->
    #{
        <<"classes">> => lists:sort(
            fun(#{<<"name">> := A}, #{<<"name">> := B}) -> A =< B end,
            [row(Class, ByName) || Class <- Classes, not is_loaded(Class)]
        )
    }.

-spec load_row(none | beamtalk_workspace_test_load:load()) -> map() | null.
load_row(none) ->
    null;
load_row(#{run := Run, state := State, done := Done, total := Total, stopping := Stopping} = Load) ->
    Row = #{
        <<"run">> => Run,
        <<"of">> =>
            case maps:get('of', Load) of
                all -> null;
                Class -> Class
            end,
        <<"state">> => atom_to_binary(State, utf8),
        <<"done">> => Done,
        <<"total">> => Total,
        <<"stopping">> => Stopping
    },
    case Load of
        #{result := {value, Result}} ->
            Row#{<<"result">> => Result};
        #{result := {error, Error}} ->
            Row#{<<"error">> => beamtalk_error:format_safe(Error)};
        #{reason := Reason} ->
            Row#{<<"error">> => beamtalk_error:format_text("~0tp", [Reason])};
        #{} ->
            Row
    end.

-spec senders(binary(), [class()]) -> [map()].
senders(Selector, Classes) ->
    [
        #{
            <<"class">> => Name,
            <<"class_side">> => ClassSide,
            <<"method">> => Method,
            <<"line">> => Line,
            <<"source_file">> => File,
            <<"source_origin">> => <<"project">>
        }
     || #{name := Name, file := File, methods := Methods} = Class <- Classes,
        #{selector := Method, class_side := ClassSide, sends := Sends} <- Methods,
        {ok, Line} <- [maps:find(Selector, Sends)],
        not is_loaded(Class)
    ].

%% Several classes of a file can have the same name as others: each counts.
-spec tests_of(binary(), [class()], by_name()) -> [map()].
tests_of(Name, Classes, ByName) ->
    lists:sort(
        fun(#{<<"class">> := A}, #{<<"class">> := B}) -> A =< B end,
        [
            #{
                <<"class">> => Test,
                <<"loaded">> => is_loaded(Class),
                <<"tests">> => Tests
            }
         || #{name := Test, references := References} = Class <- Classes,
            Test =/= Name,
            lists:member(Name, References),
            [_ | _] = Tests <- [tests(Class, ByName)]
        ]
    ).

-spec names(binary(), by_name()) -> [binary()].
names(Name, ByName) ->
    case ByName of
        #{Name := #{references := References}} -> References;
        #{} -> []
    end.

-spec page(binary(), by_name()) -> map() | null.
page(Name, ByName) ->
    maybe
        #{Name := Known} ?= ByName,
        false ?= is_loaded(Known),
        {ok, #{class := #{definition := Definition, comment := Comment, methods := Methods}}} ?=
            beamtalk_workspace_test_index:read_class(Name),
        (row(Known, ByName))#{
            <<"definition">> => Definition,
            <<"comment">> => Comment,
            <<"methods">> => [
                #{
                    <<"selector">> => Selector,
                    <<"class_side">> => ClassSide,
                    <<"line">> => Line,
                    <<"source">> => Source
                }
             || #{
                    selector := Selector,
                    class_side := ClassSide,
                    line := Line,
                    source := Source
                } <- Methods
            ]
        }
    else
        _ -> null
    end.

-spec row(class(), by_name()) -> map().
row(#{methods := Methods} = Class, ByName) ->
    #{
        <<"name">> => maps:get(name, Class),
        <<"superclass">> =>
            case Class of
                #{superclass := undefined} -> null;
                #{superclass := Superclass} -> Superclass
            end,
        <<"comment">> => maps:get(comment, Class),
        <<"abstract">> => maps:get(abstract, Class),
        <<"source_file">> => maps:get(file, Class),
        <<"source_origin">> => <<"project">>,
        <<"line">> => maps:get(line, Class),
        <<"tests">> => tests(Class, ByName),
        <<"methods">> => [
            #{<<"selector">> => Selector, <<"class_side">> => ClassSide, <<"line">> => Line}
         || #{selector := Selector, class_side := ClassSide, line := Line} <- Methods
        ]
    }.

%%====================================================================
%% Which of them are tests
%%====================================================================

%% The tests that `beamtalk_test_case:find_tests_to_run/0` will have for the class once it is loaded.
-spec tests(class(), by_name()) -> [binary()].
tests(#{abstract := true}, _ByName) ->
    [];
tests(#{file := File} = Class, ByName) ->
    case beamtalk_test_case:is_sample_file(File) of
        true ->
            [];
        false ->
            case inherited_tests(Class, ByName, #{}) of
                {ok, Tests} -> lists:usort(Tests);
                no_test_case -> []
            end
    end.

-spec inherited_tests(class(), by_name(), #{binary() => true}) -> {ok, [binary()]} | no_test_case.
inherited_tests(#{name := Name, superclass := Superclass, methods := Methods}, ByName, Seen) ->
    Own = [
        Selector
     || #{selector := Selector, class_side := false} <- Methods,
        beamtalk_test_case:is_test_selector(Selector)
    ],
    Above =
        case {Superclass, ByName} of
            {<<"TestCase">>, _} -> {ok, []};
            {undefined, _} -> no_test_case;
            {_, _} when is_map_key(Superclass, Seen) -> no_test_case;
            {_, #{Superclass := Class}} -> inherited_tests(Class, ByName, Seen#{Name => true});
            {_, #{}} -> loaded_tests(Superclass)
        end,
    case Above of
        {ok, Inherited} -> {ok, Own ++ Inherited};
        no_test_case -> no_test_case
    end.

%% A shared superclass in `src/` or a dependency.
-spec loaded_tests(binary()) -> {ok, [binary()]} | no_test_case.
loaded_tests(Name) ->
    maybe
        {ok, Class} ?= loaded_class(Name),
        true ?= lists:member(Class, beamtalk_class_registry:all_subclasses('TestCase')),
        {ok, [
            Selector
         || Atom <- beamtalk_test_case:test_class_selectors(Class),
            Selector <- [atom_to_binary(Atom, utf8)],
            beamtalk_test_case:is_test_selector(Selector)
        ]}
    else
        _ -> no_test_case
    end.

-spec is_loaded(class()) -> boolean().
is_loaded(#{name := Name}) ->
    loaded_class(Name) =/= none.

-spec loaded_class(binary()) -> {ok, atom()} | none.
loaded_class(Name) ->
    try binary_to_existing_atom(Name, utf8) of
        Class ->
            case beamtalk_runtime_api:class_exists(Class) of
                true -> {ok, Class};
                false -> none
            end
    catch
        error:badarg -> none
    end.
