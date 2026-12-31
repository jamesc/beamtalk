%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_op_payload_examples).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The Erlang half of the per-op wire payload fixture (BT-5049).

`examples/0` lists one `op_result()` term (or one `encode_error/5` call) per
example payload. `encode/1` turns an example into the exact JSON the server
puts on the wire, through the same `beamtalk_repl_ops:encode/2` seam the
WebSocket handler uses. `beamtalk_repl_op_table_tests` checks that output
against `runtime/apps/beamtalk_workspace/test/fixtures/repl_op_payloads.json`,
which the Rust `beamtalk-repl-protocol` tests and the VS Code extension tests
decode into their client types.

A payload is `{Id, Op, Term}`. `Id` is the key in the fixture (`<op>` or
`<op>/<variant>`), `Op` the REPL op that produces it.

After an intended wire change, the failure message of
`payload_examples_match_fixture_test/0` prints the new JSON for each stale
payload; paste it into the fixture.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([examples/0, encode/1, encode_all/0]).

-export_type([example/0]).

-type example() :: {Id :: binary(), Op :: binary(), Source :: term()}.

-define(MSG(Op), {protocol_msg, Op, <<"msg-1">>, <<"sess-1">>, #{}}).

test_run() ->
    #{
        <<"number">> => 3,
        <<"run">> => <<"q3Vt8kR2">>,
        <<"of">> => [<<"CounterTest">>],
        <<"state">> => <<"running">>,
        <<"planned">> => 5,
        <<"total">> => 1,
        <<"passed">> => 0,
        <<"failed">> => 1,
        <<"skipped">> => 0,
        <<"duration">> => 1.5,
        <<"tests">> => [
            #{
                <<"name">> => <<"testIncrement">>,
                <<"class">> => <<"CounterTest">>,
                <<"status">> => <<"fail">>,
                <<"error">> => <<"Expected 2, got 1">>
            }
        ]
    }.

-doc "Every example payload, in fixture order.".
-spec examples() -> [example()].
examples() ->
    Warning = #{message => <<"Unused variable: x">>, hint => <<"remove it or prefix with _">>},
    ClassNotFound = beamtalk_error:with_message(
        beamtalk_error:new(class_not_found, 'Counter'), <<"No class is called `Missing`.">>
    ),
    Frames = [
        #{
            <<"display">> => <<"Counter>>increment (counter.bt:12)">>,
            <<"module">> => <<"bt@counter">>,
            <<"function">> => <<"increment">>,
            <<"arity">> => 2,
            <<"file">> => <<"counter.bt">>,
            <<"line">> => 12,
            <<"hidden">> => false
        },
        #{
            <<"display">> => <<"gen_server:try_handle_call/4">>,
            <<"module">> => <<"gen_server">>,
            <<"function">> => <<"try_handle_call">>,
            <<"arity">> => 4,
            <<"file">> => null,
            <<"line">> => null,
            <<"hidden">> => true
        }
    ],
    MethodRow = fun(Name, Side, Line, Status, Sig, Doc) ->
        #{
            <<"name">> => Name,
            <<"selector">> => Name,
            <<"side">> => Side,
            <<"line">> => Line,
            <<"source_status">> => Status,
            <<"signature">> => Sig,
            <<"doc">> => Doc
        }
    end,
    SiteRow = #{
        <<"class">> => <<"Counter">>,
        <<"class_side">> => false,
        <<"method">> => <<"increment">>,
        <<"line">> => 12,
        <<"source_file">> => <<"/work/proj/src/counter.bt">>,
        <<"source_origin">> => <<"project">>
    },
    [
        {<<"eval">>, <<"eval">>, {ok, 3, <<>>, []}},
        {<<"eval/output_and_warnings">>, <<"eval">>,
            {ok, {beamtalk_string, <<"hi">>}, <<"hi\n">>, [Warning]}},
        {<<"eval/trace">>, <<"eval">>, {trace, [{<<"1 + 2">>, 3}, {<<"3 * 4">>, 12}], <<>>, []}},
        {<<"eval/script_exit">>, <<"eval">>, {script_exit, 3, <<"bye\n">>, []}},
        {<<"eval/error">>, <<"eval">>,
            {encode_error, <<"Error: boom">>, <<"out\n">>, [Warning], #{
                <<"line">> => 3, <<"hint">> => <<"check the receiver">>, <<"frames">> => Frames
            }}},
        %% BT-5928: an interrupt that arrives after the install committed.
        {<<"eval/interrupted_edit_landed_error">>, <<"eval">>,
            {error, beamtalk_repl_shell:interrupted_error(true)}},
        %% BT-5933 (W3, W10): a request job of an opted-in connection that was
        %% interrupted answers `interrupted`; a reused in-flight id is refused.
        {<<"describe/job_interrupted_error">>, <<"describe">>,
            {error, beamtalk_repl_shell:interrupted_error(false)}},
        {<<"describe/duplicate_request_id_error">>, <<"describe">>,
            {error, beamtalk_repl_errors:duplicate_request_id(<<"msg-1">>)}},
        {<<"get-traces/error">>, <<"get-traces">>, {error, ClassNotFound}},
        %% BT-6243: a request without a required param, refused by `dispatch/4`.
        {<<"git-diff/missing-parameter-error">>, <<"git-diff">>,
            {error, beamtalk_repl_ops:missing_parameter(<<"git-diff">>, <<"path">>)}},
        %% BT-5802: an error reply names its kind, which is how MCP and the LSP
        %% tell an absent selector (their `ifAbsent` fallback) from a refusal.
        {<<"remove-method">>, <<"remove-method">>,
            {value, #{
                <<"class">> => <<"Counter">>,
                <<"selector">> => <<"increment">>,
                <<"side">> => <<"instance">>
            }}},
        {<<"remove-method/selector-not-found-error">>, <<"remove-method">>,
            {error,
                beamtalk_error:with_message(
                    beamtalk_error:new(selector_not_found, 'Counter'),
                    <<"Counter does not define #bogus locally">>
                )}},
        {<<"complete">>, <<"complete">>, {completions, [<<"Counter">>, <<"CounterTest">>]}},
        {<<"diagnostics">>, <<"diagnostics">>,
            {diagnostics, [
                #{
                    message => <<"Unexpected token">>,
                    severity => <<"error">>,
                    start => 4,
                    'end' => 9
                }
            ]}},
        {<<"statements">>, <<"statements">>,
            {value, #{<<"statements">> => [<<"a := 1">>, <<"a + 1">>]}}},
        {<<"input-finished">>, <<"input-finished">>, {value, #{<<"finished">> => false}}},
        {<<"command">>, <<"command">>, {value, beamtalk_repl_commands:answer(<<":test Cart">>)}},
        {<<"command/usage">>, <<"command">>, {value, beamtalk_repl_commands:answer(<<":sync x">>)}},
        {<<"show-codegen">>, <<"show-codegen">>,
            {codegen, <<"module 'bt@counter' []">>, [<<"a warning">>]}},
        {<<"erlang-help">>, <<"erlang-help">>, {docs, <<"lists:map/2\n\nApply a function.">>}},
        {<<"test">>, <<"test">>,
            {test_results, #{
                '$beamtalk_class' => 'TestResult',
                total => 3,
                passed => 1,
                failed => 1,
                skipped => 1,
                duration => 12,
                tests => [
                    #{name => testOk, status => pass, class => 'CounterTest'},
                    #{name => testBad, status => fail, error => <<"expected 1, got 2">>},
                    #{name => testLater, status => skip, reason => <<"not yet">>}
                ]
            }}},
        {<<"load-source">>, <<"load-source">>, {loaded, [#{name => "Counter"}], [Warning]}},
        {<<"load-project">>, <<"load-project">>,
            {load_project, [<<"Counter">>],
                [
                    #{
                        <<"path">> => <<"src/bad.bt">>,
                        <<"kind">> => <<"compile_error">>,
                        <<"message">> => <<"Unexpected token">>
                    }
                ],
                <<"Loaded 1 class, 1 failed">>, []}},
        {<<"sessions">>, <<"sessions">>, {sessions, [#{id => <<"sess-1">>}]}},
        {<<"close">>, <<"close">>, {status, ok}},
        %% BT-5807: `close` naming an id no live session has. VS Code's
        %% `closeSession` reads this reply as "already gone".
        {<<"close/not-found-error">>, <<"close">>,
            {error, beamtalk_repl_ops_session:session_not_found_error(<<"sess-9">>)}},
        {<<"health">>, <<"health">>, {health, <<"ws-1">>, <<"nonce-1">>}},
        {<<"actors">>, <<"actors">>,
            {actors, [
                #{
                    pid => list_to_pid("<0.123.0>"),
                    class => 'Counter',
                    module => 'bt@counter',
                    spawned_at => 1234567890,
                    system => false
                },
                #{
                    pid => list_to_pid("<0.5.0>"),
                    class => 'TranscriptStream',
                    module => 'bt@stdlib@transcript_stream',
                    spawned_at => null,
                    system => true
                }
            ]}},
        {<<"inspect">>, <<"inspect">>, {inspect, #{count => 3, name => <<"c">>}}},
        {<<"describe">>, <<"describe">>,
            {describe,
                #{
                    <<"eval">> => #{
                        <<"params">> => [<<"code">>], <<"optional">> => [<<"trace">>]
                    },
                    <<"health">> => #{<<"params">> => []}
                },
                #{<<"protocol">> => <<"2.0">>, <<"beamtalk">> => <<"0.0.0">>}}},
        {<<"methods">>, <<"methods">>,
            {methods,
                [
                    MethodRow(<<"increment">>, <<"instance">>, 12, <<"indexed">>, null, null),
                    MethodRow(
                        <<"new">>,
                        <<"class">>,
                        null,
                        <<"synthetic">>,
                        <<"new -> Counter">>,
                        <<"Make one.">>
                    )
                ],
                [
                    #{<<"name">> => <<"count">>, <<"line">> => 5},
                    #{<<"name">> => <<"step">>, <<"line">> => null}
                ]}},
        {<<"inherited-methods">>, <<"inherited-methods">>,
            {inherited_methods, [
                maps:put(
                    <<"defining_class">>,
                    <<"Object">>,
                    MethodRow(<<"printString">>, <<"instance">>, null, <<"indexed">>, null, null)
                )
            ]}},
        {<<"list-classes">>, <<"list-classes">>,
            {class_list, [
                #{
                    <<"name">> => <<"Counter">>,
                    <<"superclass">> => <<"Actor">>,
                    <<"doc">> => <<"A counter.">>,
                    <<"sealed">> => false,
                    <<"abstract">> => false,
                    <<"internal">> => false,
                    <<"source_file">> => <<"/work/proj/src/counter.bt">>,
                    <<"actor_count">> => 2,
                    <<"source_origin">> => <<"project">>
                },
                #{
                    <<"name">> => <<"Object">>,
                    <<"superclass">> => null,
                    <<"doc">> => null,
                    <<"sealed">> => false,
                    <<"abstract">> => true,
                    <<"internal">> => false,
                    <<"source_file">> => null,
                    <<"actor_count">> => 0,
                    <<"source_origin">> => <<"stdlib">>
                }
            ]}},
        {<<"nav-query">>, <<"nav-query">>, {value, #{<<"sites">> => [SiteRow]}}},
        {<<"nav-symbols">>, <<"nav-symbols">>,
            {value, #{
                <<"classes">> => [
                    #{
                        <<"name">> => <<"Counter">>,
                        <<"source_file">> => <<"/work/proj/src/counter.bt">>,
                        <<"source_origin">> => <<"project">>,
                        <<"line">> => 3,
                        <<"methods">> => [
                            #{
                                <<"selector">> => <<"increment">>,
                                <<"class_side">> => false,
                                <<"line">> => 12
                            }
                        ]
                    }
                ]
            }}},
        {<<"browse-classes">>, <<"browse-classes">>,
            {value, [
                #{
                    <<"name">> => <<"Counter">>,
                    <<"superclass">> => <<"Actor">>,
                    <<"category">> => <<"proj">>,
                    <<"comment">> => <<"A counter.">>,
                    <<"sealed">> => false,
                    <<"typed">> => true,
                    <<"abstract">> => false,
                    <<"internal">> => false,
                    <<"source_file">> => <<"/work/proj/src/counter.bt">>,
                    <<"origin">> => <<"project">>,
                    <<"source_origin">> => <<"project">>,
                    <<"package">> => <<"proj">>,
                    <<"code_md5">> => <<"900150983cd24fb0d6963f7d28e17f72">>,
                    <<"is_test">> => false,
                    <<"is_protocol">> => false
                }
            ]}},
        {<<"browse-protocols">>, <<"browse-protocols">>,
            {value, #{
                <<"class">> => <<"Counter">>,
                <<"side">> => <<"instance">>,
                <<"protocols">> => [
                    #{
                        <<"name">> => <<"accessing">>,
                        <<"selectors">> => [
                            #{
                                <<"selector">> => <<"increment">>,
                                <<"line">> => 12,
                                <<"source_status">> => <<"indexed">>,
                                <<"origin">> => <<"project">>,
                                <<"source_origin">> => <<"project">>,
                                <<"package">> => <<"proj">>,
                                <<"signature">> => null,
                                <<"doc">> => null
                            }
                        ]
                    }
                ]
            }}},
        {<<"browse-type-aliases">>, <<"browse-type-aliases">>,
            {value, [
                #{
                    <<"name">> => <<"Count">>,
                    <<"expansion">> => <<"Integer">>,
                    <<"doc">> => null,
                    <<"source_file">> => <<"src/types.bt">>,
                    <<"internal">> => false,
                    <<"package">> => <<"proj">>,
                    <<"source_origin">> => <<"project">>
                }
            ]}},
        {<<"browse-alias-source">>, <<"browse-alias-source">>,
            {value, #{
                <<"name">> => <<"Count">>,
                <<"package">> => <<"proj">>,
                <<"source_file">> => <<"src/types.bt">>,
                <<"source_origin">> => <<"project">>,
                <<"editable">> => false,
                <<"content">> => <<"type Count = Integer\n">>
            }}},
        {<<"start-tests">>, <<"start-tests">>,
            {value, #{<<"already">> => false, <<"test_run">> => test_run()}}},
        {<<"test-runs">>, <<"test-runs">>, {value, #{<<"test_run">> => test_run()}}},
        {<<"test-runs/list">>, <<"test-runs">>,
            {value, #{<<"test_runs">> => [maps:remove(<<"tests">>, test_run())]}}},
        {<<"list-tests">>, <<"list-tests">>,
            {value, #{
                <<"classes">> => [
                    #{<<"class">> => <<"CounterTest">>, <<"selectors">> => [<<"testIncrement">>]}
                ]
            }}},
        {<<"project-tests">>, <<"project-tests">>,
            {value, #{
                <<"state">> => <<"ready">>,
                <<"broken">> => [],
                <<"classes">> => [
                    #{
                        <<"name">> => <<"CounterTest">>,
                        <<"superclass">> => <<"TestCase">>,
                        <<"comment">> => <<"Checks the counter.">>,
                        <<"abstract">> => false,
                        <<"source_file">> => <<"/proj/test/counter_test.bt">>,
                        <<"source_origin">> => <<"project">>,
                        <<"line">> => 4,
                        <<"tests">> => [<<"testIncrement">>],
                        <<"methods">> => [
                            #{
                                <<"selector">> => <<"testIncrement">>,
                                <<"class_side">> => false,
                                <<"line">> => 6
                            }
                        ]
                    }
                ]
            }}},
        {<<"load-tests">>, <<"load-tests">>,
            {value, #{
                <<"classes">> => [<<"CounterTest">>],
                <<"errors">> => [],
                <<"summary">> => <<"Loaded 1 class">>
            }}},
        {<<"reload-findings">>, <<"reload-findings">>,
            {value, #{
                <<"findings">> => [
                    beamtalk_repl_protocol:encode_reload_finding(#{
                        owner => <<"Caller">>,
                        changed_class => <<"Counter">>,
                        selector => <<"reset">>,
                        classification => removal,
                        severity => <<"warning">>,
                        message => <<"Counter>>reset was removed">>,
                        sites => [#{method => <<"run">>, class_side => false, line => 7}],
                        start => 10,
                        'end' => 15
                    })
                ]
            }}},
        %% BT-5203: the editing writes, each `{value, Map}` of scalars.
        {<<"save-method">>, <<"save-method">>,
            {value, #{
                <<"class">> => <<"Counter">>,
                <<"selector">> => <<"increment">>,
                <<"source">> => <<"increment => self.value + 1">>,
                <<"version">> => <<"0f1e2d3c4b5a6978">>,
                <<"lints">> => [
                    <<
                        "Lint, line 2 of the method: unnecessary parentheses\n"
                        "Hint: Remove the parentheses"
                    >>
                ]
            }}},
        {<<"save-class">>, <<"save-class">>,
            {value, #{
                <<"path">> => <<"src/Greeter.bt">>,
                <<"source">> => <<"Object subclass: Greeter\n">>
            }}},
        {<<"save-class-comment">>, <<"save-class-comment">>,
            {value, #{
                <<"class">> => <<"Counter">>,
                <<"version">> => <<"0f1e2d3c4b5a6978">>,
                <<"replaced">> => <<"none">>
            }}},
        {<<"read-file">>, <<"read-file">>,
            {value, #{
                <<"path">> => <<"docs/guide.md">>,
                <<"text">> => <<"# Guide\n">>,
                <<"version">> => <<"0f1e2d3c4b5a6978">>,
                <<"unsaved">> => false
            }}},
        {<<"save-file">>, <<"save-file">>,
            {value, #{
                <<"path">> => <<"docs/guide.md">>,
                <<"version">> => <<"0f1e2d3c4b5a6978">>,
                <<"unsaved">> => true
            }}},
        {<<"revert-method">>, <<"revert-method">>,
            {value, #{<<"class">> => <<"Counter">>, <<"selector">> => <<"increment">>}}},
        {<<"revert-entries">>, <<"revert-entries">>,
            {value, #{
                <<"reverted">> => 3,
                <<"left">> => [
                    #{
                        <<"class">> => <<"Counter">>,
                        <<"selector">> => <<"increment">>,
                        <<"reason">> => <<"it was edited after that">>,
                        <<"edited_by">> => <<"human">>
                    }
                ]
            }}},
        {<<"put-back-entries">>, <<"put-back-entries">>,
            {value, #{
                <<"put_back">> => 2,
                <<"left">> => [
                    #{
                        <<"class">> => <<"Counter">>,
                        <<"selector">> => <<"increment">>,
                        <<"reason">> => <<"it was edited after the undo">>,
                        <<"edited_by">> => <<"human">>
                    }
                ]
            }}},
        {<<"packages">>, <<"packages">>,
            {value, #{
                <<"packages">> => [
                    #{
                        <<"name">> => <<"stdlib">>,
                        <<"version">> => <<"0.4.0">>,
                        <<"class_count">> => 120,
                        <<"dependencies">> => [],
                        <<"description">> => <<"The standard library of Beamtalk">>,
                        <<"licenses">> => [<<"Apache-2.0">>],
                        <<"repository">> => <<"https://github.com/jamesc/beamtalk">>,
                        <<"documentation">> => <<"https://www.beamtalk.dev/apidocs/">>,
                        <<"fetched_from">> => null,
                        <<"fetched_commit">> => null,
                        <<"repository_directory">> => null
                    }
                ]
            }}},
        {<<"reload-file">>, <<"reload-file">>,
            {value, #{<<"classes">> => [<<"Counter">>, <<"Greeter">>]}}},
        %% BT-5204: workspace state. Each `{value, Map}` is the wire projection
        %% (`beamtalk_repl_ops_state`): binary keys, `null` for absent.
        {<<"flush">>, <<"flush">>,
            {value, #{
                <<"flushed">> => 1,
                <<"files">> => [<<"src/counter.bt">>],
                <<"newClasses">> => 0,
                <<"removedClasses">> => 0,
                <<"skipped">> => [
                    #{
                        <<"seq">> => 2,
                        <<"class">> => <<"Gone">>,
                        <<"reason">> => <<"destructive">>
                    }
                ],
                <<"conflicts">> => []
            }}},
        {<<"agent-turn">>, <<"agent-turn">>, {value, #{<<"turn">> => <<"5f2c">>}}},
        {<<"plan-save">>, <<"plan-save">>,
            {value, #{
                <<"entries">> => [
                    #{
                        <<"epoch">> => 1,
                        <<"seq">> => 3,
                        <<"class">> => <<"Counter">>,
                        <<"selector">> => <<"value">>,
                        <<"side">> => <<"instance">>,
                        <<"kind">> => <<"instance">>,
                        <<"old_class">> => null,
                        <<"old_selector">> => null,
                        <<"files">> => [<<"src/counter.bt">>],
                        <<"turn">> => <<"5f2c">>,
                        <<"removes">> => false,
                        <<"on_top_of">> => [<<"4e1b">>, null]
                    },
                    #{
                        <<"epoch">> => 1,
                        <<"seq">> => 4,
                        <<"class">> => null,
                        <<"selector">> => null,
                        <<"side">> => null,
                        <<"kind">> => <<"file">>,
                        <<"old_class">> => null,
                        <<"old_selector">> => null,
                        <<"files">> => [<<"README.md">>],
                        <<"turn">> => null,
                        <<"removes">> => false,
                        <<"on_top_of">> => []
                    }
                ],
                <<"skipped">> => [
                    #{
                        <<"epoch">> => 1,
                        <<"seq">> => 2,
                        <<"class">> => <<"Gone">>,
                        <<"selector">> => null,
                        <<"side">> => null,
                        <<"kind">> => <<"remove-class">>,
                        <<"old_class">> => null,
                        <<"old_selector">> => null,
                        <<"files">> => [<<"src/gone.bt">>],
                        <<"turn">> => null,
                        <<"removes">> => true,
                        <<"on_top_of">> => [],
                        <<"reason">> => <<"destructive">>
                    }
                ]
            }}},
        {<<"plan-commit">>, <<"plan-commit">>,
            {value, #{
                <<"branch">> => <<"fix/it">>,
                <<"new_branch">> => true,
                <<"on_main">> => false,
                <<"files">> => [
                    #{
                        <<"path">> => <<"src/counter.bt">>,
                        <<"change">> => <<"changed">>,
                        <<"turns">> => [<<"5f2c">>]
                    },
                    #{
                        <<"path">> => <<"README.md">>,
                        <<"change">> => <<"added">>,
                        <<"turns">> => null
                    }
                ],
                <<"hooks">> => [<<"pre-commit">>],
                <<"operation">> => #{
                    <<"message">> => <<"Fix it">>,
                    <<"files">> => [<<"README.md">>, <<"src/counter.bt">>],
                    <<"new_branch">> => <<"fix/it">>,
                    <<"branch">> => <<"main">>,
                    <<"head">> => <<"9fceb02d0ae598e95dc970b74767f19372d61af8">>,
                    <<"tree">> => <<"4b825dc642cb6eb9a060e54bf8d69288fbee4904">>
                }
            }}},
        {<<"plan-push">>, <<"plan-push">>,
            {value, #{
                <<"branch">> => <<"fix/it">>,
                <<"remote">> => <<"origin">>,
                <<"address">> => <<"https://github.com/ada/bank.git">>,
                <<"main">> => <<"main">>,
                <<"commits">> => [
                    #{
                        <<"id">> => <<"9fceb02d0ae598e95dc970b74767f19372d61af8">>,
                        <<"subject">> => <<"Fix it">>,
                        <<"more">> => false,
                        <<"turn">> => null,
                        <<"files">> => [<<"src/counter.bt">>]
                    }
                ],
                <<"top">> => <<"/home/ada/bank">>,
                <<"prefix">> => <<"">>,
                <<"hooks">> => [<<"pre-push">>],
                <<"operation">> => #{
                    <<"title">> => <<"Fix it">>,
                    <<"text">> => null,
                    <<"branch">> => <<"fix/it">>,
                    <<"remote">> => <<"origin">>,
                    <<"address">> => <<"https://github.com/ada/bank.git">>,
                    <<"address_mark">> => <<"5A17">>,
                    <<"head">> => <<"9fceb02d0ae598e95dc970b74767f19372d61af8">>,
                    <<"commits">> => [<<"9fceb02d0ae598e95dc970b74767f19372d61af8">>]
                }
            }}},
        {<<"agent-permit">>, <<"agent-permit">>, {value, #{<<"kind">> => <<"save">>}}},
        {<<"use-permit-commit">>, <<"use-permit">>,
            {value, #{
                <<"branch">> => <<"fix/it">>,
                <<"commit">> => <<"9fceb02d0ae598e95dc970b74767f19372d61af8">>,
                <<"files">> => [<<"src/counter.bt">>],
                <<"hook">> => null,
                <<"differs">> => #{
                    <<"files">> => [<<"README.md">>], <<"message">> => false
                }
            }}},
        {<<"use-permit-push">>, <<"use-permit">>,
            {value, #{
                <<"branch">> => <<"fix/it">>,
                <<"remote">> => <<"origin">>,
                <<"address">> => <<"https://github.com/ada/bank.git">>,
                <<"commits">> => 1,
                <<"page">> =>
                    <<"https://github.com/ada/bank/compare/main...fix/it?expand=1&title=Fix%20it">>,
                <<"text_left_out">> => false
            }}},
        {<<"use-permit">>, <<"use-permit">>,
            {value, #{
                <<"flushed">> => 1,
                <<"files">> => [<<"src/counter.bt">>],
                <<"newClasses">> => 0,
                <<"removedClasses">> => 0,
                <<"skipped">> => [],
                <<"conflicts">> => []
            }}},
        {<<"unsaved-files">>, <<"unsaved-files">>,
            {value, #{
                <<"files">> => [
                    #{
                        <<"path">> => <<"/p/src/counter.bt">>,
                        <<"source">> => <<"Value subclass: Counter\n">>
                    },
                    #{<<"path">> => <<"/p/src/gone.bt">>, <<"source">> => null},
                    #{
                        <<"path">> => <<"/p/src/other.bt">>,
                        <<"error">> => <<"The file was changed outside the workspace.">>
                    }
                ]
            }}},
        {<<"changes">>, <<"changes">>,
            {value, #{
                <<"entries">> => [
                    #{
                        <<"seq">> => 1,
                        <<"className">> => <<"Counter">>,
                        <<"selector">> => <<"increment">>,
                        <<"kind">> => <<"instance">>,
                        <<"side">> => <<"instance">>,
                        <<"intent">> => <<"durable">>,
                        <<"flushable">> => true,
                        <<"authorKind">> => <<"human">>,
                        <<"turn">> => null,
                        <<"loggedAt">> => 1790000000000,
                        <<"sourceFile">> => <<"src/counter.bt">>,
                        <<"orphan">> => false,
                        <<"priorEpoch">> => false,
                        <<"flushed">> => false,
                        <<"active">> => true,
                        <<"shadowed">> => false,
                        <<"clean">> => false,
                        <<"holdsAutoflush">> => false,
                        <<"hiddenByTries">> => [],
                        <<"diff">> => <<"-  increment => 1\n+  increment => 2\n">>,
                        <<"oldClass">> => null,
                        <<"oldSelector">> => null,
                        <<"files">> => [<<"src/counter.bt">>]
                    }
                ],
                <<"truncated">> => false,
                <<"open_turns">> => [<<"5f2c">>],
                <<"defined_classes">> => #{<<"5f2c">> => [<<"Greeter">>]},
                <<"pending_truncated">> => false,
                <<"dirty">> => #{<<"Counter">> => [<<"increment">>]}
            }}},
        {<<"info">>, <<"info">>,
            {value, #{
                <<"version">> => #{
                    <<"runtime_version">> => <<"0.6.0">>,
                    <<"protocol_version">> => <<"2.0">>,
                    <<"otp_release">> => <<"27">>,
                    <<"erts_version">> => <<"15.0">>
                },
                <<"node">> => <<"beamtalk_workspace_ab12@localhost">>,
                <<"workspace_id">> => <<"ws-ab12">>,
                <<"settings">> => #{<<"autoflush">> => false},
                <<"project">> => #{
                    <<"name">> => <<"bank">>,
                    <<"dependencies">> => [<<"http">>],
                    <<"supervisor">> => <<"BankSupervisor">>,
                    <<"texts">> => [<<"README.md">>]
                },
                <<"application">> => #{
                    <<"state">> => <<"failed">>,
                    <<"name">> => <<"bank">>,
                    <<"reason">> => <<"BANK_DB is not set">>,
                    <<"report">> => <<"BANK_DB is not set">>,
                    <<"unset">> => [<<"BANK_DB">>],
                    <<"missing">> => [<<"BANK_DB">>]
                }
            }}},
        {<<"package-readme">>, <<"package-readme">>,
            {value, #{
                <<"package">> => <<"http">>,
                <<"text">> => <<"# HTTP\n">>,
                <<"truncated">> => false
            }}},
        {<<"project-text">>, <<"project-text">>,
            {value, #{
                <<"name">> => <<"README.md">>,
                <<"text">> => <<"# Bank\n">>,
                <<"truncated">> => false
            }}},
        {<<"start-application">>, <<"start-application">>,
            {value, #{
                <<"state">> => <<"running">>,
                <<"name">> => <<"bank">>,
                <<"reason">> => null,
                <<"report">> => null,
                <<"unset">> => [],
                <<"missing">> => []
            }}},
        %% BT-5205: git ops, `{value, Map}` wire-shaped (`beamtalk_repl_ops_git`).
        %% `git-unstage` and `git-revert-file` answer the same `{path}` as `git-stage`.
        {<<"git-status">>, <<"git-status">>,
            {value, #{
                <<"branch">> => <<"main">>,
                <<"upstream">> => <<"origin/main">>,
                <<"ahead">> => 1,
                <<"behind">> => 0,
                <<"files">> => [
                    #{
                        <<"path">> => <<"src/counter.bt">>,
                        <<"index">> => <<"unmodified">>,
                        <<"worktree">> => <<"modified">>
                    }
                ],
                <<"truncated">> => false
            }}},
        {<<"git-diff">>, <<"git-diff">>,
            {value, #{
                <<"path">> => <<"src/counter.bt">>,
                <<"worktree">> => <<"@@ -1 +1 @@\n-value => 0\n+value => 1\n">>,
                <<"staged">> => <<>>,
                <<"truncated">> => false,
                <<"version">> => <<"5f2c9a0d1e4b7c8f">>
            }}},
        {<<"git-log">>, <<"git-log">>,
            {value, #{
                <<"commits">> => [
                    #{
                        <<"sha">> => <<"0123456789abcdef0123456789abcdef01234567">>,
                        <<"short_sha">> => <<"0123456">>,
                        <<"subject">> => <<"Add Counter">>,
                        <<"author">> => <<"Ada">>,
                        <<"ts">> => <<"2026-11-26T10:00:00+00:00">>
                    }
                ],
                <<"limit">> => 20
            }}},
        {<<"git-stage">>, <<"git-stage">>, {value, #{<<"path">> => <<"src/counter.bt">>}}},
        {<<"git-commit">>, <<"git-commit">>, {value, #{<<"committed">> => true}}},
        {<<"git-branch">>, <<"git-branch">>,
            {value, #{
                <<"branch">> => <<"fix/withdraw">>,
                <<"remote">> => <<"origin">>,
                <<"main">> => <<"main">>,
                <<"unpushed">> => 1,
                <<"page">> => null,
                <<"command">> =>
                    <<"git push -u origin refs/heads/fix/withdraw:refs/heads/fix/withdraw">>
            }}},
        {<<"git-push">>, <<"git-push">>,
            {value, #{
                <<"pushed">> => true,
                <<"branch">> => <<"fix/withdraw">>,
                <<"remote">> => <<"origin">>,
                <<"main">> => <<"main">>,
                <<"page">> =>
                    <<"https://github.com/ada/bank/compare/main...fix/withdraw?expand=1">>
            }}},
        {<<"git-new-branch">>, <<"git-new-branch">>,
            {value, #{<<"branch">> => <<"fix/withdraw">>, <<"hook">> => null}}},
        %% BT-5205: process navigation (`beamtalk_repl_ops_process`). The term holds a
        %% live `handle`; `encode/2` sends its stable id, and a foreign child's is `null`.
        {<<"children">>, <<"children">>,
            {children, #{
                <<"children">> => [
                    #{
                        <<"label">> => <<"Counter">>,
                        <<"className">> => <<"Counter">>,
                        <<"kind">> => <<"beamtalkActor">>,
                        <<"pid">> => <<"<0.201.0>">>,
                        <<"registeredName">> => null,
                        <<"childCount">> => 0,
                        <<"isSupervisor">> => false,
                        <<"handle">> =>
                            {beamtalk_object, 'Counter', counter, list_to_pid("<0.201.0>")}
                    },
                    #{
                        <<"label">> => <<"process">>,
                        <<"className">> => null,
                        <<"kind">> => <<"otpProcess">>,
                        <<"pid">> => <<"<0.202.0>">>,
                        <<"registeredName">> => null,
                        <<"childCount">> => 0,
                        <<"isSupervisor">> => false,
                        <<"handle">> => null
                    }
                ],
                <<"truncated">> => false
            }}},
        {<<"process-info">>, <<"process-info">>,
            {value, #{
                <<"pid">> => <<"<0.201.0>">>,
                <<"alive">> => true,
                <<"status">> => <<"waiting">>,
                <<"message_queue_len">> => 0,
                <<"memory">> => 2688,
                <<"reductions">> => 4021
            }}}
    ].

-doc "The wire JSON (a binary) of one example.".
-spec encode(example()) -> binary().
encode({_Id, Op, {encode_error, Message, Output, Warnings, Metadata}}) ->
    beamtalk_repl_protocol:encode_error(
        Message, ?MSG(Op), fun(M) -> M end, Output, Warnings, Metadata
    );
encode({_Id, Op, Term}) ->
    beamtalk_repl_ops:encode(Term, ?MSG(Op)).

-doc "Every example's decoded wire JSON, keyed by example id.".
-spec encode_all() -> #{binary() => json:decode_value()}.
encode_all() ->
    maps:from_list([{Id, json:decode(encode(Ex))} || {Id, _Op, _} = Ex <- examples()]).
