%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_class_dispatch.

Coverage target: ≥ 85% of beamtalk_class_dispatch.erl.

Test groups:

   1. Pure unit tests — class_method_fun_name/1, is_test_execution_selector/1
   2. handle_class_method_call/5 — found, not_found, test_spawn
   4. unwrap_class_call/1 — ok and error paths
   5. undef classification — module_not_loaded vs method_not_found
   6. class_send/3 — undefined class, unknown selector, new/spawn
   7. self_class_name/0 — via dictionary/unregistered processes
   8. find_class_method_in_ancestors — chain traversal, depth limits
   9. metaclass_send — local and not_found paths
  10. undef classification extended — local vs inherited hint variants
  11. invoke_class_method error paths — internal undef, raises, multi-arg dispatch
  12. class_send instantiation variants — new:, spawnWith:
  13. handle_self_instantiation — error paths (new:, spawnWith:)
  14. class_send_with_recovery — noproc crash recovery
  15. metaclass_send extended — not_found, dead pid
  16. try_class_chain_fallthrough — Class chain dispatch
  18. class_self_send/3 — self-send
  19. Class-chain sends skip the class process (BT-4073)
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%% Selector used in undef-classification tests.
-define(TEST_SELECTOR, bt999_dispatch_test_method).

%%% ============================================================================
%%% Setup / Teardown helpers
%%% ============================================================================

%% Minimal setup: pg process group + ETS hierarchy table.
%% Use start_link result instead of whereis/2 to avoid TOCTOU race under
%% parallel test execution (another process can start pg between the check
%% and the call, making the {ok, _} match fail).
setup_minimal() ->
    beamtalk_test_boot:registry(),
    [].

teardown_pids(Pids) ->
    lists:foreach(
        fun(Pid) ->
            beamtalk_test_proc:stop(Pid)
        end,
        Pids
    ).

%% Full runtime setup used for class_send integration tests.
%% Pattern-match return values so setup failures produce clear errors
%% rather than confusing downstream test failures.
setup_runtime() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

teardown_runtime(_) ->
    ok.

%% Start a minimal class gen_server whose implementation module is Module.
start_test_class(ClassName, Module) ->
    ClassInfo = #{
        superclass => none,
        module => Module,
        class_methods => #{?TEST_SELECTOR => <<>>}
    },
    beamtalk_object_class:start_link(ClassName, ClassInfo).

%%% ============================================================================
%%% 1. Pure unit tests — class_method_fun_name/1 and is_test_execution_selector/1
%%% ============================================================================

class_method_fun_name_test_() ->
    [
        {"unary selector gets class_ prefix",
            ?_assertEqual(class_foo, beamtalk_class_dispatch:class_method_fun_name(foo))},
        {"keyword selector gets class_ prefix",
            ?_assertEqual(
                'class_with:',
                beamtalk_class_dispatch:class_method_fun_name('with:')
            )},
        {"multi-keyword selector gets class_ prefix",
            ?_assertEqual(
                'class_from:to:',
                beamtalk_class_dispatch:class_method_fun_name('from:to:')
            )},
        {"binary selector gets class_ prefix",
            ?_assertEqual('class_+', beamtalk_class_dispatch:class_method_fun_name('+'))},
        {"selector with uppercase gets class_ prefix",
            ?_assertEqual(
                'class_DefaultValue',
                beamtalk_class_dispatch:class_method_fun_name('DefaultValue')
            )}
    ].

%%====================================================================
%% class_method_fun_name/1 — long-selector hashing guard
%%
%% Without this guard, a selector long enough that `"class_" ++ Selector`
%% exceeds Erlang's 255-byte atom limit would crash `list_to_atom/1` with
%% `system_limit` instead of producing a name — reachable at runtime via
%% `perform:` with a dynamically-built selector, even though no
%% *compile-time* selector is ever that long. This now mirrors the Rust
%% codegen's compile-time hashing guard exactly (same FNV-1a 64-bit hash,
%% same 255-byte threshold, same "class_kw_<16-hex>" naming) so a selector
%% built at runtime gets the same atom the compiler would have produced for
%% the equivalent selector at compile time.
%%====================================================================

class_method_fun_name_memoised_result_is_stable_test() ->
    %% BT-4771: the second call reads the `persistent_term` memo and must return
    %% the identical atom the first call derived, for short and hashed names.
    Short = 'bt4771MemoSelector:with:',
    Long = list_to_atom(lists:duplicate(250, $z)),
    First = [beamtalk_class_dispatch:class_method_fun_name(S) || S <- [Short, Long]],
    Second = [beamtalk_class_dispatch:class_method_fun_name(S) || S <- [Short, Long]],
    ?assertEqual(First, Second),
    ?assertEqual('class_bt4771MemoSelector:with:', hd(First)).

class_method_fun_name_long_selector_does_not_crash_test() ->
    %% Simulates a selector assembled at runtime (e.g. via `perform:`) rather
    %% than known at compile time — `list_to_atom/1` on the raw
    %% "class_" ++ Selector string would raise `system_limit` here
    %% without the hashing guard.
    LongSelector = list_to_atom(lists:duplicate(250, $a)),
    Result = beamtalk_class_dispatch:class_method_fun_name(LongSelector),
    ?assert(is_atom(Result)),
    ?assert(lists:prefix("class_kw_", atom_to_list(Result))).

class_method_fun_name_boundary_exactly_fits_unhashed_test() ->
    %% "class_" (6) + 249 chars = 255, exactly at the atom limit — unchanged.
    Selector = list_to_atom(lists:duplicate(249, $a)),
    Expected = list_to_atom("class_" ++ lists:duplicate(249, $a)),
    ?assertEqual(Expected, beamtalk_class_dispatch:class_method_fun_name(Selector)).

%% A selector of 250 to 255 bytes has two names, the one in the source and its hash, and a
%% build before BT-6797 used the hash in sends of a class literal and for generated keyword
%% constructors. Whichever name the class registered (`Registered`) and the send carries
%% (`Sent`), the send finds the method, and the nearest class's method wins whatever form
%% its ancestor's has.
long_selector_two_names_test_() ->
    {setup, fun setup_minimal/0, fun teardown_pids/1, [
        {
            lists:flatten(
                io_lib:format("~p bytes, ~p over ~p, sent as ~p", [Size, Kid, Base, Sent])
            ),
            fun() -> assert_nearest_wins(Size, Base, Kid, Sent) end
        }
     || Size <- [250, 255],
        Base <- [source, hashed],
        Kid <- [source, hashed],
        Sent <- [source, hashed]
    ]}.

assert_nearest_wins(Size, BaseForm, KidForm, SentForm) ->
    Own = lists:duplicate(Size, $o),
    Over = lists:duplicate(Size, $v),
    BaseName = beamtalk_test_unique:atom("BT6797Base"),
    KidName = beamtalk_test_unique:atom("BT6797Kid"),
    Load = fun(Name, Result, Texts) ->
        Funs = [beamtalk_class_dispatch:class_method_fun_name(list_to_atom(T)) || T <- Texts],
        beamtalk_test_module:load([
            io_lib:format("-module(~p).\n", [Name]),
            [io_lib:format("-export([~p/1]).\n", [F]) || F <- Funs],
            [io_lib:format("~p(_) -> ~p.\n", [F, Result]) || F <- Funs]
        ])
    end,
    BaseModule = Load(beamtalk_test_unique:atom("bt6797_base"), base, [Own, Over]),
    KidModule = Load(beamtalk_test_unique:atom("bt6797_kid"), kid, [Over]),
    Start = fun(Name, Super, Module, Selectors) ->
        {ok, Pid} = beamtalk_object_class:start_link(Name, #{
            superclass => Super, module => Module, class_methods => maps:from_keys(Selectors, <<>>)
        }),
        Pid
    end,
    BasePid = Start(BaseName, none, BaseModule, [
        selector_as(BaseForm, Own), selector_as(BaseForm, Over)
    ]),
    KidPid = Start(KidName, BaseName, KidModule, [selector_as(KidForm, Over)]),
    beamtalk_test_class:with_class([KidPid, BasePid], fun() ->
        try
            Send = fun(Pid, Text) ->
                beamtalk_object_class:class_send(Pid, selector_as(SentForm, Text), [])
            end,
            ?assertEqual(base, Send(BasePid, Own)),
            ?assertEqual(base, Send(BasePid, Over)),
            ?assertEqual(base, Send(KidPid, Own)),
            ?assertEqual(kid, Send(KidPid, Over)),
            Call = fun(Pid, Text) ->
                gen_server:call(
                    Pid,
                    {class_method_call, selector_as(SentForm, Text), [],
                        beamtalk_class_dispatch:local_session_context()}
                )
            end,
            ?assertEqual({ok, base}, Call(KidPid, Own)),
            ?assertEqual({ok, kid}, Call(KidPid, Over)),
            ?assert(
                beamtalk_class_dispatch:class_understands_class_selector(
                    KidName, selector_as(SentForm, Over)
                )
            ),
            Missing = selector_as(SentForm, lists:duplicate(Size, $m)),
            ?assertBtError(
                does_not_understand, KidName, Missing, Send(KidPid, lists:duplicate(Size, $m))
            )
        after
            beamtalk_test_module:unload(BaseModule),
            beamtalk_test_module:unload(KidModule)
        end
    end).

%% The same for a runtime fun (ADR 0084), from the class itself and from a subclass.
long_selector_runtime_fun_test_() ->
    {setup, fun setup_minimal/0, fun teardown_pids/1, [
        {lists:flatten(io_lib:format("registered as ~p, sent as ~p", [Registered, Sent])), fun() ->
            assert_runtime_fun_found(Registered, Sent)
        end}
     || Registered <- [source, hashed], Sent <- [source, hashed]
    ]}.

assert_runtime_fun_found(RegisteredForm, SentForm) ->
    Text = lists:duplicate(250, $r),
    BaseName = beamtalk_test_unique:atom("BT6797FunBase"),
    KidName = beamtalk_test_unique:atom("BT6797FunKid"),
    {ok, BasePid} = beamtalk_object_class:start_link(BaseName, #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{
            selector_as(RegisteredForm, Text) => #{block => fun(_) -> from_fun end, arity => 1}
        }
    }),
    {ok, KidPid} = beamtalk_object_class:start_link(KidName, #{
        superclass => BaseName,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{}
    }),
    beamtalk_test_class:with_class([KidPid, BasePid], fun() ->
        Sent = selector_as(SentForm, Text),
        [
            ?assertEqual(from_fun, beamtalk_object_class:class_send(Pid, Sent, []))
         || Pid <- [BasePid, KidPid]
        ]
    end).

selector_as(source, Text) ->
    list_to_atom(Text);
selector_as(hashed, Text) ->
    "class_" ++ Hashed =
        atom_to_list(beamtalk_class_dispatch:class_method_fun_name(list_to_atom(Text))),
    list_to_atom(Hashed).

%% Conformance: `class_method_fun_name/1` must hash a long selector
%% identically to the Rust codegen's `safe_class_method_fn_name`
%% (`crates/beamtalk-codegen/src/core_erlang/selector_mangler.rs`) — same
%% FNV-1a 64-bit hash, same threshold, same naming scheme. The corpus is the
%% single source of truth both implementations are pinned to; the Rust side
%% asserts the identical cases in
%% `selector_mangler::tests::safe_class_method_fn_name_matches_shared_corpus`.
class_method_fun_name_matches_shared_corpus_test() ->
    Cases = load_class_method_fun_name_corpus(),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(Case) ->
            SelectorBin = maps:get(<<"selector">>, Case),
            ExpectedBin = maps:get(<<"expected_fn_name">>, Case),
            Why = maps:get(<<"why">>, Case, <<>>),
            %% Selectors are bound atoms from user programs — the
            %% corpus values are all valid Erlang atom text (<=300 bytes
            %% raw), so `binary_to_atom/2` here mirrors real usage, not a
            %% test-only shortcut.
            Selector = binary_to_atom(SelectorBin, utf8),
            Expected = binary_to_atom(ExpectedBin, utf8),
            ?assertEqual(
                Expected,
                beamtalk_class_dispatch:class_method_fun_name(Selector),
                {corpus_mismatch, byte_size(SelectorBin), Why}
            )
        end,
        Cases
    ).

%% Load the shared class-method-fun-name conformance corpus from the repo
%% tree. `beamtalk_test_corpus` walks up from the test CWD to the
%% project root (the dir holding `Cargo.toml`), then reads the fixture both
%% surfaces share.
load_class_method_fun_name_corpus() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "class_method_fun_name_corpus.json"
    ]).

is_test_execution_selector_test_() ->
    [
        {"runAll is a test execution selector",
            ?_assert(beamtalk_class_dispatch:is_test_execution_selector(runAll))},
        {"runAll: is a test execution selector",
            ?_assert(beamtalk_class_dispatch:is_test_execution_selector('runAll:'))},
        {"run: is a test execution selector",
            ?_assert(beamtalk_class_dispatch:is_test_execution_selector('run:'))},
        {"run:method: is a test execution selector",
            ?_assert(beamtalk_class_dispatch:is_test_execution_selector('run:method:'))},
        {"increment is not a test execution selector",
            ?_assertNot(beamtalk_class_dispatch:is_test_execution_selector(increment))},
        {"new is not a test execution selector",
            ?_assertNot(beamtalk_class_dispatch:is_test_execution_selector(new))},
        {"anything is not a test execution selector",
            ?_assertNot(beamtalk_class_dispatch:is_test_execution_selector(anything))}
    ].

%%% ============================================================================
%%% 2. handle_class_method_call/5 — direct tests
%%% ============================================================================

handle_class_method_call_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"selector not in local methods and not in chain returns not_found",
            fun test_hcmc_not_found/0},
        {"selector in local methods, successful return", fun test_hcmc_success/0},
        {"runAll selector with TestCase class returns test_spawn", fun test_hcmc_test_spawn/0},
        {"run: selector with TestCase class returns test_spawn", fun test_hcmc_test_spawn_run/0},
        {"keyword selector with one argument dispatches correctly", fun test_hcmc_keyword_arg/0}
    ]}.

%% Selector absent from both local map and class chain → {error, not_found}.
%% Class not in hierarchy table so chain immediately returns not_found.
test_hcmc_not_found() ->
    Result = beamtalk_class_dispatch:handle_class_method_call(
        nonExistentSelector,
        [],
        'HcmcTestClass',
        some_module,
        #{}
    ),
    ?assertEqual({error, not_found}, Result).

%% Selector in local class_methods, module has the function → {reply, {ok, V}}.
test_hcmc_success() ->
    LocalMethods = #{testSuccess => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        testSuccess,
        [],
        'HcmcSuccessClass',
        beamtalk_class_dispatch_test_helper,
        LocalMethods
    ),
    ?assertMatch({reply, {ok, test_success_result}}, Result).

%% runAll selector with ClassName='TestCase' → test_spawn (no erlang:apply call).
test_hcmc_test_spawn() ->
    LocalMethods = #{runAll => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        runAll,
        [],
        'TestCase',
        some_module,
        LocalMethods
    ),
    ?assertEqual(test_spawn, Result).

%% run: selector with ClassName='TestCase' → test_spawn.
test_hcmc_test_spawn_run() ->
    LocalMethods = #{'run:' => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        'run:',
        [some_test],
        'TestCase',
        some_module,
        LocalMethods
    ),
    ?assertEqual(test_spawn, Result).

%% One-argument keyword selector dispatched with correct arity.
test_hcmc_keyword_arg() ->
    LocalMethods = #{'testWith:' => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        'testWith:',
        [hello],
        'HcmcKeywordClass',
        beamtalk_class_dispatch_test_helper,
        LocalMethods
    ),
    ?assertMatch({reply, {ok, {with_arg, hello}}}, Result).

%%% ============================================================================
%%% 4. unwrap_class_call/1
%%% ============================================================================

unwrap_class_call_test_() ->
    [
        {"unwrap {ok, Value} returns Value",
            ?_assertEqual(42, beamtalk_class_dispatch:unwrap_class_call({ok, 42}))},
        {"unwrap {ok, nil} returns nil",
            ?_assertEqual(nil, beamtalk_class_dispatch:unwrap_class_call({ok, nil}))},
        {"unwrap {ok, atom} returns atom",
            ?_assertEqual(hello, beamtalk_class_dispatch:unwrap_class_call({ok, hello}))},
        {"unwrap {error, _} raises an error",
            ?_assertError(
                _,
                beamtalk_class_dispatch:unwrap_class_call(
                    {error, beamtalk_error:new(does_not_understand, 'Foo', bar)}
                )
            )}
    ].

%%% ============================================================================
%%% 5. undef classification — module_not_loaded vs method_not_found
%%% ============================================================================

dispatch_undef_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"module not loaded returns class_not_found error", fun test_module_not_loaded/0},
        {"method not found returns does_not_understand error", fun test_method_not_found/0}
    ]}.

%% When the class module is not loaded, `{class_method_call, …}` returns
%% a structured `class_not_found` error instead of a raw Erlang `undef`.
test_module_not_loaded() ->
    ClassName = 'BT999ModuleNotLoadedTest',
    %% bt999_not_loaded_module_bt999 is deliberately never loaded.
    {ok, Pid} = start_test_class(ClassName, bt999_not_loaded_module_bt999),
    beamtalk_test_class:with_class(Pid, fun() ->
        Result = gen_server:call(
            Pid,
            {class_method_call, ?TEST_SELECTOR, [], beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result),
        %% The hint must name the receiver class.
        {error, #beamtalk_error{hint = Hint}} = Result,
        ?assert(binary:match(element(2, Hint), atom_to_binary(ClassName, utf8)) =/= nomatch)
    end).

%% When the module IS loaded but the class method function is absent,
%% `{class_method_call, …}` returns `does_not_understand` instead of raw undef.
test_method_not_found() ->
    ClassName = 'BT999MethodNotFoundTest',
    %% `erlang` is always loaded; `erlang:class_bt999_dispatch_test_method/2`
    %% does not exist, so erlang:apply raises undef at the dispatch call site.
    {ok, Pid} = start_test_class(ClassName, erlang),
    beamtalk_test_class:with_class(Pid, fun() ->
        Result = gen_server:call(
            Pid,
            {class_method_call, ?TEST_SELECTOR, [], beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result),
        %% The hint must name the selector.
        {error, #beamtalk_error{hint = Hint}} = Result,
        ?assert(
            binary:match(element(2, Hint), atom_to_binary(?TEST_SELECTOR, utf8)) =/= nomatch
        )
    end).

%%% ============================================================================
%%% 6. class_send/3 — integration tests
%%% ============================================================================

class_send_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"class_send with undefined pid raises class_not_found", fun test_class_send_undefined/0},
        {"class_send spawn creates an actor instance", fun test_class_send_new/0},
        {"class_send unknown selector raises does_not_understand", fun test_class_send_dnu/0},
        {"class_send successful user-defined class method", fun test_class_send_user_method/0},
        {"class_send re-raises a connected Program exit: as a throw",
            fun test_class_send_script_exit_propagates/0},
        {"class_send leaves the class group leader alone without an entry sink",
            fun test_class_send_keeps_group_leader_by_default/0},
        {"class_send adopts the caller's entry group leader for the call",
            fun test_class_send_adopts_entry_group_leader/0},
        {"class_send restores the class group leader after the call",
            fun test_class_send_restores_group_leader/0},
        {"class_send ignores a dead entry group leader",
            fun test_class_send_ignores_dead_entry_group_leader/0}
    ]}.

%% class_send(undefined, ...) raises class_not_found immediately.
test_class_send_undefined() ->
    ?assertBtError(class_not_found, beamtalk_class_dispatch:class_send(undefined, someMethod, [])),
    %% BT-4723: generated code passes the class name when its lookup found no
    %% process; the error names that class rather than 'unknown'.
    ?assertBtError(
        class_not_found,
        'MissingFixture',
        beamtalk_class_dispatch:class_send('MissingFixture', 'new', [])
    ).

%% class_send(Pid, spawn, []) calls gen_server and creates a Counter actor instance.
%% Counter inherits from Actor, so spawn (not new) creates instances.
test_class_send_new() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    CounterPid = beamtalk_class_registry:whereis_class('Counter'),
    ?assertNotEqual(undefined, CounterPid),
    Result = beamtalk_class_dispatch:class_send(CounterPid, spawn, []),
    try
        %% spawn returns a beamtalk_object (Counter actor instance with pid)
        ?assertMatch(#beamtalk_object{class = 'Counter'}, Result)
        %% Stops a spawned actor, not a class: kept as try/after (not with_class).
    after
        %% Clean up the spawned actor process to prevent cross-test leakage.
        case Result of
            #beamtalk_object{pid = ActorPid} when is_pid(ActorPid) ->
                beamtalk_test_proc:stop(ActorPid);
            _ ->
                ok
        end
    end.

%% BT-5021: an actor whose `initialize` outlasts the 5 s init timeout. The class
%% process answers with its structured `timeout` error just after 5 s; the
%% caller's `gen_server:call` used to give up at the same 5 s mark first and
%% exit raw. Both spawn selectors must reach the structured error.
class_send_spawn_slow_initialize_is_structured_timeout_test_() ->
    {setup, fun setup_runtime/0, fun teardown_runtime/1, [
        {timeout, 30, fun() ->
            ClassName = 'Bt5021SlowActor',
            {ok, Pid} = beamtalk_object_class:start_link(ClassName, #{
                superclass => 'Actor',
                module => beamtalk_slow_spawn_test_helper,
                class_methods => #{}
            }),
            %% BT-6081: a short initialize timeout; the helper's `initialize` outlasts it.
            beamtalk_test_boot:with_app_env(beamtalk_runtime, initialize_timeout_ms, 200, fun() ->
                beamtalk_test_class:with_class(Pid, fun() ->
                    ?assertBtError(
                        timeout_error, beamtalk_class_dispatch:class_send(Pid, spawn, [])
                    ),
                    ?assertBtError(
                        timeout_error,
                        beamtalk_class_dispatch:class_send(Pid, 'spawnWith:', [#{}])
                    )
                end)
            end)
        end}
    ]}.

%% class_send for a selector not defined anywhere raises does_not_understand.
test_class_send_dnu() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    CounterPid = beamtalk_class_registry:whereis_class('Counter'),
    ?assertBtError(
        does_not_understand,
        'Counter',
        beamtalk_class_dispatch:class_send(CounterPid, definitelyNotAMethod, [])
    ).

%% class_send for a user-defined class method returns the result.
%% Uses a small test class with a real helper module.
test_class_send_user_method() ->
    ClassName = 'BT1085ClassSendTest',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testSuccess => <<>>}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        Result = beamtalk_class_dispatch:class_send(Pid, testSuccess, []),
        ?assertEqual(test_success_result, Result)
    end).

%% ADR 0099 §3: a connected `Program exit: N` raised inside a class
%% method must propagate across the class gen_server boundary back to the caller
%% (the eval/dispatch worker) as the `{beamtalk_script_exit, N}` *throw*, so the
%% worker reports the status and ends the session. Without the
%% class_send_dispatch/3 re-raise it would be wrapped by unwrap_class_call/1 as an
%% `error:`-class exception and the connected exit code would be lost (CLI exits 1
%% instead of N).
test_class_send_script_exit_propagates() ->
    ClassName = 'BT2691ScriptExitTest',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testScriptExit => <<>>}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        ?assertThrow(
            {beamtalk_script_exit, 7},
            beamtalk_class_dispatch:class_send(Pid, testScriptExit, [])
        )
    end).

%%% ----------------------------------------------------------------------------
%%% Entry group-leader propagation across the class gen_server hop.
%%%
%%% A class gen_server is long-lived, so it keeps the group leader it inherited
%%% at spawn and a class method's `Console` output misses the calling session's
%%% IO capture entirely — which is how `beamtalk run … --connect` used to drop
%%% the entry's output. `beamtalk_repl_eval:do_dispatch/5` publishes its capture
%%% process as `beamtalk_entry_group_leader`; these tests pin the contract that
%%% key relies on, from the caller's side.
%%% ----------------------------------------------------------------------------

%% Start a class whose only method reports the group leader it ran under.
start_group_leader_probe_class(ClassName) ->
    beamtalk_object_class:start_link(ClassName, #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testGroupLeader => <<>>}
    }).

%% Run `Body(ClassPid)` against a freshly started probe class, always stopping it.
with_group_leader_probe_class(ClassName, Body) ->
    {ok, Pid} = start_group_leader_probe_class(ClassName),
    beamtalk_test_class:with_class(Pid, fun() ->
        Body(Pid)
    end).

%% A live process to stand in for the IO-capture sink. Idles until told to stop
%% so it stays a valid group-leader target for the whole test.
spawn_sink() ->
    spawn(fun Loop() ->
        receive
            stop -> ok;
            _ -> Loop()
        end
    end).

%% No `beamtalk_entry_group_leader` seeded (every path except the `run-entry`
%% op): the class gen_server keeps its own group leader, so nothing about where
%% existing callers' output goes changes.
%% White-box: clears the `beamtalk_entry_group_leader` process-dictionary key `class_send` adopts, to test the default.
test_class_send_keeps_group_leader_by_default() ->
    erase(beamtalk_entry_group_leader),
    with_group_leader_probe_class('BT2963DefaultGlTest', fun(Pid) ->
        {group_leader, ClassGl} = erlang:process_info(Pid, group_leader),
        ?assertEqual(
            {ClassGl, undefined},
            beamtalk_class_dispatch:class_send(Pid, testGroupLeader, [])
        )
    end).

%% With the key seeded, the method body runs under the caller's sink — the whole
%% point, since `Console` resolves `standard_io` to the group leader — and still
%% sees the key, so a nested class-method call re-propagates it.
%% White-box: plants the `beamtalk_entry_group_leader` process-dictionary key `class_send` adopts; no public setter.
test_class_send_adopts_entry_group_leader() ->
    Sink = spawn_sink(),
    try
        put(beamtalk_entry_group_leader, Sink),
        with_group_leader_probe_class('BT2963AdoptGlTest', fun(Pid) ->
            ?assertEqual(
                {Sink, Sink},
                beamtalk_class_dispatch:class_send(Pid, testGroupLeader, [])
            )
        end)
    after
        erase(beamtalk_entry_group_leader),
        Sink ! stop
    end.

%% The adoption lasts exactly one call: afterwards the class gen_server is back
%% on its original group leader, so a later call from a *different* session (or
%% after the sink dies) is unaffected.
%% White-box: plants the `beamtalk_entry_group_leader` process-dictionary key `class_send` adopts and restores; no public setter.
test_class_send_restores_group_leader() ->
    Sink = spawn_sink(),
    try
        with_group_leader_probe_class('BT2963RestoreGlTest', fun(Pid) ->
            {group_leader, Before} = erlang:process_info(Pid, group_leader),
            put(beamtalk_entry_group_leader, Sink),
            ?assertEqual(
                {Sink, Sink},
                beamtalk_class_dispatch:class_send(Pid, testGroupLeader, [])
            ),
            erase(beamtalk_entry_group_leader),
            ?assertEqual({group_leader, Before}, erlang:process_info(Pid, group_leader)),
            ?assertEqual(
                {Before, undefined},
                beamtalk_class_dispatch:class_send(Pid, testGroupLeader, [])
            )
        end)
    after
        erase(beamtalk_entry_group_leader),
        Sink ! stop
    end.

%% A sink that died before the call (client disconnected mid-dispatch) must not
%% take the class gen_server down with it: `group_leader/2` raises badarg on a
%% dead pid, so the swap is skipped and the method runs under the original.
%% White-box: plants a dead `beamtalk_entry_group_leader` process-dictionary entry to pin that `class_send` ignores it.
test_class_send_ignores_dead_entry_group_leader() ->
    Dead = spawn_sink(),
    Ref = monitor(process, Dead),
    Dead ! stop,
    ?awaitMessage({'DOWN', Ref, process, Dead, _}),
    try
        put(beamtalk_entry_group_leader, Dead),
        with_group_leader_probe_class('BT2963DeadGlTest', fun(Pid) ->
            {group_leader, ClassGl} = erlang:process_info(Pid, group_leader),
            ?assertEqual(
                {ClassGl, Dead},
                beamtalk_class_dispatch:class_send(Pid, testGroupLeader, [])
            )
        end)
    after
        erase(beamtalk_entry_group_leader)
    end.

%%% ============================================================================
%%% 7. self_class_name — the class named in self-instantiation errors
%%%
%%% The self-instantiation error path (class_send(self(), spawn, []) when the
%%% class row has no usable class metadata) names the class from the pid
%%% reverse index (`beamtalk_object_class_read:own_class_name/0`), or `unknown`. A registered process
%%% name is NOT consulted (class_name_from_pid/1 used to parse it; BT-4892).
%%% ============================================================================

self_class_name_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"reverse-index class name is used", fun test_class_name_from_index/0},
        {"unregistered process yields unknown class name",
            fun test_class_name_from_unregistered_pid/0},
        {"registered name is not parsed for the class name",
            fun test_class_name_ignores_registered_name/0}
    ]}.

%% A class name in the pid reverse index, but no row (so no module): the
%% self-instantiation fallback error names that class.
test_class_name_from_index() ->
    ClassName = 'BT4892DictNameTestClass',
    beamtalk_test_class_row:as_class_process(ClassName),
    try
        ?assertBtError(
            instantiation_error, ClassName, beamtalk_class_dispatch:class_send(self(), spawn, [])
        )
    after
        beamtalk_test_class_row:forget_class_process(ClassName)
    end.

%% An anonymous (unregistered) process with no reverse-index entry:
%% the class name is `unknown`.
test_class_name_from_unregistered_pid() ->
    Parent = self(),
    spawn(fun() ->
        try
            beamtalk_class_dispatch:class_send(self(), spawn, [])
        catch
            %% BT-4900: kept hand-written - raises inside a spawned process and reports the error by message
            error:#{error := Error} ->
                Parent ! {error_received, Error}
        end
    end),
    receive
        {error_received, #beamtalk_error{kind = instantiation_error, class = unknown}} ->
            ok
    after 5000 ->
        ?assert(false)
    end.

%% A process registered as beamtalk_class_<Name> but with no reverse-index
%% entry is `unknown`: the registered name is no longer parsed.
test_class_name_ignores_registered_name() ->
    RegName = beamtalk_class_BT4892RegisteredOnly,
    register(RegName, self()),
    try
        ?assertBtError(
            instantiation_error, unknown, beamtalk_class_dispatch:class_send(self(), spawn, [])
        )
    after
        unregister(RegName)
    end.

%%% ============================================================================
%%% 8. find_class_method_in_ancestors — chain traversal
%%% ============================================================================

class_method_chain_traversal_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"selector found in parent class is returned", fun test_chain_finds_parent_method/0},
        {"selector not in any ancestor returns not_found", fun test_chain_not_found_anywhere/0},
        {"max depth guard fires at depth > 20 via 22-class chain", fun test_chain_depth_limit/0},
        {"ETS-missing class terminates with none before depth guard",
            fun test_chain_none_termination/0}
    ]}.

%% Register a parent and child class; child's handle_class_method_call
%% walks to parent and finds the method there.
test_chain_finds_parent_method() ->
    ParentName = 'BT1085Parent',
    ChildName = 'BT1085Child',

    ParentInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testSuccess => <<>>}
    },
    ChildInfo = #{
        superclass => ParentName,
        module => some_unloaded_module_bt1085,
        class_methods => #{}
    },

    {ok, ParentPid} = beamtalk_object_class:start_link(ParentName, ParentInfo),
    {ok, ChildPid} = beamtalk_object_class:start_link(ChildName, ChildInfo),
    beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
        %% handle_class_method_call on child for testSuccess — not in child,
        %% walks to parent and invokes beamtalk_class_dispatch_test_helper:class_testSuccess/1.
        Result = gen_server:call(
            ChildPid,
            {class_method_call, testSuccess, [], beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertMatch({ok, test_success_result}, Result)
    end).

%% Selector not found in any ancestor → {error, not_found}.
test_chain_not_found_anywhere() ->
    ClassName = 'BT1085ChainNotFound',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        Result = gen_server:call(
            Pid,
            {class_method_call, completelyAbsentSelector, [],
                beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertEqual({error, not_found}, Result)
    end).

%% The ?MAX_HIERARCHY_DEPTH guard terminates runaway chain walks gracefully.
%%
%% Build 22 actual class processes (BT1085Depth0 … BT1085Depth21) where each
%% has the next as its superclass, and BT1085Depth21 points to the non-running
%% BT1085Depth22.  The walk increments the depth counter at each level:
%%   BT1085Depth1 → depth 0, BT1085Depth2 → depth 1, …, BT1085Depth21 → depth 20,
%%   BT1085Depth22 → depth 21 (21 > MAX_HIERARCHY_DEPTH=20) → guard fires.
test_chain_depth_limit() ->
    %% Build a 22-process chain; the 22nd class's superclass is a phantom name
    %% (not started) so the depth guard fires before any lookup attempt on it.
    N = 21,
    % elp:fixme W0023 intentional atom creation
    Names = [
        list_to_atom("BT1085Depth" ++ integer_to_list(I))
     || I <- lists:seq(0, N)
    ],
    % elp:fixme W0023 intentional atom creation
    PhantomName = list_to_atom("BT1085Depth" ++ integer_to_list(N + 1)),
    Pids = lists:map(
        fun(I) ->
            Name = lists:nth(I + 1, Names),
            Superclass =
                if
                    I < N -> lists:nth(I + 2, Names);
                    true -> PhantomName
                end,
            {ok, Pid} = beamtalk_object_class:start_link(Name, #{
                superclass => Superclass,
                module => bt1085_depth_test_nonexistent,
                class_methods => #{}
            }),
            Pid
        end,
        lists:seq(0, N)
    ),
    try
        %% Walk from BT1085Depth0; depth guard fires at depth 21 before
        %% touching the phantom BT1085Depth22.
        Result = beamtalk_class_dispatch:handle_class_method_call(
            chainDepthTestSelector, [], hd(Names), bt1085_depth_test_nonexistent, #{}
        ),
        ?assertEqual({error, not_found}, Result)
    after
        lists:foreach(
            fun(P) ->
                beamtalk_test_proc:stop(P)
            end,
            Pids
        )
    end.

%% ETS-missing class (superclass_from_ets returns none) terminates immediately.
%% This is the common fast path; the depth guard above covers the deep-chain path.
test_chain_none_termination() ->
    ClassName = 'BT1085NoChain',
    %% Class not in ETS so superclass_from_ets returns none on first call.
    Result = beamtalk_class_dispatch:handle_class_method_call(
        anySelector, [], ClassName, some_module, #{}
    ),
    ?assertEqual({error, not_found}, Result).

%%% ============================================================================
%%% 9. metaclass_send via gen_server path (minimal)
%%% ============================================================================

metaclass_send_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"metaclass_method_call found locally returns result", fun test_metaclass_method_found/0}
    ]}.

test_metaclass_method_found() ->
    ClassName = 'BT1085MetaTest',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testSuccess => <<>>}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        %% metaclass_method_call uses the same handler as class_method_call
        Result = gen_server:call(
            Pid,
            {metaclass_method_call, testSuccess, [],
                beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertMatch({ok, test_success_result}, Result)
    end).

%%% ============================================================================
%%% 10. undef classification — indirect tests via handle_class_method_call
%%% ============================================================================

undef_classification_extended_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"local method, module not loaded → class_not_found with local hint",
            fun test_undef_local_module_not_loaded/0},
        {"local method, module loaded but method absent → does_not_understand with local hint",
            fun test_undef_local_method_not_found/0},
        {"inherited method, module not loaded → class_not_found with inheritance hint",
            fun test_undef_inherited_module_not_loaded/0},
        {"inherited method, module loaded, absent → does_not_understand, inheritance hint",
            fun test_undef_inherited_method_not_found/0}
    ]}.

%% Local class method, module not loaded → class_not_found with hint naming the class.
test_undef_local_module_not_loaded() ->
    ClassName = 'BT1963LocalUndefClass',
    LocalMethods = #{myMethod => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        myMethod, [], ClassName, bt1963_nonexistent_local_module, LocalMethods
    ),
    ?assertMatch({reply, {error, #beamtalk_error{kind = class_not_found}}}, Result),
    {reply, {error, #beamtalk_error{hint = Hint}}} = Result,
    %% Hint should mention the class name but NOT "inherits" (local method).
    ?assert(binary:match(element(2, Hint), atom_to_binary(ClassName, utf8)) =/= nomatch),
    ?assertEqual(nomatch, binary:match(element(2, Hint), <<"inherits">>)).

%% Local class method, module loaded but function absent → does_not_understand.
test_undef_local_method_not_found() ->
    ClassName = 'BT1963LocalDNUClass',
    %% `erlang` is always loaded but has no class_absentLocalMethod/1.
    LocalMethods = #{absentLocalMethod => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        absentLocalMethod, [], ClassName, erlang, LocalMethods
    ),
    ?assertMatch({reply, {error, #beamtalk_error{kind = does_not_understand}}}, Result),
    {reply, {error, #beamtalk_error{hint = Hint}}} = Result,
    %% Hint should name the selector and NOT mention "inherited".
    ?assert(binary:match(element(2, Hint), <<"absentLocalMethod">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(element(2, Hint), <<"inherited">>)).

%% Inherited method, defining class module not loaded → class_not_found with inheritance hint.
test_undef_inherited_module_not_loaded() ->
    ParentName = 'BT1963UndefParent',
    ChildName = 'BT1963UndefChild',
    ParentInfo = #{
        superclass => none,
        module => bt1963_undef_parent_nonexistent,
        class_methods => #{inheritedSelector => <<>>}
    },
    ChildInfo = #{
        superclass => ParentName,
        module => bt1963_undef_child_mod,
        class_methods => #{}
    },
    {ok, ParentPid} = beamtalk_object_class:start_link(ParentName, ParentInfo),
    {ok, ChildPid} = beamtalk_object_class:start_link(ChildName, ChildInfo),
    beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
        Result = gen_server:call(
            ChildPid,
            {class_method_call, inheritedSelector, [],
                beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result),
        {error, #beamtalk_error{hint = Hint}} = Result,
        ?assert(binary:match(element(2, Hint), <<"inherits">>) =/= nomatch)
    end).

%% Inherited method, defining class module loaded but function absent → does_not_understand.
test_undef_inherited_method_not_found() ->
    ParentName = 'BT1963DNUParent',
    ChildName = 'BT1963DNUChild',
    %% `erlang` is always loaded but won't have class_inheritedAbsentSel/2.
    ParentInfo = #{
        superclass => none,
        module => erlang,
        class_methods => #{inheritedAbsentSel => <<>>}
    },
    ChildInfo = #{
        superclass => ParentName,
        module => bt1963_dnu_child_mod,
        class_methods => #{}
    },
    {ok, ParentPid} = beamtalk_object_class:start_link(ParentName, ParentInfo),
    {ok, ChildPid} = beamtalk_object_class:start_link(ChildName, ChildInfo),
    beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
        Result = gen_server:call(
            ChildPid,
            {class_method_call, inheritedAbsentSel, [],
                beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result),
        {error, #beamtalk_error{hint = Hint}} = Result,
        ?assert(binary:match(element(2, Hint), <<"inherited">>) =/= nomatch)
    end).

%%% ============================================================================
%%% 11. invoke_class_method error paths
%%% ============================================================================

invoke_class_method_errors_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"internal undef in method body returns {error, undef}", fun test_invoke_internal_undef/0},
        {"method that raises error returns {error, Reason}", fun test_invoke_raises_error/0},
        {"connected Program exit: passes through the apply catch",
            fun test_invoke_script_exit_passthrough/0},
        {"multi-arg keyword selector dispatches correctly", fun test_invoke_two_arg_keyword/0},
        {"NLR relay replies {error, Nlr}", fun test_invoke_nlr_relay_replies_nlr/0}
    ]}.

%% class method that calls a non-existent function internally → {error, undef}.
test_invoke_internal_undef() ->
    LocalMethods = #{testInternalUndef => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        testInternalUndef,
        [],
        'BT1963InternalUndefClass',
        beamtalk_class_dispatch_test_helper,
        LocalMethods
    ),
    ?assertMatch({reply, {error, undef}}, Result).

%% class method that raises error(test_deliberate_error) → {error, test_deliberate_error}.
test_invoke_raises_error() ->
    LocalMethods = #{testRaise => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        testRaise,
        [],
        'BT1963RaiseClass',
        beamtalk_class_dispatch_test_helper,
        LocalMethods
    ),
    %% BT-4829: the reply carries the wrapped exception with the class
    %% process's own stacktrace, not the bare reason.
    ?assertMatch({reply, {error, #{raw_stacktrace := [_ | _]}}}, Result),
    {reply, {error, Err}} = Result,
    ?assertEqual(
        test_deliberate_error, maps:get(reason, (maps:get(error, Err))#beamtalk_error.details)
    ).

%% A class method raising the connected `Program exit:` signal
%% (`throw({beamtalk_script_exit, 7})`) is passed through the apply catch as
%% `{error, {beamtalk_script_exit, 7}}` — no "method failed" log, ready for
%% class_send_dispatch/3 to re-raise as a throw.
test_invoke_script_exit_passthrough() ->
    LocalMethods = #{testScriptExit => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        testScriptExit,
        [],
        'BT2691ScriptExitClass',
        beamtalk_class_dispatch_test_helper,
        LocalMethods
    ),
    ?assertMatch({reply, {error, {beamtalk_script_exit, 7}}}, Result).

%% Two-argument keyword selector dispatches correctly.
test_invoke_two_arg_keyword() ->
    LocalMethods = #{'testTwoArgs:and:' => <<>>},
    Result = beamtalk_class_dispatch:handle_class_method_call(
        'testTwoArgs:and:',
        [alpha, beta],
        'BT1963TwoArgClass',
        beamtalk_class_dispatch_test_helper,
        LocalMethods
    ),
    ?assertMatch({reply, {ok, {two_args, alpha, beta}}}, Result).

%% ADR 0110: a foreign `^` (NLR throw) relaying out of a class method replies
%% `{error, Nlr}` so the caller re-throws it.
test_invoke_nlr_relay_replies_nlr() ->
    Result = beamtalk_class_dispatch:handle_class_method_call(
        testNlrThrow,
        [],
        'BT3707NlrClass',
        beamtalk_class_dispatch_test_helper,
        #{testNlrThrow => <<>>}
    ),
    ?assertEqual({reply, {error, {'$bt_nlr', bt3036_token, nlr_value, nlr_state}}}, Result).

%%% ============================================================================
%%% 12. class_send instantiation variants
%%% ============================================================================

class_send_instantiation_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"class_send spawnWith: with map creates actor", fun test_class_send_spawn_with_map/0},
        {"class_send new: exercises the new: clause path", fun test_class_send_new_colon/0}
    ]}.

%% class_send(Pid, 'spawnWith:', [Map]) creates an actor with initial state.
test_class_send_spawn_with_map() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    CounterPid = beamtalk_class_registry:whereis_class('Counter'),
    ?assertNotEqual(undefined, CounterPid),
    InitState = #{},
    Result = beamtalk_class_dispatch:class_send(CounterPid, 'spawnWith:', [InitState]),
    try
        ?assertMatch(#beamtalk_object{class = 'Counter'}, Result)
        %% Stops a spawned actor, not a class: kept as try/after (not with_class).
    after
        case Result of
            #beamtalk_object{pid = ActorPid} when is_pid(ActorPid) ->
                beamtalk_test_proc:stop(ActorPid);
            _ ->
                ok
        end
    end.

%% class_send(Pid, 'new:', [Map]) exercises the new: clause path in class_send.
%% Uses a test class with a custom new handler that just returns the map.
test_class_send_new_colon() ->
    ClassName = 'BT1963NewColonTest',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testSuccess => <<>>}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        %% The new: clause calls gen_server:call(Pid, {new, [Map]}).
        %% The helper module exports no new/0, so instantiation routes this through
        %% the generic, module-free instantiation path, returning a
        %% $beamtalk_class-tagged instance map (without this it would raise
        %% because there was no real new handler). The new: clause path is
        %% still exercised; the observable is now a generic instance.
        Result = beamtalk_class_dispatch:class_send(Pid, 'new:', [#{}]),
        ?assert(is_map(Result))
    end).

%%% ============================================================================
%%% 13. handle_self_instantiation error paths
%%% ============================================================================

self_instantiation_error_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"self-send new: without process dict raises instantiation_error",
            fun test_self_instantiation_new_colon_error/0},
        {"self-send spawnWith: without process dict raises instantiation_error",
            fun test_self_instantiation_spawn_with_error/0}
    ]}.

%% class_send(self(), 'new:', [Map]) when process dict has no class metadata
%% triggers handle_self_instantiation → handle_self_instantiation_error.
test_self_instantiation_new_colon_error() ->
    ?assertBtError(instantiation_error, beamtalk_class_dispatch:class_send(self(), 'new:', [#{}])).

%% class_send(self(), 'spawnWith:', [Map]) when process dict has no class metadata
%% triggers handle_self_instantiation → handle_self_instantiation_error.
test_self_instantiation_spawn_with_error() ->
    ?assertBtError(
        instantiation_error, beamtalk_class_dispatch:class_send(self(), 'spawnWith:', [#{}])
    ).

%%% ============================================================================
%%% 14. class_send_with_recovery — noproc crash recovery
%%% ============================================================================

class_send_recovery_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"class_send to dead pid with unknown class raises class_not_found",
            fun test_send_dead_pid_unknown/0},
        {"class_send to dead pid logs structured error", fun test_send_dead_pid_structured_error/0}
    ]}.

%% Sending to a dead pid that isn't in the class registry raises class_not_found.
test_send_dead_pid_unknown() ->
    %% Spawn and immediately kill a process so we have a valid-looking dead pid.
    DeadPid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(DeadPid),
    ?assertBtError(class_not_found, beamtalk_class_dispatch:class_send(DeadPid, someMethod, [])).

%% Sending to a dead class pid gives a structured error with correct hint.
test_send_dead_pid_structured_error() ->
    DeadPid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(DeadPid),
    %% Hint should mention pid not found or not running.
    ?assertBtErrorHintContains(
        class_not_found,
        _,
        _,
        <<"not">>,
        beamtalk_class_dispatch:class_send(DeadPid, testSelector, [])
    ).

%%% ============================================================================
%%% 15. metaclass_send extended tests
%%% ============================================================================

metaclass_send_extended_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"metaclass_method_call not found returns {error, not_found}",
            fun test_metaclass_method_not_found/0},
        {"metaclass_send to dead pid raises class_not_found", fun test_metaclass_dead_pid/0}
    ]}.

%% metaclass_method_call for absent selector returns {error, not_found}.
test_metaclass_method_not_found() ->
    ClassName = 'BT1963MetaDNU',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        Result = gen_server:call(
            Pid,
            {metaclass_method_call, absentSelector, [],
                beamtalk_class_dispatch:local_session_context()}
        ),
        ?assertEqual({error, not_found}, Result)
    end).

%% metaclass_send to a dead pid raises class_not_found (crash recovery path).
test_metaclass_dead_pid() ->
    DeadPid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(DeadPid),
    Self = beamtalk_class_object:new_meta('Bt5939DeadMeta', DeadPid),
    ?assertBtError(
        class_not_found, beamtalk_class_dispatch:metaclass_send(DeadPid, someMethod, [], Self)
    ).

%%% ============================================================================
%%% 16. try_class_chain_fallthrough via class_send
%%% ============================================================================

class_chain_fallthrough_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"class_send falls through to Class chain for printString",
            fun test_fallthrough_print_string/0}
    ]}.

%% When a class method is not found locally, class_send_dispatch falls
%% through to try_class_chain_fallthrough which checks the Class chain.
%% printString is defined on Object (via Class chain) and returns a string.
test_fallthrough_print_string() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    CounterPid = beamtalk_class_registry:whereis_class('Counter'),
    ?assertNotEqual(undefined, CounterPid),
    Result = beamtalk_class_dispatch:class_send(CounterPid, printString, []),
    ?assertMatch({beamtalk_string, _}, Result).

%%% ============================================================================
%%% Additional dispatch-pipeline coverage
%%% ============================================================================

%% class_send with an unexpected result shape from the class gen_server falls
%% through to unwrap_class_call/1 (the "Other" branch in class_send_dispatch).
%% We simulate this by sending a message the class gen_server will reply to
%% with a bare tuple using handle_call — use the generic catch-all which
%% returns {ok, Result} or {error, ...}, ensuring normal flow. This test
%% verifies that a successful {ok, Value} is correctly unwrapped when a
%% user-defined class method returns a simple value.
class_send_user_method_unwrap_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"user-defined class method returns unwrapped value", fun test_class_send_unwrap_ok_tuple/0}
    ]}.

test_class_send_unwrap_ok_tuple() ->
    ClassName = 'BT1981UnwrapTestClass',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testSuccess => <<>>}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        %% class_send routes through class_send_dispatch → class_method_call
        %% → {ok, test_success_result} → returned as-is.
        Result = beamtalk_class_dispatch:class_send(Pid, testSuccess, []),
        ?assertEqual(test_success_result, Result)
    end).

%% BT-4679: the former class_send_self_instantiation_* tests. Directly invoking class_send
%% with self() as the ClassPid triggers handle_self_instantiation, which reads the
%% class's own row (ADR 0158); each row sets up (or leaves out) that identity and expects
%% an instantiation_error. {Label, Selector, Args, Setup}, where Setup lists
%% `{identity, Name}` (the pid reverse index names this process `Name`) and
%% `{row, Name, Module, IsAbstract}` (a row for `Name`; `undefined` leaves a fact unset).
class_send_self_instantiation_error_test_() ->
    [
        {Label, fun() -> class_send_self_instantiation_error_case(Selector, Args, Setup) end}
     || {Label, Selector, Args, Setup} <- [
            %% No identity, no row in an eunit worker: instantiation_error.
            {"missing metadata, new", 'new', [], []},
            {"missing metadata, new:", 'new:', [#{}], []},
            {"missing metadata, spawn", spawn, [], []},
            {"missing metadata, spawnWith:", 'spawnWith:', [#{}], []},
            %% class name set but module and is_abstract unset: second clause.
            {"missing module", 'new', [], [
                {identity, 'BT1981SelfInstMissingModule'},
                {row, 'BT1981SelfInstMissingModule', undefined, undefined}
            ]},
            %% class name and module set but is_abstract unset: third clause.
            {"missing is_abstract", 'new', [], [
                {identity, 'BT1981SelfInstNoAbstract'},
                {row, 'BT1981SelfInstNoAbstract', some_fake_module, undefined}
            ]},
            %% is_abstract set to a non-boolean: catch-all final clause.
            {"corrupt is_abstract", 'new', [], [
                {identity, 'BT1981SelfInstCorrupt'},
                {row, 'BT1981SelfInstCorrupt', some_fake_module, not_a_boolean}
            ]},
            %% No class name: handle_self_instantiation_error names the class `unknown`.
            {"unregistered process, no metadata", 'new', [], []}
        ]
    ].

class_send_self_instantiation_error_case(Selector, Args, Setup) ->
    ok = apply_self_class_setup(Setup),
    try
        ?assertBtError(
            instantiation_error, beamtalk_class_dispatch:class_send(self(), Selector, Args)
        )
    after
        clear_self_class_setup(Setup)
    end.

%% Make this process a class process as far as a reader can tell (see the table above).
apply_self_class_setup(Setup) ->
    ok = beamtalk_class_metadata:new(),
    lists:foreach(
        fun
            ({identity, Name}) ->
                beamtalk_test_class_row:as_class_process(Name);
            ({row, Name, Module, IsAbstract}) ->
                beamtalk_test_class_row:insert(Name, Module, [], none, undefined),
                %% `put_facts/2` takes any term: the corrupt case is a non-boolean.
                beamtalk_test_class_row:put_facts(Name, #{is_abstract => IsAbstract})
        end,
        Setup
    ).

clear_self_class_setup(Setup) ->
    lists:foreach(
        fun
            ({identity, Name}) -> beamtalk_test_class_row:forget_class_process(Name);
            ({row, Name, _, _}) -> beamtalk_test_class_row:delete(Name)
        end,
        Setup
    ).

%% `self class <selector>` inside a class method routes through metaclass_send with
%% Pid =:= self(). The previous implementation issued a
%% `gen_server:call(self(), {metaclass_method_call, ...})` and deadlocked with
%% `{calling_self, ...}`. The self-call branch now short-circuits spawn/new selectors to the
%% row-backed helpers and raises a structured dispatch_error for anything
%% else.
%% BT-4679: the former metaclass_send_self_call_* tests.
%% {Label, ExpectedKind, Selector, Args, Setup}, Setup as for the table above.
metaclass_send_self_call_test_() ->
    [
        {Label, fun() -> metaclass_send_self_call_case(Kind, Selector, Args, Setup) end}
     || {Label, Kind, Selector, Args, Setup} <- [
            {"spawnWith: with missing metadata", instantiation_error, 'spawnWith:', [#{}], []},
            {"spawnWith:as: with missing metadata", instantiation_error, 'spawnWith:as:',
                [#{}, anyName], []},
            {"unknown selector raises dispatch_error", dispatch_error, someUserSelector, [], []},
            %% Guard in handle_metaclass_self_named_spawn/3 must reject `Module = undefined`
            %% explicitly: `is_atom(undefined)` returns true, so a row with the
            %% name/is_abstract facts set but no module would otherwise
            %% slip through into `class_self_spawn_*` and crash.
            {"named spawn with missing module metadata", instantiation_error, 'spawnWith:as:',
                [#{}, anyName], [
                    {identity, 'BT2005GuardTestClass'},
                    {row, 'BT2005GuardTestClass', undefined, false}
                ]}
        ]
    ].

metaclass_send_self_call_case(Kind, Selector, Args, Setup) ->
    Self = beamtalk_class_object:new_meta('Object', self()),
    ok = apply_self_class_setup(Setup),
    try
        ?assertBtError(Kind, beamtalk_class_dispatch:metaclass_send(self(), Selector, Args, Self))
    after
        clear_self_class_setup(Setup)
    end.

%% is_test_execution_selector branches — exhaustively cover each test selector.
is_test_execution_selector_exhaustive_test() ->
    ?assert(beamtalk_class_dispatch:is_test_execution_selector(runAll)),
    ?assert(beamtalk_class_dispatch:is_test_execution_selector('runAll:')),
    ?assert(beamtalk_class_dispatch:is_test_execution_selector('run:')),
    ?assert(beamtalk_class_dispatch:is_test_execution_selector('run:method:')),
    ?assertNot(beamtalk_class_dispatch:is_test_execution_selector(anyOther)),
    ?assertNot(beamtalk_class_dispatch:is_test_execution_selector('increment')).

%% class_method_fun_name prefixing behaviour for keyword selectors.
class_method_fun_name_keyword_test() ->
    ?assertEqual(
        'class_withAll:',
        beamtalk_class_dispatch:class_method_fun_name('withAll:')
    ),
    ?assertEqual(
        'class_from:to:',
        beamtalk_class_dispatch:class_method_fun_name('from:to:')
    ).

%% class_send_dispatch 'Other' branch: a method that returns {error, RealError}
%% (not not_found) flows through unwrap_class_call which re-raises.
class_send_dispatch_returns_real_error_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"class method returning {error, beamtalk_error} is re-raised",
            fun test_class_send_dispatch_real_error/0}
    ]}.

test_class_send_dispatch_real_error() ->
    %% beamtalk_class_dispatch_test_helper:class_testRaise/1 does error(test_deliberate_error),
    %% which invoke_class_method catches and returns as {reply, {error, Err}}.
    %% class_send_dispatch then hits the Other-branch → unwrap_class_call → raises.
    ClassName = 'BT1981RealErrorTestClass',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testRaise => <<>>}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        ?assertError(
            _,
            beamtalk_class_dispatch:class_send(Pid, testRaise, [])
        )
    end).

%% try_class_chain_fallthrough with a class method that raises a non-DNU error.
%% class_send routes to the fallthrough, which returns {error, Error} — the
%% real-error branch wraps and re-raises via error(Wrapped).
class_chain_fallthrough_real_error_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup_runtime/0, fun teardown_runtime/1, fun(_) ->
        [{"fallthrough propagates real Class chain errors", fun test_fallthrough_real_error/0}]
    end}.

test_fallthrough_real_error() ->
    %% Send an unknown selector to a class object — this falls through into
    %% the Class chain and eventually surfaces DNU. We simply assert the
    %% operation raises a beamtalk exception.
    ok = beamtalk_test_class:ensure_counter_loaded(),
    CounterPid = beamtalk_class_registry:whereis_class('Counter'),
    ?assertError(
        #{'$beamtalk_class' := _, error := _},
        beamtalk_class_dispatch:class_send(CounterPid, zzNonExistentClassSel, [])
    ).

%% class_send on an already-dead class gen_server exercises the recovery
%% path; without a registered restartable class, it surfaces class_not_found.
class_send_recovery_unregistered_pid_test() ->
    %% Spawn and immediately kill a process whose pid isn't in the registry.
    Pid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(Pid),
    ?assertNot(is_process_alive(Pid)),
    ?assertBtError(class_not_found, beamtalk_class_dispatch:class_send(Pid, anySelector, [])).

%% metaclass_send_dispatch: route to a dead metaclass pid exercises recovery
metaclass_send_unregistered_pid_test() ->
    Pid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(Pid),
    ?assertNot(is_process_alive(Pid)),
    Self = beamtalk_class_object:new_meta('Bt5939UnregisteredMeta', Pid),
    ?assertError(
        #{'$beamtalk_class' := _, error := _},
        beamtalk_class_dispatch:metaclass_send(Pid, anySelector, [], Self)
    ).

%% metaclass_send_dispatch fallthrough: when metaclass_method_call returns
%% not_found, dispatch falls through to beamtalk_dispatch:lookup on 'Metaclass'.
%% If 'Metaclass' is not registered, class_not_found gracefully raises DNU.
metaclass_send_fallthrough_class_not_found_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"metaclass fallthrough raises DNU when Metaclass not registered",
            fun test_metaclass_fallthrough_dnu/0}
    ]}.

test_metaclass_fallthrough_dnu() ->
    ClassName = 'BT1981MetaFallthrough',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    Self = beamtalk_class_object:new_meta('Bt5939UnregisteredMeta', Pid),
    beamtalk_test_class:with_class(Pid, fun() ->
        %% Unknown selector → metaclass_method_call returns {error, not_found}
        %% → falls through to beamtalk_dispatch:lookup(Sel, [], Self, #{}, 'Metaclass')
        %% → 'Metaclass' not registered → class_not_found → graceful DNU raise.
        ?assertBtError(
            does_not_understand,
            beamtalk_class_dispatch:metaclass_send(Pid, zzFakeSelector, [], Self)
        )
    end).

%% class_send test selector uses long timeout (300000ms); exercise the
%% test-selector branch in class_send_dispatch by dispatching runAll to
%% a class that doesn't define it → {error, not_found} → fallthrough
%% raises DNU.
class_send_test_selector_timeout_branch_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"test selector uses longer timeout in class_send_dispatch",
            fun test_class_send_test_selector/0}
    ]}.

test_class_send_test_selector() ->
    ClassName = 'BT1981TestSelectorClass',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        %% runAll is a test execution selector → test-timeout branch.
        %% Not defined → {error, not_found} → fallthrough → DNU raise.
        ?assertError(
            _,
            beamtalk_class_dispatch:class_send(Pid, runAll, [])
        )
    end).

%% handle_self_instantiation successful type-dispatch branches — fire the
%% Type=new/Type=spawn cases with a bogus module so instantiation itself
%% fails, but the dispatch branch executes first.
class_send_self_instantiation_new_dispatch_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"handle_self_instantiation Type=new dispatch branch fires",
            fun test_self_instantiation_new_branch/0},
        {"handle_self_instantiation Type=spawn dispatch branch fires",
            fun test_self_instantiation_spawn_branch/0}
    ]}.

test_self_instantiation_new_branch() ->
    Setup = [
        {identity, 'BT1981SelfInstNew'},
        {row, 'BT1981SelfInstNew', bt1981_nonexistent_module, false}
    ],
    ok = apply_self_class_setup(Setup),
    try
        %% Dispatch hits Type=new branch → calls class_self_new which will
        %% itself fail (module doesn't exist), but the branch is covered.
        _ =
            (try
                beamtalk_class_dispatch:class_send(self(), 'new', [])
            catch
                _:_ -> ok
            end),
        ok
    after
        clear_self_class_setup(Setup)
    end.

test_self_instantiation_spawn_branch() ->
    Setup = [
        {identity, 'BT1981SelfInstSpawn'},
        {row, 'BT1981SelfInstSpawn', bt1981_nonexistent_module, false}
    ],
    ok = apply_self_class_setup(Setup),
    try
        _ =
            (try
                beamtalk_class_dispatch:class_send(self(), spawn, [])
            catch
                _:_ -> ok
            end),
        ok
    after
        clear_self_class_setup(Setup)
    end.

%%% ============================================================================
%%% ADR 0084: runtime class-side fun dispatch
%%% ============================================================================

runtime_class_method_fun_test_() ->
    {foreach, fun setup_minimal/0, fun teardown_pids/1, [
        {"register-time class-method fun is callable", fun test_runtime_fun_callable/0},
        {"a reloaded class-method fun installs a callable class-method fun",
            fun test_put_class_method_live/0},
        {"subclass dispatches an inherited runtime class method via the store",
            fun test_inherited_runtime_class_method/0},
        {"a runtime fun shadows a compiled class method of the same selector",
            fun test_runtime_fun_shadows_compiled/0},
        {"compiled selectors on a mixed class still dispatch to the module",
            fun test_mixed_class_compiled_selector/0},
        {"compile-time-only class keeps the gate flag closed and skips the store",
            fun test_compile_only_class_gate_closed/0},
        {"a runtime class-method fun that raises surfaces a structured error",
            fun test_runtime_fun_raises/0},
        {"class_self_dispatch_local resolves local, inherited, and DNU",
            fun test_class_self_dispatch_local/0}
    ]}.

%% A class-method fun supplied at registration is callable.
test_runtime_fun_callable() ->
    ClassName = 'BT2266ThreadVars',
    AddFun = fun(_ClassSelf, N) -> N + 1 end,
    ClassInfo = #{
        superclass => none,
        module => bt2266_no_module,
        class_methods => #{'add:' => #{block => AddFun, arity => 2}}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        ?assert(beamtalk_class_metadata:has_runtime_class_methods(ClassName)),
        ?assertEqual(1, beamtalk_class_dispatch:class_send(Pid, 'add:', [0])),
        ?assertEqual(3, beamtalk_class_dispatch:class_send(Pid, 'add:', [2]))
    end).

%% A reloaded class-method fun installs a class-method fun on a live class object.
test_put_class_method_live() ->
    ClassName = 'BT2266LivePut',
    ClassInfo = #{
        superclass => none,
        module => bt2266_no_module,
        class_methods => #{}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        %% Before install: the gate is closed.
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods(ClassName)),
        GetCount = fun(_ClassSelf) -> 10 end,
        ok = beamtalk_test_class_row:reload_class_fun(Pid, getCount, GetCount),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods(ClassName)),
        ?assertEqual(10, beamtalk_class_dispatch:class_send(Pid, getCount, []))
    end).

%% A subclass dispatches a runtime class method defined on an ancestor. The fun
%% is resolved from the retrieval store keyed by the DEFINING class (the parent),
%% so the walk uses only ETS — no gen_server hop into the parent.
test_inherited_runtime_class_method() ->
    ParentName = 'BT2266InhParent',
    ChildName = 'BT2266InhChild',
    GreetFun = fun(_ClassSelf, Name) -> {greeting, Name} end,
    ParentInfo = #{
        superclass => none,
        module => bt2266_parent_no_module,
        class_methods => #{'greet:' => #{block => GreetFun, arity => 2}}
    },
    ChildInfo = #{
        superclass => ParentName,
        module => bt2266_child_no_module,
        class_methods => #{}
    },
    {ok, ParentPid} = beamtalk_object_class:start_link(ParentName, ParentInfo),
    {ok, ChildPid} = beamtalk_object_class:start_link(ChildName, ChildInfo),
    beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
        ?assertEqual(
            {greeting, world},
            beamtalk_class_dispatch:class_send(ChildPid, 'greet:', [world])
        ),
        %% The fun lives under the defining (parent) class; the child has no
        %% runtime class methods of its own.
        ?assertMatch(
            {ok, #{block := _}},
            beamtalk_class_metadata:lookup_class_method_fun(ParentName, 'greet:')
        ),
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods(ChildName))
    end).

%% A runtime fun installed for a selector that the compiled module also exports
%% shadows the compiled export (last writer wins, mirroring instance live-patch).
test_runtime_fun_shadows_compiled() ->
    ClassName = 'BT2266Shadow',
    OverrideFun = fun(_ClassSelf) -> overridden_value end,
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testSuccess => #{block => OverrideFun, arity => 1}}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        %% Compiled class_testSuccess/1 returns test_success_result; the runtime
        %% fun shadows it.
        ?assertEqual(overridden_value, beamtalk_class_dispatch:class_send(Pid, testSuccess, []))
    end).

%% On a class carrying both a runtime fun and a compiled-method reference, the
%% compiled selector still dispatches to the module export even though the gate
%% flag is open (set by the runtime fun).
test_mixed_class_compiled_selector() ->
    ClassName = 'BT2266Mixed',
    RuntimeFun = fun(_ClassSelf) -> from_runtime end,
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{
            runtimeOnly => #{block => RuntimeFun, arity => 1},
            testSuccess => #{arity => 1}
        }
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        ?assert(beamtalk_class_metadata:has_runtime_class_methods(ClassName)),
        ?assertEqual(from_runtime, beamtalk_class_dispatch:class_send(Pid, runtimeOnly, [])),
        %% testSuccess has no runtime fun → falls through to the compiled export.
        ?assertEqual(
            error, beamtalk_class_metadata:lookup_class_method_fun(ClassName, testSuccess)
        ),
        ?assertEqual(test_success_result, beamtalk_class_dispatch:class_send(Pid, testSuccess, []))
    end).

%% A class with only compiled-method references keeps the gate flag closed, so
%% dispatch never consults the funs store and goes straight to the module.
test_compile_only_class_gate_closed() ->
    ClassName = 'BT2266CompileOnly',
    ClassInfo = #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testSuccess => #{arity => 1}}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods(ClassName)),
        ?assertEqual(
            error, beamtalk_class_metadata:lookup_class_method_fun(ClassName, testSuccess)
        ),
        ?assertEqual(test_success_result, beamtalk_class_dispatch:class_send(Pid, testSuccess, []))
    end).

%% A runtime fun that raises is caught and surfaced as a structured error
%% (the {raised, ...} outcome → re-raised by class_send).
test_runtime_fun_raises() ->
    ClassName = 'BT2266Raise',
    BoomFun = fun(_ClassSelf) -> error(boom) end,
    ClassInfo = #{
        superclass => none,
        module => bt2266_no_module,
        class_methods => #{boom => #{block => BoomFun, arity => 1}}
    },
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, ClassInfo),
    beamtalk_test_class:with_class(Pid, fun() ->
        ?assertError(_, beamtalk_class_dispatch:class_send(Pid, boom, []))
    end).

%% class_self_dispatch_local/3: the self-send primitive for builder class-method
%% funs — local runtime fun first, else chain (super/inherited), else DNU.
test_class_self_dispatch_local() ->
    ParentName = 'BT2267DispParent',
    ChildName = 'BT2267DispChild',
    LocalFun = fun(_ClassSelf) -> local_value end,
    BumpFun = fun(_ClassSelf) -> bumped end,
    InheritedFun = fun(_ClassSelf) -> inherited_value end,
    ParentInfo = #{
        superclass => none,
        module => bt2267_disp_parent_no_module,
        class_methods => #{inherited => #{block => InheritedFun, arity => 1}}
    },
    ChildInfo = #{
        superclass => ParentName,
        module => bt2267_disp_child_no_module,
        class_methods => #{
            local => #{block => LocalFun, arity => 1},
            bump => #{block => BumpFun, arity => 1}
        }
    },
    {ok, ParentPid} = beamtalk_object_class:start_link(ParentName, ParentInfo),
    {ok, ChildPid} = beamtalk_object_class:start_link(ChildName, ChildInfo),
    beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
        %% Local runtime fun resolves.
        ?assertEqual(
            local_value,
            beamtalk_class_dispatch:class_self_dispatch_local(
                ChildName, local, [], class_self(ChildName)
            )
        ),
        %% A second local fun answers its bare value.
        ?assertEqual(
            bumped,
            beamtalk_class_dispatch:class_self_dispatch_local(
                ChildName, bump, [], class_self(ChildName)
            )
        ),
        %% Not local → falls back to the chain and finds the inherited method.
        ?assertEqual(
            inherited_value,
            beamtalk_class_dispatch:class_self_dispatch_local(
                ChildName, inherited, [], class_self(ChildName)
            )
        ),
        %% Nothing anywhere → structured does_not_understand.
        ?assertBtError(
            does_not_understand,
            beamtalk_class_dispatch:class_self_dispatch_local(
                ChildName, missing, [], class_self(ChildName)
            )
        )
    end).

%%% ============================================================================
%%% 18. class_self_send/3 — self-send
%%%
%%% A `self someSelector` send from inside another class method of the SAME
%%% class (`class_self_send/3`, called by compiled code when the selector is
%%% not bound statically to a direct call) resolves through the class-side
%%% chain walk and runs the found method in the caller's process.
%%% ============================================================================

class_self_send_test_() ->
    {foreach, fun setup_class_self_send/0, fun teardown_pids/1, [
        {"class_self_send/3 runs a class method of the class's own table",
            fun test_class_self_send_found/0},
        {"a raising self-sent class method surfaces the raised error, not a raw exit",
            fun test_class_self_send_raise_surfaces_error/0}
    ]}.

setup_class_self_send() ->
    setup_minimal(),
    beamtalk_class_shadow_flags:mark_ready(),
    %% BT-4300: a class-side self-send builds `ClassSelf` from the receiving
    %% class's registered pid (it may run in any process), so each class this
    %% group sends to is registered.
    [
        begin
            {ok, Pid} = beamtalk_object_class:start_link(Name, #{
                superclass => none,
                module => beamtalk_class_dispatch_test_helper,
                class_methods => #{
                    testSuccess => <<>>, testRaise => <<>>
                }
            }),
            unlink(Pid),
            Pid
        end
     || Name <- ['Bt3198SelfSendFound', 'Bt3198SelfSendRaise']
    ].

%% class_self_send/3 runs in the caller (here the test process), not in the
%% class gen_server; `ClassSelf` is the registered class's real reference.
test_class_self_send_found() ->
    Result = beamtalk_class_dispatch:class_self_send(
        class_self('Bt3198SelfSendFound'), testSuccess, []
    ),
    %% ADR 0130 §3: the bare result, no wrapper.
    ?assertEqual(test_success_result, Result).

%% A raising class method: `unwrap_self_dispatch_outcome/3` re-raises it
%% directly (erlang:raise/3, no beamtalk_exception_handler:reraise wrapping)
%% since self-dispatch runs in the caller's own process rather than the class
%% gen_server's handle_call.
test_class_self_send_raise_surfaces_error() ->
    ?assertError(
        test_deliberate_error,
        beamtalk_class_dispatch:class_self_send(
            class_self('Bt3198SelfSendRaise'), testRaise, []
        )
    ).

%%% ============================================================================
%%% 19. class_super_dispatch/4 — class-side `super` (BT-4001)
%%%
%%% Walks from the sending class's superclass and never consults the sending
%%% class itself (a class method that sends `super` must not recurse into
%%% itself).
%%% ============================================================================

class_super_dispatch_test_() ->
    {foreach, fun setup_class_self_send/0, fun teardown_pids/1, [
        {"skips the sending class's own class method",
            fun test_class_super_dispatch_skips_own_method/0},
        {"runs the found method under the live receiver's tag",
            fun test_class_super_dispatch_passes_receiver_tag/0},
        {"raises does_not_understand when no ancestor defines the selector",
            fun test_class_super_dispatch_dnu/0}
    ]}.

%% Parent defines `shared` (a runtime class-method fun); Child does not.
with_super_parent_child(Prefix, Body) ->
    with_super_parent_child(Prefix, #{}, Body).

%% As above, with the child's own class methods.
with_super_parent_child(Prefix, ChildMethods, Body) ->
    ParentName = list_to_atom(Prefix ++ "Parent"),
    ChildName = list_to_atom(Prefix ++ "Child"),
    ParentInfo = #{
        superclass => none,
        module => list_to_atom(Prefix ++ "_parent_no_module"),
        class_methods => #{
            shared => #{block => fun(_ClassSelf) -> from_parent_method end, arity => 1},
            tagOf => #{
                block => fun(ClassSelf) -> beamtalk_class_object:name(ClassSelf) end, arity => 1
            }
        }
    },
    ChildInfo = #{
        superclass => ParentName,
        module => list_to_atom(Prefix ++ "_child_no_module"),
        class_methods => ChildMethods
    },
    {ok, ParentPid} = beamtalk_object_class:start_link(ParentName, ParentInfo),
    {ok, ChildPid} = beamtalk_object_class:start_link(ChildName, ChildInfo),
    beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
        Body(ParentName, ChildName)
    end).

test_class_super_dispatch_skips_own_method() ->
    ChildMethods = #{shared => #{block => fun(_ClassSelf) -> from_own_method end, arity => 1}},
    with_super_parent_child("Bt4001SuperOwn", ChildMethods, fun(_ParentName, ChildName) ->
        ChildTag = beamtalk_class_registry:class_object_tag(ChildName),
        %% A self-send (`class_self_send/3`) would answer the child's own
        %% method; `super` must not.
        ?assertEqual(
            from_parent_method,
            beamtalk_class_dispatch:class_super_dispatch(
                ChildName, shared, [], tag_self(ChildTag)
            )
        )
    end).

test_class_super_dispatch_passes_receiver_tag() ->
    with_super_parent_child("Bt4001SuperTag", fun(_ParentName, ChildName) ->
        ReceiverTag = 'Bt4001SuperTagGrandchild class',
        ?assertEqual(
            'Bt4001SuperTagGrandchild',
            beamtalk_class_dispatch:class_super_dispatch(
                ChildName, tagOf, [], tag_self(ReceiverTag)
            )
        )
    end).

test_class_super_dispatch_dnu() ->
    with_super_parent_child("Bt4001SuperDnu", fun(_ParentName, ChildName) ->
        ChildTag = beamtalk_class_registry:class_object_tag(ChildName),
        ?assertBtError(
            does_not_understand,
            beamtalk_class_dispatch:class_super_dispatch(ChildName, missing, [], tag_self(ChildTag))
        )
    end).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

%% BT-4301: the class-side self-send entry points take the calling method's
%% own `ClassSelf`, never a name or tag to rebuild it from. These build that
%% receiver for a direct call: the registered class's real reference, or (for a
%% receiver tag with no class behind it) a reference carrying just the tag.
class_self(ClassName) ->
    case beamtalk_class_registry:resolve_class_object(ClassName) of
        undefined -> tag_self(beamtalk_class_registry:class_object_tag(ClassName));
        ClassSelf -> ClassSelf
    end.

tag_self(Tag) ->
    %% `Tag` is the opaque class-side key (`'Foo class'`); the class object is
    %% named by the plain class name.
    {Name, _} = beamtalk_class_registry:class_side_key_parse(Tag),
    case beamtalk_class_registry:resolve_class_object(Name) of
        {?BT_CLASS_OBJECT_TAG, _, _} = ClassSelf -> ClassSelf;
        undefined -> beamtalk_class_object:new(Name, self())
    end.

%%% ============================================================================
%%% class_self_direct_ok/4 (BT-3666 compiled fast-path guard)
%%% ============================================================================

class_self_direct_ok_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup_runtime/0, fun teardown_runtime/1, [
        {"defining-class receiver with no shadowing takes the direct call", fun() ->
            ?assert(
                beamtalk_class_dispatch:class_self_direct_ok(
                    'Object', 'Object class', 'Object', bt3666_no_such_selector
                )
            )
        end},
        {"subclass receiver declines (walk reaches the override)", fun() ->
            ?assertNot(
                beamtalk_class_dispatch:class_self_direct_ok(
                    'Integer', 'Object class', 'Object', bt3666_no_such_selector
                )
            )
        end},
        {"a runtime class-method fun shadows the compiled method", fun() ->
            Sel = bt3666_fun_shadow,
            ok = beamtalk_class_shadow_flags:set(runtime_fun, 'Object', self()),
            try
                ?assertNot(
                    beamtalk_class_dispatch:class_self_direct_ok(
                        'Object', 'Object class', 'Object', Sel
                    )
                )
            after
                ok = beamtalk_class_shadow_flags:clear_if_owner(runtime_fun, 'Object', self())
            end
        end},
        {"TestCase run selectors never take the direct call", fun() ->
            ?assertNot(
                beamtalk_class_dispatch:class_self_direct_ok(
                    'TestCase', 'TestCase class', 'TestCase', runAll
                )
            )
        end}
    ]}.

%%====================================================================
%% BT-3820: not_found fallthrough must not message a stalled class process
%%====================================================================

%% `class_send_dispatch/3` makes one `class_method_call`; on a miss it used to
%% make two more 5s-timeout `gen_server:call`s (`class_name`, `module_name`) into
%% the same class process before falling through to the `Class` chain. The fake
%% class answers the miss and then stops serving its mailbox, so those calls
%% would time out. With the ETS-backed lookups the send completes (here with the
%% expected does_not_understand, `Class` not being registered in this test).
class_send_not_found_fallthrough_does_not_message_stalled_class_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup,
        fun() ->
            beamtalk_test_boot:registry(),
            beamtalk_class_metadata:new(),
            {ok, Pid} = test_stall_after_miss_class:start(),
            beamtalk_class_registry:record_class_pid(Pid, 'StallAfterMissClass'),
            beamtalk_test_class_row:insert(
                'StallAfterMissClass', test_stall_after_miss_class, [], 'Object', false
            ),
            Pid
        end,
        fun(Pid) ->
            exit(Pid, kill),
            ok = beamtalk_class_registry:forget_class_pids(Pid, 'StallAfterMissClass'),
            beamtalk_test_class_row:delete('StallAfterMissClass')
        end,
        fun(Pid) ->
            [
                {timeout, 20,
                    ?_test(begin
                        Result =
                            try
                                beamtalk_class_dispatch:class_send(
                                    Pid, noSuchInheritedSelector, []
                                ),
                                returned
                            catch
                                Class:Reason -> {Class, Reason}
                            end,
                        %% An `error` (does_not_understand), not an `exit` timeout
                        %% from a call into the stalled class.
                        ?assertMatch({error, _}, Result),
                        {error, Reason1} = Result,
                        ?assertNotEqual(
                            nomatch,
                            string:find(
                                lists:flatten(io_lib:format("~p", [Reason1])), "does_not_understand"
                            )
                        )
                    end)},
                {timeout, 20,
                    ?_test(begin
                        %% resolve_class_object/1 also answers without messaging the class.
                        {ok, Pid2} = test_stall_after_miss_class:start(),
                        beamtalk_class_registry:record_class_pid(Pid2, 'StallResolveClass'),
                        beamtalk_test_class_row:insert(
                            'StallResolveClass', test_stall_after_miss_class, [], 'Object', false
                        ),
                        ok = sys:suspend(Pid2),
                        RegName = beamtalk_class_registry:registry_name('StallResolveClass'),
                        try
                            true = register(RegName, Pid2),
                            ?assertMatch(
                                {?BT_CLASS_OBJECT_TAG, 'StallResolveClass', Pid2},
                                beamtalk_class_registry:resolve_class_object('StallResolveClass')
                            ),
                            %% The module is read from the published row, never
                            %% by messaging the (suspended) class.
                            ?assertEqual(
                                test_stall_after_miss_class,
                                beamtalk_class_object:module(
                                    beamtalk_class_registry:resolve_class_object(
                                        'StallResolveClass'
                                    )
                                )
                            )
                        after
                            try
                                unregister(RegName)
                            catch
                                _:_ -> ok
                            end,
                            ok = sys:resume(Pid2),
                            exit(Pid2, kill),
                            ok = beamtalk_class_registry:forget_class_pids(
                                Pid2, 'StallResolveClass'
                            ),
                            beamtalk_test_class_row:delete('StallResolveClass')
                        end
                    end)}
            ]
        end}.

%%% ----------------------------------------------------------------------------
%%% BT-4115: a class method's deliberate `signal:` is relayed to the caller,
%%% which owns reporting it, so the class process logs it at debug only. A raw
%%% Erlang crash still logs at error with the class-side stacktrace, which the
%%% relay does not carry.
%%% ----------------------------------------------------------------------------

relayed_class_method_raise_log_level_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"caught Error signal: in a class method logs exactly one debug event",
            fun test_relayed_signal_not_logged_at_error/0},
        {"a raw Erlang crash in a class method still logs at error",
            fun test_relayed_raw_error_logged_at_error/0},
        {"a does_not_understand in a class method still logs at error",
            fun test_relayed_dnu_logged_at_error/0}
    ]}.

test_relayed_signal_not_logged_at_error() ->
    Events = relay_log_events('BT4115SignalLogClass', testSignal, fun(Pid) ->
        ?assertBtErrorTagged(
            'Error', _, 'Error', _, beamtalk_class_dispatch:class_send(Pid, testSignal, [])
        )
    end),
    assert_relay_logged_at_debug_only(Events).

test_relayed_raw_error_logged_at_error() ->
    Events = relay_log_events('BT4115RaiseLogClass', testRaise, fun(Pid) ->
        ?assertError(_, beamtalk_class_dispatch:class_send(Pid, testRaise, []))
    end),
    ?assertMatch([#{level := error, meta := #{stacktrace := [_ | _]}}], Events).

test_relayed_dnu_logged_at_error() ->
    %% A runtime error has the same wrapped exception shape as a signal, but
    %% no signal marker: it must keep its error-level, class-side record.
    Events = relay_log_events('BT4115DnuLogClass', testDnu, fun(Pid) ->
        ?assertBtError(does_not_understand, beamtalk_class_dispatch:class_send(Pid, testDnu, []))
    end),
    ?assertMatch([#{level := error, meta := #{stacktrace := [_ | _]}}], Events).

%% Start a one-method class, run Body against it with every log level captured,
%% and answer the "Class method ~p:~p failed" events it produced.
relay_log_events(ClassName, Selector, Body) ->
    beamtalk_test_log:with_capture(all, fun() ->
        {ok, Pid} = beamtalk_object_class:start_link(ClassName, #{
            superclass => none,
            module => beamtalk_class_dispatch_test_helper,
            class_methods => #{Selector => <<>>}
        }),
        beamtalk_test_class:with_class(Pid, fun() ->
            Body(Pid),
            %% The handler runs in the class process, before its reply reaches us,
            %% so every event is already in the mailbox.
            [
                Event
             || #{msg := {"Class method ~p:~p failed", _}} = Event <- beamtalk_test_log:drain()
            ]
        end)
    end).

assert_relay_logged_at_debug_only(Events) ->
    ?assertMatch([#{level := debug}], Events).

%%% ============================================================================
%%% 19. Class-chain sends skip the class process (BT-4073)
%%% ============================================================================

%% Run `Fun` with `'receive'` tracing on `Pids`; return `{Result, GenCalls}`,
%% `GenCalls` being every `'$gen_call'` request those processes received.
with_gen_calls_traced(Pids, Fun) ->
    Live = lists:usort([P || P <- Pids, is_pid(P)]),
    [1 = erlang:trace(P, true, ['receive']) || P <- Live],
    Result =
        try
            Fun()
        after
            [erlang:trace(P, false, ['receive']) || P <- Live]
        end,
    [
        ?awaitMessage({trace_delivered, P, Ref})
     || P <- Live, Ref <- [erlang:trace_delivered(P)]
    ],
    {Result, drain_gen_calls([])}.

drain_gen_calls(Acc) ->
    receive
        {trace, P, 'receive', {'$gen_call', _From, Request}} ->
            drain_gen_calls([{P, Request} | Acc]);
        {trace, _, 'receive', _} ->
            drain_gen_calls(Acc)
    after 0 ->
        lists:reverse(Acc)
    end.

class_pids(Names) ->
    [beamtalk_class_registry:whereis_class(N) || N <- Names].

class_obj(Name) ->
    beamtalk_class_registry:class_object_from_pid(beamtalk_class_registry:whereis_class(Name)).

start_bt4073_class(ClassName, Superclass, ClassMethods) ->
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, #{
        superclass => Superclass,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => ClassMethods
    }),
    Pid.

stop_quietly(Pid) ->
    beamtalk_test_proc:stop(Pid).

class_chain_skip_test_() ->
    {foreach, fun setup_runtime/0, fun teardown_runtime/1, [
        {"Behaviour/Class-chain sends make no gen_server call to a class process",
            fun test_class_chain_send_makes_no_gen_call/0},
        {"a user class method still runs in the class process",
            fun test_user_class_method_still_routes_to_class/0},
        {"an inherited class method still runs in the class process",
            fun test_inherited_class_method_still_routes_to_class/0},
        {"a runtime-installed class-method fun shadows the Class chain",
            fun test_runtime_class_fun_shadows_class_chain/0},
        {"ADR 0153: class-side fieldAt:/fieldAt:put:/hasField:/clearField: raise DNU, class survives",
            fun test_class_field_reflection_is_dnu/0},
        {"an unknown selector still raises does_not_understand on the class",
            fun test_class_chain_skip_dnu/0},
        {"BT-5270: an unknown selector reaches a class-side doesNotUnderstand:args:",
            fun test_class_side_dnu_override_receives_unknown/0},
        {"BT-5270: a subclass inherits the class-side doesNotUnderstand:args:",
            fun test_class_side_dnu_override_inherited/0},
        {"BT-5270: the instance-side ProtoObject default is not a class-side override",
            fun test_class_side_dnu_default_is_not_override/0},
        {"BT-6237: a Class-protocol send walks the class side once, then answers from the memo",
            fun test_class_protocol_send_walks_once/0},
        {"BT-6237: a selector no class defines takes the Class chain in the caller",
            fun test_class_chain_send_without_gen_call_unknown_selector/0},
        {"BT-6237: a class and a metaclass send answer every method outcome the same",
            fun test_class_and_metaclass_replies_agree/0},
        {"BT-6237: a runtime fun and a compiled export raise the same outcomes",
            fun test_runtime_fun_and_compiled_outcomes_agree/0},
        {"BT-6237: class and self-send share the does-not-understand override rule",
            fun test_dnu_override_rule_is_shared/0}
    ]}.

test_class_chain_send_makes_no_gen_call() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    Counter = class_obj('Counter'),
    Actor = class_obj('Actor'),
    Object = class_obj('Object'),
    Watched = class_pids(['Counter', 'Actor', 'Object', 'Class', 'Behaviour']),
    {Results, GenCalls} = with_gen_calls_traced(Watched, fun() ->
        [
            beamtalk_message_dispatch:send(Counter, allSuperclasses, []),
            beamtalk_message_dispatch:send(Counter, 'inheritsFrom:', [Actor]),
            beamtalk_message_dispatch:send(Counter, 'isKindOf:', [Object]),
            beamtalk_message_dispatch:send(Counter, name, [])
        ]
    end),
    ?assertEqual([], GenCalls),
    [Supers, Inherits, IsKind, _Name] = Results,
    ?assert(lists:member(Actor, Supers)),
    ?assert(lists:member(Object, Supers)),
    ?assertEqual(true, Inherits),
    ?assertEqual(true, IsKind).

test_user_class_method_still_routes_to_class() ->
    Pid = start_bt4073_class('BT4073UserMethod', none, #{testSelf => <<>>}),
    try
        {Result, GenCalls} = with_gen_calls_traced([Pid], fun() ->
            beamtalk_class_dispatch:class_send(Pid, testSelf, [])
        end),
        ?assertEqual(Pid, Result),
        ?assertMatch([{Pid, {class_method_call, testSelf, [], _}}], GenCalls)
    after
        stop_quietly(Pid)
    end.

test_inherited_class_method_still_routes_to_class() ->
    Parent = start_bt4073_class('BT4073Parent', none, #{testSuccess => <<>>}),
    Child = start_bt4073_class('BT4073Child', 'BT4073Parent', #{}),
    try
        ?assertEqual(
            test_success_result, beamtalk_class_dispatch:class_send(Child, testSuccess, [])
        )
    after
        stop_quietly(Child),
        stop_quietly(Parent)
    end.

test_runtime_class_fun_shadows_class_chain() ->
    Pid = start_bt4073_class('BT4073RuntimeFun', none, #{}),
    try
        ?assertMatch(
            {beamtalk_string, _}, beamtalk_class_dispatch:class_send(Pid, printString, [])
        ),
        ok = beamtalk_test_class_row:reload_class_fun(Pid, printString, fun(_Self) ->
            shadowed
        end),
        ?assertEqual(shadowed, beamtalk_class_dispatch:class_send(Pid, printString, []))
    after
        stop_quietly(Pid)
    end.

test_class_field_reflection_is_dnu() ->
    %% ADR 0153 decision 7 (BT-5155): a class has no fields, so the four
    %% instance-field reflection selectors raise the ordinary
    %% does_not_understand, and the class process survives each.
    Pid = start_bt4073_class('BT5155ClassField', none, #{}),
    try
        lists:foreach(
            fun({Selector, Args}) ->
                ?assertBtError(
                    does_not_understand,
                    'BT5155ClassField',
                    Selector,
                    beamtalk_class_dispatch:class_send(Pid, Selector, Args)
                )
            end,
            [
                {'fieldAt:', [counter]},
                {'fieldAt:put:', [counter, 5]},
                {'hasField:', [counter]},
                {'clearField:', [counter]}
            ]
        ),
        ?assert(is_process_alive(Pid))
    after
        stop_quietly(Pid)
    end.

test_class_chain_skip_dnu() ->
    Pid = start_bt4073_class('BT4073Dnu', none, #{}),
    try
        {_, GenCalls} = with_gen_calls_traced([Pid], fun() ->
            ?assertBtError(
                does_not_understand,
                'BT4073Dnu',
                bt4073Nope,
                beamtalk_class_dispatch:class_send(Pid, bt4073Nope, [])
            )
        end),
        ?assertEqual([], GenCalls)
    after
        stop_quietly(Pid)
    end.

%% BT-5270: an unknown message to a class object goes to the class-side
%% `doesNotUnderstand:args:` (a runtime-installed fun stands in for it).
test_class_side_dnu_override_receives_unknown() ->
    Pid = start_bt4073_class('BT5270Dnu', none, #{}),
    try
        ok = beamtalk_test_class_row:reload_class_fun(
            Pid, 'doesNotUnderstand:args:', fun(_Self, Selector, Args) -> {got, Selector, Args} end
        ),
        ?assertEqual(
            {got, bt5270Nope, []}, beamtalk_class_dispatch:class_send(Pid, bt5270Nope, [])
        ),
        ?assertEqual(
            {got, 'bt5270Nope:', [1]}, beamtalk_class_dispatch:class_send(Pid, 'bt5270Nope:', [1])
        )
    after
        stop_quietly(Pid)
    end.

test_class_side_dnu_override_inherited() ->
    Parent = start_bt4073_class('BT5270DnuParent', none, #{}),
    Child = start_bt4073_class('BT5270DnuChild', 'BT5270DnuParent', #{}),
    try
        ok = beamtalk_test_class_row:reload_class_fun(
            Parent, 'doesNotUnderstand:args:', fun(_Self, Selector, _Args) -> {got, Selector} end
        ),
        ?assertEqual({got, bt5270Nope}, beamtalk_class_dispatch:class_send(Child, bt5270Nope, []))
    after
        stop_quietly(Child),
        stop_quietly(Parent)
    end.

test_class_side_dnu_default_is_not_override() ->
    Pid = start_bt4073_class('BT5270NoDnu', none, #{}),
    try
        ?assertNot(
            beamtalk_class_dispatch:class_understands_class_selector(
                'BT5270NoDnu', 'doesNotUnderstand:args:'
            )
        ),
        ?assertBtError(
            does_not_understand,
            'BT5270NoDnu',
            bt5270Nope,
            beamtalk_class_dispatch:class_send(Pid, bt5270Nope, [])
        )
    after
        stop_quietly(Pid)
    end.

%%% ===========================================================================
%%% BT-4075: class_object_understands/2 — only a class object asks its class side
%%% ===========================================================================

class_object_understands_non_class_values_test_() ->
    [
        ?_assertNot(beamtalk_class_dispatch:class_object_understands(42, 'error:')),
        ?_assertNot(beamtalk_class_dispatch:class_object_understands(<<"x">>, 'error:')),
        %% An actor instance (its tag has no " class" suffix) is not a class object.
        ?_assertNot(
            beamtalk_class_dispatch:class_object_understands(
                #beamtalk_object{class = 'Counter', class_mod = counter, pid = self()}, 'error:'
            )
        ),
        %% A class object of an unregistered class has no class-side methods.
        ?_assertNot(
            beamtalk_class_dispatch:class_object_understands(
                {?BT_CLASS_OBJECT_TAG, 'BT4075Unregistered', self()},
                'error:'
            )
        )
    ].

%%% ============================================================================
%%% 20. One class-side walk, one reply path, one DNU rule (BT-6237)
%%% ============================================================================

%% Count calls to `find_class_side_method/3` (the one class-side walk) made by
%% this process while `Fun` runs. A process cannot be its own call tracer, so a
%% collector process receives the trace events.
count_class_side_walks(Fun) ->
    MFA = {beamtalk_class_dispatch, find_class_side_method, 3},
    Collector = spawn_link(fun() -> walk_collector(0) end),
    1 = erlang:trace_pattern(MFA, true, [local]),
    1 = erlang:trace(self(), true, [call, {tracer, Collector}]),
    try
        Result = Fun(),
        erlang:trace(self(), false, [call]),
        Collector ! {done, self()},
        ?awaitMessage({walks, Count}),
        {Result, Count}
    after
        _ = erlang:trace(self(), false, [call]),
        _ = erlang:trace_pattern(MFA, false, [local])
    end.

walk_collector(N) ->
    receive
        {trace, _, call, {beamtalk_class_dispatch, find_class_side_method, _}} ->
            walk_collector(N + 1);
        {trace, _, _, _} ->
            walk_collector(N);
        {done, Pid} ->
            Pid ! {walks, N}
    end.

%% `Foo superclass` / `Foo name` are answered by the `Class` chain, not by a
%% class method. The send used to walk the class side once for the in-caller
%% verdict and again, uncached, to learn nothing defines it. It now walks once
%% (the verdict), and the next send reads the memo.
test_class_protocol_send_walks_once() ->
    Pid = start_bt4073_class('BT6237Walk', none, #{}),
    try
        {Name1, First} = count_class_side_walks(fun() ->
            beamtalk_class_dispatch:class_send(Pid, name, [])
        end),
        {Name2, Second} = count_class_side_walks(fun() ->
            beamtalk_class_dispatch:class_send(Pid, name, [])
        end),
        ?assertEqual(Name1, Name2),
        ?assertEqual(1, First),
        ?assertEqual(0, Second),
        %% And the class process is never asked.
        {_, GenCalls} = with_gen_calls_traced([Pid], fun() ->
            beamtalk_class_dispatch:class_send(Pid, name, [])
        end),
        ?assertEqual([], GenCalls)
    after
        stop_quietly(Pid)
    end.

%% Nothing defines the selector anywhere: the Class chain is asked in the
%% caller and raises the structured error without the class process.
test_class_chain_send_without_gen_call_unknown_selector() ->
    Pid = start_bt4073_class('BT6237Unknown', none, #{}),
    try
        {_, GenCalls} = with_gen_calls_traced([Pid], fun() ->
            ?assertBtError(
                does_not_understand,
                'BT6237Unknown',
                bt6237Nope,
                beamtalk_class_dispatch:class_send(Pid, bt6237Nope, [])
            )
        end),
        ?assertEqual([], GenCalls)
    after
        stop_quietly(Pid)
    end.

%% What a send did, comparable across the two tags: the value, a throw, or the
%% kind of the error raised.
send_outcome(Fun) ->
    try
        {ok, Fun()}
    catch
        throw:Thrown -> {throw, Thrown};
        error:#{error := #beamtalk_error{kind = Kind}} -> {error, Kind};
        error:#beamtalk_error{kind = Kind} -> {error, Kind}
    end.

%% `Target sel` (`class_method_call`) and `Target class sel`
%% (`metaclass_method_call`) reach the same handler and now the same reply
%% interpretation: a value, a connected `Program exit:`, a `^` unwinding out of
%% the method and each failure give the same outcome on either route.
test_class_and_metaclass_replies_agree() ->
    ClassName = 'BT6237Replies',
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{
            testSuccess => <<>>,
            testScriptExit => <<>>,
            testNlrThrow => <<>>,
            testRaise => <<>>,
            testSignal => <<>>,
            testDnu => <<>>,
            testInternalUndef => <<>>
        }
    }),
    Meta = beamtalk_class_object:new_meta(ClassName, Pid),
    beamtalk_test_class:with_class(Pid, fun() ->
        lists:foreach(
            fun(Selector) ->
                Via = send_outcome(fun() ->
                    beamtalk_class_dispatch:class_send(Pid, Selector, [])
                end),
                ViaMeta = send_outcome(fun() ->
                    beamtalk_class_dispatch:metaclass_send(Pid, Selector, [], Meta)
                end),
                ?assertEqual({Selector, Via}, {Selector, ViaMeta})
            end,
            [
                testSuccess,
                testScriptExit,
                testNlrThrow,
                testRaise,
                testSignal,
                testDnu,
                testInternalUndef
            ]
        ),
        %% The shapes themselves, so agreement is not agreement on a failure.
        ?assertEqual(
            {ok, test_success_result},
            send_outcome(fun() -> beamtalk_class_dispatch:class_send(Pid, testSuccess, []) end)
        ),
        ?assertEqual(
            {throw, {beamtalk_script_exit, 7}},
            send_outcome(fun() -> beamtalk_class_dispatch:class_send(Pid, testScriptExit, []) end)
        ),
        ?assertMatch(
            {throw, {'$bt_nlr', bt3036_token, nlr_value, nlr_state}},
            send_outcome(fun() -> beamtalk_class_dispatch:class_send(Pid, testNlrThrow, []) end)
        )
    end).

%% One `try` applies a runtime fun and a compiled export; the clauses are the
%% same, only the `undef` rule and the log text differ.
test_runtime_fun_and_compiled_outcomes_agree() ->
    {ok, Compiled} = beamtalk_object_class:start_link('BT6237Compiled', #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{testScriptExit => <<>>, testNlrThrow => <<>>, testRaise => <<>>}
    }),
    {ok, Funs} = beamtalk_object_class:start_link('BT6237Funs', #{
        superclass => none,
        module => beamtalk_class_dispatch_test_helper,
        class_methods => #{}
    }),
    beamtalk_test_class:with_class(Compiled, fun() ->
        beamtalk_test_class:with_class(Funs, fun() ->
            ok = beamtalk_test_class_row:reload_class_fun(Funs, bt6237FunValue, fun(_) ->
                fun_value
            end),
            ok = beamtalk_test_class_row:reload_class_fun(Funs, bt6237FunExit, fun(_) ->
                throw({beamtalk_script_exit, 7})
            end),
            ok = beamtalk_test_class_row:reload_class_fun(Funs, bt6237FunNlr, fun(_) ->
                throw({'$bt_nlr', bt3036_token, nlr_value, nlr_state})
            end),
            ok = beamtalk_test_class_row:reload_class_fun(Funs, bt6237FunRaise, fun(_) ->
                error(test_deliberate_error)
            end),
            Run = fun(Pid, Sel) ->
                send_outcome(fun() -> beamtalk_class_dispatch:class_send(Pid, Sel, []) end)
            end,
            ?assertEqual({ok, fun_value}, Run(Funs, bt6237FunValue)),
            ?assertEqual({throw, {beamtalk_script_exit, 7}}, Run(Funs, bt6237FunExit)),
            ?assertMatch(
                {throw, {'$bt_nlr', bt3036_token, nlr_value, nlr_state}},
                Run(Funs, bt6237FunNlr)
            ),
            %% The compiled export gives the same outcome for the same body.
            ?assertEqual(Run(Funs, bt6237FunExit), Run(Compiled, testScriptExit)),
            ?assertEqual(Run(Funs, bt6237FunNlr), Run(Compiled, testNlrThrow)),
            ?assertEqual(Run(Funs, bt6237FunRaise), Run(Compiled, testRaise))
        end)
    end).

%% The external send and the class-side self-send forward an unknown selector
%% to the same `doesNotUnderstand:args:` override, and neither forwards the
%% override's own selector.
test_dnu_override_rule_is_shared() ->
    Pid = start_bt4073_class('BT6237Dnu', none, #{}),
    try
        ?assertEqual(none, beamtalk_class_dispatch:dnu_forward_owner('BT6237Dnu', bt6237Nope)),
        ok = beamtalk_test_class_row:reload_class_fun(
            Pid, 'doesNotUnderstand:args:', fun(_Self, Selector, Args) -> {got, Selector, Args} end
        ),
        ?assertMatch(
            {ok, 'BT6237Dnu', _},
            beamtalk_class_dispatch:dnu_forward_owner('BT6237Dnu', bt6237Nope)
        ),
        ?assertEqual(
            none, beamtalk_class_dispatch:dnu_forward_owner('BT6237Dnu', 'doesNotUnderstand:args:')
        ),
        ?assert(beamtalk_class_dispatch:class_dnu_override('BT6237Dnu')),
        ?assertEqual(
            {got, bt6237Nope, []}, beamtalk_class_dispatch:class_send(Pid, bt6237Nope, [])
        )
    after
        stop_quietly(Pid)
    end.
