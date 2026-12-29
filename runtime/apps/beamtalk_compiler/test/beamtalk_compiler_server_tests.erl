%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_compiler_server_tests).

-moduledoc """
Tests for beamtalk_compiler_server internal functions.

Tests response handlers, compile_core_erlang,
and gen_server edge cases (unknown call, cast, info).
Integration tests (compile_expression, compile, diagnostics, version)
are covered in beamtalk_compiler_tests.erl.
""".

-include_lib("eunit/include/eunit.hrl").

%%% ---------------------------------------------------------------
%%% compile_core_erlang/1 — direct coverage of the server's function
%%% ---------------------------------------------------------------

compile_core_erlang_test_() ->
    beamtalk_test_core_erlang:compile_tests(
        fun beamtalk_compiler_server:compile_core_erlang/1,
        #{
            valid => test_server_mod,
            unbound_var => bt_server_unbound_var,
            warn => bt_server_warn_test,
            %% A live compile logs its warnings (BT-5420).
            warnings => log
        }
    ).

compile_core_erlang_with_warnings_test() ->
    %% A valid module should compile even if compile:forms returns warnings
    CoreErlang = valid_core_erlang(),
    Result = beamtalk_compiler_server:compile_core_erlang(CoreErlang),
    ?assertMatch({ok, _, _}, Result).

%%% ---------------------------------------------------------------
%%% handle_compile_response/1 — internal response handler
%%% ---------------------------------------------------------------

handle_compile_response_ok_test() ->
    Response = #{
        status => ok,
        core_erlang => <<"core">>,
        module_name => <<"mod">>,
        classes => [<<"Foo">>],
        warnings => []
    },
    Result = beamtalk_compiler_server:handle_compile_response(Response),
    ?assertMatch(
        {ok, #{
            core_erlang := <<"core">>,
            module_name := <<"mod">>,
            classes := [<<"Foo">>],
            warnings := []
        }},
        Result
    ).

%% ADR 0108 hot-reload re-check trigger: a class-defining
%% compile's `referenced_aliases` field must survive this response
%% reshaping, defaulting to `[]` for an older compiler-port binary that
%% omits the key.
handle_compile_response_ok_forwards_referenced_aliases_test() ->
    Response = #{
        status => ok,
        core_erlang => <<"core">>,
        module_name => <<"mod">>,
        classes => [<<"Foo">>],
        warnings => [],
        referenced_aliases => [<<"Direction">>]
    },
    Result = beamtalk_compiler_server:handle_compile_response(Response),
    ?assertMatch(
        {ok, #{referenced_aliases := [<<"Direction">>]}},
        Result
    ).

%% The protocol_definition clause is a
%% *separate* reshaping match arm from the class-definition one above — it
%% must forward `referenced_aliases` too, since it rebuilds the reply map
%% by hand instead of forwarding `Response` verbatim.
handle_compile_response_protocol_definition_forwards_referenced_aliases_test() ->
    Response = #{
        status => ok,
        kind => protocol_definition,
        core_erlang => <<"core">>,
        module_name => <<"mod">>,
        protocols => [<<"Directional">>],
        warnings => [],
        referenced_aliases => [<<"Direction">>]
    },
    Result = beamtalk_compiler_server:handle_compile_response(Response),
    ?assertMatch(
        {ok, protocol_definition, #{referenced_aliases := [<<"Direction">>]}},
        Result
    ).

%% Defensive default: a protocol_definition response omitting the field
%% entirely (an older compiler-port binary) must still
%% decode, with `referenced_aliases => []` rather than crashing.
handle_compile_response_protocol_definition_defaults_referenced_aliases_test() ->
    Response = #{
        status => ok,
        kind => protocol_definition,
        core_erlang => <<"core">>,
        module_name => <<"mod">>,
        protocols => [<<"Directional">>],
        warnings => []
    },
    Result = beamtalk_compiler_server:handle_compile_response(Response),
    ?assertMatch(
        {ok, protocol_definition, #{referenced_aliases := []}},
        Result
    ).

handle_compile_response_error_test() ->
    Response = #{status => error, diagnostics => [<<"parse error">>]},
    Result = beamtalk_compiler_server:handle_compile_response(Response),
    ?assertEqual({error, [<<"parse error">>]}, Result).

handle_compile_response_unexpected_test() ->
    Response = #{status => unknown_status, data => <<"garbage">>},
    Result = beamtalk_compiler_server:handle_compile_response(Response),
    ?assertMatch(
        {error, [#{message := <<"Unexpected compiler response">>}]},
        Result
    ).

%%% ---------------------------------------------------------------
%%% handle_diagnostics_response/1 — internal response handler
%%% ---------------------------------------------------------------

handle_diagnostics_response_ok_test() ->
    Response = #{status => ok, diagnostics => [#{message => <<"warn">>}]},
    Result = beamtalk_compiler_server:handle_diagnostics_response(Response),
    ?assertEqual({ok, [#{message => <<"warn">>}]}, Result).

handle_diagnostics_response_error_test() ->
    Response = #{status => error, diagnostics => [<<"syntax error">>]},
    Result = beamtalk_compiler_server:handle_diagnostics_response(Response),
    ?assertEqual({error, [<<"syntax error">>]}, Result).

handle_diagnostics_response_unexpected_test() ->
    Response = #{bogus => true},
    Result = beamtalk_compiler_server:handle_diagnostics_response(Response),
    ?assertMatch(
        {error, [#{message := <<"Unexpected compiler response">>}]},
        Result
    ).

%%% ---------------------------------------------------------------
%%% handle_version_response/1 — internal response handler
%%% ---------------------------------------------------------------

handle_version_response_ok_test() ->
    Response = #{status => ok, version => <<"1.0.0">>},
    Result = beamtalk_compiler_server:handle_version_response(Response),
    ?assertEqual({ok, <<"1.0.0">>}, Result).

handle_version_response_unexpected_test() ->
    Response = #{status => error, message => <<"fail">>},
    Result = beamtalk_compiler_server:handle_version_response(Response),
    ?assertEqual({error, unexpected_response}, Result).

%%% ---------------------------------------------------------------
%%% ADR 0050 Phase 3: Class cache (register_class, clear_classes)
%%% ---------------------------------------------------------------

class_cache_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, [
        {"register → class visible in state", fun register_class_visible/0},
        {"register twice → overwrites", fun register_class_overwrites/0},
        {"clear_classes → cache emptied", fun clear_classes_empties/0},
        {"crash recovery → no builtins in cache", fun crash_recovery_populates/0},
        {"register_class when server down → no crash", fun register_when_down/0},
        {"remove_class → class no longer in cache", fun remove_class_removes/0},
        {"remove_class leaves other classes untouched", fun remove_class_leaves_others/0},
        {"remove_class of unregistered class is a no-op", fun remove_class_unknown_is_noop/0},
        {"remove_class when server down → no crash", fun remove_class_when_down/0}
    ]}.

register_class_visible() ->
    beamtalk_compiler_server:clear_classes(),
    Meta = #{class => 'TestFoo', superclass => 'Object', fields => []},
    beamtalk_compiler_server:register_class('TestFoo', Meta),
    %% gen_server mailbox ordering: the synchronous get_classes/0 call is
    %% guaranteed to be processed after the preceding cast.
    Classes = beamtalk_compiler_server:get_classes(),
    ?assertMatch(#{class := 'TestFoo'}, maps:get('TestFoo', Classes)).

register_class_overwrites() ->
    beamtalk_compiler_server:clear_classes(),
    Meta1 = #{class => 'TestBar', superclass => 'Object', fields => []},
    Meta2 = #{class => 'TestBar', superclass => 'Actor', fields => [x]},
    beamtalk_compiler_server:register_class('TestBar', Meta1),
    beamtalk_compiler_server:register_class('TestBar', Meta2),
    Classes = beamtalk_compiler_server:get_classes(),
    ?assertMatch(#{superclass := 'Actor', fields := [x]}, maps:get('TestBar', Classes)).

clear_classes_empties() ->
    Meta = #{class => 'TestBaz', superclass => 'Object', fields => []},
    beamtalk_compiler_server:register_class('TestBaz', Meta),
    ok = beamtalk_compiler_server:clear_classes(),
    Classes = beamtalk_compiler_server:get_classes(),
    ?assertEqual(#{}, Classes).

crash_recovery_populates() ->
    %% Restart the server and check that recovery excludes builtins.
    %% Note: if no non-builtin Beamtalk classes are loaded, recovery correctly
    %% returns #{} — the assertion checks the invariant "no builtins in cache".
    application:stop(beamtalk_compiler),
    application:start(beamtalk_compiler),
    %% application:start/1 is synchronous — init/1 (including recovery) has
    %% completed before start/1 returns, so no sleep is needed.
    Classes = beamtalk_compiler_server:get_classes(),
    BuiltinSet = sets:from_list(beamtalk_class_metadata:all_builtins()),
    ?assert(
        maps:fold(
            fun(ClassName, _Meta, Acc) ->
                Acc andalso not sets:is_element(ClassName, BuiltinSet)
            end,
            true,
            Classes
        )
    ).

register_when_down() ->
    %% Calling register_class/2 when the server is not running must not crash.
    application:stop(beamtalk_compiler),
    ?assertEqual(ok, beamtalk_compiler_server:register_class('TestDown', #{class => 'TestDown'})),
    application:start(beamtalk_compiler).

%% remove_class/1 drops a class from the ambient cache.
remove_class_removes() ->
    beamtalk_compiler_server:clear_classes(),
    Meta = #{class => 'TestBT3105', superclass => 'Object', fields => []},
    beamtalk_compiler_server:register_class('TestBT3105', Meta),
    ?assert(maps:is_key('TestBT3105', beamtalk_compiler_server:get_classes())),

    ok = beamtalk_compiler_server:remove_class('TestBT3105'),

    ?assertNot(maps:is_key('TestBT3105', beamtalk_compiler_server:get_classes())).

remove_class_leaves_others() ->
    beamtalk_compiler_server:clear_classes(),
    beamtalk_compiler_server:register_class(
        'TestBT3105A', #{class => 'TestBT3105A', superclass => 'Object', fields => []}
    ),
    beamtalk_compiler_server:register_class(
        'TestBT3105B', #{class => 'TestBT3105B', superclass => 'Object', fields => []}
    ),

    ok = beamtalk_compiler_server:remove_class('TestBT3105A'),

    Classes = beamtalk_compiler_server:get_classes(),
    ?assertNot(maps:is_key('TestBT3105A', Classes)),
    ?assert(maps:is_key('TestBT3105B', Classes)).

remove_class_unknown_is_noop() ->
    beamtalk_compiler_server:clear_classes(),
    ?assertEqual(ok, beamtalk_compiler_server:remove_class('TestBT3105NeverRegistered')),
    ?assertEqual(#{}, beamtalk_compiler_server:get_classes()).

remove_class_when_down() ->
    %% Calling remove_class/1 when the server is not running must not crash.
    application:stop(beamtalk_compiler),
    ?assertEqual(ok, beamtalk_compiler_server:remove_class('TestBT3105Down')),
    application:start(beamtalk_compiler).

%%% ---------------------------------------------------------------
%%% Protocol cache (register_protocol, remove_protocol,
%%% get_protocols), mirroring the class_cache_test_ suite above.
%%% ---------------------------------------------------------------

protocol_cache_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, [
        {"register_protocol → protocol visible in get_protocols", fun register_protocol_visible/0},
        {"register_protocol twice → overwrites", fun register_protocol_overwrites/0},
        {"clear_classes → protocol cache emptied too", fun clear_classes_empties_protocols/0},
        {"register_protocol when server down → no crash", fun register_protocol_when_down/0},
        {"remove_protocol → protocol no longer in cache", fun remove_protocol_removes/0},
        {"remove_protocol leaves other protocols untouched", fun remove_protocol_leaves_others/0},
        {"remove_protocol of unregistered protocol is a no-op",
            fun remove_protocol_unknown_is_noop/0},
        {"remove_protocol when server down → no crash", fun remove_protocol_when_down/0},
        {"beamtalk_protocol_registry:register_protocol/1 notifies the ambient cache",
            fun protocol_registry_register_notifies_compiler_server/0},
        {"beamtalk_protocol_registry:unregister_protocol/1 notifies the ambient cache",
            fun protocol_registry_unregister_notifies_compiler_server/0},
        {
            "diagnostics/3 threads protocol_registry so a runtime-seeded protocol "
            "class entry doesn't shadow the protocol",
            fun api_diagnostics_protocol_registry_suppresses_false_protocol_mismatch/0
        },
        {
            "compile/2 threads protocol_registry so a runtime-seeded protocol "
            "class entry doesn't shadow the protocol",
            fun api_compile_protocol_registry_suppresses_false_protocol_mismatch/0
        },
        {
            "compile_method/3 threads protocol_registry so a runtime-seeded protocol "
            "class entry doesn't shadow the protocol",
            fun api_compile_method_protocol_registry_suppresses_false_protocol_mismatch/0
        }
    ]}.

%% Exercises the real cross-app entry point
%% (`beamtalk_protocol_registry:register_protocol/1`, in `beamtalk_runtime`)
%% rather than `beamtalk_compiler_server:register_protocol/2` directly, so a
%% regression in the notification hook itself (not just this module's own
%% cast handler, already covered above) would fail this test.
%%
%% `beamtalk_protocol_registry:init/0` is idempotent (`ensure_protocol_table/0`
%% only creates the ETS table if absent) — called directly here rather than
%% starting the whole `beamtalk_runtime` application, which `beamtalk_compiler`
%% tests have no other reason to depend on.
protocol_registry_register_notifies_compiler_server() ->
    beamtalk_protocol_registry:init(),
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_protocol_registry:register_protocol(#{
        name => 'TestBT3473Registry',
        required_methods => [#{selector => foo, arity => 0}],
        type_params => []
    }),
    Protocols = beamtalk_compiler_server:get_protocols(),
    ?assertMatch(#{name := 'TestBT3473Registry'}, maps:get('TestBT3473Registry', Protocols)).

%% `unregister_protocol/1` matches by the `module` metadata field
%% (the same convention `remove_class/1` uses), so the registered `Info`
%% must carry one for this test to purge it.
protocol_registry_unregister_notifies_compiler_server() ->
    beamtalk_protocol_registry:init(),
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_protocol_registry:register_protocol(#{
        name => 'TestBT3473RegistryB',
        module => 'test_bt3473_registry_b_mod',
        required_methods => [],
        type_params => []
    }),
    ?assert(maps:is_key('TestBT3473RegistryB', beamtalk_compiler_server:get_protocols())),

    ok = beamtalk_protocol_registry:unregister_protocol('test_bt3473_registry_b_mod'),

    ?assertNot(maps:is_key('TestBT3473RegistryB', beamtalk_compiler_server:get_protocols())).

register_protocol_visible() ->
    beamtalk_compiler_server:clear_classes(),
    Info = #{name => 'TestProto', required_methods => [#{selector => foo, arity => 0}]},
    beamtalk_compiler_server:register_protocol('TestProto', Info),
    Protocols = beamtalk_compiler_server:get_protocols(),
    ?assertMatch(#{name := 'TestProto'}, maps:get('TestProto', Protocols)).

register_protocol_overwrites() ->
    beamtalk_compiler_server:clear_classes(),
    Info1 = #{name => 'TestProto2', required_methods => [#{selector => foo, arity => 0}]},
    Info2 = #{name => 'TestProto2', required_methods => [#{selector => bar, arity => 1}]},
    beamtalk_compiler_server:register_protocol('TestProto2', Info1),
    beamtalk_compiler_server:register_protocol('TestProto2', Info2),
    Protocols = beamtalk_compiler_server:get_protocols(),
    ?assertMatch(
        #{required_methods := [#{selector := bar, arity := 1}]},
        maps:get('TestProto2', Protocols)
    ).

clear_classes_empties_protocols() ->
    Info = #{name => 'TestProto3', required_methods => []},
    beamtalk_compiler_server:register_protocol('TestProto3', Info),
    ok = beamtalk_compiler_server:clear_classes(),
    ?assertEqual(#{}, beamtalk_compiler_server:get_protocols()).

register_protocol_when_down() ->
    %% Calling register_protocol/2 when the server is not running must not crash.
    application:stop(beamtalk_compiler),
    ?assertEqual(
        ok, beamtalk_compiler_server:register_protocol('TestProtoDown', #{name => 'TestProtoDown'})
    ),
    application:start(beamtalk_compiler).

remove_protocol_removes() ->
    beamtalk_compiler_server:clear_classes(),
    Info = #{name => 'TestBT3473', required_methods => []},
    beamtalk_compiler_server:register_protocol('TestBT3473', Info),
    ?assert(maps:is_key('TestBT3473', beamtalk_compiler_server:get_protocols())),

    ok = beamtalk_compiler_server:remove_protocol('TestBT3473'),

    ?assertNot(maps:is_key('TestBT3473', beamtalk_compiler_server:get_protocols())).

remove_protocol_leaves_others() ->
    beamtalk_compiler_server:clear_classes(),
    beamtalk_compiler_server:register_protocol('TestBT3473A', #{
        name => 'TestBT3473A', required_methods => []
    }),
    beamtalk_compiler_server:register_protocol('TestBT3473B', #{
        name => 'TestBT3473B', required_methods => []
    }),

    ok = beamtalk_compiler_server:remove_protocol('TestBT3473A'),

    Protocols = beamtalk_compiler_server:get_protocols(),
    ?assertNot(maps:is_key('TestBT3473A', Protocols)),
    ?assert(maps:is_key('TestBT3473B', Protocols)).

remove_protocol_unknown_is_noop() ->
    beamtalk_compiler_server:clear_classes(),
    ?assertEqual(ok, beamtalk_compiler_server:remove_protocol('TestBT3473NeverRegistered')),
    ?assertEqual(#{}, beamtalk_compiler_server:get_protocols()).

remove_protocol_when_down() ->
    %% Calling remove_protocol/1 when the server is not running must not crash.
    application:stop(beamtalk_compiler),
    ?assertEqual(ok, beamtalk_compiler_server:remove_protocol('TestBT3473Down')),
    application:start(beamtalk_compiler).

%% `diagnostics/3`'s ambient `class_hierarchy => true` opt-in used to
%% surface a runtime-seeded protocol only as a zero-method class-cache entry
%% — the actual wire shape `beamtalk_protocol_registry:create_protocol_class/2`
%% produces (no `superclass`, no `method_info`; see that function and
%% `beamtalk_class_publish`'s `CompilerMeta` handling) — defeating the
%% nominal-mismatch escape hatch and making every selector on
%% a protocol-typed receiver look unresolved. Proves both halves: the false
%% positives reproduce with only `class_hierarchy` seeded, and disappear
%% once `protocol_registry` carries the same name.
api_diagnostics_protocol_registry_suppresses_false_protocol_mismatch() ->
    ok = beamtalk_compiler_server:clear_classes(),
    Source = <<
        "Value subclass: NullTimer\n"
        "  cancel -> Boolean => false\n"
        "  isActive -> Boolean => true\n"
        "\n"
        "typed Object subclass: Pool\n"
        "  make -> TimeoutToken => NullTimer new\n"
        "  use: t :: TimeoutToken -> Boolean => t cancel\n"
        "  go -> Boolean => self use: NullTimer new\n"
    >>,
    beamtalk_compiler_server:register_class('TimeoutToken', #{
        is_sealed => true, is_abstract => true
    }),

    {ok, DiagsBefore} = beamtalk_compiler_server:diagnostics(Source, <<"expression">>, #{
        class_hierarchy => true
    }),
    ?assert(any_message_contains(DiagsBefore, <<"declares return type TimeoutToken">>)),
    ?assert(any_message_contains(DiagsBefore, <<" has no ">>)),

    beamtalk_compiler_server:register_protocol('TimeoutToken', #{
        name => 'TimeoutToken',
        required_methods => [
            #{selector => cancel, arity => 0},
            #{selector => isActive, arity => 0}
        ],
        type_params => []
    }),

    {ok, DiagsAfter} = beamtalk_compiler_server:diagnostics(Source, <<"expression">>, #{
        class_hierarchy => true
    }),
    ?assertNot(any_message_contains(DiagsAfter, <<"declares return type TimeoutToken">>)),
    ?assertNot(any_message_contains(DiagsAfter, <<" has no ">>)).

%% Test-only helper: does any diagnostic's `message` contain `Needle`?
any_message_contains(Diagnostics, Needle) ->
    lists:any(
        fun(D) -> binary:match(maps:get(message, D), Needle) =/= nomatch end,
        Diagnostics
    ).

%% Test-only helper: does any warning's message (`compile`/`compile_method`'s
%% `warnings` field, one `#{message, hint?}` map per warning — BT-4449)
%% contain `Needle`?
any_warning_contains(Warnings, Needle) ->
    lists:any(
        fun(#{message := Message}) -> binary:match(Message, Needle) =/= nomatch end, Warnings
    ).

%% The `compile/2` sibling of
%% `api_diagnostics_protocol_registry_suppresses_false_protocol_mismatch` above
%% — `compile/2` (unlike `diagnostics/3`) runs codegen, which enforces the
%% one-class-per-file rule, so `NullTimer` can't be defined inline alongside
%% `Pool` the way the diagnostics test does it. Instead `NullTimer` is seeded
%% into the ambient class cache with a real `method_info` (the wire shape a
%% class compiled in an earlier REPL turn/another file actually has), standing
%% in for a cross-file class; `compile/2` threads
%% `class_hierarchy`/`protocol_registry` unconditionally (see
%% `handle_call({compile, ...})`'s doc), so no opt-in flag is needed here.
api_compile_protocol_registry_suppresses_false_protocol_mismatch() ->
    ok = beamtalk_compiler_server:clear_classes(),
    Source = <<
        "typed Object subclass: Pool\n"
        "  make -> TimeoutToken => NullTimer new\n"
        "  use: t :: TimeoutToken -> Boolean => t cancel\n"
        "  go -> Boolean => self use: NullTimer new\n"
    >>,
    beamtalk_compiler_server:register_class('NullTimer', #{
        superclass => 'Value',
        is_sealed => false,
        is_abstract => false,
        is_value => true,
        is_typed => false,
        fields => [],
        field_types => #{},
        method_info => #{
            cancel => #{arity => 0, param_types => [], return_type => 'Boolean'},
            isActive => #{arity => 0, param_types => [], return_type => 'Boolean'}
        },
        class_method_info => #{}
    }),
    beamtalk_compiler_server:register_class('TimeoutToken', #{
        is_sealed => true, is_abstract => true
    }),

    {ok, #{warnings := WarningsBefore}} = beamtalk_compiler_server:compile(Source, #{
        module_name => <<"bt@pool">>
    }),
    ?assert(any_warning_contains(WarningsBefore, <<"declares return type TimeoutToken">>)),
    ?assert(any_warning_contains(WarningsBefore, <<" has no ">>)),

    beamtalk_compiler_server:register_protocol('TimeoutToken', #{
        name => 'TimeoutToken',
        required_methods => [
            #{selector => cancel, arity => 0},
            #{selector => isActive, arity => 0}
        ],
        type_params => []
    }),

    {ok, #{warnings := WarningsAfter}} = beamtalk_compiler_server:compile(Source, #{
        module_name => <<"bt@pool">>
    }),
    ?assertNot(any_warning_contains(WarningsAfter, <<"declares return type TimeoutToken">>)),
    ?assertNot(any_warning_contains(WarningsAfter, <<" has no ">>)).

%% The `compile_method/3` sibling of the test above — the live-image
%% write surface (IDE save / `compile:source:` / REPL `>>`) hits the same
%% false positive when patching a method onto an already-installed class.
%% `ClassSource` carries the pre-fix type-mismatch (`make`); the patched
%% `MethodSource` carries the pre-fix Dnu (`use:`) — both re-checked together
%% on the merged module.
api_compile_method_protocol_registry_suppresses_false_protocol_mismatch() ->
    ok = beamtalk_compiler_server:clear_classes(),
    ClassSource = <<
        "typed Object subclass: Pool\n"
        "  make -> TimeoutToken => NullTimer new\n"
    >>,
    MethodSource = <<"use: t :: TimeoutToken -> Boolean =>\n  t cancel">>,
    beamtalk_compiler_server:register_class('NullTimer', #{
        superclass => 'Value',
        is_sealed => false,
        is_abstract => false,
        is_value => true,
        is_typed => false,
        fields => [],
        field_types => #{},
        method_info => #{
            cancel => #{arity => 0, param_types => [], return_type => 'Boolean'},
            isActive => #{arity => 0, param_types => [], return_type => 'Boolean'}
        },
        class_method_info => #{}
    }),
    beamtalk_compiler_server:register_class('TimeoutToken', #{
        is_sealed => true, is_abstract => true
    }),

    {ok, #{warnings := WarningsBefore}} = beamtalk_compiler_server:compile_method(
        ClassSource, MethodSource, #{module_name => <<"bt@pool">>, is_class_method => false}
    ),
    ?assert(any_warning_contains(WarningsBefore, <<"declares return type TimeoutToken">>)),
    ?assert(any_warning_contains(WarningsBefore, <<" has no ">>)),

    beamtalk_compiler_server:register_protocol('TimeoutToken', #{
        name => 'TimeoutToken',
        required_methods => [
            #{selector => cancel, arity => 0},
            #{selector => isActive, arity => 0}
        ],
        type_params => []
    }),

    {ok, #{warnings := WarningsAfter}} = beamtalk_compiler_server:compile_method(
        ClassSource, MethodSource, #{module_name => <<"bt@pool">>, is_class_method => false}
    ),
    ?assertNot(any_warning_contains(WarningsAfter, <<"declares return type TimeoutToken">>)),
    ?assertNot(any_warning_contains(WarningsAfter, <<" has no ">>)).

%%% ---------------------------------------------------------------
%%% ADR 0108 hot-reload re-check trigger: ambient alias cache
%%% (register_aliases, get_aliases)
%%% ---------------------------------------------------------------

alias_cache_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, [
        {"register → alias visible in state", fun register_aliases_visible/0},
        {"redefinition overwrites by name", fun register_aliases_redefinition_overwrites/0},
        {"parametric redefinition overwrites by name (ADR 0164)",
            fun register_aliases_parametric_redefinition_overwrites/0},
        {"two sessions' aliases merge, neither wipes the other",
            fun register_aliases_concurrent_sessions_merge/0},
        {"clear_classes → alias cache emptied too", fun clear_classes_empties_aliases/0},
        {"register_aliases when server down → no crash", fun register_aliases_when_down/0},
        {"compile_expression/3 backstops the ambient alias cache (BT-2956)",
            fun compile_expression_ambient_alias_backstop/0},
        {"compile_expression_trace/3 backstops the ambient alias cache too (BT-2956)",
            fun compile_expression_trace_ambient_alias_backstop/0}
    ]}.

register_aliases_visible() ->
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_compiler_server:register_aliases([<<"type Direction = #north | #south">>]),
    ?assertEqual(
        [<<"type Direction = #north | #south">>], beamtalk_compiler_server:get_aliases()
    ).

register_aliases_redefinition_overwrites() ->
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_compiler_server:register_aliases([<<"type Direction = #north | #south">>]),
    ok = beamtalk_compiler_server:register_aliases([
        <<"type Direction = #north | #south | #east | #west">>
    ]),
    ?assertEqual(
        [<<"type Direction = #north | #south | #east | #west">>],
        beamtalk_compiler_server:get_aliases()
    ).

%% ADR 0164: a parametric alias's line is `type Name(T) = ...`; its merge key
%% is the bare name, so it replaces the non-parametric line of the same name.
register_aliases_parametric_redefinition_overwrites() ->
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_compiler_server:register_aliases([<<"type Option = Integer | Nil">>]),
    ok = beamtalk_compiler_server:register_aliases([<<"type Option(T) = T | Nil">>]),
    ?assertEqual([<<"type Option(T) = T | Nil">>], beamtalk_compiler_server:get_aliases()).

%% ADR 0108 adversarial review finding: `beamtalk_compiler_server` is a
%% single node-global process shared by every concurrent REPL session
%% (`beamtalk_session_sup`). Session A registering its own alias table must
%% not wipe session B's — the ambient cache merges by alias name rather
%% than replacing wholesale (see the `aliases` field's doc).
register_aliases_concurrent_sessions_merge() ->
    beamtalk_compiler_server:clear_classes(),
    %% Session A's own current table (just `Foo`).
    ok = beamtalk_compiler_server:register_aliases([<<"type Foo = Integer">>]),
    %% Session B's own, entirely disjoint table (just `Bar`) — must merge
    %% in alongside Foo, not replace it.
    ok = beamtalk_compiler_server:register_aliases([<<"type Bar = String">>]),
    Aliases = lists:sort(beamtalk_compiler_server:get_aliases()),
    ?assertEqual(
        lists:sort([<<"type Foo = Integer">>, <<"type Bar = String">>]),
        Aliases
    ).

clear_classes_empties_aliases() ->
    ok = beamtalk_compiler_server:register_aliases([<<"type Baz = Symbol">>]),
    ok = beamtalk_compiler_server:clear_classes(),
    ?assertEqual([], beamtalk_compiler_server:get_aliases()).

register_aliases_when_down() ->
    application:stop(beamtalk_compiler),
    ?assertEqual(ok, beamtalk_compiler_server:register_aliases([<<"type Down = Integer">>])),
    application:start(beamtalk_compiler).

%% `compile_expression/3` (no explicit `known_type_aliases`) must
%% still resolve an earlier-turn alias via the ambient cache — proving the
%% `{compile_expression}` handler defaults `known_type_aliases` the same
%% way `{compile}`/`{compile_method}` do, instead of only ever
%% seeing whatever (if anything) the caller happened to pass in `Options`.
compile_expression_ambient_alias_backstop() ->
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_compiler_server:register_aliases([<<"type Direction = #north | #south">>]),
    {ok, protocol_definition, ProtocolInfo} = beamtalk_compiler_server:compile_expression(
        <<"Protocol define: Directional\n  heading: d :: Direction -> Boolean\n">>,
        <<"bt@ambient_backstop">>,
        []
    ),
    ?assertEqual([<<"Direction">>], maps:get(referenced_aliases, ProtocolInfo)).

%% `compile_expression_trace/3,4` hits the identical `maps:merge/2` ambient-alias
%% backstop as `compile_expression/3,4` (see the matching comment on both
%% `handle_call` clauses), but it rejects class/protocol definitions outright, so
%% it can't reuse `compile_expression_ambient_alias_backstop/0`'s
%% `referenced_aliases` payload assertion above. Instead this proves the same
%% thing observably: a plain expression's `matchExhaustive:` only sees `Direction`
%% resolve to the closed 4-member union (and so reports the `#west` gap as a
%% compile error) when the ambient alias cache actually reached the trace-mode
%% compile — without it, `Direction` falls back to an unresolved type and
%% `matchExhaustive:` has nothing closed to check against.
compile_expression_trace_ambient_alias_backstop() ->
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_compiler_server:register_aliases([
        <<"type Direction = #north | #south | #east | #west">>
    ]),
    {error, Diagnostics} = beamtalk_compiler_server:compile_expression_trace(
        <<
            "scrutinee :: Direction := #north. "
            "scrutinee matchExhaustive: [#north -> 0; #south -> 1; #east -> 2]"
        >>,
        <<"bt@trace_ambient_backstop">>,
        []
    ),
    ?assert(
        lists:any(
            fun(D) ->
                Msg = maps:get(message, D),
                binary:match(Msg, <<"non-exhaustive matchExhaustive:">>) =/= nomatch andalso
                    binary:match(Msg, <<"#west">>) =/= nomatch
            end,
            Diagnostics
        )
    ).

%%% ---------------------------------------------------------------
%%% Noproc degradation — call-path API functions return
%%% {error, noproc, Msg} when the compiler server is not running.
%%% Silent-fallback functions (get_classes/0, get_aliases/0) return
%%% empty data structures matching their contract spec.
%%% Covers lines that were previously unreachable in test because no
%%% test ever called these functions without a live server process.
%%% ---------------------------------------------------------------

noproc_degradation_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, [
        {"resolve_method_span/4 when down → {error, noproc, _}",
            fun resolve_method_span_when_down/0},
        {"resolve_class_span/2 when down → {error, noproc, _}", fun resolve_class_span_when_down/0},
        {"find_selector_send_spans/4 when down → {error, noproc, _}",
            fun find_selector_send_spans_when_down/0},
        {"find_definition_selector_spans/5 when down → {error, noproc, _}",
            fun find_definition_selector_spans_when_down/0},
        {"categorize_methods/2 when down → {error, noproc, _}", fun categorize_methods_when_down/0},
        {"replace_class_definition/3 when down → {error, noproc, _}",
            fun replace_class_definition_when_down/0},
        {"reindent_method_source/2 when down → {error, noproc, _}",
            fun reindent_method_source_when_down/0},
        {"reindent_method_source/3 when down → {error, noproc, _}",
            fun reindent_method_source_with_file_when_down/0},
        {"get_classes/0 when down → #{} (silent fallback)", fun get_classes_when_down/0},
        {"get_protocols/0 when down → #{} (silent fallback)", fun get_protocols_when_down/0},
        {"get_aliases/0 when down → [] (silent fallback)", fun get_aliases_when_down/0}
    ]}.

resolve_method_span_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:resolve_method_span(
        <<"Object subclass: Tmp\n  foo => 1\n">>, <<"Tmp">>, <<"foo">>, instance
    ),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

resolve_class_span_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:resolve_class_span(
        <<"Object subclass: Tmp\n">>, <<"Tmp">>
    ),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

find_selector_send_spans_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:find_selector_send_spans(
        <<"self foo">>, <<"foo">>, <<"bar">>, false
    ),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

find_definition_selector_spans_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:find_definition_selector_spans(
        <<"Object subclass: Tmp\n  foo => 1\n">>, <<"Tmp">>, <<"foo">>, <<"bar">>, instance
    ),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

categorize_methods_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:categorize_methods(
        <<"Object subclass: Tmp\n  foo => 1\n">>, <<"Tmp">>
    ),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

replace_class_definition_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:replace_class_definition(
        <<"Object subclass: Tmp\n  state: x = 0\n  foo => self.x\n">>,
        <<"Tmp">>,
        <<"Object subclass: Tmp">>
    ),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

reindent_method_source_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:reindent_method_source(<<"foo => 1">>, <<"  ">>),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

reindent_method_source_with_file_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:reindent_method_source(
        <<"foo => 1">>, <<"  ">>, <<"src/foo.bt">>
    ),
    application:start(beamtalk_compiler),
    ?assertMatch({error, noproc, _}, Result).

get_classes_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:get_classes(),
    application:start(beamtalk_compiler),
    ?assertEqual(#{}, Result).

get_protocols_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:get_protocols(),
    application:start(beamtalk_compiler),
    ?assertEqual(#{}, Result).

get_aliases_when_down() ->
    application:stop(beamtalk_compiler),
    Result = beamtalk_compiler_server:get_aliases(),
    application:start(beamtalk_compiler),
    ?assertEqual([], Result).

%%% ---------------------------------------------------------------
%%% gen_server edge cases (via running server)
%%% ---------------------------------------------------------------

gen_server_edge_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, [
        {"unknown call returns error", fun unknown_call/0},
        {"wrong-arity port_call is an unknown request", fun wrong_arity_port_call/0},
        {"cast is ignored gracefully", fun cast_ignored/0},
        {"unknown info is ignored gracefully", fun unknown_info/0}
    ]}.

unknown_call() ->
    Result = gen_server:call(beamtalk_compiler_server, {bogus_request, 42}, 5000),
    ?assertEqual({error, unknown_request}, Result).

wrong_arity_port_call() ->
    %% BT-5046: not in the forward allowlist at this arity, so the server
    %% replies instead of crashing in erlang:apply/3.
    Result = gen_server:call(
        beamtalk_compiler_server, {port_call, categorize_methods, [<<"src">>]}, 5000
    ),
    ?assertEqual({error, unknown_request}, Result),
    ?assert(is_pid(whereis(beamtalk_compiler_server))).

cast_ignored() ->
    %% cast should not crash the server
    gen_server:cast(beamtalk_compiler_server, {bogus_cast}),
    ok = beamtalk_test_wait:sync(beamtalk_compiler_server),
    %% Server is still alive
    ?assert(is_pid(whereis(beamtalk_compiler_server))).

unknown_info() ->
    %% Sending random message should not crash the server
    beamtalk_compiler_server ! {unexpected_message, 123},
    ok = beamtalk_test_wait:sync(beamtalk_compiler_server),
    ?assert(is_pid(whereis(beamtalk_compiler_server))).

%%% ---------------------------------------------------------------
%%% inject_diagnostics_failure/1 (test-only fault injection)
%%%
%%% Direct, isolated coverage of the mechanism itself — one-shot consumption
%%% and self-clearing — independent of `beamtalk_repl_loader_recheck_tests`'s
%%% higher-level integration tests (which exercise it as a means to reach
%%% `beamtalk_recheck`'s otherwise-unreachable `failed` outcome).
%%% ---------------------------------------------------------------

diagnostics_fault_injection_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, [
        {"armed fault fails the next diagnostics call", fun fault_fails_next_call/0},
        {"fault self-clears after being consumed", fun fault_self_clears/0},
        {"unarmed diagnostics call reaches the real port", fun no_fault_reaches_port/0}
    ]}.

fault_fails_next_call() ->
    ok = beamtalk_compiler_server:inject_diagnostics_failure(<<"BT-2832 test fault">>),
    Result = beamtalk_compiler_server:diagnostics(<<"1 + 2">>),
    ?assertMatch({error, [#{message := <<"BT-2832 test fault">>}]}, Result).

fault_self_clears() ->
    ok = beamtalk_compiler_server:inject_diagnostics_failure(<<"BT-2832 test fault">>),
    FaultedResult = beamtalk_compiler_server:diagnostics(<<"1 + 2">>),
    ?assertMatch({error, _}, FaultedResult),
    %% The fault was consumed by the call above — this one must reach the
    %% real port and succeed normally, proving the flag is one-shot, not
    %% "stuck on" for the rest of the process's life.
    RecoveredResult = beamtalk_compiler_server:diagnostics(<<"1 + 2">>),
    ?assertMatch({ok, _}, RecoveredResult).

no_fault_reaches_port() ->
    %% No fault armed — an ordinary diagnostics call is unaffected.
    Result = beamtalk_compiler_server:diagnostics(<<"1 + 2">>),
    ?assertMatch({ok, _}, Result).

%%% ---------------------------------------------------------------
%%% inject_diagnostics_exit/0 (test-only fault injection)
%%%
%%% Sibling to inject_diagnostics_failure/1 above: that mechanism
%%% only forces an ordinary `{error, _}' *return*, which cannot reach
%%% `beamtalk_recheck:recheck_image_class/2''s (and
%%% `recheck_owner_for_leaf_change/3''s) additional `catch' clause guarding
%%% against the compiler port's `gen_server:call' itself *exiting*
%%% (`noproc'/`timeout'). This hook instead stops the server without
%%% replying, so the caller's `gen_server:call' raises an exit — see
%%% `beamtalk_recheck_tests.erl' for the higher-level regression coverage
%%% this exists to enable.
%%% ---------------------------------------------------------------

diagnostics_exit_fault_injection_test_() ->
    {timeout, 10,
        {setup, fun start_compiler/0, fun stop_compiler/1, [
            {"armed exit fault makes the next diagnostics call exit, not return",
                fun exit_fault_makes_next_call_exit/0},
            {"compiler server recovers (supervisor restart) after the injected exit",
                fun exit_fault_recovers_after_restart/0}
        ]}}.

exit_fault_makes_next_call_exit() ->
    ok = beamtalk_compiler_server:inject_diagnostics_exit(),
    ?assertExit({shutdown, _}, beamtalk_compiler_server:diagnostics(<<"1 + 2">>)),
    %% Let beamtalk_compiler_sup finish restarting before the next test in
    %% this group runs — otherwise its own inject call could race the
    %% not-yet-re-registered name.
    ok = beamtalk_compiler_test_helper:wait_for_compiler_server_restart().

exit_fault_recovers_after_restart() ->
    ok = beamtalk_compiler_server:inject_diagnostics_exit(),
    ?assertExit({shutdown, _}, beamtalk_compiler_server:diagnostics(<<"1 + 2">>)),
    %% beamtalk_compiler_sup (one_for_one/permanent) restarts the server
    %% immediately after the injected stop — wait for the registered name to
    %% come back, then prove the next call reaches a fresh, healthy process
    %% (the fault is one-shot, not stuck broken for the rest of the run).
    ok = beamtalk_compiler_test_helper:wait_for_compiler_server_restart(),
    ?assertMatch({ok, _}, beamtalk_compiler_server:diagnostics(<<"1 + 2">>)).

%%% ---------------------------------------------------------------
%%% BT-5021: a closed compiler port does not drop the ambient caches
%%%
%%% `beamtalk_compiler_port:port_roundtrip/6` closes the port on a request
%%% timeout. The server used to stop on the resulting `{'EXIT', Port, normal}`,
%%% and its supervisor's restart rebuilt only `classes` from loaded modules —
%%% `aliases`, `protocols` and classes with no loaded module were lost.
%%% Closing the port from the test process leaves the server in the same
%%% state the timeout path does, without waiting out the 30 s port timeout.
%%% ---------------------------------------------------------------

port_close_keeps_ambient_caches_test_() ->
    {timeout, 30,
        {setup, fun start_compiler/0, fun stop_compiler/1, fun(_) ->
            [?_test(port_close_keeps_ambient_caches())]
        end}}.

port_close_keeps_ambient_caches() ->
    beamtalk_compiler_server:clear_classes(),
    ok = beamtalk_compiler_server:register_aliases([<<"type BT5021Alias = Integer">>]),
    beamtalk_compiler_server:register_protocol('BT5021Proto', #{
        name => 'BT5021Proto',
        required_methods => [#{selector => foo, arity => 0}],
        type_params => []
    }),
    beamtalk_compiler_server:register_class('BT5021NoModule', #{
        class => 'BT5021NoModule', superclass => 'Object'
    }),
    Aliases = beamtalk_compiler_server:get_aliases(),
    Protocols = beamtalk_compiler_server:get_protocols(),
    Classes = beamtalk_compiler_server:get_classes(),
    ?assertMatch([_], Aliases),
    ?assert(maps:is_key('BT5021Proto', Protocols)),
    ?assert(maps:is_key('BT5021NoModule', Classes)),
    Server = whereis(beamtalk_compiler_server),
    [OldPort] = [
        P
     || P <- erlang:ports(), erlang:port_info(P, connected) =:= {connected, Server}
    ],
    true = port_close(OldPort),
    %% Until the server has handled the EXIT, requests meet the closed port;
    %% poll until one succeeds on the replacement port.
    ok = beamtalk_test_wait:until(
        fun() ->
            erlang:port_info(OldPort) =:= undefined andalso
                element(1, beamtalk_compiler_server:compile_expression(<<"1 + 2">>, <<"t">>, [])) =:=
                    ok
        end,
        5000
    ),
    %% The new port has no classes yet, so it was sent them again (BT-7374).
    ?assertMatch(
        {ok, _},
        beamtalk_compiler_server:diagnostics(<<"1 + 2">>, <<"expression">>, #{
            class_hierarchy => true
        })
    ),
    ?assertEqual(Server, whereis(beamtalk_compiler_server)),
    ?assertEqual(Aliases, beamtalk_compiler_server:get_aliases()),
    ?assertEqual(Protocols, beamtalk_compiler_server:get_protocols()),
    ?assert(maps:is_key('BT5021NoModule', beamtalk_compiler_server:get_classes())).

%%% ---------------------------------------------------------------
%%% BT-7374: the port keeps the ambient classes between two requests
%%% ---------------------------------------------------------------

kept_classes_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, fun(_) ->
        [
            {"every request sees the classes of its time", ?_test(kept_classes_follow())},
            {"an overlay does not replace them", ?_test(kept_classes_survive_an_overlay())},
            {"a compiler that lost them gets them again", ?_test(kept_classes_lost())}
        ]
    end}.

%% Only a class that the compiler knows with a String result makes this a type finding.
-define(USES_KEPT, <<
    "Object subclass: UsesKept\n  "
    "run: c :: Bt7374Kept -> Integer => (c amount) + 1\n"
>>).

kept_class(ReturnType) ->
    #{
        class => 'Bt7374Kept',
        superclass => 'Object',
        method_info => #{amount => #{arity => 0, param_types => [], return_type => ReturnType}}
    }.

kept_findings(ClassHierarchy) ->
    {ok, Diagnostics} = beamtalk_compiler_server:diagnostics(
        ?USES_KEPT, <<"expression">>, #{class_hierarchy => ClassHierarchy}
    ),
    length(Diagnostics).

kept_classes_follow() ->
    beamtalk_compiler_server:clear_classes(),
    beamtalk_compiler_server:register_class('Bt7374Kept', kept_class('Integer')),
    ?assertEqual([0, 0], [kept_findings(true) || _ <- [1, 2]]),
    beamtalk_compiler_server:register_class('Bt7374Kept', kept_class('String')),
    [First, Second] = [kept_findings(true) || _ <- [1, 2]],
    ?assert(First > 0),
    ?assertEqual(First, Second),
    beamtalk_compiler_server:register_class('Bt7374Kept', kept_class('Integer')),
    ?assertEqual([0, 0], [kept_findings(true) || _ <- [1, 2]]).

%% A request that has new classes does not get to the compiler. It refuses the next one, which only
%% names them, and gets them with the one after that.
kept_classes_lost() ->
    beamtalk_compiler_server:clear_classes(),
    beamtalk_compiler_server:register_class('Bt7374Kept', kept_class('Integer')),
    ?assertEqual(0, kept_findings(true)),
    beamtalk_compiler_server:register_class('Bt7374Kept', kept_class('String')),
    Ask = fun() ->
        beamtalk_compiler_server:diagnostics(
            ?USES_KEPT, <<"expression">>, #{class_hierarchy => true}
        )
    end,
    Lost = {error, [#{message => <<"lost">>}]},
    ok = meck:new(beamtalk_compiler_port, [passthrough, no_link]),
    try
        ok = meck:expect(beamtalk_compiler_port, port_roundtrip, fun(_, _, _, _, _, _) -> Lost end),
        ?assertEqual(Lost, Ask())
    after
        meck:unload(beamtalk_compiler_port)
    end,
    ?assertMatch({error, [_]}, Ask()),
    ?assert(kept_findings(true) > 0).

kept_classes_survive_an_overlay() ->
    beamtalk_compiler_server:clear_classes(),
    beamtalk_compiler_server:register_class('Bt7374Kept', kept_class('Integer')),
    ?assertEqual(0, kept_findings(true)),
    ?assert(kept_findings(#{'Bt7374Kept' => kept_class('String')}) > 0),
    ?assertEqual(0, kept_findings(true)).

%%% ---------------------------------------------------------------
%%% Helpers
%%% ---------------------------------------------------------------

%%% ---------------------------------------------------------------
%%% Public API integration — drive each server call through to the live
%%% compiler port (covers the API wrappers + handle_call clauses + the
%%% do_compile / do_diagnostics / do_version / send_port_request plumbing).
%%% ---------------------------------------------------------------

server_api_test_() ->
    {setup, fun start_compiler/0, fun stop_compiler/1, [
        {"compile_expression/3", fun api_compile_expression/0},
        {"compile_expression/4 with options", fun api_compile_expression_opts/0},
        {"compile_expression/3 warning carries its hint as a field (BT-4449)",
            fun api_compile_expression_warning_hint/0},
        {"compile_expression_trace/3", fun api_compile_trace/0},
        {"compile_expression_trace/4 with options", fun api_compile_trace_opts/0},
        {"compile/2 class definition", fun api_compile/0},
        {"diagnostics/1", fun api_diagnostics/0},
        {"version/0", fun api_version/0},
        {"resolve_completion_type/1", fun api_resolve_completion_type/0},
        {"resolve_completion_type/1 returns type_unknown on call timeout (BT-4860)",
            {timeout, 30, fun api_resolve_completion_type_timeout/0}},
        {"find_all_sends_in_source/1", fun api_find_all_sends/0},
        {"find_names_in_source/2", fun api_find_names/0},
        {"find_names_in_source/2 gives up after its timeout", fun api_find_names_timeout/0},
        {"statement_texts/2", fun api_statement_texts/0},
        {"input_finished/2", fun api_input_finished/0},
        {"find_field_readers_in_source/2", fun api_find_field_readers/0},
        {"find_field_writers_in_source/2", fun api_find_field_writers/0},
        {"find_ffi_sites_in_source/4", fun api_find_ffi_sites/0},
        {"resolve_method_span/4", fun api_resolve_method_span/0},
        {"diagnostics/3 class_hierarchy overlay map is per-request only (BT-3109)",
            fun api_diagnostics_class_hierarchy_overlay_does_not_touch_ambient_cache/0},
        {"diagnostics/3 source_path applies the file's project table (BT-4325)",
            fun api_diagnostics_source_path_applies_project_table/0}
    ]}.

api_compile_expression() ->
    {ok, Core, [], _} = beamtalk_compiler_server:compile_expression(<<"1 + 2">>, <<"m">>, []),
    ?assert(binary:match(Core, <<"'erlang':'+'">>) =/= nomatch).

%% BT-4449: the real port's warning shape, end to end through the Erlang
%% client — a hinted warning is `#{message, hint}`, a plain one has no `hint`
%% key. Pins the Rust `respond::build_warning_terms` shape against
%% `beamtalk_compiler_port:warning()`.
api_compile_expression_warning_hint() ->
    {ok, _Core, Warnings, _} =
        beamtalk_compiler_server:compile_expression(<<"\"abc\" sizee">>, <<"m">>, []),
    ?assertMatch(
        [
            #{
                message := <<"String has no `sizee`. Did you mean `size`?">>,
                subject := #{kind := unknown_selector, selector := <<"sizee">>}
            }
        ],
        Warnings
    ),
    {ok, _, Hinted, _} =
        beamtalk_compiler_server:compile_expression(<<"NoSuchBt4449 new">>, <<"m">>, []),
    ?assertMatch(
        [
            #{
                message := <<"No class is called `NoSuchBt4449`.">>,
                hint := <<"If it exists", _/binary>>
            }
        ],
        Hinted
    ),
    ?assert(lists:all(fun(W) -> is_map(W) andalso is_binary(maps:get(message, W)) end, Warnings)).

api_compile_expression_opts() ->
    Options = #{class_module_index => #{<<"Counter">> => <<"bt@app@counter">>}},
    {ok, Core, _, _} =
        beamtalk_compiler_server:compile_expression(<<"1 + 2">>, <<"m">>, [], Options),
    ?assert(binary:match(Core, <<"'erlang':'+'">>) =/= nomatch).

api_compile_trace() ->
    {ok, Core, [], _} =
        beamtalk_compiler_server:compile_expression_trace(<<"1 + 2">>, <<"m">>, []),
    ?assert(binary:match(Core, <<"'erlang':'+'">>) =/= nomatch).

api_compile_trace_opts() ->
    Options = #{class_hierarchy => #{'Counter' => #{superclass => 'Object'}}},
    {ok, Core, _, _} =
        beamtalk_compiler_server:compile_expression_trace(<<"1 + 2">>, <<"m">>, [], Options),
    ?assert(binary:match(Core, <<"'erlang':'+'">>) =/= nomatch).

api_compile() ->
    Source = <<"Object subclass: TmpServerC\n\n  foo => 1\n">>,
    Result = beamtalk_compiler_server:compile(Source, #{}),
    ?assertMatch({ok, _}, Result).

api_diagnostics() ->
    Result = beamtalk_compiler_server:diagnostics(<<"1 + 2">>),
    ?assertMatch({ok, _}, Result).

%% BT-4325: `source_path' reaches the port, which checks the buffer under
%% that file's project scope — here the project's `[diagnostics] type =
%% "error"' table turns a type mismatch the port-cwd scope reports as a
%% warning into the error `load_project' would fail on.
api_diagnostics_source_path_applies_project_table() ->
    Root = filename:join(
        binary_to_list(element(2, beamtalk_file:'tempDirectory'())),
        "bt4325_" ++ beamtalk_test_unique:id()
    ),
    SourcePath = filename:join([Root, "src", "bad.bt"]),
    ok = filelib:ensure_dir(SourcePath),
    try
        ok = file:write_file(
            filename:join(Root, "beamtalk.toml"),
            <<
                "[package]\nname = \"bt4325\"\nversion = \"0.1.0\"\n\n"
                "[diagnostics]\ntype = \"error\"\n"
            >>
        ),
        Source = <<"typed Value subclass: Bad\n  field: n :: Integer = \"oops\"\n">>,
        ok = file:write_file(SourcePath, Source),
        {ok, Scoped} = beamtalk_compiler_server:diagnostics(Source, <<"expression">>, #{
            source_path => unicode:characters_to_binary(SourcePath)
        }),
        {ok, Unscoped} = beamtalk_compiler_server:diagnostics(Source, <<"expression">>, #{}),
        ?assertEqual([<<"error">>], mismatch_severities(Scoped)),
        ?assertNotEqual([<<"error">>], mismatch_severities(Unscoped))
    after
        file:del_dir_r(Root)
    end.

mismatch_severities(Diagnostics) ->
    [
        Severity
     || #{message := Message, severity := Severity} <- Diagnostics,
        binary:match(Message, <<"declared as Integer">>) =/= nomatch
    ].

api_version() ->
    Result = beamtalk_compiler_server:version(),
    ?assertMatch({ok, _}, Result).

%% Passing a map() as `class_hierarchy` threads it as this one
%% request's class-hierarchy context, verbatim, without ever writing it into
%% `beamtalk_compiler_server`'s ambient `classes` cache — the overlay the
%% request actually saw (`#{'ApiOverlayCounter' => ...}`, a class never
%% registered ambiently at all) must remain invisible to `get_classes/0`
%% both before and after the call.
api_diagnostics_class_hierarchy_overlay_does_not_touch_ambient_cache() ->
    ok = beamtalk_compiler_server:clear_classes(),
    AmbientBefore = beamtalk_compiler_server:get_classes(),
    ?assertEqual(error, maps:find('ApiOverlayCounter', AmbientBefore)),
    Overlay = #{
        'ApiOverlayCounter' => #{
            superclass => 'Object',
            method_info => #{size => #{arity => 0, param_types => [], return_type => 'String'}}
        }
    },
    {ok, _Diagnostics} =
        beamtalk_compiler_server:diagnostics(<<"1 + 2">>, <<"expression">>, #{
            class_hierarchy => Overlay
        }),
    AmbientAfter = beamtalk_compiler_server:get_classes(),
    ?assertEqual(AmbientBefore, AmbientAfter),
    ?assertEqual(error, maps:find('ApiOverlayCounter', AmbientAfter)).

api_resolve_completion_type() ->
    Result = beamtalk_compiler_server:resolve_completion_type(<<"42">>),
    ?assert(
        Result =:= {error, type_unknown} orelse
            (is_tuple(Result) andalso element(1, Result) =:= ok)
    ).

%% A gen_server:call timeout exits with {timeout, {gen_server, call, _}}, not
%% the bare atom `timeout'. Suspending the server makes the call time out (a
%% short timeout is passed in, BT-6081, instead of waiting out the 5 s default).
api_resolve_completion_type_timeout() ->
    ok = sys:suspend(beamtalk_compiler_server),
    try
        ?assertEqual(
            {error, type_unknown},
            beamtalk_compiler_server:resolve_completion_type(<<"42">>, 200)
        )
    after
        ok = sys:resume(beamtalk_compiler_server)
    end.

api_find_all_sends() ->
    {ok, Sends} = beamtalk_compiler_server:find_all_sends_in_source(<<"x printNl">>),
    ?assert(lists:any(fun(S) -> maps:get(selector, S) =:= <<"printNl">> end, Sends)).

api_find_names() ->
    ?assertMatch(
        {ok, [#{kind := selector, name := <<"printNl">>}]},
        beamtalk_compiler_server:find_names_in_source(<<"m => x printNl">>, 5000)
    ).

api_find_names_timeout() ->
    ok = sys:suspend(beamtalk_compiler_server),
    try
        ?assertMatch(
            {error, [#{message := <<"Compiler server timed out">>}]},
            beamtalk_compiler_server:find_names_in_source(<<"m => x printNl">>, 50)
        )
    after
        ok = sys:resume(beamtalk_compiler_server)
    end.

api_statement_texts() ->
    ?assertEqual(
        {ok, [<<"a := 1">>, <<"a + 1">>]},
        beamtalk_compiler_server:statement_texts(<<"a := 1\na + 1">>, 5000)
    ).

api_input_finished() ->
    [
        ?assertEqual({Source, {ok, Finished}}, {
            Source, beamtalk_compiler_server:input_finished(Source, 5000)
        })
     || {Source, Finished} <- [
            {<<"1 + 2">>, true},
            {<<"Package classes:">>, false},
            {<<"Object subclass: Cart">>, false},
            {<<"Object subclass: Cart\n">>, true}
        ]
    ].

api_find_field_readers() ->
    {ok, Lines} =
        beamtalk_compiler_server:find_field_readers_in_source(<<"^ self.value">>, value),
    ?assert(lists:member(1, Lines)).

api_find_field_writers() ->
    {ok, Lines} =
        beamtalk_compiler_server:find_field_writers_in_source(<<"self.value := 42">>, value),
    ?assert(lists:member(1, Lines)).

api_find_ffi_sites() ->
    %% BT-4908: the source must be a method definition (the port wraps it in a
    %% synthetic class); a bare expression has no method to scope the call to and
    %% yields no sites.
    Source = <<"rev: x => (Erlang lists) reverse: x">>,
    ?assertEqual(
        {ok, [1]},
        beamtalk_compiler_server:find_ffi_sites_in_source(Source, lists, reverse, any)
    ),
    ?assertEqual(
        {ok, [1]},
        beamtalk_compiler_server:find_ffi_sites_in_source(Source, lists, reverse, 1)
    ),
    ?assertEqual(
        {ok, []},
        beamtalk_compiler_server:find_ffi_sites_in_source(Source, lists, reverse, 2)
    ).

api_resolve_method_span() ->
    Source = <<
        "Object subclass: SpanServerC\n"
        "\n"
        "  increment => self.value := self.value + 1\n"
    >>,
    {ok, #{start := Start, 'end' := End}, Prev} =
        beamtalk_compiler_server:resolve_method_span(
            Source, <<"SpanServerC">>, <<"increment">>, instance
        ),
    ?assertEqual(Prev, binary:part(Source, Start, End - Start)).

start_compiler() ->
    beamtalk_test_boot:compiler().

stop_compiler(_) ->
    ok.

valid_core_erlang() ->
    beamtalk_test_core_erlang:valid_source(test_server_mod).

%%====================================================================
%% BT-5046: the {port_call, F, Args} allowlist matches the real forwards
%%====================================================================

port_forwards_are_exported_by_port_module_test() ->
    Exports = beamtalk_compiler_port:module_info(exports),
    lists:foreach(
        fun(FA) -> ?assert(lists:member(FA, Exports), FA) end,
        beamtalk_compiler_server:port_forwards()
    ).

every_port_call_wrapper_is_in_the_allowlist_test() ->
    Src = filename:join([filename:dirname(?FILE), "..", "src", "beamtalk_compiler_server.erl"]),
    {ok, Bin} = file:read_file(Src),
    {match, Matches} = re:run(
        Bin, "\\{port_call, (\\w+), \\[([^\\]]*)\\]\\}", [global, {capture, [1, 2], binary}]
    ),
    Allowed = beamtalk_compiler_server:port_forwards(),
    ?assert(length(Matches) >= 18),
    lists:foreach(
        fun([Fun, Args]) ->
            Arity = length([A || A <- binary:split(Args, <<",">>, [global]), A =/= <<>>]) + 1,
            ?assert(
                lists:member({binary_to_atom(Fun), Arity}, Allowed),
                {Fun, Arity}
            )
        end,
        Matches
    ).
