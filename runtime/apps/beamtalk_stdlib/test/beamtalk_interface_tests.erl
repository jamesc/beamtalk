%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_interface_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_interface module.

Tests log_compiler_diagnostics/2: verifies that an OTP logger call
fires at the appropriate level when the compiler port returns {error, Diagnostics}
in findSendersIn/2 and findReferencesToIn/2, while [] is still returned
(per-method fault-tolerance contract unchanged).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% Helpers
%%% ============================================================================

%% Wait for one captured log event of the given level.
%% Returns {ok, LogEvent} | not_found.
collect_log(Level, Timeout) ->
    case beamtalk_test_log:await(fun(#{level := L}) -> L =:= Level end, Timeout) of
        {ok, E} -> {ok, E};
        timeout -> not_found
    end.

%%% ============================================================================
%%% log_compiler_diagnostics/2 — warning for parse failure
%%% ============================================================================

log_compiler_diagnostics_warning_test() ->
    %% Diagnostics that do NOT indicate port unavailability should trigger
    %% a LOG_WARNING.
    Handle = beamtalk_test_log:start_capture(all),
    try
        Diagnostics = [#{message => <<"Parse error: unexpected token">>}],
        beamtalk_interface:log_compiler_diagnostics(Diagnostics, 'findSendersIn:selector:'),
        Result = collect_log(warning, 500),
        ?assertMatch({ok, _}, Result),
        {ok, Event} = Result,
        %% Verify the log metadata carries domain, selector, and diagnostics payload
        #{meta := Meta} = Event,
        ?assertEqual([beamtalk, stdlib], maps:get(domain, Meta)),
        ?assertEqual('findSendersIn:selector:', maps:get(selector, Meta)),
        ?assertEqual(Diagnostics, maps:get(diagnostics, Meta))
    after
        beamtalk_test_log:stop_capture(Handle)
    end.

%%% ============================================================================
%%% log_compiler_diagnostics/2 — error for port unavailability
%%% ============================================================================

log_compiler_diagnostics_error_on_port_unavailable_test() ->
    %% Diagnostics that indicate the compiler server is not available should
    %% trigger a LOG_ERROR (not just a warning).
    Handle = beamtalk_test_log:start_capture(all),
    try
        Diagnostics = [#{message => <<"Compiler server is not available">>}],
        beamtalk_interface:log_compiler_diagnostics(Diagnostics, 'findReferencesToIn:class:'),
        Result = collect_log(error, 500),
        ?assertMatch({ok, _}, Result),
        {ok, Event} = Result,
        #{meta := Meta} = Event,
        ?assertEqual([beamtalk, stdlib], maps:get(domain, Meta)),
        ?assertEqual('findReferencesToIn:class:', maps:get(selector, Meta)),
        ?assertEqual(Diagnostics, maps:get(diagnostics, Meta))
    after
        beamtalk_test_log:stop_capture(Handle)
    end.

%%% ============================================================================
%%% log_compiler_diagnostics/2 — error for port timeout
%%% ============================================================================

log_compiler_diagnostics_error_on_timeout_test() ->
    %% "timed out" diagnostics also escalate to LOG_ERROR.
    Handle = beamtalk_test_log:start_capture(all),
    try
        Diagnostics = [#{message => <<"Compiler server timed out">>}],
        beamtalk_interface:log_compiler_diagnostics(Diagnostics, 'findSendersIn:selector:'),
        Result = collect_log(error, 500),
        ?assertMatch({ok, _}, Result),
        {ok, Event} = Result,
        #{meta := Meta} = Event,
        ?assertEqual([beamtalk, stdlib], maps:get(domain, Meta)),
        ?assertEqual('findSendersIn:selector:', maps:get(selector, Meta)),
        ?assertEqual(Diagnostics, maps:get(diagnostics, Meta))
    after
        beamtalk_test_log:stop_capture(Handle)
    end.

%%% ============================================================================
%%% findSendersIn/2 — still returns a list (happy path)
%%% ============================================================================

find_senders_in_returns_list_test() ->
    %% Even when the compiler returns an error (here we rely on whatever the
    %% compiler does with invalid source that cannot be parsed), findSendersIn/2
    %% must return []. The per-method fault-tolerance contract is unchanged.
    %%
    %% With a running compiler server, calling with empty binary produces {ok, []}
    %% (compiler returns empty senders for empty source), not an error. We test
    %% the error path via log_compiler_diagnostics/2 directly (above).
    %% This test confirms the happy-path return is still a list.
    Result = beamtalk_interface:findSendersIn(<<"x + 1">>, <<"ifTrue:">>),
    %% `x + 1` has no `ifTrue:` send, so [] is exact with the compiler up or down.
    ?assertEqual([], Result).

%%% ============================================================================
%%% findReferencesToIn/2 — still returns a list (happy path)
%%% ============================================================================

find_references_to_in_returns_list_test() ->
    %% As above: the happy path returns a list. The error-path is tested via
    %% log_compiler_diagnostics/2 directly.
    Result = beamtalk_interface:findReferencesToIn(<<"x + 1">>, 'Integer'),
    %% No `Integer` reference in the source: [] with the compiler up or down.
    ?assertEqual([], Result).

%%% ============================================================================
%%% Navigation FFI type-error and degrade-to-[] paths
%%%
%%% These exercise the navigation FFI exports without a running class registry:
%%% the input-validation error clauses and (where the compiler port is not
%%% running under EUnit) the {error, Diagnostics} -> [] degrade branch.
%%% ============================================================================

find_senders_in_rejects_bad_args_test() ->
    ?assertBtError(type_error, 'Beamtalk', beamtalk_interface:findSendersIn(not_a_binary, ifTrue)).

all_sends_in_returns_list_test() ->
    Result = beamtalk_interface:allSendsIn(<<"x foo: 1">>),
    %% BT-4908: left as a type check on purpose. The exact value depends on whether
    %% the compiler port is up ([] when down, one `foo:` send when up).
    ?assert(is_list(Result)).

all_sends_in_rejects_bad_args_test() ->
    ?assertBtError(type_error, _, 'allSendsIn:', beamtalk_interface:allSendsIn(not_a_binary)).

find_references_to_in_rejects_bad_args_test() ->
    ?assertBtError(type_error, 'Beamtalk', beamtalk_interface:findReferencesToIn(123, 'Integer')).

find_field_readers_in_returns_list_test() ->
    Result = beamtalk_interface:findFieldReadersIn(<<"x + 1">>, count),
    ?assertEqual([], Result).

find_field_writers_in_returns_list_test() ->
    Result = beamtalk_interface:findFieldWritersIn(<<"x + 1">>, count),
    ?assertEqual([], Result).

find_field_access_rejects_bad_args_test() ->
    ?assertBtError(type_error, beamtalk_interface:findFieldReadersIn(not_a_binary, count)).

ffi_sites_in_returns_list_test() ->
    Result = beamtalk_interface:ffiSitesIn(<<"x + 1">>, <<"lists">>, <<"reverse">>, any),
    ?assertEqual([], Result).

ffi_sites_in_integer_arity_test() ->
    Result = beamtalk_interface:ffiSitesIn(<<"x + 1">>, lists, reverse, 1),
    ?assertEqual([], Result).

ffi_sites_in_rejects_bad_args_test() ->
    ?assertBtError(
        type_error,
        _,
        'ffiSitesIn:module:function:arity:',
        beamtalk_interface:ffiSitesIn(<<"x">>, <<"lists">>, <<"reverse">>, -1)
    ).

%%% ============================================================================
%%% version/0 fallback
%%%
%%% Under EUnit the beamtalk_runtime app is typically not started, so version/0
%%% takes the <<"unknown">> fallback. Either way it must return a binary.
%%% ============================================================================

version_returns_string_test() ->
    ?assertMatch({beamtalk_string, _}, beamtalk_interface:version()).

version_matches_app_vsn_when_loaded_test() ->
    %% Load (not start) the runtime app so application:get_key/2 returns {ok, Vsn},
    %% driving the {ok, Vsn} -> list_to_binary(Vsn) branch of version/0.
    _ = application:load(beamtalk_runtime),
    Result = beamtalk_interface:version(),
    case application:get_key(beamtalk_runtime, vsn) of
        {ok, Vsn} -> ?assertEqual({beamtalk_string, list_to_binary(Vsn)}, Result);
        _ -> ?assertEqual({beamtalk_string, <<"unknown">>}, Result)
    end.

dispatch_version_matches_app_vsn_when_loaded_test() ->
    _ = application:load(beamtalk_runtime),
    Result = beamtalk_interface:dispatch(
        version, [], beamtalk_test_repl:fake_self(beamtalk, self())
    ),
    case application:get_key(beamtalk_runtime, vsn) of
        {ok, Vsn} -> ?assertEqual({beamtalk_string, list_to_binary(Vsn)}, Result);
        _ -> ?assertEqual({beamtalk_string, <<"unknown">>}, Result)
    end.

dispatch_version_returns_string_test() ->
    ?assertMatch(
        {beamtalk_string, _},
        beamtalk_interface:dispatch(version, [], beamtalk_test_repl:fake_self(beamtalk, self()))
    ).

dispatch_unknown_selector_raises_dnu_test() ->
    ?assertBtError(
        does_not_understand,
        'Beamtalk',
        beamtalk_interface:dispatch(
            noSuchSelectorXyz, [], beamtalk_test_repl:fake_self(beamtalk, self())
        )
    ).

%%% ============================================================================
%%% Live registry tests
%%%
%%% Load the full stdlib so the class registry is populated with real classes
%%% (Integer, Object, etc.) and exercise allClasses/0, classNamed/1,
%%% help/1, help/2, erlangHelp/1, erlangHelp/2 — including the
%%% format_class_help / format_method_help / collect_flattened_methods /
%%% find_defining_class hierarchy-walking helpers and the not-found error paths.
%%% ============================================================================

live_setup() ->
    %% Boot through the shared beamtalk_test_boot helper rather than
    %% an ad hoc pg/bootstrap/init sequence — see beamtalk_test_runner_tests's
    %% live_setup/0 for the ordering this must preserve.
    beamtalk_test_boot:boot_real_stdlib('Object'),
    ok.

live_teardown(_) ->
    ok.

live_registry_test_() ->
    {setup, fun live_setup/0, fun live_teardown/1, fun(_) ->
        [
            {"allClasses returns a non-empty list of class objects", fun() ->
                Classes = beamtalk_interface:allClasses(),
                ?assert(is_list(Classes)),
                ?assert(length(Classes) > 0),
                lists:foreach(
                    fun(C) -> ?assertMatch({?BT_CLASS_OBJECT_TAG, _, _}, C) end,
                    Classes
                )
            end},
            {"classNamed by atom returns a class object", fun() ->
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, 'Integer', _},
                    beamtalk_interface:classNamed('Integer')
                )
            end},
            {"classNamed by tagged Beamtalk String returns a class object", fun() ->
                ?assertEqual(
                    beamtalk_interface:classNamed('Integer'),
                    beamtalk_interface:classNamed({beamtalk_string, <<"Integer">>})
                ),
                ?assertEqual(
                    nil,
                    beamtalk_interface:classNamed({beamtalk_string, <<"ZzzNoSuchClass">>})
                )
            end},
            {"classNamed by binary returns a class object", fun() ->
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, 'Integer', _},
                    beamtalk_interface:classNamed(<<"Integer">>)
                )
            end},
            {"classNamed unknown binary returns nil", fun() ->
                ?assertEqual(nil, beamtalk_interface:classNamed(<<"ZzzNoSuchClass">>))
            end},
            {"classNamed metaclass tag returns a metaclass object", fun() ->
                ?assertMatch(
                    {?BT_METACLASS_OBJECT_TAG, 'Integer', _},
                    beamtalk_interface:classNamed('Integer class')
                )
            end},
            {"classNamed resolves a known class", fun() ->
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, 'Integer', _},
                    beamtalk_interface:classNamed('Integer')
                )
            end},
            {"classNamed unknown metaclass tag returns nil", fun() ->
                ?assertEqual(nil, beamtalk_interface:classNamed('ZzzNope class'))
            end},
            %% BT-4095: the tolerant SystemNavigation walk's registry reads.
            {"classesNamed drops unregistered names and keeps order", fun() ->
                ?assertMatch(
                    [
                        {?BT_CLASS_OBJECT_TAG, 'Object', _},
                        {?BT_CLASS_OBJECT_TAG, 'Integer', _}
                    ],
                    beamtalk_interface:classesNamed(['Object', 'ZzzNoSuchClass', 'Integer', 42])
                )
            end},
            %% BT-6289 (step 0 of the SystemNavigation wrappers design): pin
            %% today's answer for a class still inside `init/1`. The class
            %% process holds its registered name but has no reverse-index row
            %% yet, so `classesNamed/1` SKIPS it, as it skips an unknown name.
            %% Step R4 (retire `classesNamed/1`) makes `SystemNavigation
            %% classesNamed:` a loop over `Beamtalk classNamed:`, which answers
            %% nil after a delay for such a class (owner-approved); this test
            %% then moves with it.
            {"classesNamed skips a class still inside init/1 (BT-6289 pin)", fun() ->
                Name = 'BT6289MidInitProbe',
                RegName = beamtalk_class_registry:registry_name(Name),
                Holder = spawn(fun() ->
                    receive
                        stop -> ok
                    end
                end),
                true = register(RegName, Holder),
                try
                    ?assertEqual(Holder, beamtalk_class_registry:whereis_class(Name)),
                    ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(Holder)),
                    ?assertEqual([], beamtalk_interface:classesNamed([Name])),
                    ?assertMatch(
                        [{?BT_CLASS_OBJECT_TAG, 'Integer', _}],
                        beamtalk_interface:classesNamed([Name, 'Integer'])
                    )
                after
                    Holder ! stop,
                    ok = beamtalk_test_wait:until(fun() ->
                        beamtalk_class_registry:whereis_class(Name) =:= undefined
                    end)
                end
            end},
            {"liveClassName names a live class and its metaclass", fun() ->
                Integer = beamtalk_interface:classNamed('Integer'),
                Meta = beamtalk_interface:classNamed('Integer class'),
                ?assertEqual('Integer', beamtalk_interface:liveClassName(Integer)),
                ?assertEqual('Integer', beamtalk_interface:liveClassName(Meta)),
                ?assertEqual(nil, beamtalk_interface:liveClassName(42))
            end},
            {"liveClassName is nil for a class whose process has exited", fun() ->
                Dead = spawn(fun() -> ok end),
                MRef = monitor(process, Dead),
                ?awaitMessage({'DOWN', MRef, process, Dead, _}),
                ?assertEqual(
                    nil,
                    beamtalk_interface:liveClassName({?BT_CLASS_OBJECT_TAG, 'Gone', Dead})
                )
            end},
            %% A class killed untrappably keeps its reverse-index row (terminate/2
            %% did not run) and is awaiting auto-restart: crashed, not removed.
            {"liveClassName still names a crashed class whose row survives", fun() ->
                Dead = spawn(fun() -> ok end),
                MRef = monitor(process, Dead),
                ?awaitMessage({'DOWN', MRef, process, Dead, _}),
                ok = beamtalk_class_registry:record_class_pid(Dead, 'BT4095Crashed'),
                try
                    ?assertEqual(
                        'BT4095Crashed',
                        beamtalk_interface:liveClassName(
                            {?BT_CLASS_OBJECT_TAG, 'BT4095Crashed', Dead}
                        )
                    )
                after
                    ok = beamtalk_class_registry:forget_class_pids(Dead, 'BT4095Crashed')
                end
            end},
            {"classNamed integer arg raises type_error", fun() ->
                ?assertBtError(type_error, beamtalk_interface:classNamed(42))
            end},
            %% Review: a non-list argument is a type error, like classNamed/1.
            {"classesNamed non-list arg raises type_error", fun() ->
                ?assertBtError(type_error, beamtalk_interface:classesNamed(42))
            end},
            {"help: on a known class returns its formatted help", fun() ->
                {beamtalk_string, H} = beamtalk_interface:help('Integer'),
                ?assertNotEqual(nomatch, binary:match(H, <<"Integer">>))
            end},
            {"help: by binary class name works", fun() ->
                {beamtalk_string, H} = beamtalk_interface:help(<<"Integer">>)
            end},
            {"help: unknown class raises class_not_found", fun() ->
                ?assertBtError(class_not_found, beamtalk_interface:help('ZzzNoSuchClass'))
            end},
            {"help:selector: on an own method returns its signature", fun() ->
                {beamtalk_string, H} = beamtalk_interface:help('Integer', '+'),
                ?assertNotEqual(nomatch, binary:match(H, <<"Integer">>)),
                ?assertNotEqual(nomatch, binary:match(H, <<"+">>))
            end},
            {"help:selector: with a binary selector works", fun() ->
                {beamtalk_string, H} = beamtalk_interface:help('Integer', <<"+">>)
            end},
            {"help:selector: unknown selector raises does_not_understand", fun() ->
                ?assertBtError(
                    does_not_understand, beamtalk_interface:help('Integer', zzzNoSuchMethod)
                )
            end},
            {"help:selector: unknown class raises class_not_found", fun() ->
                ?assertBtError(class_not_found, beamtalk_interface:help('ZzzNoSuchClass', foo))
            end},
            {"help:selector: on Metaclass new returns metaclass doc", fun() ->
                {beamtalk_string, H} = beamtalk_interface:help('Metaclass', new),
                ?assertNotEqual(nomatch, binary:match(H, <<"Metaclass">>))
            end},
            {"help:selector: on Metaclass unknown selector raises dnu", fun() ->
                ?assertBtError(
                    does_not_understand, beamtalk_interface:help('Metaclass', zzzNoSuchMeta)
                )
            end},
            {"help: on a metaclass object answers the class-side protocol (BT-6184)", fun() ->
                Pid = beamtalk_class_registry:whereis_class('Integer'),
                Meta = beamtalk_class_object:new_meta('Integer', Pid),
                {beamtalk_string, H} = beamtalk_interface:help(Meta),
                ?assertMatch(<<"== Integer class ==", _/binary>>, H),
                ?assertEqual(nomatch, binary:match(H, <<"== Integer < ">>))
            end},
            {"help:selector: on a metaclass object looks at the class side only (BT-6184)", fun() ->
                    Pid = beamtalk_class_registry:whereis_class('Integer'),
                    Meta = beamtalk_class_object:new_meta('Integer', Pid),
                    %% `+` is an instance method of Integer, not a class method.
                    ?assertBtError(does_not_understand, beamtalk_interface:help(Meta, '+')),
                    %% `name` is in the `Class` protocol every class object answers.
                    {beamtalk_string, H} = beamtalk_interface:help(Meta, name),
                    ?assertNotEqual(nomatch, binary:match(H, <<"name">>))
                end},
            {"dispatch help: routes to handle_help", fun() ->
                {beamtalk_string, H} = beamtalk_interface:dispatch(
                    'help:', ['Integer'], beamtalk_test_repl:fake_self(beamtalk, self())
                )
            end},
            {"dispatch help:selector: routes to handle_help_selector", fun() ->
                {beamtalk_string, H} = beamtalk_interface:dispatch(
                    'help:selector:',
                    ['Integer', '+'],
                    beamtalk_test_repl:fake_self(beamtalk, self())
                )
            end},
            {"dispatch erlangHelp: routes through", fun() ->
                {beamtalk_string, H} = beamtalk_interface:dispatch(
                    'erlangHelp:', [<<"lists">>], beamtalk_test_repl:fake_self(beamtalk, self())
                )
            end},
            {"erlangHelp: on a known module returns docs", fun() ->
                ?assertMatch(
                    {beamtalk_string, _}, beamtalk_interface:erlangHelp(<<"lists">>)
                )
            end},
            {"erlangHelp: unknown module raises not_found", fun() ->
                ?assertBtError(
                    not_found, beamtalk_interface:erlangHelp(<<"zzz_no_such_module_xyz">>)
                )
            end},
            {"erlangHelp: non-binary arg raises type_error", fun() ->
                ?assertBtError(type_error, beamtalk_interface:erlangHelp(123))
            end},
            {"erlangHelp:selector: on a known function returns docs", fun() ->
                ?assertMatch(
                    {beamtalk_string, _},
                    beamtalk_interface:erlangHelp(<<"lists">>, <<"reverse">>)
                )
            end},
            {"erlangHelp:selector: with an atom selector works", fun() ->
                ?assertMatch(
                    {beamtalk_string, _},
                    beamtalk_interface:erlangHelp(<<"lists">>, reverse)
                )
            end},
            {"erlangHelp:selector: unknown function raises not_found", fun() ->
                ?assertBtError(
                    not_found, beamtalk_interface:erlangHelp(<<"lists">>, <<"zzzNoSuchFn">>)
                )
            end},
            {"erlangHelp:selector: unknown module raises not_found", fun() ->
                ?assertBtError(
                    not_found, beamtalk_interface:erlangHelp(<<"zzz_no_module">>, <<"reverse">>)
                )
            end},
            {"erlangHelp:selector: non-binary module raises type_error", fun() ->
                ?assertBtError(type_error, beamtalk_interface:erlangHelp(123, <<"reverse">>))
            end},
            {"findSendersIn on real source returns a list", fun() ->
                R = beamtalk_interface:findSendersIn(<<"self foo: 1. self foo: 2">>, 'foo:'),
                ?assert(is_list(R))
            end},
            {"dispatch allClasses routes to allClasses/0", fun() ->
                R = beamtalk_interface:dispatch(
                    allClasses, [], beamtalk_test_repl:fake_self(beamtalk, self())
                ),
                ?assert(is_list(R)),
                ?assert(length(R) > 0)
            end},
            {"dispatch classNamed: routes to handle_class_named", fun() ->
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, 'Integer', _},
                    beamtalk_interface:dispatch(
                        'classNamed:', ['Integer'], beamtalk_test_repl:fake_self(beamtalk, self())
                    )
                )
            end},
            {"dispatch erlangHelp:selector: routes through", fun() ->
                {beamtalk_string, R} = beamtalk_interface:dispatch(
                    'erlangHelp:selector:',
                    [<<"lists">>, <<"reverse">>],
                    beamtalk_test_repl:fake_self(beamtalk, self())
                )
            end},
            {"help: on the root class renders a header without '<'", fun() ->
                %% ProtoObject is the hierarchy root (superclass none) — exercises
                %% the header branch that omits the '< Super' part
                %% (format_class_help line 991).
                {beamtalk_string, H} = beamtalk_interface:help('ProtoObject'),
                ?assertNotEqual(nomatch, binary:match(H, <<"== ProtoObject ==">>))
            end},
            {"help: on a subclass lists inherited methods", fun() ->
                %% Integer < Number < Object: the help output groups inherited
                %% methods by their defining class (collect_flattened_methods +
                %% group_by_class + InheritedParts).
                {beamtalk_string, H} = beamtalk_interface:help('Integer'),
                ?assertNotEqual(nomatch, binary:match(H, <<"Inherited from">>))
            end},
            {"help:selector: on an inherited method notes inheritance", fun() ->
                %% asString is defined on Object; asking Integer about it walks
                %% find_defining_class and emits an "(inherited from ...)" note.
                {beamtalk_string, H} = beamtalk_interface:help('Integer', asString)
            end},
            {"classNamed non-class binary returns nil", fun() ->
                %% A binary that is not a class name and not a metaclass tag.
                ?assertEqual(nil, beamtalk_interface:classNamed(<<"not a class name!">>))
            end},
            {"help: accepts a class-object tuple (resolve_class_name pid path)", fun() ->
                %% Passing the class object itself exercises the
                %% resolve_class_name(#beamtalk_object{pid=...}) clause.
                ClassObj = beamtalk_interface:classNamed('Integer'),
                {beamtalk_string, H} = beamtalk_interface:help(ClassObj)
            end},
            {"help: with a non-class argument raises type_error", fun() ->
                ?assertBtError(type_error, beamtalk_interface:help(3.14))
            end},
            {"help: on an abstract class shows the [abstract] modifier", fun() ->
                %% Number is abstract — exercises the {false, true} modifier branch.
                {beamtalk_string, H} = beamtalk_interface:help('Number'),
                ?assertNotEqual(nomatch, binary:match(H, <<"[abstract]">>))
            end},
            {"help: on a sealed class shows the [sealed] modifier", fun() ->
                %% Symbol is sealed — exercises the {true, false} modifier branch.
                {beamtalk_string, H} = beamtalk_interface:help('Symbol'),
                ?assertNotEqual(nomatch, binary:match(H, <<"[sealed]">>))
            end},
            {"dispatch help:selector: unknown class raises class_not_found", fun() ->
                %% Drives the dispatch('help:selector:', ...) {error,Err} ->
                %% beamtalk_error:raise branch.
                ?assertBtError(
                    class_not_found,
                    beamtalk_interface:dispatch(
                        'help:selector:',
                        ['ZzzNoSuchClass', foo],
                        beamtalk_test_repl:fake_self(beamtalk, self())
                    )
                )
            end},
            {"classNamed integer arg raises type_error", fun() ->
                %% Drives the classNamed/1 {error,Err} -> raise branch.
                ?assertBtError(type_error, beamtalk_interface:classNamed(42))
            end},
            {"help:selector: resolves a class-side method", fun() ->
                %% `new` is a class-side method (inherited from Value): the
                %% instance-side resolve returns nil, so resolve_help_method
                %% falls through to the {class_method, Selector} branch and
                %% find_defining_class_method walks the class-side tables.
                {beamtalk_string, H} = beamtalk_interface:help('Integer', new),
                ?assertNotEqual(nomatch, binary:match(H, <<"new">>))
            end},
            {"help: lists own class methods with their signatures (BT-4166)", fun() ->
                %% Binary's factories are class-side only; before BT-4166
                %% `help:` never mentioned them, so a parameter type like
                %% `List(Integer)` was only learnable from a compile error.
                {beamtalk_string, H} = beamtalk_interface:help('Binary'),
                ?assertNotEqual(nomatch, binary:match(H, <<"\nClass methods:\n">>)),
                ?assertNotEqual(
                    nomatch,
                    binary:match(H, <<"\n  fromBytes: bytes :: List(Integer) -> Binary">>)
                )
            end},
            {"help: lists class methods for a class-side-only facade (BT-4166)", fun() ->
                %% Logger has no instance methods of its own — every method
                %% is class-side, and `help:` used to list none of them.
                {beamtalk_string, H} = beamtalk_interface:help('Logger'),
                ?assertEqual(nomatch, binary:match(H, <<"Instance methods:">>)),
                ?assertNotEqual(nomatch, binary:match(H, <<"\nClass methods:\n">>)),
                ?assertNotEqual(nomatch, binary:match(H, <<"\n  info: message :: String">>))
            end},
            {"help: summarises inherited class methods by defining class (BT-4166)", fun() ->
                {beamtalk_string, H} = beamtalk_interface:help('Integer'),
                ?assertNotEqual(
                    nomatch, binary:match(H, <<"\nInherited class methods from Value (">>)
                ),
                %% Inherited class methods are summarised, not listed as own.
                [_, ClassSection] = binary:split(H, <<"\nClass methods:\n">>),
                [OwnClassLines | _] = binary:split(ClassSection, <<"\nInherited">>),
                ?assertEqual(nomatch, binary:match(OwnClassLines, <<"  new">>))
            end},
            {"help:selector: on a class method carries its doc comment (BT-4166)", fun() ->
                {beamtalk_string, H} = beamtalk_interface:help('Binary', 'fromBytes:'),
                ?assertNotEqual(
                    nomatch, binary:match(H, <<"fromBytes: bytes :: List(Integer) -> Binary">>)
                ),
                ?assertNotEqual(nomatch, binary:match(H, <<"Create a binary from a list">>))
            end}
        ]
    end}.

%%% ============================================================================
%%% make_method_not_found_error/2 renders the canonical (quoted) DNU
%%% message instead of hand-rolling its own unquoted copy.
%%% ============================================================================

make_method_not_found_error_quotes_selector_test() ->
    Error = beamtalk_interface:make_method_not_found_error('Counter', increment),
    ?assertEqual(
        {beamtalk_string, <<"Counter does not understand 'increment'">>},
        Error#beamtalk_error.message
    ),
    ?assertEqual(increment, Error#beamtalk_error.selector),
    ?assertEqual(
        {beamtalk_string, <<"Use Beamtalk help: Counter to see available methods.">>},
        Error#beamtalk_error.hint
    ).
