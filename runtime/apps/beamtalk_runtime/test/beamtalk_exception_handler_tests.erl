%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_exception_handler_tests).

-moduledoc """
EUnit tests for beamtalk_exception_handler module.

Tests exception wrapping, ensure_wrapped/1, and exception map patterns (ADR 0015).
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk_class_derived_cache.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%%% Tests for ensure_wrapped/1 (ADR 0015) — pure, no class system needed

%% Already-wrapped Exception maps pass through unchanged
ensure_wrapped_idempotent_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    Wrapped = beamtalk_exception_handler:wrap(Error),
    Result = beamtalk_exception_handler:ensure_wrapped(Wrapped),
    ?assertEqual(Wrapped, Result).

%% Raw beamtalk_error records get wrapped
ensure_wrapped_wraps_raw_error_test() ->
    Error = beamtalk_error:new(type_error, 'String'),
    Result = beamtalk_exception_handler:ensure_wrapped(Error),
    ?assertMatch(#{'$beamtalk_class' := _, error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(type_error, Inner#beamtalk_error.kind).

%% Raw Erlang terms get wrapped and classified: a bare badarg with no
%% dispatch context becomes its own argument_error kind, not generic runtime_error.
ensure_wrapped_wraps_raw_erlang_test() ->
    Result = beamtalk_exception_handler:ensure_wrapped(badarg),
    ?assertMatch(#{'$beamtalk_class' := _, error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(argument_error, Inner#beamtalk_error.kind).

%% Double-wrapping doesn't happen
ensure_wrapped_no_double_wrap_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    Wrapped1 = beamtalk_exception_handler:ensure_wrapped(Error),
    Wrapped2 = beamtalk_exception_handler:ensure_wrapped(Wrapped1),
    ?assertEqual(Wrapped1, Wrapped2).

%%% Tests for kind_to_class/1 — pure, no class system needed

%% One row per case: {Kind, ExpectedClass}. The kind is the EUnit test title,
%% so a failure names the case.
kind_to_class_cases() ->
    [
        {does_not_understand, 'RuntimeError'},
        {arity_mismatch, 'RuntimeError'},
        %% BT-4912: kinds emitted by codegen classify as RuntimeError, not bare Error.
        {uninitialized_state_error, 'RuntimeError'},
        {stateful_block_dispatch, 'RuntimeError'},
        {pattern_mismatch, 'RuntimeError'},
        {unknown_field, 'RuntimeError'},
        {immutable_value, 'RuntimeError'},
        {type_error, 'TypeError'},
        {instantiation_error, 'InstantiationError'},
        {runtime_error, 'RuntimeError'},
        {index_out_of_bounds, 'RuntimeError'},
        {class_not_found, 'RuntimeError'},
        {no_superclass, 'RuntimeError'},
        {class_already_exists, 'RuntimeError'},
        {dispatch_error, 'RuntimeError'},
        {callback_failed, 'RuntimeError'},
        {actor_dead, 'RuntimeError'},
        {future_expired, 'RuntimeError'},
        {future_not_awaited, 'RuntimeError'},
        {internal_error, 'RuntimeError'},
        {user_error, 'Error'},
        {signal, 'Error'},
        {some_unknown_kind, 'Error'}
    ].

kind_to_class_test_() ->
    [
        {
            "kind_to_class: " ++ atom_to_list(Kind),
            ?_assertEqual(Class, beamtalk_exception_handler:kind_to_class(Kind))
        }
     || {Kind, Class} <- kind_to_class_cases()
    ].

%%% Tests for wrap/1 class hierarchy — pure, no class system needed

wrap_sets_runtime_error_class_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(Error),
    ?assertEqual('RuntimeError', Class).

wrap_sets_type_error_class_test() ->
    Error = beamtalk_error:new(type_error, 'String'),
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(Error),
    ?assertEqual('TypeError', Class).

wrap_sets_instantiation_error_class_test() ->
    Error = beamtalk_error:new(instantiation_error, 'Actor'),
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(Error),
    ?assertEqual('InstantiationError', Class).

wrap_unknown_kind_falls_back_to_error_test() ->
    Error = beamtalk_error:new(some_custom_kind, 'Foo'),
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(Error),
    ?assertEqual('Error', Class).

wrap_raw_erlang_term_becomes_runtime_error_test() ->
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(badarg),
    ?assertEqual('RuntimeError', Class).

wrap_runtime_error_kind_becomes_runtime_error_test() ->
    Error = beamtalk_error:new(runtime_error, 'SomeClass'),
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(Error),
    ?assertEqual('RuntimeError', Class).

%%% Tests requiring class system
%%% is_exception_class/1, matches_class/2 now delegate to class hierarchy

hierarchy_test_() ->
    {setup, fun setup_class_system/0, fun teardown_class_system/1, [
        %% is_exception_class/1 tests (derived from class system)
        {"Exception is an exception class", fun() ->
            ?assertEqual(true, beamtalk_exception_handler:is_exception_class('Exception'))
        end},
        {"Error is an exception class", fun() ->
            ?assertEqual(true, beamtalk_exception_handler:is_exception_class('Error'))
        end},
        {"RuntimeError is an exception class", fun() ->
            ?assertEqual(true, beamtalk_exception_handler:is_exception_class('RuntimeError'))
        end},
        {"TypeError is an exception class", fun() ->
            ?assertEqual(true, beamtalk_exception_handler:is_exception_class('TypeError'))
        end},
        {"InstantiationError is an exception class", fun() ->
            ?assertEqual(true, beamtalk_exception_handler:is_exception_class('InstantiationError'))
        end},
        {"Dictionary is not an exception class", fun() ->
            ?assertEqual(false, beamtalk_exception_handler:is_exception_class('Dictionary'))
        end},
        {"Integer is not an exception class", fun() ->
            ?assertEqual(false, beamtalk_exception_handler:is_exception_class('Integer'))
        end},
        {"Unregistered class is not an exception class", fun() ->
            ?assertEqual(false, beamtalk_exception_handler:is_exception_class('NonExistent'))
        end},

        %% matches_class/2 with nil (catch all)
        {"nil matches any wrapped error", fun() ->
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(true, beamtalk_exception_handler:matches_class(nil, Wrapped))
        end},

        %% matches_class/2 with atom class names
        {"Exception atom matches wrapped error", fun() ->
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Exception', Wrapped))
        end},

        %% matches_class/2 with kind atoms (backward compat removed — kinds are not class names)
        {"kind atom does not match directly (not a class name)", fun() ->
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(
                false, beamtalk_exception_handler:matches_class(does_not_understand, Wrapped)
            )
        end},

        %% Hierarchy-aware matches_class/2
        {"RuntimeError catches does_not_understand", fun() ->
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('RuntimeError', Wrapped))
        end},
        {"RuntimeError rejects type_error", fun() ->
            Error = beamtalk_error:new(type_error, 'String'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(false, beamtalk_exception_handler:matches_class('RuntimeError', Wrapped))
        end},
        {"TypeError catches type_error", fun() ->
            Error = beamtalk_error:new(type_error, 'String'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('TypeError', Wrapped))
        end},
        {"TypeError rejects does_not_understand", fun() ->
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(false, beamtalk_exception_handler:matches_class('TypeError', Wrapped))
        end},
        {"Error catches all subclasses", fun() ->
            DNU = beamtalk_exception_handler:wrap(
                beamtalk_error:new(does_not_understand, 'Integer')
            ),
            TE = beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'String')),
            IE = beamtalk_exception_handler:wrap(beamtalk_error:new(instantiation_error, 'Actor')),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Error', DNU)),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Error', TE)),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Error', IE))
        end},
        {"Exception catches everything", fun() ->
            DNU = beamtalk_exception_handler:wrap(
                beamtalk_error:new(does_not_understand, 'Integer')
            ),
            TE = beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'String')),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Exception', DNU)),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Exception', TE))
        end},

        %% Metaclass ("ClassName class") variant tests
        {"class object RuntimeError catches does_not_understand", fun() ->
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(
                true,
                beamtalk_exception_handler:matches_class(
                    {?BT_CLASS_OBJECT_TAG, 'RuntimeError', self()}, Wrapped
                )
            )
        end},
        {"class object TypeError catches type_error", fun() ->
            Error = beamtalk_error:new(type_error, 'String'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(
                true,
                beamtalk_exception_handler:matches_class(
                    {?BT_CLASS_OBJECT_TAG, 'TypeError', self()}, Wrapped
                )
            )
        end},
        {"class object Exception catches everything", fun() ->
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(
                true,
                beamtalk_exception_handler:matches_class(
                    {?BT_CLASS_OBJECT_TAG, 'Exception', self()}, Wrapped
                )
            )
        end},

        %% User-defined error subclasses
        {"wrap uses exception class from error record", fun() ->
            %% When error.class is an exception class, wrap should use it
            Error = #beamtalk_error{
                kind = signal,
                class = 'RuntimeError',
                selector = undefined,
                message = <<"test">>,
                hint = undefined,
                details = #{}
            },
            #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(Error),
            ?assertEqual('RuntimeError', Class)
        end},
        {"wrap falls back to kind_to_class for non-exception class", fun() ->
            %% When error.class is NOT an exception class, fall back to kind_to_class
            Error = beamtalk_error:new(does_not_understand, 'Integer'),
            #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap(Error),
            ?assertEqual('RuntimeError', Class)
        end},
        {"matches_class_name uses exception class from error record", fun() ->
            %% Error with exception class in error.class should match by that class
            Error = #beamtalk_error{
                kind = signal,
                class = 'RuntimeError',
                selector = undefined,
                message = <<"test">>,
                hint = undefined,
                details = #{}
            },
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('RuntimeError', Wrapped)),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Error', Wrapped)),
            ?assertEqual(true, beamtalk_exception_handler:matches_class('Exception', Wrapped))
        end},
        {"matches_class_name rejects non-matching exception class", fun() ->
            Error = #beamtalk_error{
                kind = signal,
                class = 'RuntimeError',
                selector = undefined,
                message = <<"test">>,
                hint = undefined,
                details = #{}
            },
            Wrapped = beamtalk_exception_handler:wrap(Error),
            ?assertEqual(false, beamtalk_exception_handler:matches_class('TypeError', Wrapped))
        end},
        {"signal_message/2 preserves exception class", fun() ->
            ?assertBtErrorMessage(
                signal,
                'RuntimeError',
                _,
                {beamtalk_string, <<"test msg">>},
                beamtalk_exception_handler:signal_message(<<"test msg">>, 'RuntimeError')
            )
        end}
    ]}.

%% signal_from_class/1 unit test
signal_from_class_test_() ->
    {"signal_from_class preserves class and uses class name as message", fun() ->
        ?assertBtErrorMessage(
            signal,
            'MyCustomError',
            _,
            {beamtalk_string, <<"MyCustomError">>},
            beamtalk_exception_handler:signal_from_class('MyCustomError')
        )
    end}.

%%% ===================================================================
%%% dispatch/3 tests — pure, no class system needed
%%% ===================================================================

make_test_exception() ->
    Error = #beamtalk_error{
        kind = does_not_understand,
        class = 'Integer',
        selector = 'foo',
        message = {beamtalk_string, <<"Integer does not understand 'foo'">>},
        hint = {beamtalk_string, <<"Check spelling">>},
        details = #{extra => data}
    },
    #{'$beamtalk_class' => 'RuntimeError', error => Error}.

dispatch_message_test() ->
    Ex = make_test_exception(),
    ?assertEqual(
        {beamtalk_string, <<"Integer does not understand 'foo'">>},
        beamtalk_exception_handler:dispatch('message', [], Ex)
    ).

dispatch_hint_test() ->
    Ex = make_test_exception(),
    ?assertEqual(
        {beamtalk_string, <<"Check spelling">>},
        beamtalk_exception_handler:dispatch('hint', [], Ex)
    ).

dispatch_hint_nil_when_undefined_test() ->
    Error = beamtalk_error:new(runtime_error, 'SomeClass'),
    Ex = #{'$beamtalk_class' => 'RuntimeError', error => Error},
    ?assertEqual(nil, beamtalk_exception_handler:dispatch('hint', [], Ex)).

dispatch_kind_test() ->
    Ex = make_test_exception(),
    ?assertEqual(
        does_not_understand,
        beamtalk_exception_handler:dispatch('kind', [], Ex)
    ).

dispatch_selector_test() ->
    Ex = make_test_exception(),
    ?assertEqual(
        'foo',
        beamtalk_exception_handler:dispatch('selector', [], Ex)
    ).

dispatch_selector_nil_when_undefined_test() ->
    Error = beamtalk_error:new(runtime_error, 'SomeClass'),
    Ex = #{'$beamtalk_class' => 'RuntimeError', error => Error},
    ?assertEqual(nil, beamtalk_exception_handler:dispatch('selector', [], Ex)).

dispatch_error_class_test() ->
    Ex = make_test_exception(),
    ?assertEqual(
        'Integer',
        beamtalk_exception_handler:dispatch('errorClass', [], Ex)
    ).

%% BT-4227: an undefined class maps to nil, not the `undefined` atom.
dispatch_error_class_nil_when_undefined_test() ->
    Error = (beamtalk_error:new(runtime_error, 'SomeClass'))#beamtalk_error{class = undefined},
    Ex = #{'$beamtalk_class' => 'RuntimeError', error => Error},
    ?assertEqual(nil, beamtalk_exception_handler:dispatch('errorClass', [], Ex)).

%% BT-3954: reason exposes details.reason, nil when absent.
dispatch_reason_nil_when_absent_test() ->
    Ex = make_test_exception(),
    ?assertEqual(nil, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_raw_atom_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped(closed),
    ?assertEqual(closed, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_raw_tuple_test() ->
    Reason = {tls_alert, {bad_certificate, "x"}},
    Ex = beamtalk_exception_handler:ensure_wrapped(Reason),
    ?assertEqual(Reason, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_badkey_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped({badkey, k}),
    ?assertEqual({badkey, k}, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_original_reason_test() ->
    Error = beamtalk_error:with_details(
        beamtalk_error:new(runtime_error, 'Foo', bar),
        #{original_class => error, original_reason => {badmatch, 1}}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    ?assertEqual({badmatch, 1}, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_erlang_error_test() ->
    Error = beamtalk_error:with_details(
        beamtalk_error:new(type_error, 'ErlangModule', abs),
        #{erlang_error => badarg, erlang_stacktrace => []}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    ?assertEqual(badarg, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_prefers_reason_key_test() ->
    Error = beamtalk_error:with_details(
        beamtalk_error:new(key_error, 'ErlangModule', get),
        #{reason => {badkey, k}, erlang_error => {badkey, k}, original_reason => other}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    ?assertEqual({badkey, k}, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_wrapped_exception_is_nil_test() ->
    %% A Beamtalk exception recorded as original_reason is not a raw term.
    Inner = beamtalk_exception_handler:wrap(beamtalk_error:new(signal, 'Error')),
    Error = beamtalk_error:with_details(
        beamtalk_error:new(runtime_error, 'Foo', bar),
        #{original_class => error, original_reason => Inner}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    ?assertEqual(nil, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_value_object_is_kept_test() ->
    %% A non-exception Beamtalk object raised as a raw term is still returned.
    Obj = #{'$beamtalk_class' => 'Point', x => 1, y => 2},
    Error = beamtalk_error:with_details(
        beamtalk_error:new(runtime_error, 'ErlangModule', foo), #{reason => Obj}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    ?assertEqual(Obj, beamtalk_exception_handler:dispatch('reason', [], Ex)).

dispatch_reason_exit_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped(exit, shutdown, []),
    ?assertEqual(shutdown, beamtalk_exception_handler:dispatch('reason', [], Ex)).

%% BT-4174: details exposes the structured details map.
dispatch_details_empty_when_absent_test() ->
    Ex = beamtalk_exception_handler:wrap(beamtalk_error:new(signal, 'Error')),
    ?assertEqual(#{}, beamtalk_exception_handler:dispatch('details', [], Ex)).

dispatch_details_returns_map_test() ->
    Error = beamtalk_error:with_details(
        beamtalk_error:new(parse_error, 'Binary', asString), #{offset => 5}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    ?assertEqual(#{offset => 5}, beamtalk_exception_handler:dispatch('details', [], Ex)).

dispatch_details_wraps_nested_error_test() ->
    Inner = beamtalk_error:new(signal, 'Error'),
    Error = beamtalk_error:with_details(
        beamtalk_error:new(runtime_error, 'Foo', bar), #{cause => Inner}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    #{cause := Wrapped} = beamtalk_exception_handler:dispatch('details', [], Ex),
    ?assertEqual(beamtalk_exception_handler:wrap(Inner), Wrapped).

dispatch_details_undefined_is_nil_raw_binary_kept_test() ->
    Error = beamtalk_error:with_details(
        beamtalk_error:new(io_error, 'File', 'readAll:'),
        #{new_path => undefined, path => <<"a.txt">>}
    ),
    Ex = beamtalk_exception_handler:wrap(Error),
    ?assertEqual(
        #{new_path => nil, path => <<"a.txt">>},
        beamtalk_exception_handler:dispatch('details', [], Ex)
    ).

dispatch_details_no_error_field_test() ->
    ?assertEqual(
        #{}, beamtalk_exception_handler:dispatch('details', [], #{'$beamtalk_class' => 'Error'})
    ).

dispatch_print_string_test() ->
    Ex = make_test_exception(),
    Result = beamtalk_exception_handler:dispatch('printString', [], Ex),
    ?assertMatch({beamtalk_string, _}, Result).

dispatch_stack_trace_with_frames_test() ->
    Ex = (make_test_exception())#{stacktrace => [frame1, frame2]},
    ?assertEqual(
        [frame1, frame2],
        beamtalk_exception_handler:dispatch('stackTrace', [], Ex)
    ).

dispatch_stack_trace_empty_when_missing_test() ->
    Ex = make_test_exception(),
    ?assertEqual(
        [],
        beamtalk_exception_handler:dispatch('stackTrace', [], Ex)
    ).

dispatch_class_test_() ->
    {setup,
        fun() ->
            ok = beamtalk_class_shadow_flags:mark_ready(),
            ok = beamtalk_test_boot:boot_real_stdlib('RuntimeError')
        end,
        fun(_) -> ok end, fun() ->
            Ex = make_test_exception(),
            Expected = beamtalk_primitive:class_of_object_by_name('RuntimeError'),
            ?assert(is_tuple(Expected)),
            ?assertEqual(Expected, beamtalk_exception_handler:dispatch('class', [], Ex))
        end}.

dispatch_signal_raises_test() ->
    Ex = make_test_exception(),
    ?assertBtError(does_not_understand, beamtalk_exception_handler:dispatch('signal', [], Ex)).

dispatch_signal_colon_raises_test() ->
    Ex = make_test_exception(),
    ?assertBtErrorMessage(
        does_not_understand,
        'Integer',
        _,
        {beamtalk_string, <<"custom msg">>},
        beamtalk_exception_handler:dispatch('signal:', [<<"custom msg">>], Ex)
    ),
    %% BT-6198: the exception class tag still names the hierarchy class.
    Raised =
        try
            beamtalk_exception_handler:dispatch('signal:', [<<"custom msg">>], Ex)
        catch
            error:R -> R
        end,
    ?assertEqual('RuntimeError', maps:get(?BT_CLASS_TAG_KEY, Raised)).

dispatch_unknown_selector_raises_test() ->
    Ex = make_test_exception(),
    %% After removing the does_not_understand catch-all,
    %% unknown selectors cause a function_clause error — the compiled
    %% bt@stdlib@exception module handles Object-inherited methods.
    ?assertError(
        function_clause,
        beamtalk_exception_handler:dispatch('nonExistent', [], Ex)
    ).

%%% ===================================================================
%%% has_method/1 tests — pure
%%% ===================================================================

has_method_message_test() -> ?assert(beamtalk_exception_handler:has_method('message')).
has_method_hint_test() -> ?assert(beamtalk_exception_handler:has_method('hint')).
has_method_kind_test() -> ?assert(beamtalk_exception_handler:has_method('kind')).
has_method_selector_test() -> ?assert(beamtalk_exception_handler:has_method('selector')).
has_method_error_class_test() -> ?assert(beamtalk_exception_handler:has_method('errorClass')).
has_method_reason_test() -> ?assert(beamtalk_exception_handler:has_method('reason')).
has_method_details_test() -> ?assert(beamtalk_exception_handler:has_method('details')).
has_method_print_string_test() -> ?assert(beamtalk_exception_handler:has_method('printString')).
has_method_stack_trace_test() -> ?assert(beamtalk_exception_handler:has_method('stackTrace')).
has_method_class_test() -> ?assert(beamtalk_exception_handler:has_method('class')).
has_method_signal_test() -> ?assert(beamtalk_exception_handler:has_method('signal')).
has_method_signal_colon_test() -> ?assert(beamtalk_exception_handler:has_method('signal:')).
has_method_unknown_test() -> ?assertNot(beamtalk_exception_handler:has_method('nonExistent')).

%%% ===================================================================
%%% ensure_wrapped/2 tests (stacktrace capture)
%%% ===================================================================

ensure_wrapped_2_wraps_with_stacktrace_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    Stacktrace = [{some_mod, some_fun, 2, [{file, "test.erl"}, {line, 10}]}],
    Result = beamtalk_exception_handler:ensure_wrapped(Error, Stacktrace),
    ?assertMatch(#{'$beamtalk_class' := _, error := _, raw_stacktrace := _}, Result),
    Frames = beamtalk_exception_handler:frames(Result),
    ?assertEqual(1, length(Frames)),
    [Frame] = Frames,
    ?assertMatch(#{'$beamtalk_class' := 'StackFrame'}, Frame).

ensure_wrapped_2_already_wrapped_adds_stacktrace_test() ->
    Error = beamtalk_error:new(type_error, 'String'),
    Wrapped = beamtalk_exception_handler:wrap(Error),
    Stacktrace = [{mod, fun1, 1, []}],
    Result = beamtalk_exception_handler:ensure_wrapped(Wrapped, Stacktrace),
    ?assertMatch(#{raw_stacktrace := _}, Result),
    ?assertEqual(1, length(beamtalk_exception_handler:frames(Result))).

ensure_wrapped_2_empty_stacktrace_test() ->
    Error = beamtalk_error:new(runtime_error, 'Object'),
    Result = beamtalk_exception_handler:ensure_wrapped(Error, []),
    ?assertMatch(#{raw_stacktrace := []}, Result),
    ?assertEqual([], beamtalk_exception_handler:frames(Result)).

%%% ===================================================================
%%% Lazy stack frames (BT-4115)
%%% ===================================================================

%% A catch stores the raw stacktrace; StackFrame objects are built on read.
ensure_wrapped_stores_raw_stacktrace_not_frames_test() ->
    Stacktrace = [{some_mod, some_fun, 2, [{file, "test.erl"}, {line, 10}]}],
    Result = beamtalk_exception_handler:ensure_wrapped(error, badarg, Stacktrace),
    ?assertEqual(Stacktrace, maps:get(raw_stacktrace, Result)),
    ?assertNot(is_map_key(stacktrace, Result)).

%% A frame carrying its argument list keeps only the arity, so no argument
%% terms are retained or shipped with the exception.
capture_drops_frame_arguments_test() ->
    Big = fun() -> ok end,
    Stacktrace = [
        {m, f, [Big, self(), <<"payload">>], [{line, 3}]},
        {m, g, 1, []}
    ],
    Result = beamtalk_exception_handler:ensure_wrapped(error, function_clause, Stacktrace),
    ?assertEqual(
        [{m, f, 3, [{line, 3}]}, {m, g, 1, []}],
        maps:get(raw_stacktrace, Result)
    ).

%% frames/1 answers exactly what eager wrapping used to store.
frames_match_eager_wrap_test() ->
    Stacktrace = [
        {lists, map, [a, b], [{file, "lists.erl"}, {line, 12}]},
        {erlang, apply, 2, []}
    ],
    Result = beamtalk_exception_handler:ensure_wrapped(error, badarg, Stacktrace),
    ?assertEqual(
        beamtalk_stack_frame:wrap(Stacktrace),
        beamtalk_exception_handler:frames(Result)
    ),
    %% `stackTrace` lists the frames shown by default; the rest stay in frames/1.
    ?assertEqual(
        beamtalk_stack_frame:visible_frames(beamtalk_stack_frame:wrap(Stacktrace)),
        beamtalk_exception_handler:dispatch('stackTrace', [], Result)
    ),
    ?assertMatch(
        [#{module := lists}], beamtalk_exception_handler:dispatch('stackTrace', [], Result)
    ).

%% An exception built by an older node/code version carries StackFrame objects
%% under `stacktrace`; they are still answered.
frames_falls_back_to_legacy_stacktrace_key_test() ->
    Ex = (make_test_exception())#{stacktrace => [frame1]},
    ?assertEqual([frame1], beamtalk_exception_handler:frames(Ex)).

%% Re-wrapping a legacy exception replaces its `stacktrace` key with the raw
%% capture, so the map has a single stacktrace source.
ensure_wrapped_drops_legacy_stacktrace_key_test() ->
    Legacy = (make_test_exception())#{stacktrace => [frame1]},
    ST = [{m, f, 0, []}],
    Two = beamtalk_exception_handler:ensure_wrapped(Legacy, ST),
    Three = beamtalk_exception_handler:ensure_wrapped(error, Legacy, ST),
    ?assertNot(is_map_key(stacktrace, Two)),
    ?assertNot(is_map_key(stacktrace, Three)),
    ?assertEqual(ST, maps:get(raw_stacktrace, Two)),
    ?assertEqual(ST, maps:get(raw_stacktrace, Three)).

%% Only the signal primitives mark a raise as a deliberate signal (BT-4115):
%% a runtime error raised through beamtalk_error:raise/1 has the same wrapped
%% shape but no marker.
is_signal_only_for_signal_primitives_test() ->
    Signalled =
        try
            beamtalk_exception_handler:class_signal_message(<<"boom">>, 'Error')
        catch
            error:S -> S
        end,
    Runtime =
        try
            beamtalk_error:raise(beamtalk_error:new(does_not_understand, 'UndefinedObject'))
        catch
            error:R -> R
        end,
    ?assert(beamtalk_exception_handler:is_signal(Signalled)),
    ?assertNot(beamtalk_exception_handler:is_signal(Runtime)),
    ?assertNot(beamtalk_exception_handler:is_signal(badarith)).

frames_empty_when_nothing_captured_test() ->
    ?assertEqual([], beamtalk_exception_handler:frames(make_test_exception())).

%% ensure_wrapped/4 keeps an inner raw capture rather than backfilling.
ensure_wrapped_4_keeps_inner_raw_stacktrace_test() ->
    Inner = beamtalk_exception_handler:ensure_wrapped(error, badarg, [{inner, f, 0, []}]),
    Result = beamtalk_exception_handler:ensure_wrapped(
        error, Inner, [{outer, g, 0, []}], #{selector => 'do:'}
    ),
    ?assertEqual([{inner, f, 0, []}], maps:get(raw_stacktrace, Result)).

%%% ===================================================================
%%% ensure_wrapped/3 tests (Erlang exception type)
%%% ===================================================================

ensure_wrapped_3_exit_wraps_as_exit_error_test() ->
    Result = beamtalk_exception_handler:ensure_wrapped(exit, 1, []),
    ?assertMatch(#{'$beamtalk_class' := 'ExitError', error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(erlang_exit, Inner#beamtalk_error.kind).

ensure_wrapped_3_throw_wraps_as_throw_error_test() ->
    Result = beamtalk_exception_handler:ensure_wrapped(throw, 1, []),
    ?assertMatch(#{'$beamtalk_class' := 'ThrowError', error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(erlang_throw, Inner#beamtalk_error.kind).

ensure_wrapped_3_error_wraps_as_runtime_error_test() ->
    Result = beamtalk_exception_handler:ensure_wrapped(error, 1, []),
    ?assertMatch(#{'$beamtalk_class' := 'RuntimeError', error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(runtime_error, Inner#beamtalk_error.kind).

ensure_wrapped_3_already_wrapped_passes_through_test() ->
    Error = beamtalk_error:new(type_error, 'Integer'),
    Wrapped = beamtalk_exception_handler:wrap(Error),
    Result = beamtalk_exception_handler:ensure_wrapped(error, Wrapped, []),
    ?assertMatch(#{'$beamtalk_class' := _, raw_stacktrace := []}, Result).

ensure_wrapped_3_beamtalk_error_wraps_correctly_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Counter'),
    Result = beamtalk_exception_handler:ensure_wrapped(error, Error, []),
    ?assertMatch(#{'$beamtalk_class' := 'RuntimeError', error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(does_not_understand, Inner#beamtalk_error.kind).

ensure_wrapped_3_exit_preserves_message_test() ->
    Result = beamtalk_exception_handler:ensure_wrapped(exit, "shutdown", []),
    #{error := Inner} = Result,
    ?assertMatch({beamtalk_string, _}, Inner#beamtalk_error.message).

ensure_wrapped_3_undef_shows_mfa_test() ->
    ST = [{some_mod, some_fun, 2, [{file, "test.erl"}, {line, 10}]}],
    Result = beamtalk_exception_handler:ensure_wrapped(error, undef, ST),
    ?assertMatch(#{'$beamtalk_class' := 'RuntimeError', error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(runtime_error, Inner#beamtalk_error.kind),
    ?assertEqual(
        {beamtalk_string, <<"Undefined function: some_mod:some_fun/2">>},
        Inner#beamtalk_error.message
    ).

ensure_wrapped_3_undef_empty_stacktrace_test() ->
    Result = beamtalk_exception_handler:ensure_wrapped(error, undef, []),
    #{error := Inner} = Result,
    ?assertEqual({beamtalk_string, <<"Undefined function">>}, Inner#beamtalk_error.message).

%%% ===================================================================
%%% class_to_kind/1 tests — pure, no class system needed
%%% ===================================================================

class_to_kind_instantiation_error_test() ->
    ?assertEqual(
        instantiation_error, beamtalk_exception_handler:class_to_kind('InstantiationError')
    ).

class_to_kind_type_error_test() ->
    ?assertEqual(type_error, beamtalk_exception_handler:class_to_kind('TypeError')).

class_to_kind_unknown_falls_back_to_signal_test() ->
    ?assertEqual(signal, beamtalk_exception_handler:class_to_kind('SomeUserClass')).

class_to_kind_error_falls_back_to_signal_test() ->
    ?assertEqual(signal, beamtalk_exception_handler:class_to_kind('Error')).

class_to_kind_runtime_error_falls_back_to_signal_test() ->
    ?assertEqual(signal, beamtalk_exception_handler:class_to_kind('RuntimeError')).

%%% ===================================================================
%%% dispatch signal: on a caught exception keeps its kind (BT-6198)
%%% ===================================================================

resignal_keeps_kind_that_class_to_kind_cannot_derive_test() ->
    Error = beamtalk_error:new(user_error, 'Error'),
    Wrapped = beamtalk_exception_handler:ensure_wrapped(error, Error, []),
    ?assertEqual(signal, beamtalk_exception_handler:class_to_kind('Error')),
    Caught =
        try
            beamtalk_exception_handler:dispatch('signal:', [<<"again">>], Wrapped)
        catch
            error:Raised -> Raised
        end,
    #{error := Resignalled} = Caught,
    ?assertEqual(user_error, Resignalled#beamtalk_error.kind),
    ?assertEqual('Error', Resignalled#beamtalk_error.class),
    ?assertEqual({beamtalk_string, <<"again">>}, Resignalled#beamtalk_error.message).

%%% ===================================================================
%%% ensure_wrapped/3 — future_rejected unwrapping
%%% ===================================================================

ensure_wrapped_3_throw_future_rejected_beamtalk_error_test() ->
    %% future_rejected with a raw beamtalk_error should be unwrapped and wrapped
    Inner = beamtalk_error:new(type_error, 'Future'),
    Reason = {future_rejected, Inner},
    Result = beamtalk_exception_handler:ensure_wrapped(throw, Reason, []),
    ?assertMatch(#{'$beamtalk_class' := 'TypeError', error := _}, Result),
    #{error := WrappedInner} = Result,
    ?assertEqual(type_error, WrappedInner#beamtalk_error.kind).

ensure_wrapped_3_throw_future_rejected_already_wrapped_test() ->
    %% future_rejected with an already-wrapped map should pass through
    Inner = beamtalk_error:new(does_not_understand, 'Integer'),
    AlreadyWrapped = beamtalk_exception_handler:wrap(Inner),
    Reason = {future_rejected, AlreadyWrapped},
    Result = beamtalk_exception_handler:ensure_wrapped(throw, Reason, []),
    ?assertMatch(#{'$beamtalk_class' := 'RuntimeError', error := _}, Result),
    #{error := UnwrappedInner} = Result,
    ?assertEqual(does_not_understand, UnwrappedInner#beamtalk_error.kind),
    ?assertEqual('Integer', UnwrappedInner#beamtalk_error.class).

ensure_wrapped_3_throw_future_rejected_error_tuple_test() ->
    %% future_rejected with {error, WrappedMap} should also be unwrapped
    Inner = beamtalk_error:new(runtime_error, 'Actor'),
    AlreadyWrapped = beamtalk_exception_handler:wrap(Inner),
    Reason = {future_rejected, {error, AlreadyWrapped}},
    Result = beamtalk_exception_handler:ensure_wrapped(throw, Reason, []),
    ?assertMatch(#{'$beamtalk_class' := 'RuntimeError', error := _}, Result),
    #{error := UnwrappedInner} = Result,
    ?assertEqual(runtime_error, UnwrappedInner#beamtalk_error.kind),
    ?assertEqual('Actor', UnwrappedInner#beamtalk_error.class).

ensure_wrapped_3_throw_non_future_wraps_as_throw_error_test() ->
    %% Non-future_rejected throw becomes ThrowError
    Result = beamtalk_exception_handler:ensure_wrapped(throw, some_reason, []),
    ?assertMatch(#{'$beamtalk_class' := 'ThrowError', error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(erlang_throw, Inner#beamtalk_error.kind).

%%% ===================================================================
%%% wrap_raw/1 — badarity wrapping
%%% ===================================================================

wrap_raw_badarity_test() ->
    Fun = fun(X) -> X end,
    Raw = {badarity, {Fun, [1, 2, 3]}},
    Result = beamtalk_exception_handler:wrap(Raw),
    ?assertMatch(#{'$beamtalk_class' := 'RuntimeError', error := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(arity_mismatch, Inner#beamtalk_error.kind),
    ?assertEqual('Block', Inner#beamtalk_error.class),
    ?assertMatch({beamtalk_string, _}, Inner#beamtalk_error.message),
    ?assertMatch({beamtalk_string, _}, Inner#beamtalk_error.hint),
    #{expected_args := 1, actual_args := 3} = Inner#beamtalk_error.details.

%%% ===================================================================
%%% wrap_raw/2 — raw-error classification into buckets A/B/C
%%% ===================================================================

%% Helper: classify a raw reason (no context) and return the inner error.
classify(Reason) ->
    #{error := Inner} = beamtalk_exception_handler:wrap_raw(Reason),
    Inner.

%% Helper: classify a raw reason with a dispatch breadcrumb.
classify(Reason, Context) ->
    #{error := Inner} = beamtalk_exception_handler:wrap_raw(Reason, Context),
    Inner.

%%% --- Bucket A: user-input errors ---

wrap_raw_badarith_is_type_error_test() ->
    Inner = classify(badarith),
    ?assertEqual(type_error, Inner#beamtalk_error.kind),
    ?assertMatch({beamtalk_string, _}, Inner#beamtalk_error.hint).

wrap_raw_badarith_class_is_type_error_test() ->
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap_raw(badarith),
    ?assertEqual('TypeError', Class).

wrap_raw_badkey_is_key_error_test() ->
    Inner = classify({badkey, <<"missing">>}),
    ?assertEqual(key_error, Inner#beamtalk_error.kind),
    ?assertEqual(
        #{key => <<"missing">>, reason => {badkey, <<"missing">>}},
        Inner#beamtalk_error.details
    ).

wrap_raw_badmap_is_type_error_test() ->
    Inner = classify({badmap, 42}),
    ?assertEqual(type_error, Inner#beamtalk_error.kind).

%% BT-5213: the term codegen raises for a String or Symbol ordered against
%% another kind is a located type_error naming both classes.
wrap_raw_ordering_type_error_test() ->
    Reason = {?BT_ORDERING_TYPE_ERROR_TAG, {beamtalk_string, <<"a">>}, '<', 5},
    Inner = classify(Reason),
    ?assertEqual(type_error, Inner#beamtalk_error.kind),
    ?assertEqual('String', Inner#beamtalk_error.class),
    ?assertEqual('<', Inner#beamtalk_error.selector),
    ?assertEqual(
        {beamtalk_string, <<"String>><: cannot order a String against Integer"/utf8>>},
        Inner#beamtalk_error.message
    ),
    ?assertEqual(
        {beamtalk_string, <<
            "'<' cannot order a String against Integer — the argument must be a String"/utf8
        >>},
        Inner#beamtalk_error.hint
    ),
    ?assertEqual(#{got => 'Integer', reason => Reason}, Inner#beamtalk_error.details),
    #{'$beamtalk_class' := Class} = beamtalk_exception_handler:wrap_raw(Reason),
    ?assertEqual('TypeError', Class).

wrap_raw_ordering_type_error_symbol_test() ->
    Inner = classify({?BT_ORDERING_TYPE_ERROR_TAG, abc, '>=', nil}),
    ?assertEqual(type_error, Inner#beamtalk_error.kind),
    ?assertEqual('Symbol', Inner#beamtalk_error.class),
    ?assertEqual(
        {beamtalk_string, <<
            "'>=' cannot order a Symbol against UndefinedObject — the argument must be a Symbol"/utf8
        >>},
        Inner#beamtalk_error.hint
    ).

%% A future on the right is named, not awaited: the error path never blocks.
wrap_raw_ordering_type_error_future_not_awaited_test() ->
    Future = {beamtalk_future, self()},
    Inner = classify({?BT_ORDERING_TYPE_ERROR_TAG, abc, '<', Future}),
    ?assertEqual(type_error, Inner#beamtalk_error.kind),
    ?assertMatch(#{got := 'Future'}, Inner#beamtalk_error.details).

wrap_raw_badarg_no_context_is_argument_error_test() ->
    Inner = classify(badarg),
    ?assertEqual(argument_error, Inner#beamtalk_error.kind),
    %% Without a breadcrumb the message is unlocated.
    ?assertEqual({beamtalk_string, <<"invalid argument">>}, Inner#beamtalk_error.message).

%%% --- Bucket B: internal bugs (loud, not dressed up as user errors) ---

wrap_raw_function_clause_is_internal_error_test() ->
    Inner = classify(function_clause),
    ?assertEqual(internal_error, Inner#beamtalk_error.kind),
    %% Internal bugs must read as "please report", never as a user mistake.
    ?assertEqual('RuntimeError', kind_to_class_of(Inner)),
    ?assertNotEqual(type_error, Inner#beamtalk_error.kind).

wrap_raw_case_clause_is_internal_error_test() ->
    Inner = classify({case_clause, some_value}),
    ?assertEqual(internal_error, Inner#beamtalk_error.kind).

wrap_raw_badmatch_is_internal_error_test() ->
    Inner = classify({badmatch, []}),
    ?assertEqual(internal_error, Inner#beamtalk_error.kind).

wrap_raw_if_clause_is_internal_error_test() ->
    Inner = classify(if_clause),
    ?assertEqual(internal_error, Inner#beamtalk_error.kind).

%%% --- Bucket C: resource/environment ---

wrap_raw_system_limit_is_resource_error_test() ->
    Inner = classify(system_limit),
    ?assertEqual(resource_error, Inner#beamtalk_error.kind).

wrap_raw_noproc_is_process_not_found_test() ->
    Inner = classify(noproc),
    ?assertEqual(process_not_found, Inner#beamtalk_error.kind).

wrap_raw_timeout_is_timeout_error_test() ->
    Inner = classify(timeout),
    ?assertEqual(timeout_error, Inner#beamtalk_error.kind).

wrap_raw_timeout_tuple_is_timeout_error_test() ->
    Inner = classify({timeout, gen_server_call}),
    ?assertEqual(timeout_error, Inner#beamtalk_error.kind).

%%% --- Fallback ---

wrap_raw_unknown_stays_runtime_error_test() ->
    Inner = classify({some_unknown_reason, 1, 2}),
    ?assertEqual(runtime_error, Inner#beamtalk_error.kind).

%%% --- classify_kind/1 — canonical raw-reason -> kind map ---

classify_kind_buckets_test() ->
    C = fun beamtalk_exception_handler:classify_kind/1,
    %% Bucket A — user-input
    ?assertEqual(type_error, C(badarith)),
    ?assertEqual(type_error, C({badmap, #{}})),
    ?assertEqual(type_error, C({?BT_ORDERING_TYPE_ERROR_TAG, <<>>, '<', 1})),
    ?assertEqual(key_error, C({badkey, missing})),
    ?assertEqual(argument_error, C(badarg)),
    %% Bucket B — internal bugs
    ?assertEqual(internal_error, C(function_clause)),
    ?assertEqual(internal_error, C(if_clause)),
    ?assertEqual(internal_error, C({case_clause, x})),
    ?assertEqual(internal_error, C({badmatch, x})),
    ?assertEqual(internal_error, C({try_clause, x})),
    %% Bucket C — resource/environment
    ?assertEqual(resource_error, C(system_limit)),
    ?assertEqual(process_not_found, C(noproc)),
    ?assertEqual(process_not_found, C({noproc, {gen_server, call, []}})),
    ?assertEqual(timeout_error, C(timeout)),
    ?assertEqual(timeout_error, C({timeout, ref})),
    %% Fallback — undef and unknown terms stay generic
    ?assertEqual(runtime_error, C(undef)),
    ?assertEqual(runtime_error, C({weird, term})).

%% The kind wrap_raw/2 produces must equal classify_kind/1 for every reason —
%% they share one taxonomy, so the runtime-only method path (which borrows
%% classify_kind directly) cannot drift from the dispatch-boundary path.
classify_kind_agrees_with_wrap_raw_test() ->
    Reasons = [
        badarith,
        {badmap, #{}},
        {?BT_ORDERING_TYPE_ERROR_TAG, abc, '<', 1},
        {badkey, missing},
        badarg,
        function_clause,
        if_clause,
        {case_clause, x},
        {badmatch, x},
        {try_clause, x},
        system_limit,
        noproc,
        {noproc, mfa},
        timeout,
        {timeout, ref},
        undef,
        {weird, term}
    ],
    lists:foreach(
        fun(Reason) ->
            #{error := Inner} = beamtalk_exception_handler:wrap_raw(Reason),
            ?assertEqual(
                beamtalk_exception_handler:classify_kind(Reason),
                Inner#beamtalk_error.kind
            )
        end,
        Reasons
    ).

%%% --- breadcrumb produces located messages ---

wrap_raw_badarith_with_breadcrumb_is_located_test() ->
    Inner = classify(badarith, #{selector => sum, class => 'Tuple'}),
    ?assertEqual(type_error, Inner#beamtalk_error.kind),
    ?assertEqual(sum, Inner#beamtalk_error.selector),
    ?assertEqual('Tuple', Inner#beamtalk_error.class),
    %% Message names the originating Class>>selector.
    ?assertEqual(
        match,
        re:run(element(2, Inner#beamtalk_error.message), "Tuple>>sum", [{capture, none}])
    ).

wrap_raw_badarg_with_selector_only_is_located_test() ->
    Inner = classify(badarg, #{selector => 'at:'}),
    ?assertEqual('at:', Inner#beamtalk_error.selector),
    ?assertEqual(
        match,
        re:run(element(2, Inner#beamtalk_error.message), "'at:'", [{capture, none}])
    ).

%%% --- ensure_wrapped/4: context-aware idempotent wrapper ---

ensure_wrapped_4_classifies_with_context_test() ->
    Result = beamtalk_exception_handler:ensure_wrapped(
        error, badarith, [], #{selector => sum, class => 'Tuple'}
    ),
    ?assertMatch(#{'$beamtalk_class' := 'TypeError', error := _, raw_stacktrace := _}, Result),
    #{error := Inner} = Result,
    ?assertEqual(type_error, Inner#beamtalk_error.kind),
    ?assertEqual(sum, Inner#beamtalk_error.selector).

ensure_wrapped_4_already_wrapped_preserves_innermost_test() ->
    %% Inner frame already classified the error with its selector; an outer frame
    %% with a different breadcrumb must NOT overwrite the classification (innermost
    %% wins). A stacktrace may be backfilled when the inner map lacked one, so we
    %% compare the classified error rather than full-map equality.
    InnerWrapped = beamtalk_exception_handler:wrap_raw(badarith, #{
        selector => sum, class => 'Tuple'
    }),
    Result = beamtalk_exception_handler:ensure_wrapped(
        error, InnerWrapped, [], #{selector => 'do:', class => 'OuterThing'}
    ),
    ?assertEqual(maps:get(error, InnerWrapped), maps:get(error, Result)),
    ?assertEqual('TypeError', maps:get('$beamtalk_class', Result)).

ensure_wrapped_4_already_wrapped_with_stacktrace_kept_test() ->
    %% When the inner map already carries a stacktrace, it is preserved verbatim.
    InnerWrapped = (beamtalk_exception_handler:wrap_raw(badarith, #{selector => sum}))#{
        stacktrace => [frame_a, frame_b]
    },
    Result = beamtalk_exception_handler:ensure_wrapped(error, InnerWrapped, [], #{
        selector => 'do:'
    }),
    ?assertEqual([frame_a, frame_b], maps:get(stacktrace, Result)).

ensure_wrapped_4_empty_context_delegates_test() ->
    %% No breadcrumb → identical to ensure_wrapped/3.
    R3 = beamtalk_exception_handler:ensure_wrapped(error, badarith, []),
    R4 = beamtalk_exception_handler:ensure_wrapped(error, badarith, [], #{}),
    ?assertEqual(R3, R4).

%% Helper: the exception class an inner error maps to.
kind_to_class_of(#beamtalk_error{kind = Kind}) ->
    beamtalk_exception_handler:kind_to_class(Kind).

%%% kind_to_class/1 — new classified kinds

kind_to_class_key_error_test() ->
    ?assertEqual('RuntimeError', beamtalk_exception_handler:kind_to_class(key_error)).

kind_to_class_argument_error_test() ->
    ?assertEqual('RuntimeError', beamtalk_exception_handler:kind_to_class(argument_error)).

kind_to_class_resource_error_test() ->
    ?assertEqual('RuntimeError', beamtalk_exception_handler:kind_to_class(resource_error)).

kind_to_class_process_not_found_test() ->
    ?assertEqual('RuntimeError', beamtalk_exception_handler:kind_to_class(process_not_found)).

kind_to_class_timeout_error_test() ->
    ?assertEqual('RuntimeError', beamtalk_exception_handler:kind_to_class(timeout_error)).

%%% ===================================================================
%%% signal_message/1 tests
%%% ===================================================================

signal_message_binary_test() ->
    ?assertBtErrorMessage(
        signal,
        _,
        _,
        {beamtalk_string, <<"error msg">>},
        beamtalk_exception_handler:signal_message(<<"error msg">>)
    ).

signal_message_atom_test() ->
    ?assertBtErrorMessage(
        _,
        _,
        _,
        {beamtalk_string, <<"some_atom">>},
        beamtalk_exception_handler:signal_message(some_atom)
    ).

signal_message_other_test() ->
    ?assertBtErrorMessage(
        _, _, _, {beamtalk_string, _}, beamtalk_exception_handler:signal_message(12345)
    ).

%%% ===================================================================
%%% signal/1 tests
%%% ===================================================================

signal_atom_kind_test() ->
    ?assertBtError(runtime_error, 'Exception', beamtalk_exception_handler:signal(runtime_error)).

%%% ===================================================================
%%% class_signal_message/2 and class_signal/1 tests
%%% ===================================================================

class_signal_message_with_beamtalk_object_test() ->
    ClassSelf = {?BT_CLASS_OBJECT_TAG, 'MyCustomError', self()},
    ?assertBtErrorMessage(
        signal,
        'MyCustomError',
        _,
        {beamtalk_string, <<"test msg">>},
        beamtalk_exception_handler:class_signal_message(<<"test msg">>, ClassSelf)
    ).

class_signal_message_without_class_suffix_test() ->
    %% Class tag without " class" suffix should also work
    ClassSelf = #beamtalk_object{
        class = 'Exception',
        class_mod = 'bt@stdlib@exception',
        pid = self()
    },
    ?assertBtErrorMessage(
        _,
        'Exception',
        _,
        {beamtalk_string, <<"oops">>},
        beamtalk_exception_handler:class_signal_message(<<"oops">>, ClassSelf)
    ).

class_signal_message_fallback_test() ->
    %% Neither a beamtalk_object nor a class-name atom: falls back to 'Exception'
    ?assertBtErrorMessage(
        _,
        'Exception',
        _,
        {beamtalk_string, <<"fallback">>},
        beamtalk_exception_handler:class_signal_message(<<"fallback">>, {not_an_object})
    ).

class_signal_with_beamtalk_object_test() ->
    ClassSelf = {?BT_CLASS_OBJECT_TAG, 'RuntimeError', self()},
    ?assertBtErrorMessage(
        signal,
        'RuntimeError',
        _,
        {beamtalk_string, <<"RuntimeError">>},
        beamtalk_exception_handler:class_signal(ClassSelf)
    ).

class_signal_fallback_test() ->
    ?assertBtErrorMessage(
        _,
        'Exception',
        _,
        {beamtalk_string, <<"Exception">>},
        beamtalk_exception_handler:class_signal({not_an_object})
    ).

%% BT-4115: a class-literal send (`Error signal: m`) raises in the caller and
%% passes the class-name atom; the error matches the class-object path.
class_signal_message_class_name_atom_matches_object_test() ->
    ClassSelf = {?BT_CLASS_OBJECT_TAG, 'RuntimeError', self()},
    ?assertEqual(
        caught_error(fun() ->
            beamtalk_exception_handler:class_signal_message(<<"m">>, ClassSelf)
        end),
        caught_error(fun() ->
            beamtalk_exception_handler:class_signal_message(<<"m">>, 'RuntimeError')
        end)
    ),
    ?assertEqual(
        caught_error(fun() -> beamtalk_exception_handler:class_signal(ClassSelf) end),
        caught_error(fun() -> beamtalk_exception_handler:class_signal('RuntimeError') end)
    ),
    ?assertEqual(
        caught_error(fun() ->
            beamtalk_exception_handler:class_signal_message_reason(<<"m">>, why, ClassSelf)
        end),
        caught_error(fun() ->
            beamtalk_exception_handler:class_signal_message_reason(<<"m">>, why, 'RuntimeError')
        end)
    ).

%% `nil` is the class-self of a direct-called class method, not a class name.
class_signal_nil_falls_back_to_exception_test() ->
    #{error := Inner} = caught_error(fun() -> beamtalk_exception_handler:class_signal(nil) end),
    ?assertEqual('Exception', Inner#beamtalk_error.class).

caught_error(Fun) ->
    try
        Fun(),
        no_raise
    catch
        error:Wrapped -> Wrapped
    end.

%%% ===================================================================
%%% class_signal_kind/4 tests
%%% ===================================================================

class_signal_kind_sets_kind_class_selector_hint_test() ->
    try
        beamtalk_exception_handler:class_signal_kind(
            index_out_of_bounds,
            'ListZipper',
            'left',
            <<"already at the start of the sequence">>
        ),
        ?assert(false)
    catch
        error:#{'$beamtalk_class' := 'RuntimeError', error := Inner} ->
            ?assertEqual(index_out_of_bounds, Inner#beamtalk_error.kind),
            ?assertEqual('ListZipper', Inner#beamtalk_error.class),
            ?assertEqual('left', Inner#beamtalk_error.selector),
            ?assertEqual(
                {beamtalk_string, <<"already at the start of the sequence">>},
                Inner#beamtalk_error.hint
            )
    end.

class_signal_kind_supports_any_named_kind_test() ->
    try
        beamtalk_exception_handler:class_signal_kind(
            empty_collection, 'Deque', 'peek', <<"custom hint">>
        ),
        ?assert(false)
    catch
        error:#{'$beamtalk_class' := 'RuntimeError', error := Inner} ->
            ?assertEqual(empty_collection, Inner#beamtalk_error.kind),
            ?assertEqual('Deque', Inner#beamtalk_error.class),
            ?assertEqual('peek', Inner#beamtalk_error.selector),
            ?assertEqual({beamtalk_string, <<"custom hint">>}, Inner#beamtalk_error.hint)
    end.

%%% Exception>>pass (BT-4057)

%% Run Fun in a spawned process and return how it ended: {Class, Reason, Stack}.
run_caught(Fun) ->
    Self = self(),
    Ref = make_ref(),
    spawn(fun() ->
        Result =
            try
                Fun(),
                returned
            catch
                Class:Reason:Stack -> {Class, Reason, Stack}
            end,
        Self ! {Ref, Result}
    end),
    receive
        {Ref, R} -> R
    after 2000 -> timeout
    end.

pass_re_raises_exit_with_original_reason_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped(exit, normal, []),
    ?assertMatch(#{erlang_class := exit}, Ex),
    ?assertMatch(
        {exit, normal, []},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

pass_re_raises_throw_with_original_reason_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped(throw, oops, []),
    ?assertMatch(
        {throw, oops, []},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

pass_re_raises_error_as_same_map_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped(error, badarg, []),
    ?assertMatch(
        {error, Ex, []},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

pass_rebuilds_stacktrace_from_frames_test() ->
    Frame = #{
        '$beamtalk_class' => 'StackFrame',
        module => lists,
        function => map,
        arity => 2,
        file => <<"lists.erl">>,
        line => 12,
        class_name => nil
    },
    Bad = #{'$beamtalk_class' => 'StackFrame', module => undefined, function => undefined},
    Ex0 = beamtalk_exception_handler:ensure_wrapped(exit, normal, []),
    %% A legacy (pre-BT-4115) exception: StackFrame objects, no raw capture.
    Ex = (maps:remove(raw_stacktrace, Ex0))#{stacktrace => [Frame, Bad]},
    {exit, normal, Stack} =
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end),
    ?assertEqual([{lists, map, 2, [{file, "lists.erl"}, {line, 12}]}], Stack).

%% BT-4115: `pass` re-raises the raw stacktrace captured at catch time.
pass_re_raises_raw_stacktrace_test() ->
    Stacktrace = [{lists, map, 2, [{file, "lists.erl"}, {line, 12}, {error_info, #{}}]}],
    Ex = beamtalk_exception_handler:ensure_wrapped(throw, oops, Stacktrace),
    ?assertMatch(
        {throw, oops, Stacktrace},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

pass_without_erlang_class_behaves_like_signal_test() ->
    Ex = beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'String')),
    ?assertMatch(
        {error, #{'$beamtalk_class' := _}, _},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

%% Audit of the rule "pass re-raises exactly what was caught" (BT-4057): where the
%% wrapped exception substitutes for the caught term, pass re-raises it as an error.
pass_exit_of_beamtalk_error_raises_error_test() ->
    Err = beamtalk_error:new(type_error, 'String'),
    Ex = beamtalk_exception_handler:ensure_wrapped(exit, Err, []),
    ?assertMatch(
        {error, #{'$beamtalk_class' := _, error := Err}, []},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

pass_throw_of_wrapped_map_raises_error_test() ->
    Inner = beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'String')),
    Ex = beamtalk_exception_handler:ensure_wrapped(throw, Inner, []),
    {error, Raised, []} =
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end),
    ?assertMatch(#{'$beamtalk_class' := _, error := _}, Raised).

pass_rejected_future_throw_raises_error_test() ->
    Err = beamtalk_error:new(type_error, 'String'),
    Ex = beamtalk_exception_handler:ensure_wrapped(throw, {future_rejected, Err}, []),
    ?assertMatch(#{erlang_class := error}, Ex),
    ?assertMatch(
        {error, #{error := Err}, []},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

pass_rejected_future_wrapped_throw_raises_error_test() ->
    Inner = beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'String')),
    Ex1 = beamtalk_exception_handler:ensure_wrapped(throw, {future_rejected, Inner}, []),
    Ex2 = beamtalk_exception_handler:ensure_wrapped(
        throw, {future_rejected, {error, Inner}}, []
    ),
    [
        ?assertMatch(
            {error, #{'$beamtalk_class' := _}, []},
            run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
        )
     || Ex <- [Ex1, Ex2]
    ].

pass_exit_nil_reason_keeps_exit_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped(exit, nil, []),
    ?assertMatch(
        {exit, nil, []},
        run_caught(fun() -> beamtalk_exception_handler:dispatch('pass', [], Ex) end)
    ).

pass_context_clause_records_error_class_test() ->
    Ex = beamtalk_exception_handler:ensure_wrapped(exit, normal, [], #{selector => foo}),
    ?assertMatch(#{erlang_class := exit}, Ex),
    Wrapped = beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'String')),
    Ex2 = beamtalk_exception_handler:ensure_wrapped(exit, Wrapped, [], #{selector => foo}),
    ?assertMatch(#{erlang_class := error}, Ex2).

has_method_pass_test() ->
    ?assert(beamtalk_exception_handler:has_method('pass')).

-doc "Setup class system for hierarchy tests".
setup_class_system() ->
    beamtalk_test_boot:registry(),
    beamtalk_test_boot:ensure_server(beamtalk_bootstrap),
    beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

-doc "Teardown class system".
teardown_class_system(_) ->
    ok.

%%% BT-4159: class_signal_message_reason/3

class_signal_message_reason_records_reason_test() ->
    ClassSelf = {?BT_CLASS_OBJECT_TAG, 'MyErr', self()},
    try
        beamtalk_exception_handler:class_signal_message_reason(
            <<"closed">>, {tls, closed}, ClassSelf
        ),
        ?assert(false)
    catch
        %% BT-4900: kept hand-written - also needs the raised wrapper map (Wrapped)
        error:#{error := Inner} = Wrapped ->
            ?assertEqual({tls, closed}, beamtalk_exception_handler:dispatch('reason', [], Wrapped)),
            ?assertEqual('MyErr', Inner#beamtalk_error.class),
            Formatted = beamtalk_error:format(Inner),
            ?assertNotEqual(nomatch, binary:match(Formatted, <<"Reason: {#tls, #closed}">>))
    end.

class_signal_message_reason_string_and_details_test() ->
    ClassSelf = {?BT_CLASS_OBJECT_TAG, 'MyErr', self()},
    try
        beamtalk_exception_handler:class_signal_message_reason(
            <<"x">>, {beamtalk_string, <<"disk full">>}, ClassSelf
        ),
        ?assert(false)
    catch
        %% BT-4900: kept hand-written - also needs the raised wrapper map (Wrapped)
        error:#{error := Inner} = Wrapped ->
            ?assertEqual(#{}, beamtalk_exception_handler:dispatch('details', [], Wrapped)),
            ?assertNotEqual(
                nomatch, binary:match(beamtalk_error:format(Inner), <<"Reason: \"disk full\"">>)
            )
    end.

%% BT-4252: `contains_calling_self/1` recognises OTP's `calling_self` exit in
%% every shape it takes leaving a Beamtalk send — produced here by the real
%% wrappers, not hand-built maps.
contains_calling_self_shapes_test() ->
    Raw = calling_self_exit_reason(),
    ?assertMatch({calling_self, {gen_server, call, _}}, Raw),
    ?assert(beamtalk_exception_handler:contains_calling_self(Raw)),
    %% The exit clause of ensure_wrapped/3 (an `exit:` caught in a method body).
    ExitWrapped = beamtalk_exception_handler:ensure_wrapped(exit, Raw, []),
    ?assertMatch(#{error := #beamtalk_error{details = #{reason := Raw}}}, ExitWrapped),
    ?assert(beamtalk_exception_handler:contains_calling_self(ExitWrapped)),
    %% wrap_raw/2 (the raw term re-raised as an `error:`): a `runtime_error`
    %% carrying it under `details.reason`.
    RuntimeWrapped = beamtalk_exception_handler:ensure_wrapped(
        error, Raw, [], #{selector => doc, class => 'C'}
    ),
    #{error := #beamtalk_error{kind = runtime_error} = Inner} = RuntimeWrapped,
    ?assert(beamtalk_exception_handler:contains_calling_self(RuntimeWrapped)),
    %% The bare record too.
    ?assert(beamtalk_exception_handler:contains_calling_self(Inner)),
    %% Unrelated reasons, and a `calling_self` atom alone, do not match.
    ?assertNot(beamtalk_exception_handler:contains_calling_self(badarg)),
    ?assertNot(beamtalk_exception_handler:contains_calling_self(calling_self)),
    ?assertNot(
        beamtalk_exception_handler:contains_calling_self(
            beamtalk_exception_handler:ensure_wrapped(exit, {timeout, x}, [])
        )
    ),
    %% Improper lists are walked without crashing.
    ?assert(beamtalk_exception_handler:contains_calling_self([a | Raw])).

%% The real exit: OTP refuses a `gen_server:call` to the calling process.
calling_self_exit_reason() ->
    try gen_server:call(self(), class_name) of
        _ -> error(expected_calling_self)
    catch
        exit:Reason -> Reason
    end.

%%% ===================================================================
%%% Failed binary construction names its segment (ADR 0143, BT-4406)
%%% ===================================================================

%% Constructions the tests make fail at run time. Erlang source carries the
%% compiler's segment annotation, so the BEAM reports the source position.
bs_integer_then_binary(V, P) -> <<V:8, P/binary>>.
bs_sized(V, N) -> <<V:N>>.

%% Run `Fun`, answering the caught `{Class, Reason, Stacktrace}`.
caught(Fun) ->
    try Fun() of
        Value -> error({expected_failure, Value})
    catch
        Class:Reason:Stacktrace -> {Class, Reason, Stacktrace}
    end.

%% Wrap what `Fun` raised the way an `on:do:` catch does (ensure_wrapped/3).
wrapped_failure(Fun) ->
    {Class, Reason, Stacktrace} = caught(Fun),
    #{error := Inner} = beamtalk_exception_handler:ensure_wrapped(Class, Reason, Stacktrace),
    Inner.

message_of(#beamtalk_error{message = {beamtalk_string, Message}}) -> Message.

bs_fail_non_binary_in_binary_segment_test() ->
    Inner = wrapped_failure(fun() -> bs_integer_then_binary(1, 7) end),
    ?assertEqual(argument_error, Inner#beamtalk_error.kind),
    ?assertEqual(
        <<"binary construction: segment 2 of type 'binary': expected a binary but got: 7">>,
        message_of(Inner)
    ),
    ?assertMatch(
        #{reason := badarg, segment := 2, segment_type := binary, failure := type, value := 7},
        Inner#beamtalk_error.details
    ).

bs_fail_non_integer_value_renders_as_print_string_test() ->
    %% Values render as Beamtalk printStrings: a String is quoted, a Symbol
    %% has its `#`.
    String = wrapped_failure(fun() ->
        bs_integer_then_binary({beamtalk_string, <<"hi">>}, <<>>)
    end),
    ?assertEqual(
        <<"binary construction: segment 1 of type 'integer': expected an integer but got: \"hi\"">>,
        message_of(String)
    ),
    Symbol = wrapped_failure(fun() -> bs_integer_then_binary(foo, <<>>) end),
    ?assertEqual(
        <<"binary construction: segment 1 of type 'integer': expected an integer but got: #foo">>,
        message_of(Symbol)
    ).

bs_fail_negative_size_test() ->
    Inner = wrapped_failure(fun() -> bs_sized(5, -1) end),
    ?assertEqual(argument_error, Inner#beamtalk_error.kind),
    %% `value` is the offending size; `failure` says so.
    ?assertMatch(
        #{segment := 1, segment_type := integer, failure := size, value := -1},
        Inner#beamtalk_error.details
    ),
    ?assertEqual(
        <<
            "binary construction: segment 1 of type 'integer': "
            "expected a non-negative integer as size but got: -1"
        >>,
        message_of(Inner)
    ).

%% A large value is cut short rather than flooding the message: a String or
%% Binary keeps a prefix, a collection renders depth-bounded.
bs_fail_large_value_is_truncated_test() ->
    List = wrapped_failure(fun() -> bs_sized(lists:seq(1, 1000000), 8) end),
    ListMessage = message_of(List),
    ?assert(byte_size(ListMessage) < 200),
    ?assertNotEqual(nomatch, binary:match(ListMessage, <<"|...]">>)),
    Long = binary:copy(<<"a">>, 1000),
    String = wrapped_failure(fun() -> bs_sized({beamtalk_string, Long}, 8) end),
    ?assertEqual(
        <<
            "binary construction: segment 1 of type 'integer': expected an integer but got: \"",
            (binary:copy(<<"a">>, 32))/binary,
            "\"..."
        >>,
        message_of(String)
    ),
    Binary = wrapped_failure(fun() -> bs_sized(Long, 8) end),
    BinaryMessage = message_of(Binary),
    ?assert(byte_size(BinaryMessage) < 200),
    ?assertEqual(<<"...">>, binary:part(BinaryMessage, byte_size(BinaryMessage), -3)).

%% A collection renders as its depth-bounded Erlang term, not its Beamtalk
%% printString: no user printString runs on the error path.
bs_fail_collection_renders_as_bounded_term_test() ->
    Inner = wrapped_failure(fun() -> bs_sized([1, 2], 8) end),
    ?assertEqual(
        <<"binary construction: segment 1 of type 'integer': expected an integer but got: [1,2]">>,
        message_of(Inner)
    ),
    Map = wrapped_failure(fun() -> bs_sized(#{'$beamtalk_class' => 'Point', x => 1}, 8) end),
    ?assertNotEqual(nomatch, binary:match(message_of(Map), <<"'$beamtalk_class' => 'Point'">>)).

%% BT-6798: a value whose class overrides `printString` may hide a field that way,
%% so the message shows none of its fields, and does not run the override.
bs_fail_hides_the_fields_of_a_value_with_its_own_print_test_() ->
    Value = #{'$beamtalk_class' => 'BtBsOwnPrint', secret => {beamtalk_string, <<"s3cret">>}},
    Print = fun(_) -> error(override_must_not_run) end,
    {setup,
        fun() ->
            beamtalk_test_boot:registry(),
            beamtalk_test_class:start('BtBsOwnPrint', #{
                name => 'BtBsOwnPrint',
                module => 'BtBsOwnPrint',
                superclass => none,
                instance_methods => #{'printString' => #{block => Print, arity => 0}},
                class_methods => #{}
            })
        end,
        fun beamtalk_test_class:stop/1, [
            {Title, fun() ->
                Message = message_of(wrapped_failure(fun() -> bs_sized(Term, 8) end)),
                ?assertEqual(
                    <<
                        "binary construction: segment 1 of type 'integer': "
                        "expected an integer but got: ",
                        Expected/binary
                    >>,
                    Message
                )
            end}
         || {Title, Term, Expected} <- [
                {"the value itself", Value, <<"BtBsOwnPrint(...)">>},
                {"in a list", [1, Value], <<"[1,{'BtBsOwnPrint','...'}]">>},
                {"in a tuple", {a, Value}, <<"{a,{'BtBsOwnPrint','...'}}">>},
                {"in a dictionary", #{k => Value}, <<"#{k => {'BtBsOwnPrint','...'}}">>},
                {"as a dictionary key", #{Value => 1}, <<"#{{'BtBsOwnPrint','...'} => 1}">>}
            ]
        ]}.

%% BT-6798: only the part of a wide term that the message can show is walked.
bs_fail_walks_only_what_the_message_shows_test_() ->
    Wide = lists:duplicate(1000, #{x => 1}),
    [
        {Title, fun() ->
            Hidden = beamtalk_exception_handler:bs_fail_hide(Term, 20),
            ?assert(erts_debug:flat_size(Hidden) < 1000),
            Format = fun(T) -> lists:flatten(io_lib:format("~0tP", [T, 20])) end,
            ?assertEqual(Format(Term), Format(Hidden))
        end}
     || {Title, Term} <- [
            {"list", Wide},
            {"tuple", list_to_tuple(Wide)},
            {"tuple in a tuple", {a, list_to_tuple(Wide)}}
        ]
    ].

%% A future nested in a container is never awaited by the formatter: the
%% container is rendered with the bounded Erlang term format, so the error
%% path cannot block (EUnit's 5 s default timeout would fail this test).
bs_fail_nested_future_does_not_block_test() ->
    Silent = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        Inner = wrapped_failure(fun() ->
            bs_sized([{beamtalk_future, Silent}], 8)
        end),
        ?assertEqual(argument_error, Inner#beamtalk_error.kind),
        ?assertNotEqual(nomatch, binary:match(message_of(Inner), <<"beamtalk_future">>))
    after
        Silent ! stop
    end.

%% A segment the compiler did not annotate reports index 0: the message names
%% its type and value but no position.
bs_fail_unannotated_segment_omits_position_test() ->
    Stacktrace = [
        {m, f, 1, [
            {error_info, #{
                module => erl_erts_errors,
                function => format_bs_fail,
                cause => {0, binary, type, 1}
            }}
        ]}
    ],
    Inner = classify(badarg, #{stacktrace => Stacktrace}),
    ?assertEqual(
        <<"binary construction: 'binary' segment: expected a binary but got: 1">>,
        message_of(Inner)
    ),
    ?assertNot(is_map_key(segment, Inner#beamtalk_error.details)).

%% Every stacktrace-carrying entry point reads the cause, and a dispatch
%% breadcrumb still locates the message.
bs_fail_through_ensure_wrapped_2_and_4_test() ->
    {error, badarg, Stacktrace} = caught(fun() -> bs_integer_then_binary(1, 7) end),
    #{error := Inner2} = beamtalk_exception_handler:ensure_wrapped(badarg, Stacktrace),
    ?assertEqual(
        <<"binary construction: segment 2 of type 'binary': expected a binary but got: 7">>,
        message_of(Inner2)
    ),
    #{error := Inner4} = beamtalk_exception_handler:ensure_wrapped(
        error, badarg, Stacktrace, #{selector => frame, class => 'Codec'}
    ),
    ?assertEqual(
        <<"Codec>>frame: binary construction: segment 2 of type 'binary': ",
            "expected a binary but got: 7">>,
        message_of(Inner4)
    ).

%% A badarg from anything but a binary construction is unchanged, including
%% one whose error_info comes from another OTP formatter.
bs_fail_other_badarg_is_unchanged_test() ->
    Inner = wrapped_failure(fun() -> binary_to_atom(id(1)) end),
    ?assertEqual(argument_error, Inner#beamtalk_error.kind),
    ?assertEqual(<<"invalid argument">>, message_of(Inner)),
    ?assertEqual(#{reason => badarg}, Inner#beamtalk_error.details),
    Bare = beamtalk_exception_handler:ensure_wrapped(error, badarg, [{m, f, 0, []}]),
    #{error := BareInner} = Bare,
    ?assertEqual(<<"invalid argument">>, message_of(BareInner)).

%% Hide a literal from the compiler's constant checks.
id(X) -> X.

%% BT-4837: a rejected future carries the callee's raise-site stack; awaiting it
%% from another process keeps that stack rather than the awaiter's.
ensure_wrapped_keeps_the_stack_of_a_rejected_future_test() ->
    Raise = [{maps, get, 2, []}],
    Await = [{beamtalk_future, await, 1, []}],
    Rejected = (make_test_exception())#{raw_stacktrace => Raise},
    Wrapped = beamtalk_exception_handler:ensure_wrapped(
        throw, {future_rejected, Rejected}, Await
    ),
    ?assertEqual(Raise, maps:get(raw_stacktrace, Wrapped)),
    Fresh = beamtalk_exception_handler:ensure_wrapped(
        throw, {future_rejected, beamtalk_error:new(type_error, 'Object')}, Await
    ),
    ?assertEqual(Await, maps:get(raw_stacktrace, Fresh)).

%% BT-4850: an exception that carries an empty stack (a self-send error wrapped by
%% `beamtalk_error:raise/1`) takes the catch stack at the next `reraise/4`; one
%% that carries a stack keeps it.
ensure_wrapped_context_backfills_an_empty_stack_test() ->
    Raise = [{maps, get, 2, []}],
    Catch = [{beamtalk_actor, sync_call, 5, []}],
    Ctx = #{selector => inner, class => 'Counter'},
    Empty = (make_test_exception())#{raw_stacktrace => []},
    ?assertEqual(
        Catch,
        maps:get(
            raw_stacktrace, beamtalk_exception_handler:ensure_wrapped(error, Empty, Catch, Ctx)
        )
    ),
    Carries = (make_test_exception())#{raw_stacktrace => Raise},
    ?assertEqual(
        Raise,
        maps:get(
            raw_stacktrace, beamtalk_exception_handler:ensure_wrapped(error, Carries, Catch, Ctx)
        )
    ).

%% BT-4850: `beamtalk run` and `beamtalk test` show the stack an exception carries
%% from where it was raised, else the stack of the catch.
raise_site_stacktrace_prefers_the_carried_stack_test() ->
    Raise = [{maps, get, 2, []}],
    Catch = [{beamtalk_actor, sync_call, 5, []}],
    Carries = (make_test_exception())#{raw_stacktrace => Raise},
    ?assertEqual(Raise, beamtalk_exception_handler:raise_site_stacktrace(Carries, Catch)),
    Empty = (make_test_exception())#{raw_stacktrace => []},
    ?assertEqual(Catch, beamtalk_exception_handler:raise_site_stacktrace(Empty, Catch)),
    ?assertEqual(Catch, beamtalk_exception_handler:raise_site_stacktrace(not_found, Catch)).

%% BT-4850: the stack an actor replies with has its frame arguments reduced to an
%% arity, so no argument term is shipped to the caller.
capture_stacktrace_drops_frame_arguments_test() ->
    Args = [self(), fun() -> ok end],
    ?assertEqual(
        [{m, f, 2, [{line, 3}]}],
        beamtalk_exception_handler:capture_stacktrace([{m, f, Args, [{line, 3}]}])
    ).

%% BT-6688: a stacktrace that holds no arguments (nearly every one) is stored as
%% caught, not copied.
capture_stacktrace_without_arguments_is_not_copied_test() ->
    Stacktrace = [{m, f, N, [{line, N}]} || N <- lists:seq(1, 9)],
    ?assert(
        erts_debug:same(Stacktrace, beamtalk_exception_handler:capture_stacktrace(Stacktrace))
    ).

%% ... and arguments are dropped wherever the frame is: `erlang:raise/3` accepts
%% any list, so a frame below the top can hold them too.
capture_stacktrace_drops_arguments_of_any_frame_test() ->
    Expected = [{m, f, 2, [{line, N}]} || N <- lists:seq(1, 9)],
    lists:foreach(
        fun(Pos) ->
            {Before, [{M, F, _, Loc} | After]} = lists:split(Pos - 1, Expected),
            Stacktrace = Before ++ [{M, F, [secret, self()], Loc} | After],
            ?assertEqual(Expected, beamtalk_exception_handler:capture_stacktrace(Stacktrace))
        end,
        lists:seq(1, 9)
    ).

%% BT-6688: a real `function_clause` frame carries its arguments. The wrapped
%% exception must not hold them, so neither does the copy another process
%% receives or a log line prints; both still show the frames.
caught_function_clause_holds_no_arguments_test() ->
    Secret = binary:copy(<<"argument-value">>, 100),
    {Exception, CaughtStack} =
        try
            only_accepts_ok(Secret)
        catch
            Class:Reason:Stack ->
                {beamtalk_exception_handler:ensure_wrapped(Class, Reason, Stack), Stack}
        end,
    ?assertMatch([{?MODULE, only_accepts_ok, [Secret], _} | _], CaughtStack),
    Self = self(),
    Relay = spawn_link(fun() ->
        receive
            {relay, E} -> Self ! {relayed, E}
        end
    end),
    Relay ! {relay, Exception},
    Received =
        receive
            {relayed, E} -> E
        end,
    lists:foreach(
        fun(Ex) ->
            ?assertMatch([{?MODULE, only_accepts_ok, 1, _} | _], maps:get(raw_stacktrace, Ex)),
            Logged = unicode:characters_to_binary(io_lib:format("~0tp", [Ex])),
            ?assertEqual(nomatch, binary:match(Logged, <<"argument-value">>)),
            ?assertNotEqual(nomatch, binary:match(Logged, <<"only_accepts_ok">>)),
            [Top | _] = beamtalk_exception_handler:dispatch('fullStackTrace', [], Ex),
            ?assertMatch(#{module := ?MODULE, function := only_accepts_ok, arity := 1}, Top)
        end,
        [Exception, Received]
    ).

only_accepts_ok(ok) -> ok.

%% BT-6688: the class-match verdict is memoised in the derived cache; every
%% class write must be seen by the next match. Each case first promotes the
%% verdicts to the warm tier, the only tier a repeated match reads.
memoised_match_test_() ->
    {setup, fun setup_class_system/0, fun teardown_class_system/1,
        {foreach, fun match_fixture/0, fun match_cleanup/1, [
            {"a warm match reads no class row, only the warm entry and the generation",
                fun warm_match_walks_nothing/0},
            {"a new superclass is followed", fun() ->
                put_superclass('Bt6688Err', 'Bt6688Other'),
                ?assertEqual({false, true}, match_verdicts())
            end},
            {"a new superclass of an ancestor is followed", fun() ->
                put_superclass('Bt6688Base', 'Bt6688Other'),
                ?assertEqual({true, true}, match_verdicts())
            end},
            {"a redefinition under the same superclass keeps the verdict", fun() ->
                put_superclass('Bt6688Err', 'Bt6688Base'),
                ?assertEqual({true, false}, match_verdicts())
            end},
            {"a removed class is a plain Error", fun() ->
                ok = beamtalk_test_class_row:delete('Bt6688Err'),
                ?assertEqual({false, false}, match_verdicts()),
                ?assert(beamtalk_exception_handler:matches_class('Error', signalled())),
                %% ... and registered again, it matches again.
                add_class('Bt6688Err', 'Bt6688Base'),
                ?assertEqual({true, false}, match_verdicts())
            end},
            {"a class that leaves the exception hierarchy is a plain Error", fun() ->
                put_superclass('Bt6688Err', 'Object'),
                ?assertEqual({false, false}, match_verdicts()),
                ?assertMatch(
                    #{'$beamtalk_class' := 'Error'},
                    beamtalk_exception_handler:wrap(maps:get(error, signalled()))
                )
            end}
        ]}}.

match_fixture() ->
    add_class('Bt6688Base', 'Error'),
    add_class('Bt6688Other', 'Error'),
    add_class('Bt6688Err', 'Bt6688Base'),
    ?assertEqual({true, false}, match_verdicts()),
    lists:foreach(
        fun(Filter) ->
            Key = ?DERIVED_CACHE_WARM_KEY({signal_match, 'Bt6688Err', Filter}),
            beamtalk_test_wait:until(fun() ->
                _ = match_verdicts(),
                Gen = beamtalk_class_derived_cache:generation(),
                case persistent_term:get(Key, undefined) of
                    {Gen, _} -> true;
                    _ -> false
                end
            end)
        end,
        ['Bt6688Base', 'Bt6688Other']
    ).

match_cleanup(_) ->
    [
        ok = beamtalk_test_class_row:delete(C)
     || C <- ['Bt6688Err', 'Bt6688Base', 'Bt6688Other']
    ],
    ok.

add_class(Name, Superclass) ->
    ok = beamtalk_test_class_row:insert(Name, undefined, [], Superclass, false),
    _ = beamtalk_class_metadata:acknowledge(Name, self()),
    ok.

put_superclass(Name, Superclass) ->
    ok = beamtalk_test_class_row:put_facts(Name, #{superclass => Superclass}).

%% Is a signalled `Bt6688Err` caught by a filter on `Bt6688Base`, `Bt6688Other`?
match_verdicts() ->
    {
        beamtalk_exception_handler:matches_class('Bt6688Base', signalled()),
        beamtalk_exception_handler:matches_class('Bt6688Other', signalled())
    }.

signalled() ->
    catch_signal(fun() -> beamtalk_exception_handler:signal_message(<<"x">>, 'Bt6688Err') end).

%% Traced in a process of its own: a tracer cannot trace itself.
warm_match_walks_nothing() ->
    Exception = signalled(),
    Self = self(),
    Matcher = spawn_link(fun() ->
        receive
            go -> ok
        end,
        Matched = beamtalk_exception_handler:matches_class('Bt6688Base', Exception),
        Self ! {matched, self(), Matched}
    end),
    Session = trace:session_create(bt6688_match, self(), []),
    try
        1 = trace:process(Session, Matcher, true, [call]),
        1 = trace:function(Session, {ets, lookup, 2}, true, [local]),
        1 = trace:function(Session, {persistent_term, get, 2}, true, [local]),
        Matcher ! go,
        receive
            {matched, Matcher, Matched} -> ?assert(Matched)
        end,
        Ref = erlang:trace_delivered(Matcher),
        receive
            {trace_delivered, Matcher, Ref} -> ok
        end
    after
        trace:session_destroy(Session)
    end,
    ?assertEqual([{persistent_term, get}, {persistent_term, get}], traced_calls(Matcher)).

traced_calls(Pid) ->
    receive
        {trace, Pid, call, {M, F, _}} -> [{M, F} | traced_calls(Pid)]
    after 0 -> []
    end.

%% BT-6622: the errors `signal_from_class/1` and `signal_message/3` build record
%% that `class` is the signalled class; `details` never shows the marker.
signalled_class_marker_test() ->
    lists:foreach(
        fun(Raise) ->
            #{error := #beamtalk_error{details = Details}} =
                (catch_signal(Raise)),
            ?assertEqual(true, maps:get(signalled_class, Details)),
            ?assertEqual(
                'TypeError',
                maps:get('$beamtalk_class', catch_signal(Raise))
            )
        end,
        [
            fun() -> beamtalk_exception_handler:signal_from_class('TypeError') end,
            fun() -> beamtalk_exception_handler:signal_message(<<"x">>, 'TypeError') end
        ]
    ),
    %% An error raised on a receiver carries no marker, so is classed by kind.
    Receiver = #beamtalk_error{
        kind = type_error,
        class = 'TypeError',
        message = {beamtalk_string, <<"m">>},
        details = #{}
    },
    ?assertMatch(
        #{'$beamtalk_class' := 'TypeError'},
        beamtalk_exception_handler:wrap(Receiver)
    ).

catch_signal(Fun) ->
    try
        Fun()
    catch
        error:Wrapped -> Wrapped
    end.

%%% ============================================================================
%%% start_cause/1 (BT-6835): the original error in the reason of a failed start
%%% ============================================================================

start_cause_test_() ->
    Stack = [{some_module, initialize, 2, [{file, "x.erl"}, {line, 1}]}],
    Exception = beamtalk_exception_handler:wrap(
        beamtalk_error:new(type_error, 'Counter', initialize)
    ),
    [
        {Name, ?_assertEqual(Expected, beamtalk_exception_handler:start_cause(Reason))}
     || {Name, Expected, Reason} <- [
            {"an Erlang error of `initialize`", badarith, {error, badarith, Stack}},
            {"an exit of `initialize`", bye, {exit, bye, Stack}},
            {"a throw of `initialize`", {oops, 1}, {throw, {oops, 1}, Stack}},
            {"an Erlang error of a callback", {badmatch, 1}, {{badmatch, 1}, Stack}},
            {"a raise of a start function", undef, {'EXIT', {undef, Stack}}},
            {"an exit of a start function", bye, {'EXIT', bye}},
            {"an opaque stacktrace", badarith, {error, badarith, {1 bsl 200, true, []}}},
            {"a plain reason", timeout, timeout},
            {"a structured reason", Exception, maps:get(error, Exception)},
            {"an exception object", Exception, Exception},
            %% Not a stacktrace: the term itself is the reason.
            {"a pair", {shutdown, [a, b]}, {shutdown, [a, b]}},
            {"a pair with a list of nothing", {shutdown, []}, {shutdown, []}},
            {"a triple", {failed, a, b}, {failed, a, b}},
            {"a triple that starts with a class", {error, enoent, "/etc/app.conf"},
                {error, enoent, "/etc/app.conf"}},
            {"a triple with a list of nothing", {exit, bye, []}, {exit, bye, []}}
        ]
    ].

%% The raw traces the VM really makes, from a `catch` in Core Erlang as generated
%% code has it: an OTP release that changes their shape fails here.
start_cause_of_a_raw_trace_test_() ->
    [
        {Name,
            ?_test(begin
                {_Class, Error, _Raw} = Reason = catch_raw(Fun),
                ?assertEqual(Error, beamtalk_exception_handler:start_cause(Reason))
            end)}
     || {Name, Fun} <- [
            {"error", fun() -> erlang:error(boom) end},
            {"exit", fun() -> erlang:exit(boom) end},
            {"throw", fun() -> erlang:throw(boom) end},
            {"a BIF", fun() -> atom_to_list(hd([1])) end},
            {"function_clause", fun() -> lists:foldl(1, 2, 3) end},
            {"error with arguments", fun() -> erlang:error(boom, [1, 2]) end},
            {"a raise again", fun() -> erlang:raise(error, boom, []) end}
        ]
    ].

%% `try Fun() catch <C, R, S> -> {C, R, S}` in Core Erlang; Erlang's `catch C:R:S`
%% would build the frames.
catch_raw(Fun) ->
    Mod = beamtalk_raw_trace_fixture,
    X = cerl:c_var('X'),
    F = cerl:c_var('F'),
    Vars = [cerl:c_var('C'), cerl:c_var('R'), cerl:c_var('S')],
    Body = cerl:c_try(cerl:c_apply(F, []), [X], X, Vars, cerl:c_tuple(Vars)),
    Name = cerl:c_fname(run, 1),
    Core = cerl:c_module(cerl:c_atom(Mod), [Name], [{Name, cerl:c_fun([F], Body)}]),
    {ok, Mod, Beam} = compile:forms(Core, [from_core, binary]),
    {module, Mod} = code:load_binary(Mod, "beamtalk_raw_trace_fixture", Beam),
    try
        Mod:run(Fun)
    after
        beamtalk_test_module:unload(Mod)
    end.

%% The exception object keeps where it was raised, as one caught by `on:do:` does.
start_cause_keeps_the_stacktrace_of_an_exception_test() ->
    Stack = [{some_module, initialize, 2, [{file, "x.erl"}, {line, 1}]}],
    Error = beamtalk_error:new(type_error, 'Counter', initialize),
    Exception = beamtalk_exception_handler:wrap(Error),
    [
        ?assertMatch(
            #{error := Error, raw_stacktrace := [{some_module, initialize, 2, _}]},
            beamtalk_exception_handler:start_cause(Reason)
        )
     || Reason <- [
            {error, Exception, Stack}, {error, Error, Stack}, {Exception, Stack}, {Error, Stack}
        ]
    ].
