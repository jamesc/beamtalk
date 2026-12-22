%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_undefined_function_tests).

-moduledoc """
EUnit tests for `beamtalk_class_dispatch:undefined_class_function/4`, the body
of every compiled class module's `'$handle_undefined_function'/2`
(ADR 0166 §6a).

Each test loads a hand-written module shaped like a compiled class module
after a reload removed `class_foo/1`: it exports the handler and not
`class_foo/1`. The end-to-end reload (old code still running across a real
recompile) is `tests/repl-protocol/cases/class_self_send_removed_reload.btscript`.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% Fixtures
%%% ============================================================================

setup() ->
    beamtalk_test_boot:registry(),
    ok.

%% A class module that exports the handler and `class_bar/1`, and no
%% `class_foo/1`.
load_class_module(Module, ClassName) ->
    Source = io_lib:format(
        "-module(~p).\n"
        "-export(['$handle_undefined_function'/2, class_bar/1]).\n"
        "'$handle_undefined_function'(F, A) ->\n"
        "    beamtalk_class_dispatch:undefined_class_function(~p, ~p, F, A).\n"
        "class_bar(_ClassSelf) -> bar.\n",
        [Module, Module, ClassName]
    ),
    beamtalk_test_module:load(lists:flatten(Source)).

%% A class module that has the handler and still defines `class_foo/1`.
load_class_module_with_foo(Module, ClassName) ->
    Source = io_lib:format(
        "-module(~p).\n"
        "-export(['$handle_undefined_function'/2, class_foo/1]).\n"
        "'$handle_undefined_function'(F, A) ->\n"
        "    beamtalk_class_dispatch:undefined_class_function(~p, ~p, F, A).\n"
        "class_foo(ClassSelf) -> {own_foo, element(2, ClassSelf)}.\n",
        [Module, Module, ClassName]
    ),
    beamtalk_test_module:load(lists:flatten(Source)).

%% A plain module that exports `class_foo/1` (an ancestor's compiled method).
load_ancestor_module(Module) ->
    Source = io_lib:format(
        "-module(~p).\n"
        "-export([class_foo/1]).\n"
        "class_foo(ClassSelf) -> {ancestor_foo, element(2, ClassSelf)}.\n",
        [Module]
    ),
    beamtalk_test_module:load(lists:flatten(Source)).

start_class(ClassName, Superclass, Module, ClassMethods) ->
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, #{
        superclass => Superclass,
        module => Module,
        class_methods => maps:from_keys(ClassMethods, <<>>)
    }),
    Pid.

class_self(ClassName) ->
    ClassSelf = beamtalk_class_registry:resolve_class_object(ClassName),
    ?assert(?IS_CLASS_OBJECT(ClassSelf)),
    ClassSelf.

%% The `undef` an absent function raises with no handler: its top frame is
%% `{Module, FunName, Args, []}`.
assert_plain_undef(Module, FunName, Args) ->
    try apply(Module, FunName, Args) of
        Result -> ?assertEqual(undef_expected, Result)
    catch
        error:undef:ST ->
            ?assertMatch([{Module, FunName, Args, []} | _], ST)
    end.

%%% ============================================================================
%%% Tests
%%% ============================================================================

undefined_class_function_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"the walk resolving to the missing export raises does_not_understand, not a loop",
            fun stale_registry_does_not_loop/0},
        {"a removed override reaches the inherited class method",
            fun removed_override_reaches_ancestor/0},
        {"a method the registry lists early goes to an inherited doesNotUnderstand:args:",
            fun early_registry_reaches_does_not_understand_override/0},
        {"an undef raised inside the inherited method surfaces as undef",
            fun undef_in_inherited_body_surfaces/0},
        {"a selector no class defines raises does_not_understand",
            fun removed_selector_is_not_understood/0},
        {"the walk starts at the module's class, not a subclass receiver",
            fun walk_starts_at_module_class/0},
        {"a super send into a stale ancestor runs the override once",
            fun super_into_stale_base_runs_override_once/0},
        {"a function that is not class_<selector> raises undef", fun non_class_function_undef/0},
        {"a hashed class_kw_<hash> name raises undef", fun hashed_name_undef/0},
        {"a first argument that is not a class object raises undef", fun non_class_object_undef/0},
        {"an arity that does not fit the selector raises undef", fun wrong_arity_undef/0},
        {"the runtime's apply of a missing export names the receiver and logs no error",
            fun runtime_apply_of_missing_export_is_quiet/0},
        {"a method body that sends a removed selector still logs an error",
            fun removed_send_inside_method_is_logged/0}
    ]}.

%% The registry still lists `foo` for the class whose module no longer
%% exports it (the window before the registry catches up with a load). The
%% walk answers this module's own compiled `class_foo/1`, so the handler goes
%% on from the superclass instead of calling it again. A loop would hit the test timeout.
stale_registry_does_not_loop() ->
    ClassName = beamtalk_test_unique:atom("BT6612Stale"),
    Module = beamtalk_test_unique:atom("bt6612_stale"),
    load_class_module(Module, ClassName),
    Pid = start_class(ClassName, none, Module, [foo, bar]),
    beamtalk_test_class:with_class(Pid, fun() ->
        ClassSelf = class_self(ClassName),
        ?assertBtError(does_not_understand, ClassName, foo, Module:class_foo(ClassSelf)),
        %% An export the module still has is called directly, no handler.
        ?assertEqual(bar, Module:class_bar(ClassSelf))
    end).

removed_override_reaches_ancestor() ->
    BaseName = beamtalk_test_unique:atom("BT6612Base"),
    BaseModule = beamtalk_test_unique:atom("bt6612_base"),
    ChildName = beamtalk_test_unique:atom("BT6612Child"),
    ChildModule = beamtalk_test_unique:atom("bt6612_child"),
    load_ancestor_module(BaseModule),
    load_class_module(ChildModule, ChildName),
    BasePid = start_class(BaseName, none, BaseModule, [foo]),
    ChildPid = start_class(ChildName, BaseName, ChildModule, [bar]),
    beamtalk_test_class:with_class([ChildPid, BasePid], fun() ->
        ChildSelf = class_self(ChildName),
        %% The inherited method runs with the receiver's own class object.
        ?assertEqual({ancestor_foo, ChildName}, ChildModule:class_foo(ChildSelf))
    end).

%% The registry lists `foo` before the module exports it (a reload that adds it, BT-6781).
%% Nothing else defines `foo`, so the send is answered as an unknown selector is: by the
%% class-side `doesNotUnderstand:args:` override.
early_registry_reaches_does_not_understand_override() ->
    BaseName = beamtalk_test_unique:atom("BT6781DnuBase"),
    BaseModule = beamtalk_test_unique:atom("bt6781_dnu_base"),
    ChildName = beamtalk_test_unique:atom("BT6781DnuChild"),
    ChildModule = beamtalk_test_unique:atom("bt6781_dnu_child"),
    Source = io_lib:format(
        "-module(~p).\n"
        "-export(['class_doesNotUnderstand:args:'/3]).\n"
        "'class_doesNotUnderstand:args:'(_ClassSelf, Selector, Args) -> {dnu, Selector, Args}.\n",
        [BaseModule]
    ),
    beamtalk_test_module:load(lists:flatten(Source)),
    load_class_module(ChildModule, ChildName),
    BasePid = start_class(BaseName, none, BaseModule, ['doesNotUnderstand:args:']),
    ChildPid = start_class(ChildName, BaseName, ChildModule, [foo, bar]),
    beamtalk_test_class:with_class([ChildPid, BasePid], fun() ->
        ?assertEqual({dnu, foo, []}, ChildModule:class_foo(class_self(ChildName)))
    end).

%% The method the send goes on to calls a function that does not exist: that is its own
%% error, not a missing class method.
undef_in_inherited_body_surfaces() ->
    BaseName = beamtalk_test_unique:atom("BT6781UndefBase"),
    BaseModule = beamtalk_test_unique:atom("bt6781_undef_base"),
    ChildName = beamtalk_test_unique:atom("BT6781UndefChild"),
    ChildModule = beamtalk_test_unique:atom("bt6781_undef_child"),
    Source = io_lib:format(
        "-module(~p).\n"
        "-export([class_foo/1]).\n"
        "class_foo(_ClassSelf) -> bt6781_no_such_module:run().\n",
        [BaseModule]
    ),
    beamtalk_test_module:load(lists:flatten(Source)),
    load_class_module(ChildModule, ChildName),
    BasePid = start_class(BaseName, none, BaseModule, [foo]),
    ChildPid = start_class(ChildName, BaseName, ChildModule, [foo, bar]),
    beamtalk_test_class:with_class([ChildPid, BasePid], fun() ->
        ?assertError(undef, ChildModule:class_foo(class_self(ChildName)))
    end).

removed_selector_is_not_understood() ->
    ClassName = beamtalk_test_unique:atom("BT6612Removed"),
    Module = beamtalk_test_unique:atom("bt6612_removed"),
    load_class_module(Module, ClassName),
    Pid = start_class(ClassName, none, Module, [bar]),
    beamtalk_test_class:with_class(Pid, fun() ->
        ClassSelf = class_self(ClassName),
        ?assertBtError(does_not_understand, ClassName, foo, Module:class_foo(ClassSelf))
    end).

%% The runtime's own apply of a method it resolved to `Base` (an inherited
%% method for a `Child` receiver, or `Child`'s class-side `super`) reaches
%% `Base`'s module after a reload removed the method there. The walk resumes
%% at `Base`, never at `Child`: `Grand`'s method answers, run for the `Child`
%% receiver, and `Child`'s own override does not run again.
walk_starts_at_module_class() ->
    GrandName = beamtalk_test_unique:atom("BT6612Grand"),
    GrandModule = beamtalk_test_unique:atom("bt6612_grand"),
    BaseName = beamtalk_test_unique:atom("BT6612MidBase"),
    BaseModule = beamtalk_test_unique:atom("bt6612_mid_base"),
    ChildName = beamtalk_test_unique:atom("BT6612MidChild"),
    ChildModule = beamtalk_test_unique:atom("bt6612_mid_child"),
    LoneName = beamtalk_test_unique:atom("BT6612LoneBase"),
    LoneModule = beamtalk_test_unique:atom("bt6612_lone_base"),
    load_ancestor_module(GrandModule),
    load_class_module(BaseModule, BaseName),
    load_class_module_with_foo(ChildModule, ChildName),
    load_class_module(LoneModule, LoneName),
    GrandPid = start_class(GrandName, none, GrandModule, [foo]),
    BasePid = start_class(BaseName, GrandName, BaseModule, [bar]),
    ChildPid = start_class(ChildName, BaseName, ChildModule, [foo]),
    LonePid = start_class(LoneName, none, LoneModule, [bar]),
    beamtalk_test_class:with_class([ChildPid, BasePid, GrandPid, LonePid], fun() ->
        ChildSelf = class_self(ChildName),
        ?assertEqual({ancestor_foo, ChildName}, BaseModule:class_foo(ChildSelf)),
        ?assertBtError(does_not_understand, LoneName, foo, LoneModule:class_foo(ChildSelf))
    end).

%% `Child class foo => ... super foo` while `Base`'s registry entry still lists
%% `foo` and its new module no longer defines it. `Child`'s method runs once,
%% its `super` lands in `Base`'s handler, which raises instead of walking back
%% down to `Child` (which would re-run the override for as long as the
%% registry lags).
super_into_stale_base_runs_override_once() ->
    BaseName = beamtalk_test_unique:atom("BT6612SuperBase"),
    BaseModule = beamtalk_test_unique:atom("bt6612_super_base"),
    ChildName = beamtalk_test_unique:atom("BT6612SuperChild"),
    ChildModule = beamtalk_test_unique:atom("bt6612_super_child"),
    load_class_module(BaseModule, BaseName),
    %% `class_foo/1` stands in for a compiled `Child class foo` whose body is
    %% `<side effect>. super foo`: the runtime's super apply is the call into
    %% `Base`'s module with the `Child` receiver.
    Source = io_lib:format(
        "-module(~p).\n"
        "-export(['$handle_undefined_function'/2, class_foo/1]).\n"
        "'$handle_undefined_function'(F, A) ->\n"
        "    beamtalk_class_dispatch:undefined_class_function(~p, ~p, F, A).\n"
        "class_foo(ClassSelf) -> self() ! bt6612_ran, ~p:class_foo(ClassSelf).\n",
        [ChildModule, ChildModule, ChildName, BaseModule]
    ),
    beamtalk_test_module:load(lists:flatten(Source)),
    BasePid = start_class(BaseName, none, BaseModule, [foo, bar]),
    ChildPid = start_class(ChildName, BaseName, ChildModule, [foo]),
    beamtalk_test_class:with_class([ChildPid, BasePid], fun() ->
        ?assertBtError(
            does_not_understand, BaseName, foo, ChildModule:class_foo(class_self(ChildName))
        ),
        ?assertEqual(1, count_runs(0))
    end).

count_runs(N) ->
    receive
        bt6612_ran -> count_runs(N + 1)
    after 0 -> N
    end.

non_class_function_undef() ->
    ClassName = beamtalk_test_unique:atom("BT6612Other"),
    Module = beamtalk_test_unique:atom("bt6612_other"),
    load_class_module(Module, ClassName),
    Pid = start_class(ClassName, none, Module, [bar]),
    beamtalk_test_class:with_class(Pid, fun() ->
        ClassSelf = class_self(ClassName),
        assert_plain_undef(Module, dispatch_missing, [ClassSelf]),
        assert_plain_undef(Module, class_, [ClassSelf])
    end).

hashed_name_undef() ->
    ClassName = beamtalk_test_unique:atom("BT6612Hashed"),
    Module = beamtalk_test_unique:atom("bt6612_hashed"),
    load_class_module(Module, ClassName),
    Pid = start_class(ClassName, none, Module, [bar]),
    beamtalk_test_class:with_class(Pid, fun() ->
        ClassSelf = class_self(ClassName),
        LongSelector = list_to_atom(lists:duplicate(250, $a) ++ ":"),
        HashedName = beamtalk_class_dispatch:class_method_fun_name(LongSelector),
        ?assertMatch(<<"class_kw_", _/binary>>, atom_to_binary(HashedName)),
        assert_plain_undef(Module, HashedName, [ClassSelf, 1])
    end).

non_class_object_undef() ->
    ClassName = beamtalk_test_unique:atom("BT6612NotSelf"),
    Module = beamtalk_test_unique:atom("bt6612_not_self"),
    load_class_module(Module, ClassName),
    assert_plain_undef(Module, class_foo, [not_a_class_object]),
    assert_plain_undef(Module, class_foo, []).

wrong_arity_undef() ->
    ClassName = beamtalk_test_unique:atom("BT6612Arity"),
    Module = beamtalk_test_unique:atom("bt6612_arity"),
    load_class_module(Module, ClassName),
    Pid = start_class(ClassName, none, Module, [bar]),
    beamtalk_test_class:with_class(Pid, fun() ->
        ClassSelf = class_self(ClassName),
        %% `foo` is unary: an extra argument is not a call its method made.
        assert_plain_undef(Module, class_foo, [ClassSelf, extra])
    end).

%% BT-6632: the reload race. The registry still lists `foo` for `Base`, whose
%% module no longer exports it, and the runtime applies it for a `Child`
%% receiver. The error names `Child`, the class the message went to, and
%% nothing is logged at error.
runtime_apply_of_missing_export_is_quiet() ->
    BaseName = beamtalk_test_unique:atom("BT6632Base"),
    BaseModule = beamtalk_test_unique:atom("bt6632_base"),
    ChildName = beamtalk_test_unique:atom("BT6632Child"),
    ChildModule = beamtalk_test_unique:atom("bt6632_child"),
    load_class_module(BaseModule, BaseName),
    load_class_module(ChildModule, ChildName),
    BasePid = start_class(BaseName, none, BaseModule, [foo]),
    ChildPid = start_class(ChildName, BaseName, ChildModule, [bar]),
    beamtalk_test_class:with_class([ChildPid, BasePid], fun() ->
        beamtalk_test_log:with_capture(fun() ->
            ?assertBtError(
                does_not_understand,
                ChildName,
                foo,
                beamtalk_class_dispatch:class_send(ChildPid, foo, [])
            ),
            ?assertEqual([], error_events(beamtalk_test_log:drain()))
        end)
    end).

%% `bar` is exported and runs; the DNU comes from its body, so it is logged as
%% any failure inside a class method is.
removed_send_inside_method_is_logged() ->
    ClassName = beamtalk_test_unique:atom("BT6632Body"),
    Module = beamtalk_test_unique:atom("bt6632_body"),
    Source = io_lib:format(
        "-module(~p).\n"
        "-export(['$handle_undefined_function'/2, class_bar/1]).\n"
        "'$handle_undefined_function'(F, A) ->\n"
        "    beamtalk_class_dispatch:undefined_class_function(~p, ~p, F, A).\n"
        "class_bar(ClassSelf) -> ~p:class_foo(ClassSelf).\n",
        [Module, Module, ClassName, Module]
    ),
    beamtalk_test_module:load(lists:flatten(Source)),
    Pid = start_class(ClassName, none, Module, [bar]),
    beamtalk_test_class:with_class(Pid, fun() ->
        beamtalk_test_log:with_capture(fun() ->
            ?assertBtError(
                does_not_understand,
                ClassName,
                foo,
                beamtalk_class_dispatch:class_send(Pid, bar, [])
            ),
            ?assertMatch([_ | _], error_events(beamtalk_test_log:drain()))
        end)
    end).

error_events(Events) ->
    [E || #{level := error} = E <- Events].
