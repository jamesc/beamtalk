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
        {"a selector no class defines raises does_not_understand",
            fun removed_selector_is_not_understood/0},
        {"the walk starts at the receiver, a subclass of the module's class",
            fun walk_starts_at_receiver/0},
        {"a function that is not class_<selector> raises undef", fun non_class_function_undef/0},
        {"a hashed class_kw_<hash> name raises undef", fun hashed_name_undef/0},
        {"a first argument that is not a class object raises undef", fun non_class_object_undef/0},
        {"an arity that does not fit the selector raises undef", fun wrong_arity_undef/0}
    ]}.

%% The registry still lists `foo` for the class whose module no longer
%% exports it (the window before the registry catches up with a load). The
%% walk answers this module's own compiled `class_foo/1`, so the handler
%% raises instead of calling it again. A loop would hit the test timeout.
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

removed_selector_is_not_understood() ->
    ClassName = beamtalk_test_unique:atom("BT6612Removed"),
    Module = beamtalk_test_unique:atom("bt6612_removed"),
    load_class_module(Module, ClassName),
    Pid = start_class(ClassName, none, Module, [bar]),
    beamtalk_test_class:with_class(Pid, fun() ->
        ClassSelf = class_self(ClassName),
        ?assertBtError(does_not_understand, ClassName, foo, Module:class_foo(ClassSelf))
    end).

%% The runtime's own apply of a method it resolved to `Base` (a receiver
%% `Child` that inherits it) reaches `Base`'s module after a reload removed the
%% method there. The send is to `Child`: `Child`'s override answers, and with
%% none the does-not-understand names `Child`.
walk_starts_at_receiver() ->
    BaseName = beamtalk_test_unique:atom("BT6612RecvBase"),
    BaseModule = beamtalk_test_unique:atom("bt6612_recv_base"),
    ChildName = beamtalk_test_unique:atom("BT6612RecvChild"),
    ChildModule = beamtalk_test_unique:atom("bt6612_recv_child"),
    PlainName = beamtalk_test_unique:atom("BT6612RecvPlain"),
    PlainModule = beamtalk_test_unique:atom("bt6612_recv_plain"),
    load_class_module(BaseModule, BaseName),
    load_class_module_with_foo(ChildModule, ChildName),
    load_class_module(PlainModule, PlainName),
    BasePid = start_class(BaseName, none, BaseModule, [bar]),
    ChildPid = start_class(ChildName, BaseName, ChildModule, [foo]),
    PlainPid = start_class(PlainName, BaseName, PlainModule, [bar]),
    beamtalk_test_class:with_class([ChildPid, PlainPid, BasePid], fun() ->
        ?assertEqual({own_foo, ChildName}, BaseModule:class_foo(class_self(ChildName))),
        ?assertBtError(
            does_not_understand, PlainName, foo, BaseModule:class_foo(class_self(PlainName))
        )
    end).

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
