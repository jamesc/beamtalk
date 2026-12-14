%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_tests).

-moduledoc "Unit tests for beamtalk_repl_loader module".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Helpers
%%====================================================================

%%====================================================================
%% is_stdlib_path/1
%%====================================================================

is_stdlib_path_relative_test() ->
    ?assert(beamtalk_repl_loader_support:is_stdlib_path("stdlib/src/integer.bt")).

is_stdlib_path_relative_nested_test() ->
    ?assert(beamtalk_repl_loader_support:is_stdlib_path("stdlib/src/collections/array.bt")).

is_stdlib_path_absolute_test() ->
    ?assert(
        beamtalk_repl_loader_support:is_stdlib_path("/workspace/project/stdlib/src/integer.bt")
    ).

is_stdlib_path_not_stdlib_src_test() ->
    ?assertNot(beamtalk_repl_loader_support:is_stdlib_path("src/MyClass.bt")).

is_stdlib_path_absolute_not_stdlib_test() ->
    ?assertNot(beamtalk_repl_loader_support:is_stdlib_path("/workspace/project/src/MyClass.bt")).

is_stdlib_path_no_trailing_slash_test() ->
    ?assertNot(beamtalk_repl_loader_support:is_stdlib_path("stdlib/src")).

is_stdlib_path_wrong_subdir_test() ->
    ?assertNot(beamtalk_repl_loader_support:is_stdlib_path("stdlib/srcs/integer.bt")).

is_stdlib_path_empty_test() ->
    ?assertNot(beamtalk_repl_loader_support:is_stdlib_path("")).

is_stdlib_path_deep_absolute_test() ->
    ?assert(
        beamtalk_repl_loader_support:is_stdlib_path("/home/user/beamtalk/stdlib/src/string.bt")
    ).

%%====================================================================
%% to_snake_case/1
%%====================================================================

to_snake_case_empty_test() ->
    ?assertEqual([], beamtalk_repl_loader_support:to_snake_case([])).

to_snake_case_lowercase_test() ->
    ?assertEqual("counter", beamtalk_repl_loader_support:to_snake_case("counter")).

to_snake_case_uppercase_first_test() ->
    ?assertEqual("counter", beamtalk_repl_loader_support:to_snake_case("Counter")).

to_snake_case_two_words_test() ->
    ?assertEqual("scheme_symbol", beamtalk_repl_loader_support:to_snake_case("SchemeSymbol")).

to_snake_case_three_words_test() ->
    ?assertEqual("my_counter_actor", beamtalk_repl_loader_support:to_snake_case("MyCounterActor")).

to_snake_case_acronym_no_underscore_test() ->
    %% Consecutive uppercase → no underscore inserted within them
    ?assertEqual("httprouter", beamtalk_repl_loader_support:to_snake_case("HTTPRouter")).

to_snake_case_already_snake_test() ->
    ?assertEqual("already_snake", beamtalk_repl_loader_support:to_snake_case("already_snake")).

to_snake_case_with_digits_test() ->
    ?assertEqual("app2", beamtalk_repl_loader_support:to_snake_case("App2")).

to_snake_case_all_uppercase_test() ->
    ?assertEqual("abc", beamtalk_repl_loader_support:to_snake_case("ABC")).

%%====================================================================
%% verify_class_present/3
%%====================================================================

verify_class_present_undefined_test() ->
    ?assertEqual(
        ok,
        beamtalk_repl_loader_reload:verify_class_present(undefined, [#{name => "Foo"}], "/path.bt")
    ).

verify_class_present_found_test() ->
    Classes = [#{name => "Counter"}, #{name => "Timer"}],
    ?assertEqual(
        ok, beamtalk_repl_loader_reload:verify_class_present('Counter', Classes, "/path.bt")
    ).

verify_class_present_not_found_test() ->
    Classes = [#{name => "OtherClass"}],
    Result = beamtalk_repl_loader_reload:verify_class_present('Counter', Classes, "/path.bt"),
    ?assertEqual({error, {class_not_found, 'Counter', "/path.bt", ["OtherClass"]}}, Result).

verify_class_present_empty_list_test() ->
    Result = beamtalk_repl_loader_reload:verify_class_present('Foo', [], "/path.bt"),
    ?assertEqual({error, {class_not_found, 'Foo', "/path.bt", []}}, Result).

verify_class_present_multiple_classes_test() ->
    Classes = [#{name => "A"}, #{name => "B"}, #{name => "C"}],
    ?assertEqual(ok, beamtalk_repl_loader_reload:verify_class_present('B', Classes, "/path.bt")).

%%====================================================================
%% normalize_class_source_key/1
%%====================================================================

normalize_class_source_key_binary_test() ->
    ?assertEqual(<<"Foo">>, beamtalk_repl_loader_support:normalize_class_source_key(<<"Foo">>)).

normalize_class_source_key_atom_test() ->
    ?assertEqual(<<"counter">>, beamtalk_repl_loader_support:normalize_class_source_key(counter)).

normalize_class_source_key_list_test() ->
    ?assertEqual(<<"Counter">>, beamtalk_repl_loader_support:normalize_class_source_key("Counter")).

%%====================================================================
%% extract_trailing_info/1
%%====================================================================

extract_trailing_info_no_trailing_test() ->
    ClassInfo = #{binary => <<"bin">>, module_name => my_mod, classes => []},
    ?assertEqual(no_trailing, beamtalk_repl_loader:extract_trailing_info(ClassInfo)).

extract_trailing_info_with_trailing_test() ->
    ClassInfo = #{
        binary => <<"bin">>,
        module_name => my_mod,
        trailing_binary => <<"trail_bin">>,
        trailing_module_name => trail_mod
    },
    Result = beamtalk_repl_loader:extract_trailing_info(ClassInfo),
    ?assertEqual({trailing, trail_mod, <<"trail_bin">>}, Result).

%%====================================================================
%% resolve_class_name/1
%%====================================================================

resolve_class_name_binary_existing_test() ->
    %% 'lists' is a known atom
    Result = beamtalk_repl_loader_activate:resolve_class_name(#{name => <<"lists">>}),
    ?assertEqual(lists, Result).

resolve_class_name_binary_unknown_test() ->
    Result = beamtalk_repl_loader_activate:resolve_class_name(#{
        name => <<"xyzzy_nonexistent_class_99991">>
    }),
    ?assertEqual(undefined, Result).

resolve_class_name_atom_test() ->
    Result = beamtalk_repl_loader_activate:resolve_class_name(#{name => lists}),
    ?assertEqual(lists, Result).

resolve_class_name_list_existing_test() ->
    Result = beamtalk_repl_loader_activate:resolve_class_name(#{name => "lists"}),
    ?assertEqual(lists, Result).

resolve_class_name_list_unknown_test() ->
    Result = beamtalk_repl_loader_activate:resolve_class_name(#{name => "xyzzy_nonexistent_9999"}),
    ?assertEqual(undefined, Result).

resolve_class_name_no_name_key_test() ->
    Result = beamtalk_repl_loader_activate:resolve_class_name(#{}),
    ?assertEqual(undefined, Result).

resolve_class_name_undefined_name_test() ->
    Result = beamtalk_repl_loader_activate:resolve_class_name(#{name => undefined}),
    ?assertEqual(undefined, Result).

%%====================================================================
%% existing_atom_or_undefined/1 (binary)
%%====================================================================

existing_atom_or_undefined_known_test() ->
    ?assertEqual(lists, beamtalk_repl_loader_activate:existing_atom_or_undefined(<<"lists">>)).

existing_atom_or_undefined_unknown_test() ->
    ?assertEqual(
        undefined,
        beamtalk_repl_loader_activate:existing_atom_or_undefined(<<"xyzzy_nonexistent_atom_111">>)
    ).

%%====================================================================
%% existing_atom_or_undefined/1 (charlist)
%%====================================================================

existing_atom_or_undefined_list_known_test() ->
    ?assertEqual(lists, beamtalk_repl_loader_activate:existing_atom_or_undefined("lists")).

existing_atom_or_undefined_list_unknown_test() ->
    ?assertEqual(
        undefined,
        beamtalk_repl_loader_activate:existing_atom_or_undefined("xyzzy_nonexistent_atom_222")
    ).

%%====================================================================
%% safe_atom_result/1
%%====================================================================

safe_atom_result_ok_test() ->
    ?assertEqual({true, lists}, beamtalk_repl_loader_support:safe_atom_result({ok, lists})).

safe_atom_result_error_test() ->
    ?assertEqual(false, beamtalk_repl_loader_support:safe_atom_result({error, badarg})).

%%====================================================================
%% register_class_module/1
%%====================================================================

register_class_module_no_function_exported_test() ->
    %% lists module has no register_class/0 → ok
    ?assertEqual(ok, beamtalk_repl_loader_activate:register_class_module(lists)).

register_class_module_empty_classes_test() ->
    ?assertEqual(ok, beamtalk_repl_loader_activate:register_class_module(some_nonexistent_module)).

%%====================================================================
%% register_class/0 failure (BT-5015)
%%====================================================================

%% Compile and load a throwaway module (no `on_load`) whose `register_class/0`
%% is `Body`, so `activate_module/2`'s own registration call is what fails.
load_registering_module(Name, Body) ->
    Src =
        "-module(" ++ atom_to_list(Name) ++
            ").\n-export([register_class/0]).\n"
            "register_class() -> " ++ Body ++ ".\n",
    {ok, Toks, _} = erl_scan:string(Src),
    Forms = [
        begin
            {ok, F} = erl_parse:parse_form(T),
            F
        end
     || T <- split_forms(Toks)
    ],
    {ok, Name, Bin} = compile:forms(Forms),
    {module, Name} = code:load_binary(Name, atom_to_list(Name) ++ ".erl", Bin),
    Name.

split_forms(Toks) ->
    {Form, Rest} = lists:splitwith(fun(T) -> element(1, T) =/= dot end, Toks),
    case Rest of
        [] -> [];
        [Dot | More] -> [Form ++ [Dot] | split_forms(More)]
    end.

activate_module_register_class_raises_returns_error_test_() ->
    {setup,
        fun() ->
            ok = meck:new(beamtalk_workspace_meta, [non_strict]),
            ok = meck:expect(beamtalk_workspace_meta, register_module, fun(_, _) -> ok end),
            ok = meck:expect(beamtalk_workspace_meta, update_activity, fun() -> ok end),
            load_registering_module(bt5015_raises, "erlang:error(bad_superclass)")
        end,
        fun(Mod) ->
            meck:unload(beamtalk_workspace_meta),
            code:purge(Mod),
            code:delete(Mod)
        end,
        fun(Mod) ->
            fun() ->
                {error, Err} = beamtalk_repl_loader_activate:activate_module(Mod, []),
                ?assertMatch(#beamtalk_error{kind = registration_error}, Err),
                %% The failed class must not go on to be registered as loaded.
                ?assertNot(meck:called(beamtalk_workspace_meta, register_module, '_')),
                ?assertNot(meck:called(beamtalk_workspace_meta, update_activity, '_'))
            end
        end}.

register_class_module_error_return_is_registration_error_test_() ->
    {setup, fun() -> load_registering_module(bt5015_errret, "{error, name_collision}") end,
        fun(Mod) ->
            code:purge(Mod),
            code:delete(Mod)
        end,
        fun(Mod) ->
            fun() ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = registration_error}},
                    beamtalk_repl_loader_activate:register_class_module(Mod)
                )
            end
        end}.

register_class_module_ok_test_() ->
    {setup, fun() -> load_registering_module(bt5015_ok, "ok") end,
        fun(Mod) ->
            code:purge(Mod),
            code:delete(Mod)
        end,
        fun(Mod) ->
            fun() ->
                ?assertEqual(ok, beamtalk_repl_loader_activate:register_class_module(Mod))
            end
        end}.

%%====================================================================
%% trigger_hot_reload/2
%%====================================================================

trigger_hot_reload_empty_test() ->
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, [])).

trigger_hot_reload_unknown_class_binary_test() ->
    Classes = [#{name => <<"xyzzy_nonexistent_class_88881">>}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

trigger_hot_reload_unknown_class_list_test() ->
    Classes = [#{name => "xyzzy_nonexistent_class_88882"}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

trigger_hot_reload_unknown_class_atom_test() ->
    Classes = [#{name => xyzzy_nonexistent_class_88883}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

trigger_hot_reload_undefined_name_test() ->
    Classes = [#{name => undefined}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

trigger_hot_reload_no_name_key_test() ->
    Classes = [#{}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

trigger_hot_reload_multiple_classes_test() ->
    Classes = [
        #{name => <<"xyzzy_class_a_1">>},
        #{name => "xyzzy_class_b_1"},
        #{}
    ],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

%%====================================================================
%% activate_module/2
%%====================================================================

activate_module_existing_module_test() ->
    %% lists has no register_class/0, no hot reload needed — should complete ok
    ?assertEqual(ok, beamtalk_repl_loader_activate:activate_module(lists, [])).

%%====================================================================
%% handle_load/3 — error paths
%%====================================================================

handle_load_not_found_test() ->
    State = beamtalk_repl_state:new(),
    ?assertMatch(
        {error, {file_not_found, _}, _},
        beamtalk_repl_loader:handle_load(
            "/nonexistent/x.bt", State, beamtalk_repl_compiler:build_class_indexes()
        )
    ).

handle_load_directory_test() ->
    State = beamtalk_repl_state:new(),
    ?assertMatch(
        {error, {read_error, _}, _},
        beamtalk_repl_loader:handle_load(
            beamtalk_test_fs:base_dir(), State, beamtalk_repl_compiler:build_class_indexes()
        )
    ).

handle_load_compile_error_test() ->
    UniqueId = beamtalk_test_unique:id(),
    TempFile = filename:join(
        beamtalk_test_fs:base_dir(), io_lib:format("loader_test_~s.bt", [UniqueId])
    ),
    ok = file:write_file(TempFile, <<"invalid syntax @@@">>),
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:handle_load(
        TempFile, State, beamtalk_repl_compiler:build_class_indexes()
    ),
    file:delete(TempFile),
    ?assertMatch({error, {compile_error, _}, _}, Result).

%%====================================================================
%% handle_load/3 — error paths (no compiler/runtime needed)
%%====================================================================

handle_load_3_not_found_test() ->
    State = beamtalk_repl_state:new(),
    ?assertMatch(
        {error, {file_not_found, _}, _},
        beamtalk_repl_loader:handle_load("/nonexistent/y.bt", State, #{})
    ).

handle_load_3_directory_test() ->
    State = beamtalk_repl_state:new(),
    ?assertMatch(
        {error, {read_error, _}, _},
        beamtalk_repl_loader:handle_load(beamtalk_test_fs:base_dir(), State, #{})
    ).

handle_load_3_compile_error_test() ->
    UniqueId = beamtalk_test_unique:id(),
    TempFile = filename:join(
        beamtalk_test_fs:base_dir(), io_lib:format("loader_h3_~s.bt", [UniqueId])
    ),
    ok = file:write_file(TempFile, <<"invalid syntax @@@">>),
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:handle_load(TempFile, State, #{}),
    file:delete(TempFile),
    ?assertMatch({error, _, _}, Result).

%%====================================================================
%% handle_load_source/3 — error path
%%====================================================================

handle_load_source_compile_error_test() ->
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:handle_load_source(
        <<"invalid @@@ syntax">>, "inline-bad", State
    ),
    ?assertMatch({error, _, _}, Result).

%%====================================================================
%% reload_class_file/1,2 — error paths
%%====================================================================

reload_class_file_not_found_test() ->
    ?assertEqual(
        {error, {file_not_found, "/nonexistent/x.bt"}},
        beamtalk_repl_loader_reload:reload_class_file("/nonexistent/x.bt")
    ).

reload_class_file_2_not_found_test() ->
    ?assertEqual(
        {error, {file_not_found, "/nonexistent/x.bt"}},
        beamtalk_repl_loader_reload:reload_class_file("/nonexistent/x.bt", 'MyClass')
    ).

reload_class_file_directory_test() ->
    ?assertMatch(
        {error, {read_error, _}},
        beamtalk_repl_loader_reload:reload_class_file(beamtalk_test_fs:base_dir())
    ).

reload_class_file_compile_error_test() ->
    UniqueId = beamtalk_test_unique:id(),
    TempFile = filename:join(
        beamtalk_test_fs:base_dir(), io_lib:format("loader_reload_~s.bt", [UniqueId])
    ),
    ok = file:write_file(TempFile, <<"invalid @@@ syntax">>),
    Result = beamtalk_repl_loader_reload:reload_class_file(TempFile),
    file:delete(TempFile),
    ?assertMatch({error, _}, Result).

%%====================================================================
%% compute_package_module_name/1
%%====================================================================

compute_package_module_name_no_metadata_test() ->
    %% Without workspace_meta, returns undefined so the compiler port
    %% derives the module name from the class name.  This preserves hot
    %% reload semantics: hot_counter.bt and hot_counter_v2.bt both define
    %% HotCounter → same module bt@hot_counter.
    Result = beamtalk_repl_loader_reload:compute_package_module_name("/some/path/src/Foo.bt"),
    ?assertEqual({ok, undefined}, Result).

compute_package_module_name_empty_path_test() ->
    %% A class with no backing file passes "" (protocol fan-out); it must not be
    %% named after the cwd. Holds with or without package metadata.
    ?assertEqual({ok, undefined}, beamtalk_repl_loader_reload:compute_package_module_name("")).

compute_package_module_name_no_metadata_camel_case_test() ->
    %% Same: no metadata → undefined (class-name-based naming).
    Result = beamtalk_repl_loader_reload:compute_package_module_name("/some/path/MyCounter.bt"),
    ?assertEqual({ok, undefined}, Result).

%%====================================================================
%% Session module state is derived, not copied (ADR 0157)
%%====================================================================

loader_support_has_no_session_module_state_test_() ->
    Exports = beamtalk_repl_loader_support:module_info(exports),
    [
        {atom_to_list(F), ?_assertNot(lists:member({F, A}, Exports))}
     || {F, A} <- [{maybe_add_loaded_module, 2}, {track_module_source, 3}]
    ].

%%====================================================================
%% store_file_class_sources/3
%%====================================================================

store_file_class_sources_single_test() ->
    State = beamtalk_repl_state:new(),
    Classes = [#{name => "MyClass", superclass => "Object"}],
    %% Source is written to workspace_meta (not started, so no-op); State returned unchanged.
    NewState = beamtalk_repl_loader:store_file_class_sources(
        Classes, "Object subclass: MyClass [\n]\n", State
    ),
    ?assertEqual(State, NewState).

store_file_class_sources_multiple_test() ->
    State = beamtalk_repl_state:new(),
    Classes = [#{name => "A", superclass => "Object"}, #{name => "B", superclass => "Object"}],
    NewState = beamtalk_repl_loader:store_file_class_sources(Classes, "source", State),
    ?assertEqual(State, NewState).

store_file_class_sources_empty_test() ->
    State = beamtalk_repl_state:new(),
    NewState = beamtalk_repl_loader:store_file_class_sources([], "source", State),
    ?assertEqual(State, NewState).

%%====================================================================
%% store_class_sources/4
%%====================================================================

store_class_sources_empty_classes_test() ->
    State = beamtalk_repl_state:new(),
    {Name, NewState} = beamtalk_repl_loader:store_class_sources([], my_fallback_mod, "expr", State),
    %% Falls back to module name as class name; State is unchanged (source goes to workspace_meta).
    ?assertEqual(<<"my_fallback_mod">>, Name),
    ?assertEqual(State, NewState).

store_class_sources_with_classes_binary_name_test() ->
    State = beamtalk_repl_state:new(),
    Classes = [#{name => <<"Counter">>, superclass => <<"Object">>}],
    {Name, NewState} = beamtalk_repl_loader:store_class_sources(Classes, some_mod, "expr", State),
    ?assertEqual(<<"Counter">>, Name),
    ?assertEqual(State, NewState).

store_class_sources_with_classes_list_name_test() ->
    State = beamtalk_repl_state:new(),
    Classes = [#{name => "MyActor", superclass => "Actor"}],
    {Name, NewState} = beamtalk_repl_loader:store_class_sources(Classes, some_mod, "expr", State),
    ?assertEqual(<<"MyActor">>, Name),
    ?assertEqual(State, NewState).

%%====================================================================
%% is_path_inside/2 (ADR 0082 Phase 1)
%%====================================================================

is_path_inside_direct_child_test() ->
    ?assert(beamtalk_workspace_file:path_inside("/proj", "/proj/src/Counter.bt")).

is_path_inside_root_itself_test() ->
    ?assert(beamtalk_workspace_file:path_inside("/proj", "/proj")).

is_path_inside_sibling_prefix_not_inside_test() ->
    %% "/proj-other" must NOT count as inside "/proj" — component-wise prefix,
    %% not a raw string prefix.
    ?assertNot(beamtalk_workspace_file:path_inside("/proj", "/proj-other/src/X.bt")).

is_path_inside_outside_tree_test() ->
    ?assertNot(beamtalk_workspace_file:path_inside("/proj", "/elsewhere/X.bt")).

%%====================================================================
%% method_source_binary/1 (ADR 0082 Phase 1)
%%====================================================================

method_source_binary_prefers_method_source_test() ->
    Info = #{method_source => <<"increment => 1">>, expression => <<"Counter >> increment => 1">>},
    ?assertEqual(
        <<"increment => 1">>, beamtalk_repl_loader_changelog_entries:method_source_binary(Info)
    ).

method_source_binary_accepts_list_test() ->
    Info = #{method_source => "doubled => 2"},
    ?assertEqual(
        <<"doubled => 2">>, beamtalk_repl_loader_changelog_entries:method_source_binary(Info)
    ).

method_source_binary_falls_back_to_expression_test() ->
    Info = #{expression => <<"Counter >> noop => self">>},
    ?assertEqual(
        <<"Counter >> noop => self">>,
        beamtalk_repl_loader_changelog_entries:method_source_binary(Info)
    ).

method_source_binary_empty_when_absent_test() ->
    ?assertEqual(<<>>, beamtalk_repl_loader_changelog_entries:method_source_binary(#{})).

%%====================================================================
%% patch_side/1 (ADR 0082 Phase 1)
%%====================================================================

patch_side_instance_test() ->
    ?assertEqual(instance, beamtalk_repl_loader_changelog_entries:patch_side(false)).

patch_side_class_test() ->
    ?assertEqual(class, beamtalk_repl_loader_changelog_entries:patch_side(true)).

%%====================================================================
%% span_error_entry/3 (ADR 0082 Phase 1)
%%====================================================================

span_error_entry_other_error_downgrades_test() ->
    %% A genuine resolution failure (ambiguous, port down) downgrades to
    %% memory-only with a reason. The brand-new-method (`selector_not_found')
    %% case no longer routes here — it is handled by new_method_entry/3.
    Base = #{class => <<"Counter">>},
    Entry = beamtalk_repl_loader_changelog_entries:span_error_entry(
        Base, <<"src/counter.bt">>, ambiguous
    ),
    ?assertEqual(false, maps:get(flushable, Entry)),
    ?assertEqual(<<"span_unresolved:ambiguous">>, maps:get(not_flushable_reason, Entry)).

%%====================================================================
%% sibling_method_indent/1
%%
%% Pure base-indent derivation: the leading whitespace of the first indented,
%% non-comment, non-blank line of the class body — the sibling-method step a
%% brand-new method is reshaped to before flush appends it.
%%====================================================================

sibling_method_indent_two_space_member_test() ->
    %% A 2-space-indented method/field is the typical stdlib convention.
    Disk = <<"Object subclass: Counter\n  value => 0\n  step => 1\n">>,
    ?assertEqual(<<"  ">>, beamtalk_repl_loader_changelog_entries:sibling_method_indent(Disk)).

sibling_method_indent_skips_leading_comments_test() ->
    %% Doc/line comments above the first member do not set the indentation step;
    %% the first indented *member* line does.
    Disk = <<
        "Object subclass: Counter\n"
        "  /// A counter.\n"
        "  value => 0\n"
    >>,
    %% The comment line is itself indented 2 spaces, so the step is still 2 —
    %% but the helper must reach a member line, not stop on the class header.
    ?assertEqual(<<"  ">>, beamtalk_repl_loader_changelog_entries:sibling_method_indent(Disk)).

sibling_method_indent_four_space_member_test() ->
    %% A non-standard 4-space body is honoured (we copy the sibling, not a
    %% hard-coded 2).
    Disk = <<"Object subclass: Counter\n    value => 0\n">>,
    ?assertEqual(<<"    ">>, beamtalk_repl_loader_changelog_entries:sibling_method_indent(Disk)).

sibling_method_indent_empty_body_falls_back_test() ->
    %% A class with no indented member yet falls back to the 2-space default.
    Disk = <<"Object subclass: Counter\n">>,
    ?assertEqual(<<"  ">>, beamtalk_repl_loader_changelog_entries:sibling_method_indent(Disk)).

sibling_method_indent_skips_unindented_comment_test() ->
    %% A column-0 line comment is not a member; the indented member below it sets
    %% the step.
    Disk = <<"// header\nObject subclass: Counter\n  value => 0\n">>,
    ?assertEqual(<<"  ">>, beamtalk_repl_loader_changelog_entries:sibling_method_indent(Disk)).

%%====================================================================
%% declared_class_name/1 (ADR 0082 Phase 1)
%%====================================================================

declared_class_name_single_class_test() ->
    Classes = [#{name => "Greeter", superclass => "Object"}],
    ?assertEqual({ok, <<"Greeter">>}, beamtalk_repl_loader_newclass:declared_class_name(Classes)).

declared_class_name_no_class_is_error_test() ->
    {error, Err} = beamtalk_repl_loader_newclass:declared_class_name([]),
    ?assertEqual(no_class_declared, Err#beamtalk_error.kind),
    ?assertEqual('newClass:at:', Err#beamtalk_error.selector).

declared_class_name_multiple_classes_is_error_test() ->
    %% One class per file (ADR 0040): a source with two classes is rejected, and
    %% the message names both so the user knows what to split.
    Classes = [
        #{name => "Foo", superclass => "Object"},
        #{name => "Bar", superclass => "Object"}
    ],
    {error, Err} = beamtalk_repl_loader_newclass:declared_class_name(Classes),
    ?assertEqual(multiple_classes_declared, Err#beamtalk_error.kind),
    Msg = Err#beamtalk_error.message,
    ?assertNotEqual(nomatch, binary:match(element(2, Msg), <<"Foo">>)),
    ?assertNotEqual(nomatch, binary:match(element(2, Msg), <<"Bar">>)).

%%====================================================================
%% validate_new_class/3 (ADR 0082 Phase 1)
%%====================================================================

validate_new_class_matching_name_not_loaded_ok_test() ->
    %% Declared name == basename(path) and not already loaded → ok.
    ?assertEqual(
        ok,
        beamtalk_repl_loader_newclass:validate_new_class(<<"Greeter">>, "src/greeter.bt", false)
    ).

validate_new_class_name_mismatch_is_error_test() ->
    %% (c) declared class name must match the path basename.
    {error, Err} = beamtalk_repl_loader_newclass:validate_new_class(
        <<"Greeter">>, "src/welcomer.bt", false
    ),
    ?assertEqual(class_name_mismatch, Err#beamtalk_error.kind),
    ?assertEqual('newClass:at:', Err#beamtalk_error.selector),
    Msg = Err#beamtalk_error.message,
    ?assertNotEqual(nomatch, binary:match(element(2, Msg), <<"Greeter">>)),
    ?assertNotEqual(nomatch, binary:match(element(2, Msg), <<"welcomer">>)).

validate_new_class_already_loaded_is_error_test() ->
    %% (d) a class of that name is already loaded → error even when the basename
    %% matches.
    {error, Err} = beamtalk_repl_loader_newclass:validate_new_class(
        <<"Greeter">>, "src/greeter.bt", true
    ),
    ?assertEqual(class_already_loaded, Err#beamtalk_error.kind),
    ?assertEqual('newClass:at:', Err#beamtalk_error.selector).

validate_new_class_name_mismatch_takes_precedence_over_loaded_test() ->
    %% Name mismatch is checked before the loaded check, so a mismatched name
    %% surfaces the mismatch error regardless of load state.
    {error, Err} = beamtalk_repl_loader_newclass:validate_new_class(
        <<"Greeter">>, "src/other.bt", true
    ),
    ?assertEqual(class_name_mismatch, Err#beamtalk_error.kind).

%% Any existing filesystem entry (regular file *or* directory) at the target
%% path must be reported as target_exists; otherwise newClass:at: would log a
%% durable ChangeEntry that later fails to flush with eisdir.
validate_target_path_existing_directory_is_target_exists_test() ->
    Tmp = unicode:characters_to_list(element(2, beamtalk_file:'tempDirectory'())),
    Dir =
        Tmp ++ "/bt_new_class_dir_test_" ++
            beamtalk_test_unique:id(),
    ok = file:make_dir(Dir),
    try
        {error, Err} = beamtalk_repl_loader_newclass:validate_target_path(Dir),
        ?assertEqual(target_exists, Err#beamtalk_error.kind),
        ?assertEqual('newClass:at:', Err#beamtalk_error.selector)
    after
        file:del_dir(Dir)
    end.

%%====================================================================
%% new_class/2 type-error guard (pure — no runtime needed)
%%====================================================================

new_class_non_string_args_type_error_test() ->
    %% Neither argument is a String/list, so the catch-all clause raises a
    %% type_error #beamtalk_error{} without touching the filesystem or compiler.
    {error, Err} = beamtalk_repl_loader_newclass:new_class(42, 99),
    ?assertEqual(type_error, Err#beamtalk_error.kind),
    ?assertEqual('newClass:at:', Err#beamtalk_error.selector).

%%====================================================================
%% method_source_binary/1 — list expression fallback (pure)
%%====================================================================

method_source_binary_falls_back_to_list_expression_test() ->
    %% No method_source key; expression is a string (list) — converted to binary.
    Info = #{expression => "Counter >> tick => self"},
    ?assertEqual(
        <<"Counter >> tick => self">>,
        beamtalk_repl_loader_changelog_entries:method_source_binary(Info)
    ).

%%====================================================================
%% Integration fixture: real compile + load + activate
%%
%% Starts the beamtalk_compiler port backend and the beamtalk_runtime
%% application (class registry) so the full success paths of handle_load,
%% handle_load_source, load_class_module, reload_class_file,
%% reload_method_definition and new_class can be exercised end-to-end.
%%====================================================================

loader_setup() ->
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Tmp = unicode:characters_to_list(element(2, beamtalk_file:'tempDirectory'())),
    Proj = Tmp ++ "/bt_loader_proj_" ++ beamtalk_test_unique:id(),
    ok = file:make_dir(Proj),
    %% Remember the classes alive now; teardown stops what the tests loaded.
    persistent_term:put({?MODULE, classes_before, Proj}, live_class_names()),
    %% A recorded root package (BT-3651: the launcher-set `root_package` env
    %% workspace_meta reads at init) exercises compute_package_module_name/1's
    %% package-qualified branch. The beamtalk.toml is still read by the loader's
    %% own source-index code.
    application:set_env(beamtalk_runtime, root_package, <<"loaderpkg">>),
    ok = file:write_file(
        filename:join(Proj, "beamtalk.toml"),
        <<"[package]\nname = \"loaderpkg\"\n">>
    ),
    %% A workspace_meta with a real project_path makes classify_source_file/1
    %% treat files under Proj as flushable (in-project).
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"loader_test_ws">>,
        project_path => list_to_binary(Proj),
        created_at => erlang:system_time(second)
    }),
    %% A live ChangeLog server lets do_emit_change_entry / emit_new_class_entry
    %% append successfully instead of taking only their best-effort catch path.
    beamtalk_test_boot:ensure_server(beamtalk_workspace_changelog, [
        #{workspace_id => <<"loader_test_ws">>}
    ]),
    %% BT-5923: the install jobs run under their own supervisor, as in a workspace.
    beamtalk_test_boot:ensure_server(beamtalk_workspace_install_job_sup),
    %% BT-5952: method save and remove queue in the single-writer executor.
    beamtalk_test_boot:ensure_server(beamtalk_workspace_edit_executor),
    %% ADR 0105 Phase 1: a live signature-generation store lets
    %% capture_signature_generation/1 actually record into the store instead
    %% of taking only its best-effort catch path (`noproc`).
    beamtalk_test_boot:ensure_server(beamtalk_workspace_signature_store),
    Proj.

loader_teardown(Proj) ->
    application:unset_env(beamtalk_runtime, root_package),
    stop_classes_loaded_since(Proj),
    %% Stop the singleton servers this fixture started so later test modules
    %% (e.g. beamtalk_workspace_changelog_tests, which start_link their own
    %% registered server with a {ok, Pid} match) see a clean slate.
    beamtalk_test_proc:stop_registered(beamtalk_workspace_changelog),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_signature_store),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    %% Stop the compiler app so later test modules in the shared EUnit node see
    %% the baseline "compiler not running" state (noproc error-path tests in
    %% beamtalk_repl_eval_tests depend on it).
    _ = application:stop(beamtalk_compiler),
    %% Best-effort recursive cleanup of the temp project directory.
    beamtalk_test_fs:rm_rf(Proj),
    ok.

live_class_names() ->
    [Name || {Name, _Module, _Pid} <- beamtalk_class_registry:live_class_entries()].

%% The tests load many uniquely named classes (and protocols); left running they
%% stay registered with their xref rows and show up in later modules' global
%% scans, e.g. as implementors of #bar (BT-4962).
stop_classes_loaded_since(Proj) ->
    Before = persistent_term:get({?MODULE, classes_before, Proj}, undefined),
    _ = persistent_term:erase({?MODULE, classes_before, Proj}),
    case Before of
        undefined ->
            ok;
        _ ->
            lists:foreach(
                fun(Name) ->
                    beamtalk_test_class:stop_graceful(Name),
                    ok = beamtalk_xref:purge_class(Name)
                end,
                live_class_names() -- Before
            )
    end.

%% Write a .bt file inside the project src dir and return its absolute path.
write_bt(Proj, Name, Source) ->
    Path = filename:join(Proj, Name),
    ok = file:write_file(Path, Source),
    Path.

%% Write a .bt file under <Proj>/<SubDir>/ so it gets a package-qualified module
%% name (`bt@loaderpkg@<mod>' for src/, `bt@loaderpkg@test@<mod>' for test/).
write_bt_under(Proj, SubDir, Name, Source) ->
    Dir = filename:join(Proj, SubDir),
    ok = filelib:ensure_dir(filename:join(Dir, "anchor")),
    Path = filename:join(Dir, Name),
    ok = file:write_file(Path, Source),
    Path.

%% The BEAM module a class is currently registered to (what a patch must keep).
current_module_of(ClassName) ->
    Pid = beamtalk_class_registry:whereis_class(ClassName),
    ?assert(is_pid(Pid)),
    beamtalk_object_class:module_name(Pid).

%% The live `__source__' of a method, as the IDE reads it back after a save
%% (same channel `browse_method_source' uses: a `{method, Selector}' class call).
stored_method_source(ClassName, Selector) ->
    Pid = beamtalk_class_registry:whereis_class(ClassName),
    ?assert(is_pid(Pid)),
    #{'__source__' := Src} = gen_server:call(Pid, {method, Selector}, 5000),
    Src.

t_install_method_keeps_package_and_source(_Proj) ->
    Proj = live_project_dir(),
    %% Patching a method must NOT drop the class's
    %% package-qualified module name or its on-disk source attribution — that
    %% degradation is what broke flush/revert (a project class became a
    %% stem-named, source-less `bt@<mod>').
    Path = write_bt_under(
        Proj,
        "src",
        "InstallPkg.bt",
        <<"Actor subclass: InstallPkg\n  state: v = 1\n\n  value -> Integer =>\n    self.v\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% Fresh load → package-qualified module WITH a beamtalk_source attribute.
    Mod0 = current_module_of('InstallPkg'),
    ?assertEqual('bt@loaderpkg@install_pkg', Mod0),
    ?assert(is_binary(beamtalk_reflection:source_file_from_module(Mod0))),
    %% Patch a new method via the structured install path.
    Result = beamtalk_repl_loader_methods:install_method(
        <<"InstallPkg">>,
        <<"doubled">>,
        <<"doubled -> Integer =>\n  self.v * 2">>,
        durable,
        <<"test">>,
        human,
        [],
        State1
    ),
    ?assertMatch({ok, _, _, _, _}, Result),
    %% Module name AND source attribution are PRESERVED across the patch.
    Mod1 = current_module_of('InstallPkg'),
    ?assertEqual('bt@loaderpkg@install_pkg', Mod1),
    ?assert(is_binary(beamtalk_reflection:source_file_from_module(Mod1))).

t_install_method_preserves_comments(_Proj) ->
    Proj = live_project_dir(),
    %% A method's multi-line `///' doc block must survive the save AND repeated
    %% saves (idempotent). A leading `// --- … ---' section banner is *dropped*:
    %% it is inter-method file structure, not part of the method's byte span, so
    %% the per-method stored source excludes it. The banner stays in the
    %% file because flush splices only the method's span, never the lines above it.
    Path = write_bt_under(
        Proj,
        "src",
        "InstallDoc.bt",
        <<"Actor subclass: InstallDoc\n  state: v = 1\n\n  value -> Integer =>\n    self.v\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    MethodSrc =
        <<
            "// --- Section ---\n\n/// First doc line.\n/// Second doc line.\n"
            "bumped -> Integer =>\n  self.v + 1"
        >>,
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"InstallDoc">>, <<"bumped">>, MethodSrc, durable, <<"test">>, human, [], State1
        )
    ),
    Src1 = stored_method_source('InstallDoc', bumped),
    %% The leading `//' banner is dropped from the per-method source...
    ?assertEqual(nomatch, binary:match(Src1, <<"// --- Section ---">>)),
    %% ...while the `///' doc block is preserved.
    ?assert(binary:match(Src1, <<"/// First doc line.">>) =/= nomatch),
    ?assert(binary:match(Src1, <<"/// Second doc line.">>) =/= nomatch),
    %% Save again (feeding back the stored source). Source stays byte-stable —
    %% no per-save erosion of the doc block.
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"InstallDoc">>, <<"bumped">>, Src1, durable, <<"test">>, human, [], State1
        )
    ),
    Src2 = stored_method_source('InstallDoc', bumped),
    ?assertEqual(Src1, Src2).

%% ADR 0105 Phase 1: a save through the real structured install path
%% (compile_method -> load_recompiled_method -> capture_signature_generation)
%% must land a correctly-typed signature in the store — not just the direct
%% beamtalk_workspace_signature_store:capture/4 API tested in isolation in
%% beamtalk_workspace_signature_store_tests.erl. This is the plumbing test: a
%% dropped/misspelled key anywhere in the return_type/param_types forwarding
%% chain (compiler port -> compiler_server -> repl_compiler -> repl_loader)
%% would otherwise collapse silently to the "Dynamic"/[] degenerate signature.
t_install_method_records_signature(_Proj) ->
    Proj = live_project_dir(),
    Path = write_bt_under(
        Proj,
        "src",
        "SignatureCapture.bt",
        <<"Actor subclass: SignatureCapture\n  state: v = 1\n\n  value -> Integer =>\n    self.v\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"SignatureCapture">>,
            <<"describe:">>,
            <<"describe: n :: Integer -> String =>\n  \"x\"">>,
            durable,
            <<"test">>,
            human,
            [],
            State1
        )
    ),
    Signature = beamtalk_workspace_signature_store:previous(
        <<"SignatureCapture">>, <<"describe:">>, instance
    ),
    ?assertEqual(
        #{return_type => <<"String">>, param_types => [<<"Integer">>]}, Signature
    ).

%% Two successive saves to the same method must chain: the second save's
%% "previous" is the first save's signature, not undefined/generation 0 — the
%% core ADR 0105 generation-handling guarantee, exercised end-to-end.
t_install_method_chains_signature_generations(_Proj) ->
    Proj = live_project_dir(),
    Path = write_bt_under(
        Proj,
        "src",
        "SignatureChain.bt",
        <<"Actor subclass: SignatureChain\n  state: v = 1\n\n  value -> Integer =>\n    self.v\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"SignatureChain">>,
            <<"getValue">>,
            <<"getValue -> Integer =>\n  self.v">>,
            durable,
            <<"test">>,
            human,
            [],
            State1
        )
    ),
    Gen1 = beamtalk_workspace_signature_store:previous(
        <<"SignatureChain">>, <<"getValue">>, instance
    ),
    ?assertEqual(#{return_type => <<"Integer">>, param_types => []}, Gen1),
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"SignatureChain">>,
            <<"getValue">>,
            <<"getValue -> String =>\n  \"x\"">>,
            durable,
            <<"test">>,
            human,
            [],
            State1
        )
    ),
    %% The store's "previous" now reflects generation 2 (the just-installed
    %% String-returning body) — proving generation 1's Integer signature was
    %% correctly recorded and chained through, not left as generation 0/undefined.
    Gen2 = beamtalk_workspace_signature_store:previous(
        <<"SignatureChain">>, <<"getValue">>, instance
    ),
    ?assertEqual(#{return_type => <<"String">>, param_types => []}, Gen2),
    ?assertNotEqual(Gen1, Gen2).

%% `browse-method-source`'s `disk_differs` re-reads the on-disk class
%% file *live* each browse, so an out-of-band rewrite (an external editor, or
%% another session flushing) is detected even though the image body is
%% unchanged. A diff against only the load-time `workspace_meta` snapshot
%% would stay `false` here — the snapshot still matches the image body.
t_disk_differs_reflects_live_disk(_Proj) ->
    Proj = live_project_dir(),
    Path = write_bt_under(
        Proj,
        "src",
        "DiskDiff.bt",
        <<"Actor subclass: DiskDiff\n  state: v = 1\n\n  value -> Integer => self.v\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% A fresh file load gives the module a `beamtalk_source` attribute, which is
    %% how `disk_differs` finds the file to re-read.
    ?assert(is_binary(beamtalk_reflection:source_file_from_module(current_module_of('DiskDiff')))),
    %% (1) Image == disk: the live method body appears verbatim on disk → not
    %% diverged. Capture the image body the diff compares against.
    Value0 = browse_method_value('DiskDiff'),
    ImageSource = maps:get(<<"source">>, Value0),
    ?assert(is_binary(ImageSource)),
    ?assertEqual(false, maps:get(<<"disk_differs">>, Value0)),
    {ok, OnDisk0} = file:read_file(Path),
    ?assertNotEqual(nomatch, binary:match(OnDisk0, ImageSource)),
    %% (2) Rewrite the file out-of-band (no reload): the image body is now absent
    %% from disk. A live re-read must report divergence; the load-time snapshot
    %% (unchanged) would not.
    NewFile = <<"Actor subclass: DiskDiff\n  state: v = 1\n\n  value -> Integer => self.w\n">>,
    ?assertEqual(nomatch, binary:match(NewFile, ImageSource)),
    ok = file:write_file(Path, NewFile),
    Value1 = browse_method_value('DiskDiff'),
    ?assertEqual(true, maps:get(<<"disk_differs">>, Value1)).

%% browse-method-source for the instance `value' selector, term form (the same
%% path the System Browser drives). `Msg' is unused by this op.
browse_method_value(Class) ->
    {value, V} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-method-source">>,
        #{
            <<"class">> => atom_to_binary(Class, utf8),
            <<"side">> => <<"instance">>,
            <<"selector">> => <<"value">>
        },
        {protocol_msg, <<"browse">>, <<"t1">>, <<"s1">>, #{}},
        self()
    ),
    V.

%% BT-5415: several MCP sessions `save_method` one class at once. Each save
%% reads the class source, compiles the merged class and loads its module, so
%% two overlapping saves used to race: the second `code:load_binary/3` failed
%% with `not_purged`, or the later install recompiled a source without the
%% earlier save's method and silently dropped it. Every save that answers ok
%% must be live and in the stored class source afterwards.
t_install_method_concurrent_writers(_Proj) ->
    Proj = live_project_dir(),
    Path = write_bt_under(
        Proj,
        "src",
        "InstallRace.bt",
        <<"Actor subclass: InstallRace\n  state: v = 1\n\n  base -> Integer =>\n    0\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    Writers = 5,
    Per = 6,
    Parent = self(),
    Install = fun(Sel, Body) ->
        beamtalk_repl_loader_methods:install_method(
            <<"InstallRace">>, Sel, Body, durable, <<"test">>, human, [], State1
        )
    end,
    Pids = [
        spawn_link(fun() ->
            Own = [
                {Sel, Install(Sel, <<Sel/binary, " => ", (integer_to_binary(K * 100 + I))/binary>>)}
             || I <- lists:seq(1, Per),
                Sel <- [<<"s", (integer_to_binary(K))/binary, "m", (integer_to_binary(I))/binary>>]
            ],
            Shared =
                {<<"shared">>,
                    Install(<<"shared">>, <<"shared => ", (integer_to_binary(K))/binary>>)},
            Parent ! {self(), [Shared | Own]}
        end)
     || K <- lists:seq(1, Writers)
    ],
    Results = lists:append([
        receive
            {P, R} -> R
        after 110000 -> error({writer_timeout, P})
        end
     || P <- Pids
    ]),
    Failed = [{Sel, R} || {Sel, R} <- Results, element(1, R) =/= ok],
    ?assertEqual([], Failed),
    Source = unicode:characters_to_binary(
        beamtalk_workspace_meta:get_class_source(<<"InstallRace">>)
    ),
    Missing = [
        Sel
     || {Sel, _} <- Results,
        Sel =/= <<"shared">>,
        binary:match(Source, <<Sel/binary, " =>">>) =:= nomatch
    ],
    ?assertEqual([], Missing),
    Pid = beamtalk_class_registry:whereis_class('InstallRace'),
    NotLive = [
        Sel
     || {Sel, _} <- Results,
        not is_map(gen_server:call(Pid, {method, binary_to_atom(Sel, utf8)}, 5000))
    ],
    ?assertEqual([], NotLive).

%%% ---------------------------------------------------------------------------
%%% BT-5724: install paths racing a method save
%%% ---------------------------------------------------------------------------

%% A file load of a class while a method save of it is between reading the
%% stored source and loading the merged class. Without the single writer the file load
%% ran in that window, then the save loaded the older merged source over it:
%% the file's `fromFile` was lost. Serialised, the file load runs after the
%% save and the file's content wins, in the image and in the stored source.
t_file_load_vs_save_method() ->
    {Path, State} = load_race_class("LoadRace"),
    ok = file:write_file(Path, race_source("LoadRace", <<"  fromFile -> Integer =>\n    7\n">>)),
    {Saved, Loaded} = race(
        beamtalk_repl_loader_support,
        load_binary_scoped,
        <<"LoadRace">>,
        fun() -> save_race_method(<<"LoadRace">>, State) end,
        fun() ->
            beamtalk_repl_loader:handle_load(
                Path, State, beamtalk_repl_compiler:build_class_indexes()
            )
        end
    ),
    ?assertMatch({ok, _, _, _, _}, Saved),
    ?assertMatch({ok, _, _}, Loaded),
    assert_has_method('LoadRace', <<"LoadRace">>, fromFile).

%% Same race with a stateless reload (`Workspace load:`, `reload-file`,
%% `:reload`, `:sync`): the reloaded file must win.
t_reload_vs_save_method() ->
    {Path, State} = load_race_class("ReloadRace"),
    ok = file:write_file(Path, race_source("ReloadRace", <<"  fromFile -> Integer =>\n    7\n">>)),
    {Saved, Reloaded} = race(
        beamtalk_repl_loader_support,
        load_binary_scoped,
        <<"ReloadRace">>,
        fun() -> save_race_method(<<"ReloadRace">>, State) end,
        fun() -> beamtalk_repl_loader_reload:reload_class_file(Path) end
    ),
    ?assertMatch({ok, _, _, _, _}, Saved),
    ?assertMatch({ok, _}, Reloaded),
    assert_has_method('ReloadRace', <<"ReloadRace">>, fromFile).

%% A rewrite (the install half of a rename or move) of a class while a method
%% save of it runs. Without the single writer the save landed between the rewrite's
%% snapshot and its install, and the rewrite failed as a stale snapshot.
%% Serialised, both land: the save merges into the rewritten source.
t_rewrite_vs_save_method() ->
    {_Path, State} = load_race_class("RewriteRace"),
    Source = unicode:characters_to_binary(
        beamtalk_workspace_meta:get_class_source(<<"RewriteRace">>)
    ),
    {Start, 1} = binary:match(Source, <<"0">>, [{scope, {byte_size(Source) - 3, 3}}]),
    Site = #{
        class => <<"RewriteRace">>,
        source_file => undefined,
        span => #{start => Start, 'end' => Start + 1},
        new_text => <<"5">>
    },
    {Rewritten, Saved} = race(
        beamtalk_repl_loader_reload,
        install_reload_result,
        <<"RewriteRace">>,
        fun() -> beamtalk_repl_loader_rewrite:rewrite_sites(undefined, [Site]) end,
        fun() -> save_race_method(<<"RewriteRace">>, State) end
    ),
    ?assertMatch({ok, _}, Rewritten),
    ?assertMatch({ok, _, _, _, _}, Saved),
    Final = unicode:characters_to_binary(
        beamtalk_workspace_meta:get_class_source(<<"RewriteRace">>)
    ),
    ?assertNotEqual(nomatch, binary:match(Final, <<"saved =>">>)),
    ?assertNotEqual(nomatch, binary:match(Final, <<"=> 5\n">>)),
    assert_has_method('RewriteRace', <<"RewriteRace">>, saved).

%% Two reloads of one protocol, the first parked inside its install edit.
%% Both succeed, and the user ends up flattened from the protocol source that
%% is recorded last, never from the other one.
t_two_protocol_reloads(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt5724Proto" ++ N,
    UserName = "Bt5724ProtoUser" ++ N,
    Proto = fun(Text) ->
        list_to_binary(
            "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"" ++ Text ++ "\"\n"
        )
    end,
    ProtoPath = write_bt(Proj, ProtoName ++ ".bt", Proto("v0")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserPath = write_bt(
        Proj,
        UserName ++ ".bt",
        list_to_binary("Value subclass: " ++ UserName ++ "\n  uses: " ++ ProtoName ++ "\n")
    ),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    ok = file:write_file(ProtoPath, Proto("v1")),
    {First, Second} = race(
        beamtalk_repl_loader_support,
        load_binary_scoped,
        list_to_binary(ProtoName),
        fun() -> beamtalk_repl_loader_reload:reload_class_file(ProtoPath) end,
        fun() ->
            ok = file:write_file(ProtoPath, Proto("v2")),
            beamtalk_repl_loader_reload:reload_class_file(ProtoPath)
        end
    ),
    ?assertMatch({ok, _}, First),
    ?assertMatch({ok, _}, Second),
    Tracked = maps:get(list_to_binary(ProtoName), beamtalk_workspace_meta:all_protocol_sources()),
    UserGreet = stored_method_source(list_to_atom(UserName), greet),
    [Version] = [V || V <- [<<"v1">>, <<"v2">>], binary:match(UserGreet, V) =/= nomatch],
    ?assertNotEqual(nomatch, binary:match(unicode:characters_to_binary(Tracked), Version)).

%% A load that keeps finding old code (another load of its module racing it,
%% past every retry) fails with an error naming the class, the module and any
%% process still running the old code, not a bare `not_purged`; the user sees
%% it as is, not as "Failed to load bytecode".
t_not_purged_names_holders() ->
    Holder = self(),
    Error = beamtalk_repl_loader_support:not_purged_error(
        bt5724_mod, [#{name => "OldCodeHolder"}], [Holder]
    ),
    ?assertMatch(#beamtalk_error{kind = load_error}, Error),
    #beamtalk_error{message = Message, details = Details} = Error,
    Text = iolist_to_binary(io_lib:format("~p", [Message])),
    [
        ?assertNotEqual(nomatch, binary:match(Text, Part))
     || Part <- [<<"OldCodeHolder">>, <<"bt5724_mod">>, list_to_binary(pid_to_list(Holder))]
    ],
    ?assertEqual([Holder], maps:get(holders, Details)),
    ?assertEqual(Error, beamtalk_repl_errors:ensure_structured_error({load_error, Error})),
    NoHolders = beamtalk_repl_loader_support:not_purged_error(bt5724_mod, [], []),
    ?assertEqual(
        nomatch,
        binary:match(
            iolist_to_binary(io_lib:format("~p", [NoHolders#beamtalk_error.message])), <<"process">>
        )
    ).

%%% ---------------------------------------------------------------------------
%%% BT-5743: removeFromSystem, a user's first load, a module gaining a class
%%% ---------------------------------------------------------------------------

%% `removeFromSystem` of a class while a method save of it is parked inside
%% its locked load. Without the single writer the removal ran in that window, then the
%% save loaded the class back and re-stored its source. Serialised, the save
%% finishes first and the removal then removes the class and its source.
t_remove_from_system_vs_save_method() ->
    {_Path, State} = load_race_class("RemoveRace"),
    ok = beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl),
    try
        {Saved, Removed} = race(
            beamtalk_repl_loader_support,
            load_binary_scoped,
            <<"RemoveRace">>,
            fun() -> save_race_method(<<"RemoveRace">>, State) end,
            fun() -> beamtalk_behaviour_intrinsics:classRemoveFromSystemByName('RemoveRace') end
        ),
        ?assertMatch({ok, _, _, _, _}, Saved),
        ?assertEqual(nil, Removed),
        ?assertEqual(undefined, beamtalk_class_registry:whereis_class('RemoveRace')),
        ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"RemoveRace">>))
    after
        beamtalk_workspace_callback:uninstall()
    end.

%% A user's first load compiles against protocol v0 and is parked after its
%% module loads but before its class registers (as a user of the protocol);
%% meanwhile the protocol is reloaded as v1. That reload's fan-out cannot see
%% the user, so without the re-check the user kept v0's provisions after the
%% protocol moved on to v1.
t_first_load_vs_protocol_reload(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt5743Proto" ++ N,
    UserName = "Bt5743ProtoUser" ++ N,
    Proto = fun(Text) ->
        list_to_binary(
            "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"" ++ Text ++ "\"\n"
        )
    end,
    ProtoPath = write_bt(Proj, ProtoName ++ ".bt", Proto("v0")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserPath = write_bt(
        Proj,
        UserName ++ ".bt",
        list_to_binary("Value subclass: " ++ UserName ++ "\n  uses: " ++ ProtoName ++ "\n")
    ),
    {Loaded, Reloaded} = race(
        beamtalk_repl_loader_activate,
        activate_module,
        list_to_binary(UserName),
        fun() ->
            beamtalk_repl_loader:handle_load(
                UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
            )
        end,
        fun() ->
            ok = file:write_file(ProtoPath, Proto("v1")),
            beamtalk_repl_loader_reload:reload_class_file(ProtoPath)
        end
    ),
    ?assertMatch({ok, _, _}, Loaded),
    ?assertMatch({ok, _}, Reloaded),
    UserGreet = stored_method_source(list_to_atom(UserName), greet),
    ?assertNotEqual(nomatch, binary:match(UserGreet, <<"v1">>)).

%% The review's trigger: protocol P v0 is loaded, and user U (`uses: P`,
%% `uses: Q`) is compiling when P is reloaded as v1, which provides `greet` as
%% Q already does: a clash, so U cannot be recompiled against v1. The reload
%% found no users and succeeded. U's load has already committed by its
%% re-check, so it must stay a successful load, with the module it loaded
%% tracked in the returned REPL state, not turn into an error that drops it.
t_first_load_recheck_clash_keeps_load(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5743ClashP" ++ N,
    QName = "Bt5743ClashQ" ++ N,
    UName = "Bt5743ClashUser" ++ N,
    Protocol = fun(Name, Body) ->
        list_to_binary("Protocol define: " ++ Name ++ "\n" ++ Body)
    end,
    PPath = write_bt(Proj, PName ++ ".bt", Protocol(PName, "  hello -> String => \"v0\"\n")),
    QPath = write_bt(Proj, QName ++ ".bt", Protocol(QName, "  greet -> String => \"q\"\n")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, State2} = beamtalk_repl_loader:handle_load(
        QPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    UPath = write_bt(
        Proj,
        UName ++ ".bt",
        list_to_binary(
            "Value subclass: " ++ UName ++ "\n  uses: " ++ PName ++ "\n  uses: " ++ QName ++ "\n"
        )
    ),
    %% BT-5954: both are edits of the single writer, so the reload cannot run
    %% inside U's install. U is parked after its compile, before it submits its
    %% install edit; the reload then commits first and U's install re-checks.
    {Loaded, Reloaded} = race(
        beamtalk_workspace_edit_executor,
        run,
        list_to_binary(UName),
        fun() ->
            beamtalk_repl_loader:handle_load(
                UPath, State2, beamtalk_repl_compiler:build_class_indexes()
            )
        end,
        fun() ->
            ok = file:write_file(
                PPath,
                Protocol(PName, "  hello -> String => \"v1\"\n  greet -> String => \"p\"\n")
            ),
            beamtalk_repl_loader_reload:reload_class_file(PPath)
        end
    ),
    ?assertMatch({ok, _}, Reloaded),
    ?assertMatch({ok, [#{name := _}], _}, Loaded),
    {ok, _, LoadedState} = Loaded,
    UAtom = list_to_atom(UName),
    {ok, UModule} = beamtalk_repl_loader_changelog_entries:class_module(list_to_binary(UName)),
    %% Module state is workspace state (ADR 0157): the load leaves the session as is.
    ?assertEqual(State2, LoadedState),
    ?assertMatch({file, _}, code:is_loaded(UModule)),
    ?assert(is_pid(beamtalk_class_registry:whereis_class(UAtom))),
    %% It kept the provisions it loaded with.
    ?assertNotEqual(nomatch, binary:match(stored_method_source(UAtom, hello), <<"v0">>)).

%% `removeFromSystem` while the edit executor refuses the edit (it stopped
%% before the edit started): refused as a structured error rather than a raw
%% raise, and the class is left in place.
t_remove_from_system_busy_is_structured() ->
    {_Path, _State} = load_race_class("BusyRemove"),
    ok = beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl),
    try
        with_refusing_executor(fun() ->
            ?assertBtError(
                load_error,
                beamtalk_behaviour_intrinsics:classRemoveFromSystemByName('BusyRemove')
            )
        end),
        ?assert(is_pid(beamtalk_class_registry:whereis_class('BusyRemove')))
    after
        beamtalk_workspace_callback:uninstall()
    end.

%% BT-5749: a load's recheck finds the protocol P its two users (each from its
%% own file) loaded with has since been reloaded, recompiles both against the
%% new source, and the second user's install fails. The first user was
%% already installed against the new source: it must be rolled back, so both
%% users keep the provisions they loaded with, as the warning says, rather
%% than splitting across the two versions.
t_recheck_partial_install_rolls_back(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5749P" ++ N,
    AName = "Bt5749A" ++ N,
    BName = "Bt5749B" ++ N,
    Proto = fun(Text) ->
        "Protocol define: " ++ PName ++ "\n  greet -> String => \"" ++ Text ++ "\"\n"
    end,
    User = fun(Name) ->
        list_to_binary("Value subclass: " ++ Name ++ "\n  uses: " ++ PName ++ "\n")
    end,
    PPath = write_bt(Proj, PName ++ ".bt", list_to_binary(Proto("v0"))),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    Snapshot = beamtalk_repl_loader_protocol:protocol_snapshot(),
    APath = write_bt(Proj, AName ++ ".bt", User(AName)),
    BFile = BName ++ ".bt",
    BPath = write_bt(Proj, BFile, User(BName)),
    {ok, AClasses, State2} = beamtalk_repl_loader:handle_load(
        APath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, BClasses, _State3} = beamtalk_repl_loader:handle_load(
        BPath, State2, beamtalk_repl_compiler:build_class_indexes()
    ),
    AAtom = list_to_atom(AName),
    BAtom = list_to_atom(BName),
    ?assertNotEqual(nomatch, binary:match(stored_method_source(AAtom, greet), <<"v0">>)),
    %% P is reloaded as v1 while the loads compiled: record v1 as P's current
    %% source, as that reload did, without its fan-out (which found no users).
    ok = beamtalk_workspace_meta:set_protocol_source(list_to_binary(PName), Proto("v1"), PPath),
    meck:new(beamtalk_repl_loader_reload, [passthrough]),
    meck:expect(beamtalk_repl_loader_reload, install_reload_result, fun(Compiled, LoadPath) ->
        case filename:basename(LoadPath) of
            BFile -> {error, {injected_fault, not_purged}};
            _ -> meck:passthrough([Compiled, LoadPath])
        end
    end),
    Classes = AClasses ++ BClasses,
    Result = {ok, Classes, State2},
    try
        {Rechecked, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_protocol:recheck_users(Result, Classes, Snapshot)
        end),
        ?assertEqual(Result, Rechecked),
        %% BT-5776: the load reports that both kept P's old provisions, and why.
        ?assertMatch([_], Warnings),
        [Warning] = Warnings,
        assert_contains(Warning, [
            <<"kept the old provisions of ">>,
            list_to_binary(AName),
            list_to_binary(BName),
            list_to_binary(PName),
            <<"installing a class against it failed:\n  - ", (list_to_binary(BName))/binary, ": ">>
        ]),
        %% A was installed against v1 before B failed, and rolled back.
        ?assertNotEqual(nomatch, binary:match(stored_method_source(AAtom, greet), <<"v0">>)),
        ?assertNotEqual(nomatch, binary:match(stored_method_source(BAtom, greet), <<"v0">>))
    after
        meck:unload(beamtalk_repl_loader_reload)
    end.

%% BT-5840: as `t_recheck_partial_install_rolls_back/1`, but A's rollback
%% fails too, so A may be left on the reloaded protocol. The warning must not
%% say A kept the old provisions: it names A apart, and says B kept them.
t_recheck_unrestored_class_is_named(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5840P" ++ N,
    AName = "Bt5840A" ++ N,
    BName = "Bt5840B" ++ N,
    Proto = fun(Text) ->
        "Protocol define: " ++ PName ++ "\n  greet -> String => \"" ++ Text ++ "\"\n"
    end,
    User = fun(Name) ->
        list_to_binary("Value subclass: " ++ Name ++ "\n  uses: " ++ PName ++ "\n")
    end,
    PPath = write_bt(Proj, PName ++ ".bt", list_to_binary(Proto("v0"))),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    Snapshot = beamtalk_repl_loader_protocol:protocol_snapshot(),
    AFile = AName ++ ".bt",
    BFile = BName ++ ".bt",
    APath = write_bt(Proj, AFile, User(AName)),
    BPath = write_bt(Proj, BFile, User(BName)),
    {ok, AClasses, State2} = beamtalk_repl_loader:handle_load(
        APath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, BClasses, _State3} = beamtalk_repl_loader:handle_load(
        BPath, State2, beamtalk_repl_compiler:build_class_indexes()
    ),
    ok = beamtalk_workspace_meta:set_protocol_source(list_to_binary(PName), Proto("v1"), PPath),
    %% A installs against v1; its second install (the rollback) fails. B's
    %% first install (against v1) fails; its rollback succeeds.
    Installs = counters:new(2, []),
    meck:new(beamtalk_repl_loader_reload, [passthrough]),
    meck:expect(beamtalk_repl_loader_reload, install_reload_result, fun(Compiled, LoadPath) ->
        Nth = fun(Ix) ->
            counters:add(Installs, Ix, 1),
            counters:get(Installs, Ix)
        end,
        case filename:basename(LoadPath) of
            AFile ->
                case Nth(1) of
                    1 -> meck:passthrough([Compiled, LoadPath]);
                    _ -> {error, {injected_fault, rollback}}
                end;
            BFile ->
                case Nth(2) of
                    1 -> {error, {injected_fault, not_purged}};
                    _ -> meck:passthrough([Compiled, LoadPath])
                end;
            _ ->
                meck:passthrough([Compiled, LoadPath])
        end
    end),
    Classes = AClasses ++ BClasses,
    Result = {ok, Classes, State2},
    try
        {Rechecked, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_protocol:recheck_users(Result, Classes, Snapshot)
        end),
        ?assertEqual(Result, Rechecked),
        ?assertMatch([_], Warnings),
        [Warning] = Warnings,
        ABin = list_to_binary(AName),
        BBin = list_to_binary(BName),
        PBin = list_to_binary(PName),
        assert_contains(Warning, [
            <<"Loaded, but ", BBin/binary, " kept the old provisions of ", PBin/binary>>,
            <<ABin/binary, " could not be rolled back and may run the reloaded provisions of ",
                PBin/binary>>
        ]),
        ?assertEqual(nomatch, binary:match(Warning, <<ABin/binary, ", ">>))
    after
        meck:unload(beamtalk_repl_loader_reload)
    end.

%% BT-5841: a recheck the edit executor refuses is skipped. When the protocol the class uses changed since the load compiled,
%% the skip is reported; when it did not, the load is silent.
t_recheck_skipped_for_refused_edit_warns(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5841P" ++ N,
    UName = "Bt5841User" ++ N,
    Proto = fun(Text) ->
        "Protocol define: " ++ PName ++ "\n  greet -> String => \"" ++ Text ++ "\"\n"
    end,
    PPath = write_bt(Proj, PName ++ ".bt", list_to_binary(Proto("v0"))),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    Snapshot = beamtalk_repl_loader_protocol:protocol_snapshot(),
    UPath = write_bt(
        Proj,
        UName ++ ".bt",
        list_to_binary("Value subclass: " ++ UName ++ "\n  uses: " ++ PName ++ "\n")
    ),
    {ok, Classes, State2} = beamtalk_repl_loader:handle_load(
        UPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    Result = {ok, Classes, State2},
    Recheck = fun() ->
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            with_refusing_executor(fun() ->
                beamtalk_repl_loader_protocol:recheck_users(Result, Classes, Snapshot)
            end)
        end)
    end,
    %% Nothing changed: skipped silently.
    ?assertEqual({Result, []}, Recheck()),
    %% P changed since the snapshot: the skip is reported.
    ok = beamtalk_workspace_meta:set_protocol_source(
        list_to_binary(PName), Proto("v1"), PPath
    ),
    {Rechecked, Warnings} = Recheck(),
    ?assertEqual(Result, Rechecked),
    ?assertMatch([_], Warnings),
    [Warning] = Warnings,
    assert_contains(Warning, [
        <<"Loaded, but ", (list_to_binary(UName))/binary,
            " may not have the current provisions of ", (list_to_binary(PName))/binary>>,
        <<"`ClassName reload`">>
    ]).

%% BT-5847: an error raised once the recheck's edit is running is not a refused
%% edit, so it is not reported as a skipped recheck. An install that raises is
%% a failed install: the users are rolled back (BT-5749) and the warning names
%% it. The load has committed, so it answers its result rather than crashing
%% its caller (the session shell).
t_recheck_error_inside_edit_is_not_a_skip(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5847P" ++ N,
    UName = "Bt5847User" ++ N,
    Proto = fun(Text) ->
        "Protocol define: " ++ PName ++ "\n  greet -> String => \"" ++ Text ++ "\"\n"
    end,
    PPath = write_bt(Proj, PName ++ ".bt", list_to_binary(Proto("v0"))),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    Snapshot = beamtalk_repl_loader_protocol:protocol_snapshot(),
    UFile = UName ++ ".bt",
    UPath = write_bt(
        Proj, UFile, list_to_binary("Value subclass: " ++ UName ++ "\n  uses: " ++ PName ++ "\n")
    ),
    {ok, Classes, State2} = beamtalk_repl_loader:handle_load(
        UPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    UAtom = list_to_atom(UName),
    UBin = list_to_binary(UName),
    ok = beamtalk_workspace_meta:set_protocol_source(list_to_binary(PName), Proto("v1"), PPath),
    Result = {ok, Classes, State2},
    Recheck = fun() ->
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_protocol:recheck_users(Result, Classes, Snapshot)
        end)
    end,
    Busy = {bt5847_raised_inside_edit, <<"Bt5847Other">>},
    meck:new(beamtalk_repl_loader_reload, [passthrough]),
    try
        %% U's install against v1 raises; its rollback (the second install)
        %% succeeds, so U keeps v0.
        Installs = counters:new(1, []),
        meck:expect(beamtalk_repl_loader_reload, install_reload_result, fun(Compiled, LoadPath) ->
            case filename:basename(LoadPath) of
                UFile ->
                    counters:add(Installs, 1, 1),
                    case counters:get(Installs, 1) of
                        1 -> error(Busy);
                        _ -> meck:passthrough([Compiled, LoadPath])
                    end;
                _ ->
                    meck:passthrough([Compiled, LoadPath])
            end
        end),
        {Rechecked, [Warning]} = Recheck(),
        ?assertEqual(Result, Rechecked),
        assert_contains(Warning, [
            <<"Loaded, but ", UBin/binary, " kept the old provisions">>,
            <<"installing a class against it failed:\n  - ", UBin/binary, ": ">>
        ]),
        ?assertNotEqual(nomatch, binary:match(stored_method_source(UAtom, greet), <<"v0">>))
    after
        meck:unload(beamtalk_repl_loader_reload)
    end.

%% BT-5776: a `load-source` whose recheck cannot move the new class to the
%% reloaded protocol says so in its reply, not only in the log. P is at v1,
%% which provides `greet` as Q does; the load compiles against a snapshot that
%% still holds P v0 (as when P is reloaded while the load compiles), so U
%% compiles, installs, and its recheck against v1 clashes. The reply names U,
%% the protocol it kept the old provisions of, and the clash.
t_recheck_clash_warns_on_load_source(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5776P" ++ N,
    QName = "Bt5776Q" ++ N,
    UName = "Bt5776User" ++ N,
    Protocol = fun(Name, Body) -> "Protocol define: " ++ Name ++ "\n" ++ Body end,
    PV0 = Protocol(PName, "  hello -> String => \"v0\"\n"),
    PV1 = Protocol(PName, "  hello -> String => \"v1\"\n  greet -> String => \"p\"\n"),
    PPath = write_bt(Proj, PName ++ ".bt", list_to_binary(PV1)),
    QPath = write_bt(
        Proj, QName ++ ".bt", list_to_binary(Protocol(QName, "  greet -> String => \"q\"\n"))
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, _State2} = beamtalk_repl_loader:handle_load(
        QPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    Stale = maps:put(
        list_to_binary(PName), PV0, beamtalk_repl_loader_protocol:protocol_snapshot()
    ),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(list_to_binary("bt5776-" ++ N)),
    meck:new(beamtalk_repl_loader_protocol, [passthrough]),
    meck:expect(beamtalk_repl_loader_protocol, protocol_snapshot, fun() -> Stale end),
    try
        Source = list_to_binary(
            "Value subclass: " ++ UName ++ "\n  uses: " ++ PName ++ "\n  uses: " ++ QName ++ "\n"
        ),
        Reply = beamtalk_repl_ops_load:handle_term(
            <<"load-source">>, #{<<"source">> => Source}, undefined, SessionPid
        ),
        ?assertMatch({loaded, [#{name := _}], _}, Reply),
        {loaded, _Classes, Warnings} = Reply,
        ?assertMatch([_], Warnings),
        [Warning] = Warnings,
        assert_contains(Warning, [
            <<"Loaded, but ">>,
            list_to_binary(UName),
            <<" kept the old provisions of ", (list_to_binary(PName))/binary>>,
            <<"not every class compiles against it:\n  - ", (list_to_binary(UName))/binary, ": ">>
        ]),
        %% The load committed with the provisions it compiled against.
        UAtom = list_to_atom(UName),
        ?assert(is_pid(beamtalk_class_registry:whereis_class(UAtom))),
        ?assertNotEqual(nomatch, binary:match(stored_method_source(UAtom, hello), <<"v0">>))
    after
        meck:unload(beamtalk_repl_loader_protocol),
        beamtalk_test_proc:stop(SessionPid)
    end.

%% Assert `Text` contains each of `Parts`.
assert_contains(Text, Parts) ->
    [?assertNotEqual({Part, nomatch}, {Part, binary:match(Text, Part)}) || Part <- Parts],
    ok.

%% BT-5749: the edit entry points that run a class's module as an edit,
%% while the edit executor refuses the edit (it stopped before the edit
%% started): each is refused as a structured error in its own result shape
%% rather than a raw raise, and nothing changes.
t_edit_entry_points_busy_are_structured() ->
    {_Path, State} = load_race_class("BusyEdit"),
    Source = unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(<<"BusyEdit">>)),
    {Start, 1} = binary:match(Source, <<"0">>, [{scope, {byte_size(Source) - 3, 3}}]),
    Site = #{
        class => <<"BusyEdit">>,
        source_file => undefined,
        span => #{start => Start, 'end' => Start + 1},
        new_text => <<"5">>
    },
    MethodInfo = #{
        class_name => <<"BusyEdit">>,
        selector => <<"doubled">>,
        method_source => <<"doubled => self.v * 2">>
    },
    with_refusing_executor(fun() ->
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}, _, _, _},
            save_race_method(<<"BusyEdit">>, State)
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}},
            beamtalk_repl_loader_methods:remove_method(<<"BusyEdit">>, base, instance)
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}, _, _, _},
            beamtalk_repl_loader:reload_method_definition(
                MethodInfo, [], "BusyEdit >> doubled => self.v * 2", State
            )
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}},
            beamtalk_repl_loader_rewrite:rewrite_sites(undefined, [Site])
        )
    end),
    %% Nothing changed.
    ?assertEqual(
        Source,
        unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(<<"BusyEdit">>))
    ),
    %% An error raised from inside the edit, once it runs, propagates unchanged.
    ?assertError(
        {raised_inside_edit, <<"Elsewhere">>},
        beamtalk_repl_loader_support:edit_module_classes(
            [<<"BusyEdit">>],
            fun() -> error({raised_inside_edit, <<"Elsewhere">>}) end,
            fun(Busy) -> {refused, Busy} end
        )
    ).

%% BT-5775: the protocol edit entry points (`P >> sel =>` and `P
%% removeSelector:`) while the edit executor refuses the edit: each is refused
%% as a structured error in its own result shape, and nothing changes.
t_protocol_edit_entry_points_busy_are_structured(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5775P" ++ N,
    PBin = list_to_binary(PName),
    PPath = write_bt(
        Proj,
        PName ++ ".bt",
        list_to_binary("Protocol define: " ++ PName ++ "\n  greet -> String => \"v0\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    Source = maps:get(PBin, beamtalk_workspace_meta:all_protocol_sources()),
    with_refusing_executor(fun() ->
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}, <<>>, [], _},
            beamtalk_repl_loader_protocol:patch_protocol_provision(
                PBin, <<"greet">>, <<"greet -> String => \"v1\"">>, #{}, [], State1
            )
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}},
            beamtalk_repl_loader_protocol:remove_protocol_provision(PBin, <<"greet">>, instance)
        )
    end),
    %% Nothing changed.
    ?assertEqual(Source, maps:get(PBin, beamtalk_workspace_meta:all_protocol_sources())).

%% BT-5789: a protocol reload while the edit executor refuses the edit answers
%% a structured error in its own result shape, and nothing is recorded.
t_protocol_reload_busy_is_structured(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt5789P" ++ N,
    PBin = list_to_binary(PName),
    PPath = write_bt(
        Proj,
        PName ++ ".bt",
        list_to_binary("Protocol define: " ++ PName ++ "\n  greet -> String => \"v0\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    Source = maps:get(PBin, beamtalk_workspace_meta:all_protocol_sources()),
    ok = file:write_file(
        PPath,
        list_to_binary("Protocol define: " ++ PName ++ "\n  greet -> String => \"v1\"\n")
    ),
    with_refusing_executor(fun() ->
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}},
            beamtalk_repl_loader_reload:reload_class_file(PPath)
        )
    end),
    ?assertEqual(Source, maps:get(PBin, beamtalk_workspace_meta:all_protocol_sources())).

%% BT-5743: a save waits for an edit of a class of its module that is running
%% (here a class the module "gains"), rather than running with it held
%% elsewhere. Under the single writer the save queues behind that edit, stays
%% pending while it runs, and lands once it finishes.
t_module_gains_class_while_edit_runs() ->
    {_Path, State} = load_race_class("GainRace"),
    Holder = hold_edit(<<"GainRaceGained">>),
    try
        Parent = self(),
        Saver = spawn(fun() ->
            Parent !
                {saved, self(), run_caught(fun() -> save_race_method(<<"GainRace">>, State) end)}
        end),
        wait_done_or_waiting(Saver, <<"GainRaceGained">>, 60000),
        ?assert(is_process_alive(Saver)),
        Holder ! release,
        receive
            {saved, Saver, Saved} -> ?assertMatch({ok, _, _, _, _}, Saved)
        after 60000 -> error(save_timeout)
        end,
        assert_has_method('GainRace', <<"GainRace">>, saved)
    after
        Holder ! release
    end.

%% Run `Fun` while `beamtalk_workspace_edit_executor:run/2` refuses every edit
%% with the structured busy error, as it does when it stopped before the edit
%% started: nothing runs.
with_refusing_executor(Fun) ->
    ok = meck:new(beamtalk_workspace_edit_executor, [passthrough, no_link]),
    try
        meck:expect(beamtalk_workspace_edit_executor, run, fun(Edit, _Body) ->
            Key =
                case maps:get(keys, Edit, []) of
                    [K | _] -> beamtalk_workspace_edit_executor:key(K);
                    [] -> <<"Workspace">>
                end,
            {error, beamtalk_repl_loader_support:class_busy_error(Key)}
        end),
        Fun()
    after
        meck:unload(beamtalk_workspace_edit_executor)
    end.

%% A process running an edit on the executor until sent `release`. Returns the
%% pid of the edit's job (the body's process), which takes the `release`.
hold_edit(Key) ->
    Parent = self(),
    _ = spawn(fun() ->
        beamtalk_workspace_edit_executor:run(#{keys => [Key]}, fun(_) ->
            Parent ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {holding, Job} -> Job
    after 10000 -> error(hold_timeout)
    end.

%% Load `Name` (an actor with one method, `base`) from `src/<Name>.bt`.
load_race_class(Name) ->
    Path = write_bt_under(live_project_dir(), "src", Name ++ ".bt", race_source(Name, <<>>)),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {Path, State1}.

race_source(Name, Extra) ->
    iolist_to_binary([
        "Actor subclass: ", Name, "\n  state: v = 1\n\n  base -> Integer =>\n    0\n", Extra
    ]).

save_race_method(Class, State) ->
    beamtalk_repl_loader_methods:install_method(
        Class, <<"saved">>, <<"saved => 1">>, durable, <<"test">>, human, [], State
    ).

%% The image and the stored source agree: `Selector` is live and in the source.
assert_has_method(ClassAtom, ClassBin, Selector) ->
    Source = unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(ClassBin)),
    ?assertNotEqual(nomatch, binary:match(Source, <<(atom_to_binary(Selector))/binary, " ">>)),
    Pid = beamtalk_class_registry:whereis_class(ClassAtom),
    ?assert(is_map(gen_server:call(Pid, {method, Selector}, 5000))).

%% Run `First` until it calls `GateMod:GateFun` (its first call of it), park it
%% there, then run `Second` until it either finishes or waits for class `Key`'s
%% the edit executor, then let `First` go. Returns `{FirstResult, SecondResult}`.
%% Without the single writer, `Second` runs entirely inside `First`'s window; with it,
%% `Second` waits, so the two run one after the other.
race(GateMod, GateFun, Key, First, Second) ->
    Parent = self(),
    ok = meck:new(GateMod, [passthrough, no_link]),
    try
        meck:expect(GateMod, GateFun, gate_fun(GateMod, GateFun)),
        %% The first process to reach the gate parks there. The install runs in
        %% a job (BT-5923), not in `First`'s process, so the gate is armed for
        %% whoever gets there first rather than marked in `First`'s dictionary.
        Gate = ets:new(bt5724_gate, [public]),
        true = ets:insert(Gate, {armed, Parent}),
        persistent_term:put(bt5724_gate, Gate),
        A = spawn(fun() ->
            Parent ! {race_result, self(), run_caught(First)}
        end),
        GatedJob =
            receive
                {gated, Gated} -> Gated;
                %% `First` never reached the gate: report what it returned.
                {race_result, A, Early} -> error({first_finished_ungated, Early})
            after 30000 -> error(gate_timeout)
            end,
        B = spawn(fun() -> Parent ! {race_result, self(), run_caught(Second)} end),
        %% Generous: B compiles before it reaches the executor.
        wait_done_or_waiting(B, Key, 60000),
        GatedJob ! go,
        {race_result(A), race_result(B)}
    after
        persistent_term:erase(bt5724_gate),
        meck:unload(GateMod)
    end.

gate_fun(beamtalk_repl_loader_support, load_binary_scoped) ->
    fun(M, P, B, C) ->
        gate(),
        meck:passthrough([M, P, B, C])
    end;
gate_fun(beamtalk_repl_loader_activate, activate_module) ->
    fun(M, C, P, N) ->
        gate(),
        meck:passthrough([M, C, P, N])
    end;
gate_fun(beamtalk_workspace_edit_executor, run) ->
    fun(E, F) ->
        gate(),
        meck:passthrough([E, F])
    end;
gate_fun(beamtalk_repl_loader_reload, install_reload_result) ->
    fun(R, P) ->
        gate(),
        meck:passthrough([R, P])
    end.

gate() ->
    Gate = persistent_term:get(bt5724_gate, undefined),
    case Gate =/= undefined andalso ets:take(Gate, armed) of
        [{armed, Parent}] ->
            Parent ! {gated, self()},
            receive
                go -> ok
            end;
        _ ->
            ok
    end.

%% A raise in a race arm comes back as a value, so the test reports it.
run_caught(Fun) ->
    try
        Fun()
    catch
        Class:Reason:Stack -> {raised, Class, Reason, Stack}
    end.

race_result(Pid) ->
    receive
        {race_result, Pid, Result} -> Result
    after 120000 -> error({race_timeout, Pid})
    end.

%% Poll until `Pid` has finished or is queued on the executor.
wait_done_or_waiting(Pid, Key, Deadline) when Deadline > 0 ->
    %% The edit waits in its install job (BT-5923), not in `Pid`, and the only
    %% process that can be queued for `Key` here is that job: the other edit
    %% is running. An edit on the single writer (ADR 0157 A2, BT-5953) waits
    %% in the executor's queue instead, under its submitter `Pid`.
    Waiting =
        lists:member(Pid, beamtalk_workspace_edit_executor:queued()),
    case Waiting orelse not is_process_alive(Pid) of
        true ->
            ok;
        false ->
            %% sleep: polling for another process to block or finish.
            timer:sleep(10),
            wait_done_or_waiting(Pid, Key, Deadline - 10)
    end;
wait_done_or_waiting(Pid, Key, _Deadline) ->
    error({neither_done_nor_waiting, Pid, Key}).

t_install_method_accumulation_preserves_siblings(_Proj) ->
    Proj = live_project_dir(),
    %% Round-trip fidelity across saves: the stored class source accumulates via
    %% unparse, so patching one method must NOT erode OTHER methods (or their
    %% comments) or the class's state. Save methodOne, then methodTwo, then read
    %% BOTH back from the image.
    Path = write_bt_under(
        Proj,
        "src",
        "InstallAccum.bt",
        <<
            "Actor subclass: InstallAccum\n"
            "  state: v :: Integer = 1\n\n"
            "  /// Doc for one.\n"
            "  methodOne -> Integer =>\n    self.v + 1\n\n"
            "  /// Doc for two.\n"
            "  methodTwo -> Integer =>\n    self.v + 2\n"
        >>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% Patch methodOne (with a leading banner), then patch methodTwo.
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"InstallAccum">>,
            <<"methodOne">>,
            <<"// --- one ---\n/// Doc for one (edited).\nmethodOne -> Integer =>\n  self.v + 10">>,
            durable,
            <<"test">>,
            human,
            [],
            State1
        )
    ),
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"InstallAccum">>,
            <<"methodTwo">>,
            <<"methodTwo -> Integer =>\n  self.v + 20">>,
            durable,
            <<"test">>,
            human,
            [],
            State1
        )
    ),
    %% After patching methodTwo, methodOne (its edited `///' doc + body) must still
    %% be intact — accumulation did not drop or erode the sibling method. The
    %% leading `//' banner is dropped from the per-method source.
    One = stored_method_source('InstallAccum', methodOne),
    ?assertEqual(nomatch, binary:match(One, <<"// --- one ---">>)),
    ?assert(binary:match(One, <<"Doc for one (edited).">>) =/= nomatch),
    ?assert(binary:match(One, <<"self.v + 10">>) =/= nomatch),
    Two = stored_method_source('InstallAccum', methodTwo),
    ?assert(binary:match(Two, <<"self.v + 20">>) =/= nomatch),
    %% The class state survived the accumulation (still has the `v` ivar).
    Pid = beamtalk_class_registry:whereis_class('InstallAccum'),
    ?assert(lists:member(v, beamtalk_runtime_api:instance_variables(Pid))).

t_revert_recovers_prev_from_disk(_Proj) ->
    Proj = live_project_dir(),
    %% A ChangeEntry with a known on-disk source_file but NO recorded prev_source
    %% (e.g. recorded before source attribution was preserved). find_revert_target
    %% must reconstruct the pre-patch body from disk rather than failing.
    Path = write_bt_under(
        Proj,
        "src",
        "RevertDisk.bt",
        <<"Actor subclass: RevertDisk\n  state: v = 1\n\n  bump -> Integer =>\n    self.v + 1\n">>
    ),
    {ok, _} = beamtalk_workspace_changelog:append(#{
        class => <<"RevertDisk">>,
        selector => <<"bump">>,
        kind => instance,
        source => <<"bump -> Integer => self.v + 99">>,
        intent => durable,
        flushable => true,
        author => <<"test">>,
        author_kind => human,
        source_file => list_to_binary(Path),
        span => #{start => 0, 'end' => 1}
    }),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"RevertDisk">>, bump),
    ?assertMatch({ok, _Body, _Entry}, Result),
    {ok, Body, _} = Result,
    %% The recovered body is the CURRENT on-disk method (the pre-patch state),
    %% not the patched `self.v + 99'.
    ?assert(binary:match(Body, <<"self.v + 1">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(Body, <<"99">>)).

t_install_method_test_dir_keeps_package(_Proj) ->
    Proj = live_project_dir(),
    %% A class under test/ gets `bt@loaderpkg@test@<mod>' — a patch must keep it.
    Path = write_bt_under(
        Proj,
        "test",
        "InstallSpec.bt",
        <<"Actor subclass: InstallSpec\n  state: v = 1\n\n  value -> Integer =>\n    self.v\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    ?assertEqual('bt@loaderpkg@test@install_spec', current_module_of('InstallSpec')),
    ?assertMatch(
        {ok, _, _, _, _},
        beamtalk_repl_loader_methods:install_method(
            <<"InstallSpec">>,
            <<"doubled">>,
            <<"doubled -> Integer =>\n  self.v * 2">>,
            durable,
            <<"test">>,
            human,
            [],
            State1
        )
    ),
    ?assertEqual('bt@loaderpkg@test@install_spec', current_module_of('InstallSpec')).

%% BT-4868: the loader asks the compiler port for a file's module name, so the
%% shared module-naming corpus (also run against the Rust handler and the port
%% by `beamtalk_compiler_tests`) must come out identically here. The loader only
%% decides which root a file is under; `src` / `test` cases are placed under the
%% project's `src/` / `test/`, `none` cases are used as the corpus's own
%% out-of-tree path.
t_module_naming_matches_shared_corpus(Proj) ->
    Corpus = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_compiler",
        "test",
        "fixtures",
        "module_naming_corpus.json"
    ]),
    ?assert(length(Corpus) >= 10),
    lists:foreach(
        fun(#{<<"path">> := Rel, <<"root">> := Root} = Case) ->
            Path =
                case Root of
                    <<"src">> -> filename:join([Proj, "src", binary_to_list(Rel)]);
                    <<"test">> -> filename:join([Proj, "test", binary_to_list(Rel)]);
                    <<"none">> -> binary_to_list(Rel)
                end,
            Result = beamtalk_repl_loader_reload:compute_package_module_name(Path),
            case Case of
                #{<<"module">> := Module0} ->
                    %% The corpus spells the package `web`; this project's is `loaderpkg`.
                    Module = binary:replace(Module0, <<"@web@">>, <<"@loaderpkg@">>),
                    ?assertEqual({ok, Module}, Result);
                #{<<"error">> := _} ->
                    ?assertMatch({error, {compile_error, _}}, Result)
            end
        end,
        Corpus
    ).

%% BT-4868: `my-class.bt` used to load (the loader passed `-` through);
%% `beamtalk build` rejects it, so the REPL now does too.
t_invalid_path_segment_is_load_error(Proj) ->
    ok = filelib:ensure_path(filename:join(Proj, "src")),
    Path = filename:join([Proj, "src", "my-class.bt"]),
    ok = file:write_file(Path, <<"Object subclass: Bt4868Hyphen\n  value => 1\n">>),
    try
        ?assertMatch(
            {error, {compile_error, _}}, beamtalk_repl_loader_reload:reload_class_file(Path)
        ),
        State = beamtalk_repl_state:new(),
        ?assertMatch(
            {error, {compile_error, _}, _},
            beamtalk_repl_loader:handle_load(
                Path, State, beamtalk_repl_compiler:build_class_indexes()
            )
        )
    after
        _ = file:delete(Path)
    end.

loader_integration_test_() ->
    {setup, fun loader_setup/0, fun loader_teardown/1, fun(Proj) ->
        [
            %% BT-4472: the first compile after setup pays the cold cost
            %% (loading `compile`, the compiler port, ...). Absorb it here
            %% under an explicit timeout so the untouched tests below stay
            %% on EUnit's 5 s default even under CPU saturation.
            {"warm up the compiler (BT-4472)", {timeout, 30, fun() -> t_warm_up_compiler() end}},
            {"compute_package_module_name fixture dir (BT-4868)", fun() ->
                t_compute_package_module_name_fixture(Proj)
            end},
            {"module naming matches the shared corpus (BT-4868)", fun() ->
                t_module_naming_matches_shared_corpus(Proj)
            end},
            {"an invalid path segment is a load error (BT-4868)", fun() ->
                t_invalid_path_segment_is_load_error(Proj)
            end},
            {"handle_load/3 success", fun() -> t_handle_load_success(Proj) end},
            {"handle_load/3 prebuilt indexes success", fun() ->
                t_handle_load_prebuilt_success(Proj)
            end},
            {"handle_load_source/3 success", fun() -> t_handle_load_source_success() end},
            {"load_class_module/3 success", fun() -> t_load_class_module_success(Proj) end},
            {"reload_class_file/1 success", fun() -> t_reload_class_file_success(Proj) end},
            {"reload_class_file/2 matching class", fun() ->
                t_reload_class_file_2_match(Proj)
            end},
            {"reload_class_file/2 class mismatch", fun() ->
                t_reload_class_file_2_mismatch(Proj)
            end},
            {"reload_method_definition success", fun() ->
                t_reload_method_definition_success(Proj)
            end},
            {"reload_method_definition no source", fun() ->
                t_reload_method_definition_no_source()
            end},
            {"reload_method_definition compile error", fun() ->
                t_reload_method_definition_compile_error(Proj)
            end},
            {"install_method keeps package module + source attr (bug 2)", fun() ->
                t_install_method_keeps_package_and_source(Proj)
            end},
            {"install_method preserves leading comments, idempotently (bug 1)", fun() ->
                t_install_method_preserves_comments(Proj)
            end},
            {"disk_differs re-reads the on-disk file live (BT-2567)", fun() ->
                t_disk_differs_reflects_live_disk(Proj)
            end},
            {"install_method on test/ class keeps package", fun() ->
                t_install_method_test_dir_keeps_package(Proj)
            end},
            {"install_method accumulation preserves sibling methods + state", fun() ->
                t_install_method_accumulation_preserves_siblings(Proj)
            end},
            {"a caller killed after the load (before activation, or before the source store) cannot split the install (BT-5923)",
                {timeout, 120, fun() -> t_kill_mid_install_consistent(Proj) end}},
            {"an interrupt after the install committed says the edit landed (BT-5928)",
                {timeout, 120, fun() -> t_interrupt_after_commit_reports_landed(Proj) end}},
            {"an interrupt before the install committed installs nothing (BT-5928)",
                {timeout, 120, fun() -> t_interrupt_before_commit_installs_nothing(Proj) end}},
            {"a job killed after the load, at each journal marker, is recovered (BT-5927)",
                {timeout, 300, fun() -> t_kill_job_mid_install_recovers(Proj) end}},
            {"a job killed during hot reload with live actors is recovered, instances intact (BT-5927)",
                {timeout, 120, fun() -> t_kill_job_during_hot_reload(Proj) end}},
            {"a job killed before the load is discarded without a trace (BT-5927)",
                {timeout, 120, fun() -> t_kill_job_before_load_discards(Proj) end}},
            {"a job killed after the load is recovered on file load, reload, inline class, protocol, rewrite and save-class (BT-5943)",
                {timeout, 600, fun() -> t_kill_job_every_install_path(Proj) end}},
            {"a caller killed before the source store cannot lose it at any store site (BT-5923)",
                {timeout, 300, fun() -> t_kill_before_store_each_site(Proj) end}},
            {"concurrent install_method writers on one class all land (BT-5415)",
                {timeout, 120, fun() -> t_install_method_concurrent_writers(Proj) end}},
            %% BT-5724: every other install path runs as an executor edit too. Each
            %% race parks the first operation inside its locked region (a meck
            %% gate) and starts the second; without the single writer the second runs
            %% in that window and an update is lost. Explicit timeouts: meck
            %% recompiles the gated module.
            {"file load racing a method save loses neither (BT-5724)",
                {timeout, 180, fun() -> t_file_load_vs_save_method() end}},
            {"reload racing a method save loses neither (BT-5724)",
                {timeout, 180, fun() -> t_reload_vs_save_method() end}},
            {"rename/rewrite racing a method save loses neither (BT-5724)",
                {timeout, 180, fun() -> t_rewrite_vs_save_method() end}},
            {"two protocol reloads leave users matching the protocol (BT-5724)",
                {timeout, 180, fun() -> t_two_protocol_reloads(Proj) end}},
            {"a load that keeps finding old code names the class (BT-5724)",
                {timeout, 30, fun() -> t_not_purged_names_holders() end}},
            %% BT-5743: the paths BT-5724 left outside the single writer.
            {"removeFromSystem racing a method save leaves the class removed (BT-5743)",
                {timeout, 180, fun() -> t_remove_from_system_vs_save_method() end}},
            {"a user's first load racing a protocol reload gets the new provisions (BT-5743)",
                {timeout, 180, fun() -> t_first_load_vs_protocol_reload(Proj) end}},
            {"a first load whose recheck clashes with the reloaded protocol stays loaded (BT-5743)",
                {timeout, 180, fun() -> t_first_load_recheck_clash_keeps_load(Proj) end}},
            {"removeFromSystem the executor refuses raises a structured error (BT-5743)",
                {timeout, 60, fun() -> t_remove_from_system_busy_is_structured() end}},
            {"a recheck whose second install fails rolls the first back (BT-5749)",
                {timeout, 180, fun() -> t_recheck_partial_install_rolls_back(Proj) end}},
            {"a recheck warning names a class whose rollback failed apart (BT-5840)",
                {timeout, 180, fun() -> t_recheck_unrestored_class_is_named(Proj) end}},
            {"a recheck the executor refuses reports a changed protocol (BT-5841)",
                {timeout, 180, fun() -> t_recheck_skipped_for_refused_edit_warns(Proj) end}},
            {"an error inside the recheck edit is not a skip (BT-5847)",
                {timeout, 180, fun() -> t_recheck_error_inside_edit_is_not_a_skip(Proj) end}},
            {"a load-source whose recheck clashes reports a warning (BT-5776)",
                {timeout, 180, fun() -> t_recheck_clash_warns_on_load_source(Proj) end}},
            {"edit entry points the executor refuses answer a structured error (BT-5749)",
                {timeout, 60, fun() -> t_edit_entry_points_busy_are_structured() end}},
            {"protocol edit entry points the executor refuses answer a structured error (BT-5775)",
                {timeout, 60, fun() -> t_protocol_edit_entry_points_busy_are_structured(Proj) end}},
            {"a protocol reload the executor refuses answers a structured busy error (BT-5789)",
                {timeout, 60, fun() -> t_protocol_reload_busy_is_structured(Proj) end}},
            {"an edit waits for a running edit of a class its module gained (BT-5743)",
                {timeout, 180, fun() -> t_module_gains_class_while_edit_runs() end}},
            {"revert recovers prior body from disk when prev_source absent", fun() ->
                t_revert_recovers_prev_from_disk(Proj)
            end},
            {"new_class/2 success", fun() -> t_new_class_success(Proj) end},
            {"new_class/2 target exists", fun() -> t_new_class_target_exists(Proj) end},
            {"new_class/2 outside project", fun() -> t_new_class_outside_project() end},
            {"new_class/2 name mismatch", fun() -> t_new_class_name_mismatch(Proj) end},
            {"new_class/2 already loaded", fun() -> t_new_class_already_loaded(Proj) end},
            {"new_class/2 compile error", fun() -> t_new_class_compile_error(Proj) end},
            {"compute_package_module_name with metadata", fun() ->
                t_compute_package_module_name(Proj)
            end},
            {"compute_package_module_name test dir", fun() ->
                t_compute_package_module_name_test_dir(Proj)
            end},
            {"compute_package_module_name outside subdirs", fun() ->
                t_compute_package_module_name_outside_subdirs(Proj)
            end},
            {"new_class/2 multiple classes", fun() -> t_new_class_multiple_classes(Proj) end},
            {"new_class/2 agent author", fun() -> t_new_class_agent_author(Proj) end},
            {"handle_load/3 protocol (default indexes)", fun() -> t_handle_load_protocol(Proj) end},
            {"handle_load/3 protocol", fun() -> t_handle_load_3_protocol(Proj) end},
            {"new_class/2 author_kind only", fun() -> t_new_class_author_kind_only(Proj) end},
            {"handle_load_source/3 protocol", fun() -> t_handle_load_source_protocol() end},
            {"reload_class_file/1 protocol", fun() -> t_reload_class_file_protocol(Proj) end},
            %% ADR 0127 §11 / BT-3593: atomic protocol reload fan-out.
            {"protocol reload fans out to a loaded user", fun() ->
                t_protocol_reload_fanout_reaches_user(Proj)
            end},
            %% BT-6236: a protocol defined at the REPL fans out as the file reload does.
            {"inline protocol definition fans out like the stateless reload", fun() ->
                t_inline_protocol_definition_fans_out(Proj)
            end},
            %% BT-4472: 1.7-2.0 s idle (three real compiles plus a meck
            %% proxy), so it passes EUnit's 5 s default under CPU load.
            {"protocol reload fan-out carries the load_project batch (BT-4394)",
                {timeout, 30, fun() ->
                    t_protocol_reload_fanout_carries_project_batch(Proj)
                end}},
            {"protocol reload rejects and installs nothing when a user fails", fun() ->
                t_protocol_reload_rejected_names_failing_user(Proj)
            end},
            {"protocol reload skips a user with no tracked source", fun() ->
                t_protocol_reload_skips_user_without_tracked_source(Proj)
            end},
            {"protocol reload refuses a stdlib protocol file", fun() ->
                t_protocol_reload_refuses_stdlib(Proj)
            end},
            %% BT-4420: these two tests run under an explicit 30 s timeout.
            %% Each calls `meck:new(beamtalk_repl_loader_reload, [passthrough])`,
            %% which recompiles the 7.2k-line loader (about 1 s), then does
            %% four real compiles plus a fan-out reload and rollback through
            %% the meck proxy: 3-4.5 s on an idle machine. Under CPU load
            %% that passes EUnit's default 5 s, and the kill skips the
            %% `meck:unload/1` cleanup, cancelling the fixture teardown too.
            {"protocol reload rollback merges ambient protocol sources",
                {timeout, 30, fun() ->
                    t_protocol_reload_rollback_merges_ambient_protocol_sources(Proj)
                end}},
            {"protocol reload fan-out rolls back on a bare structured abi_mismatch (BT-3773)",
                {timeout, 30, fun() ->
                    t_protocol_reload_fanout_bare_structured_error(Proj)
                end}},
            {"reload_method_definition existing method span", fun() ->
                t_reload_method_definition_existing(Proj)
            end},
            {"reload_method_definition autoflush", fun() ->
                t_reload_method_definition_autoflush(Proj)
            end},
            {"new method flushes at class body indentation (BT-2583)", fun() ->
                t_new_method_appends_indented(Proj)
            end},
            %% ADR 0105 Phase 1: the signature-generation store, exercised
            %% through the real install path (not just direct store API calls).
            {"install_method records the declared signature in the store", fun() ->
                t_install_method_records_signature(Proj)
            end},
            {"repeated install_method chains store generations", fun() ->
                t_install_method_chains_signature_generations(Proj)
            end},
            %% Redefining an existing class (the cockpit `:def` tab)
            %% records a pending 'class-def' ChangeLog entry, flushable once
            %% the resubmitted skeleton is round-trip-safe.
            {"load_class_module/3 redefinition emits class-def entry", fun() ->
                t_load_class_module_redefinition_emits_class_def_entry(Proj)
            end},
            {"load_class_module/3 redefinition flush never touches existing methods", fun() ->
                t_load_class_module_redefinition_preserves_existing_methods(Proj)
            end},
            {"load_class_module/3 redefinition round-trips sealed/typed modifiers", fun() ->
                t_load_class_module_redefinition_sealed_typed_round_trips(Proj)
            end},
            {"load_class_module/3 redefinition with methods in source is not flushable", fun() ->
                t_load_class_module_redefinition_with_methods_in_source_not_flushable(Proj)
            end},
            {"load_class_module/3 redefinition with a leading comment is not flushable", fun() ->
                t_load_class_module_redefinition_with_leading_comment_not_flushable(Proj)
            end},
            {"load_class_module/3 redefinition that would drop a field default is not flushable",
                fun() ->
                    t_load_class_module_redefinition_drops_default_not_flushable(Proj)
                end},
            {"load_class_module/3 redefinition with state declared after a method is not flushable",
                fun() ->
                    t_load_class_module_redefinition_state_after_method_not_flushable(Proj)
                end},
            {"load_class_module/3 multi-class eval logs no class-def entry", fun() ->
                t_load_class_module_multi_class_eval_no_class_def_entry(Proj)
            end},
            {"load_class_module/3 brand-new inline class has no class-def entry", fun() ->
                t_load_class_module_brand_new_inline_no_class_def_entry(Proj)
            end},
            %% A 'class-def' redefinition whose sourceFile has gone
            %% missing from disk between the original handle_load and this
            %% redefinition downgrades to memory-only (`disk_read_failed`)
            %% rather than crashing — `add_class_def_span_or_downgrade/4`'s
            %% own `file:read_file/1` failure branch.
            {"load_class_module/3 redefinition with unreadable sourceFile is not flushable",
                fun() ->
                    t_load_class_module_redefinition_disk_read_failed_not_flushable(Proj)
                end}
        ]
    end}.

t_warm_up_compiler() ->
    State = beamtalk_repl_state:new(),
    {ok, [#{name := "LoaderWarmUp"}], _} = beamtalk_repl_loader:handle_load_source(
        <<"Object subclass: LoaderWarmUp\n  v => 0\n">>, "warmup", State
    ),
    ok.

t_handle_load_success(Proj) ->
    Path = write_bt(Proj, "LoaderOne.bt", <<"Object subclass: LoaderOne\n  value => 42\n">>),
    State = beamtalk_repl_state:new(),
    {ok, ClassNames, NewState} = beamtalk_repl_loader:handle_load(
        Path, State, beamtalk_repl_compiler:build_class_indexes()
    ),
    ?assertEqual([#{name => "LoaderOne", superclass => "Object"}], ClassNames),
    %% Module state is workspace state (ADR 0157): the load leaves the session as is.
    ?assertEqual(State, NewState).

t_handle_load_prebuilt_success(Proj) ->
    Path = write_bt(Proj, "LoaderTwo.bt", <<"Object subclass: LoaderTwo\n  v => 1\n">>),
    State = beamtalk_repl_state:new(),
    %% Empty prebuilt indexes still exercise the /3 arity path.
    {ok, ClassNames, _NewState} = beamtalk_repl_loader:handle_load(Path, State, #{}),
    ?assertEqual([#{name => "LoaderTwo", superclass => "Object"}], ClassNames).

t_handle_load_source_success() ->
    State = beamtalk_repl_state:new(),
    {ok, ClassNames, _NewState} = beamtalk_repl_loader:handle_load_source(
        <<"Object subclass: LoaderInline\n  v => 9\n">>, "inline", State
    ),
    ?assertEqual([#{name => "LoaderInline", superclass => "Object"}], ClassNames).

t_load_class_module_success(Proj) ->
    %% Compile a class to obtain a real binary + module name, then drive
    %% load_class_module/3 directly with a ClassInfo map.
    Path = write_bt(Proj, "LoaderThree.bt", <<"Object subclass: LoaderThree\n  v => 3\n">>),
    {ok, Source} = file:read_file(Path),
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        binary_to_list(Source), Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    State = beamtalk_repl_state:new(),
    {ok, ClassName, Trailing, _NewState} = beamtalk_repl_loader:load_class_module(
        ClassInfo, "Object subclass: LoaderThree", State
    ),
    ?assertEqual(<<"LoaderThree">>, ClassName),
    ?assertEqual(no_trailing, Trailing).

t_reload_class_file_success(Proj) ->
    Path = write_bt(Proj, "LoaderReload.bt", <<"Object subclass: LoaderReload\n  v => 7\n">>),
    Result = beamtalk_repl_loader_reload:reload_class_file(Path),
    ?assertMatch({ok, [#{name := "LoaderReload"}]}, Result).

t_reload_class_file_2_match(Proj) ->
    Path = write_bt(Proj, "LoaderRl2.bt", <<"Object subclass: LoaderRl2\n  v => 1\n">>),
    Result = beamtalk_repl_loader_reload:reload_class_file(Path, 'LoaderRl2'),
    ?assertMatch({ok, [#{name := "LoaderRl2"}]}, Result).

t_reload_class_file_2_mismatch(Proj) ->
    Path = write_bt(Proj, "LoaderRl3.bt", <<"Object subclass: LoaderRl3\n  v => 1\n">>),
    %% Expected class name does not appear in the compiled class list → error.
    Result = beamtalk_repl_loader_reload:reload_class_file(Path, 'NotThere'),
    ?assertMatch({error, {class_not_found, 'NotThere', _, ["LoaderRl3"]}}, Result).

t_reload_method_definition_success(Proj) ->
    %% Load the class first so its source is recorded in workspace_meta, then
    %% patch a new method. This exercises the structured install (install_method_with_source),
    %% load_recompiled_method, emit_change_entry and the flushability helpers.
    Path = write_bt(Proj, "LoaderMethod.bt", <<"Object subclass: LoaderMethod\n  v => 1\n">>),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    MethodInfo = #{
        class_name => <<"LoaderMethod">>,
        selector => <<"doubled">>,
        method_source => <<"doubled => self.v * 2">>
    },
    Result = beamtalk_repl_loader:reload_method_definition(
        MethodInfo, [], "LoaderMethod >> doubled => self.v * 2", State1
    ),
    {ok, Display, EmptyBin, _Warnings, _NewState} = Result,
    ?assertEqual(<<"LoaderMethod>>doubled">>, Display),
    ?assertEqual(<<>>, EmptyBin).

%% BT-5923 (found for BT-5917, ADR 0157): a REPL `Class >> sel => ...` runs in
%% the eval worker (`beamtalk_repl_shell:spawn_eval_worker/1`), and `interrupt`
%% and the heap limit stop that worker with `exit(Pid, kill)`, which cannot be
%% trapped. The install is load -> activate -> store source -> ChangeLog.
%% Each case below parks the install at one point of that sequence, kills the
%% caller as an interrupt would, lets the install go on, and reads back what is
%% left: the install runs in a job the kill does not reach
%% (`beamtalk_workspace_install_job`), so loaded code, stored source and the
%% ChangeLog agree.
%%
%% The class is live as soon as `code:load_binary/3` returns: every generated
%% class module runs `register_class/0` as its `on_load`, so a kill any time
%% after that, including before `activate_module/2` is entered, would leave the
%% method live. `meck` is the fault-injection seam, as in the BT-5724 gates
%% above: the kill is untrappable, so it lands the same wherever the process
%% happens to be.
t_kill_mid_install_consistent(Proj) ->
    %% Parked at the start of the source store (after load and activation).
    kill_mid_install(Proj, store),
    %% Parked on entry to activation (after load, before activation runs).
    kill_mid_install(Proj, activate).

%% BT-5927 (ADR 0157, A1b): the job itself dies (a crash, a node-level kill, a
%% hot-reload failure), not only its caller. The class is live from the load,
%% so recovery rolls forward: the wrapper that monitors the job finishes
%% activation, stores the journaled source and writes the ChangeLog entry. One
%% case per journal marker the job can leave behind:
%%   store               `activated` (the start of the source store)
%%   activate            `activating` (entry to activation)
%%   after_load          `journaled`, but the module is live (md5 matches)
%%   {before_mark, M}    the marker before `M`
t_kill_job_mid_install_recovers(Proj) ->
    lists:foreach(
        fun(Point) -> kill_mid_install(Proj, Point, job) end,
        [
            store,
            activate,
            after_load,
            {before_mark, activating},
            {before_mark, activated},
            {before_mark, stored},
            {before_mark, logged}
        ]
    ).

%% Killed inside hot reload (parked on entry to `trigger_code_change/3`, with the
%% new code live and two actors running the class): recovery runs activation
%% again and the actors end up running the new code with their state intact.
t_kill_job_during_hot_reload(Proj) ->
    Name = "KillHot" ++ beamtalk_test_unique:id(),
    NameBin = list_to_binary(Name),
    NameAtom = list_to_atom(Name),
    Path = write_bt(
        Proj,
        Name ++ ".bt",
        list_to_binary("Actor subclass: " ++ Name ++ "\n  state: v = 3\n\n  value => self.v\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    ClassPid0 = beamtalk_class_registry:whereis_class(NameAtom),
    Actors = [beamtalk_class_dispatch:class_send(ClassPid0, spawn, []) || _ <- [1, 2]],
    MethodInfo = #{
        class_name => NameBin,
        selector => <<"doubled">>,
        method_source => <<"doubled => self.v * 2">>
    },
    try
        kill_at(hot_reload, job, NameBin, NameAtom, fun() ->
            beamtalk_repl_loader:reload_method_definition(
                MethodInfo, [], Name ++ " >> doubled => self.v * 2", State1
            )
        end),
        ?assertEqual([], beamtalk_workspace_install_journal:entries()),
        ?assertEqual(1, length(class_changelog_entries(NameBin))),
        lists:foreach(
            fun(Actor) ->
                ?assertEqual(6, beamtalk_message_dispatch:send(Actor, doubled, [])),
                ?assertEqual(3, beamtalk_message_dispatch:send(Actor, value, []))
            end,
            Actors
        )
    after
        %% Leave no live actors behind for the suites that list them.
        lists:foreach(fun(#beamtalk_object{pid = Pid}) -> beamtalk_test_proc:stop(Pid) end, Actors)
    end.

%% Killed before `code:load_binary/3` returns: nothing took effect, so the
%% journal entry is dropped and the signature generation rolled back.
t_kill_job_before_load_discards(Proj) ->
    Name = "KillPre" ++ beamtalk_test_unique:id(),
    NameBin = list_to_binary(Name),
    NameAtom = list_to_atom(Name),
    Path = write_bt(
        Proj, Name ++ ".bt", list_to_binary("Object subclass: " ++ Name ++ "\n  v => 1\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    SourceBefore = beamtalk_workspace_meta:get_class_source(NameBin),
    EntriesBefore = class_changelog_entries(NameBin),
    MethodInfo = #{
        class_name => NameBin,
        selector => <<"doubled">>,
        method_source => <<"doubled => self.v * 2">>
    },
    kill_at(before_load, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], Name ++ " >> doubled => self.v * 2", State1
        )
    end),
    ClassPid = beamtalk_class_registry:whereis_class(NameAtom),
    ?assertNot(beamtalk_object_class:has_method_local(ClassPid, doubled)),
    ?assertEqual(SourceBefore, beamtalk_workspace_meta:get_class_source(NameBin)),
    ?assertEqual(length(EntriesBefore), length(class_changelog_entries(NameBin))),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    %% The class still takes the next edit.
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        NameBin, <<"tripled">>, <<"tripled => self.v * 3">>, durable, <<"test">>, human, [], State1
    ),
    ?assert(
        beamtalk_object_class:has_method_local(
            beamtalk_class_registry:whereis_class(NameAtom), tripled
        )
    ).

%% BT-5943 (ADR 0157, A1b): every install path the job runs journals through
%% `beamtalk_workspace_install_journal:install/2`, so a job killed after the
%% load is rolled forward the same way. For each path the job is killed at the
%% two points where the class is live but the install is unfinished:
%%   loaded      the load returned; activation and everything after is left
%%   activated   activation ran; the source store and ChangeLog are left
%% and what is read back is stored source, live class and ChangeLog.
t_kill_job_every_install_path(Proj) ->
    lists:foreach(
        fun(Point) ->
            kill_path_file_load(Proj, Point),
            kill_path_reload(Proj, Point),
            kill_path_inline_class(Proj, Point),
            kill_path_protocol_load(Proj, Point),
            kill_path_protocol_reload(Proj, Point),
            kill_path_rewrite(Proj, Point),
            kill_path_save_class(Point)
        end,
        [{before_mark, activating}, {before_mark, stored}]
    ).

path_class(Prefix) ->
    Name = Prefix ++ beamtalk_test_unique:id(),
    {Name, list_to_binary(Name), list_to_atom(Name)}.

%% The source `Name`'s stored source is, as a binary.
stored_source(NameBin) ->
    unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(NameBin)).

class_def(Name, Methods) ->
    list_to_binary("Object subclass: " ++ Name ++ "\n" ++ Methods).

%% A loaded file replaced by a loaded newer version of itself.
kill_path_file_load(Proj, Point) ->
    {Name, NameBin, NameAtom} = path_class("KillFile"),
    Path = write_bt(Proj, Name ++ ".bt", class_def(Name, "  v => 1\n")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    EntriesBefore = class_changelog_entries(NameBin),
    New = class_def(Name, "  v => 1\n  w => 2\n"),
    ok = file:write_file(Path, New),
    kill_at(Point, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader:handle_load(Path, State1, beamtalk_repl_compiler:build_class_indexes())
    end),
    assert_recovered(NameBin, NameAtom, w, New),
    ?assertEqual(length(EntriesBefore), length(class_changelog_entries(NameBin))).

kill_path_reload(Proj, Point) ->
    {Name, NameBin, NameAtom} = path_class("KillReload"),
    Path = write_bt(Proj, Name ++ ".bt", class_def(Name, "  v => 1\n")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    EntriesBefore = class_changelog_entries(NameBin),
    New = class_def(Name, "  v => 1\n  w => 2\n"),
    ok = file:write_file(Path, New),
    kill_at(Point, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader_reload:reload_class_file(Path)
    end),
    assert_recovered(NameBin, NameAtom, w, New),
    ?assertEqual(length(EntriesBefore), length(class_changelog_entries(NameBin))).

%% The cockpit `:def` tab's redefinition of a loaded class: the install writes a
%% `class-def` ChangeLog entry, which recovery must write exactly once.
kill_path_inline_class(Proj, Point) ->
    {Name, NameBin, NameAtom} = path_class("KillInline"),
    Path = write_bt_under(Proj, "src", Name ++ ".bt", class_def(Name, "  v => 1\n")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    EntriesBefore = class_changelog_entries(NameBin),
    New = class_def(Name, "  v => 1\n  w => 2\n"),
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        binary_to_list(New), Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    kill_at(Point, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader:load_class_module(ClassInfo, binary_to_list(New), State1)
    end),
    assert_recovered(NameBin, NameAtom, w, New),
    ?assertEqual(
        [<<"class-def">>],
        [
            atom_to_binary(beamtalk_workspace_changelog:entry_kind(E))
         || E <- class_changelog_entries(NameBin) -- EntriesBefore
        ]
    ).

kill_path_protocol_load(Proj, Point) ->
    {Name, NameBin, NameAtom} = path_class("KillProto"),
    Source = list_to_binary("Protocol define: " ++ Name ++ "\n  greet -> String\n"),
    Path = write_bt(Proj, Name ++ ".bt", Source),
    State0 = beamtalk_repl_state:new(),
    kill_at(Point, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader:handle_load(Path, State0, beamtalk_repl_compiler:build_class_indexes())
    end),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    ?assert(is_pid(beamtalk_class_registry:whereis_class(NameAtom))),
    ?assertEqual(
        Source, unicode:characters_to_binary(beamtalk_workspace_meta:get_protocol_source(NameBin))
    ),
    ?assertEqual([], class_changelog_entries(NameBin)).

%% A protocol reload tracks its new source once the module is live (the track
%% is part of the journaled install); a job killed after the load must still
%% leave the new source tracked.
kill_path_protocol_reload(Proj, Point) ->
    {Name, NameBin, NameAtom} = path_class("KillProtoRe"),
    Proto = fun(Text) ->
        list_to_binary("Protocol define: " ++ Name ++ "\n  greet -> String => \"" ++ Text ++ "\"\n")
    end,
    Path = write_bt(Proj, Name ++ ".bt", Proto("v0")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    New = Proto("v1"),
    ok = file:write_file(Path, New),
    kill_at(Point, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader_reload:reload_class_file(Path)
    end),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    ?assert(is_pid(beamtalk_class_registry:whereis_class(NameAtom))),
    ?assertEqual(
        New, unicode:characters_to_binary(beamtalk_workspace_meta:get_protocol_source(NameBin))
    ).

%% Rename a method through the multi-site rewrite. Its batch ChangeLog entry is
%% written by the caller once every group installed, never per group (the same
%% as a partial install failure), so the log stays as it was.
kill_path_rewrite(Proj, Point) ->
    {Name, NameBin, NameAtom} = path_class("KillRewrite"),
    Path = write_bt(Proj, Name ++ ".bt", class_def(Name, "  v => 1\n")),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    EntriesBefore = class_changelog_entries(NameBin),
    Source = stored_source(NameBin),
    {Start, _} = binary:match(Source, <<"v =>">>),
    Site = #{
        class => NameBin,
        source_file => list_to_binary(Path),
        span => #{start => Start, 'end' => Start + 1},
        new_text => <<"w">>
    },
    kill_at(Point, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader_rewrite:rewrite_sites(Site, [])
    end),
    New = class_def(Name, "  w => 1\n"),
    assert_recovered(NameBin, NameAtom, w, New),
    ?assertNot(
        beamtalk_object_class:has_method_local(beamtalk_class_registry:whereis_class(NameAtom), v)
    ),
    ?assertEqual(length(EntriesBefore), length(class_changelog_entries(NameBin))).

%% `save-class` / `newClass:at:`: the new class's source and its `new-class`
%% ChangeLog entry both come from the journal.
kill_path_save_class(Point) ->
    {Name, NameBin, NameAtom} = path_class("KillSave"),
    Path = filename:join(live_project_dir(), Name ++ ".bt"),
    _ = file:delete(Path),
    Source = class_def(Name, "  v => 1\n"),
    kill_at(Point, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader_newclass:new_class(Source, list_to_binary(Path))
    end),
    assert_recovered(NameBin, NameAtom, v, Source),
    ?assertEqual(
        [<<"new-class">>],
        [
            atom_to_binary(beamtalk_workspace_changelog:entry_kind(E))
         || E <- class_changelog_entries(NameBin)
        ]
    ).

%% The journal is empty and the live class, stored source agree.
assert_recovered(NameBin, NameAtom, Selector, ExpectedSource) ->
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    ClassPid = beamtalk_class_registry:whereis_class(NameAtom),
    ?assert(is_pid(ClassPid)),
    ?assert(beamtalk_object_class:has_method_local(ClassPid, Selector)),
    ?assertEqual(ExpectedSource, stored_source(NameBin)).

%% Park the install of `NameBin` at `Point`, kill the caller, let the install
%% go on, and check what is left.
kill_mid_install(Proj, Point) ->
    kill_mid_install(Proj, Point, caller).

kill_mid_install(Proj, Point, Victim) ->
    Name = "KillMid" ++ beamtalk_test_unique:id(),
    NameBin = list_to_binary(Name),
    NameAtom = list_to_atom(Name),
    Path = write_bt(
        Proj, Name ++ ".bt", list_to_binary("Object subclass: " ++ Name ++ "\n  v => 1\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    SourceBefore = beamtalk_workspace_meta:get_class_source(NameBin),
    EntriesBefore = class_changelog_entries(NameBin),
    MethodInfo = #{
        class_name => NameBin,
        selector => <<"doubled">>,
        method_source => <<"doubled => self.v * 2">>
    },
    kill_at(Point, Victim, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], Name ++ " >> doubled => self.v * 2", State1
        )
    end),
    ClassPid = beamtalk_class_registry:whereis_class(NameAtom),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    %% Loaded code has the method, and the stored source and ChangeLog agree.
    ?assert(beamtalk_object_class:has_method_local(ClassPid, doubled)),
    SourceAfter = beamtalk_workspace_meta:get_class_source(NameBin),
    ?assertNotEqual(SourceBefore, SourceAfter),
    ?assertNotEqual(nomatch, string:find(SourceAfter, "doubled")),
    ?assertEqual(1, length(class_changelog_entries(NameBin)) - length(EntriesBefore)),
    %% The next save of another method merges into the stored source and keeps
    %% the method the killed caller installed.
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        NameBin, <<"tripled">>, <<"tripled => self.v * 3">>, durable, <<"test">>, human, [], State1
    ),
    ClassPid2 = beamtalk_class_registry:whereis_class(NameAtom),
    ?assert(beamtalk_object_class:has_method_local(ClassPid2, tripled)),
    ?assert(beamtalk_object_class:has_method_local(ClassPid2, doubled)).

%% Run `Install` in a spawned caller, park whoever reaches `Point` for the class
%% `NameBin`/`NameAtom` (`store`: the start of `set_class_source/2`; `activate`:
%% entry to `activate_module/2`), kill the caller with `exit(Pid, kill)` (what
%% `handle_call(interrupt, ...)` does to the eval worker), then release the
%% parked process and wait for it to finish. The parked process is the caller
%% itself when the install runs in it (the bug), or the install job.
kill_caller_at(Point, NameBin, NameAtom, Install) ->
    kill_at(Point, caller, NameBin, NameAtom, Install).

%% `Victim` is who gets `exit(_, kill)` at the park point: `caller` (an
%% interrupt, BT-5923) or `job` (the install job itself, BT-5927: a job that
%% dies anyway). With `job`, the caller's call returns or raises only after
%% recovery has run, and that is awaited.
kill_at(Point, Victim, NameBin, NameAtom, Install) ->
    Test = self(),
    %% Only the first arrival parks: a path may reach the gate again after it.
    Armed = atomics:new(1, []),
    Park = fun() ->
        case atomics:compare_exchange(Armed, 1, 0, 1) of
            ok ->
                Test ! {parked, self()},
                receive
                    release -> ok
                end;
            _ ->
                ok
        end
    end,
    GateModule =
        case Point of
            store -> beamtalk_workspace_meta;
            activate -> beamtalk_repl_loader_activate;
            before_load -> beamtalk_repl_loader_support;
            after_load -> beamtalk_repl_loader_support;
            hot_reload -> beamtalk_runtime_api;
            {before_mark, _} -> beamtalk_workspace_install_journal
        end,
    ok = meck:new(GateModule, [passthrough]),
    try
        case Point of
            before_load ->
                ok = meck:expect(GateModule, load_binary_scoped, fun(Mod, P, Bin, Classes) ->
                    case
                        lists:member(
                            NameAtom, beamtalk_repl_loader_support:class_name_atoms(Classes)
                        )
                    of
                        true -> Park();
                        false -> ok
                    end,
                    meck:passthrough([Mod, P, Bin, Classes])
                end);
            after_load ->
                ok = meck:expect(GateModule, load_binary_scoped, fun(Mod, P, Bin, Classes) ->
                    Result = meck:passthrough([Mod, P, Bin, Classes]),
                    case
                        lists:member(
                            NameAtom, beamtalk_repl_loader_support:class_name_atoms(Classes)
                        )
                    of
                        true -> Park();
                        false -> ok
                    end,
                    Result
                end);
            hot_reload ->
                ok = meck:expect(GateModule, trigger_code_change, fun(Mod, Pids, Extra) ->
                    %% Only a reload that has instances to migrate.
                    case Pids of
                        [] -> ok;
                        _ -> Park()
                    end,
                    meck:passthrough([Mod, Pids, Extra])
                end);
            {before_mark, Marker} ->
                ok = meck:expect(GateModule, mark, fun(Id, M) ->
                    case M =:= Marker of
                        true -> Park();
                        false -> ok
                    end,
                    meck:passthrough([Id, M])
                end);
            store ->
                ok = meck:expect(GateModule, set_class_source, fun
                    (Key, Src) when Key =:= NameBin ->
                        Park(),
                        meck:passthrough([Key, Src]);
                    (Key, Src) ->
                        meck:passthrough([Key, Src])
                end);
            activate ->
                ok = meck:expect(GateModule, activate_module, fun(Mod, Classes) ->
                    case
                        lists:member(
                            NameAtom, beamtalk_repl_loader_support:class_name_atoms(Classes)
                        )
                    of
                        true ->
                            Park(),
                            meck:passthrough([Mod, Classes]);
                        false ->
                            meck:passthrough([Mod, Classes])
                    end
                end)
        end,
        {Worker, Mon} = spawn_monitor(fun() -> Install() end),
        Parked =
            receive
                {parked, ParkedPid} -> ParkedPid
            after 60000 -> timeout
            end,
        ?assert(is_pid(Parked)),
        case Victim of
            caller ->
                exit(Worker, kill),
                receive
                    {'DOWN', Mon, process, Worker, killed} -> ok
                after 5000 -> error(worker_not_killed)
                end;
            job ->
                ?assertNotEqual(Parked, Worker),
                ?assert(is_process_alive(Parked)),
                JobDown = erlang:monitor(process, Parked),
                exit(Parked, kill),
                receive
                    {'DOWN', JobDown, process, Parked, killed} -> ok
                after 5000 -> error(job_not_killed)
                end,
                receive
                    {'DOWN', Mon, process, Worker, _} -> ok
                after 60000 -> error(recovery_did_not_finish)
                end
        end,
        case Victim =:= job orelse Parked =:= Worker of
            %% The install ran in the killed caller: nothing is left to finish it.
            true ->
                ok;
            false ->
                ?assert(is_process_alive(Parked)),
                JobMon = erlang:monitor(process, Parked),
                Parked ! release,
                receive
                    {'DOWN', JobMon, process, Parked, _} -> ok
                after 60000 -> error(install_job_did_not_finish)
                end
        end
    after
        meck:unload(GateModule)
    end.

%% BT-5928 (ADR 0157 owner decision 1(b)): `interrupt` reaches the shell while an
%% eval worker waits on an install job. The worker stands in as a shell eval
%% worker; the shell answers its eval. Parked just after the commit claim
%% (`landed`: the source store) the edit lands and the reply says so; parked just
%% before it (`before`: the load-error scrub that precedes the claim) the job is
%% cancelled and nothing is installed.
t_interrupt_after_commit_reports_landed(Proj) ->
    {Err, NameAtom} = interrupt_install(Proj, landed),
    ?assertMatch(#beamtalk_error{kind = interrupted, details = #{edit_landed := true}}, Err),
    {beamtalk_string, Msg} = Err#beamtalk_error.message,
    ?assertNotEqual(nomatch, string:find(Msg, <<"already been installed">>)),
    ?assert(
        beamtalk_object_class:has_method_local(
            beamtalk_class_registry:whereis_class(NameAtom), doubled
        )
    ).

t_interrupt_before_commit_installs_nothing(Proj) ->
    {Err, NameAtom} = interrupt_install(Proj, before),
    ?assertMatch(
        #beamtalk_error{kind = interrupted, message = {beamtalk_string, <<"Interrupted">>}}, Err
    ),
    ?assertEqual(#{}, Err#beamtalk_error.details),
    ?assertNot(
        beamtalk_object_class:has_method_local(
            beamtalk_class_registry:whereis_class(NameAtom), doubled
        )
    ).

interrupt_install(Proj, Point) ->
    Name = "IntrCommit" ++ beamtalk_test_unique:id(),
    NameBin = list_to_binary(Name),
    NameAtom = list_to_atom(Name),
    Path = write_bt(
        Proj, Name ++ ".bt", list_to_binary("Object subclass: " ++ Name ++ "\n  v => 1\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    MethodInfo = #{
        class_name => NameBin,
        selector => <<"doubled">>,
        method_source => <<"doubled => self.v * 2">>
    },
    Test = self(),
    Armed = atomics:new(1, []),
    Park = fun() ->
        case atomics:compare_exchange(Armed, 1, 0, 1) of
            ok ->
                Test ! {parked, self()},
                receive
                    release -> ok
                end;
            _ ->
                ok
        end
    end,
    {GateModule, GateFun} =
        case Point of
            landed -> {beamtalk_workspace_meta, set_class_source};
            before -> {beamtalk_runtime_api, clear_pending_load_errors_by_names}
        end,
    ok = meck:new(GateModule, [passthrough]),
    try
        case Point of
            landed ->
                ok = meck:expect(GateModule, GateFun, fun
                    (Key, Src) when Key =:= NameBin ->
                        Park(),
                        meck:passthrough([Key, Src]);
                    (Key, Src) ->
                        meck:passthrough([Key, Src])
                end);
            before ->
                ok = meck:expect(GateModule, GateFun, fun(Names) ->
                    case lists:member(NameAtom, Names) of
                        true -> Park();
                        false -> ok
                    end,
                    meck:passthrough([Names])
                end)
        end,
        Worker = spawn(fun() ->
            _ = beamtalk_repl_loader:reload_method_definition(
                MethodInfo, [], Name ++ " >> doubled => self.v * 2", State1
            ),
            receive
                done -> ok
            end
        end),
        Job =
            receive
                {parked, J} -> J
            after 60000 -> error(install_did_not_park)
            end,
        ?assertNotEqual(Worker, Job),
        {ok, Shell} = beamtalk_repl_shell:start_link(list_to_binary("intr-" ++ Name)),
        beamtalk_test_repl:inject_shell_worker(
            Shell, Worker, fun(_) -> make_ref() end, {async, Test}
        ),
        ok = beamtalk_repl_shell:interrupt(Shell),
        Err =
            receive
                {eval_error, E, _, _} -> E
            after 5000 -> error(no_interrupt_reply)
            end,
        JobMon = erlang:monitor(process, Job),
        Job ! release,
        receive
            {'DOWN', JobMon, process, Job, _} -> ok
        after 60000 -> error(install_job_did_not_finish)
        end,
        beamtalk_repl_shell:stop(Shell),
        {Err, NameAtom}
    after
        meck:unload(GateModule)
    end.

%% BT-5923: the same kill, parked at the start of the source store, at every
%% other path that stores source after a load: file load, inline load, reload,
%% method removal, new class and rewrite. After the killed caller's install has
%% finished, the stored source is the source that was loaded.
t_kill_before_store_each_site(Proj) ->
    Id = beamtalk_test_unique:id(),
    %% file load of a new class
    N1 = "KillSiteFile" ++ Id,
    P1 = write_bt(Proj, N1 ++ ".bt", class_with_marker(N1, "fileMarker")),
    kill_site(N1, "fileMarker", fun() ->
        beamtalk_repl_loader:handle_load(
            P1, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
        )
    end),
    %% inline load of a new class
    N2 = "KillSiteInline" ++ Id,
    kill_site(N2, "inlineMarker", fun() ->
        beamtalk_repl_loader:handle_load_source(
            class_with_marker(N2, "inlineMarker"), "inline", beamtalk_repl_state:new()
        )
    end),
    %% stateless reload of a changed file
    N3 = "KillSiteReload" ++ Id,
    P3 = write_bt(Proj, N3 ++ ".bt", class_with_marker(N3, "base")),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        P3, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    ok = file:write_file(P3, class_with_marker(N3, "reloadMarker")),
    kill_site(N3, "reloadMarker", fun() -> beamtalk_repl_loader_reload:reload_class_file(P3) end),
    %% method removal
    N4 = "KillSiteRemove" ++ Id,
    P4 = write_bt(Proj, N4 ++ ".bt", class_with_marker(N4, "doomed")),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        P4, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    kill_site(N4, {absent, "doomed"}, fun() ->
        beamtalk_repl_loader_methods:remove_method(list_to_binary(N4), doomed, instance)
    end),
    %% new class from the REPL
    N5 = "KillSiteNew" ++ Id,
    P5 = filename:join(live_project_dir(), N5 ++ ".bt"),
    kill_site(N5, "newMarker", fun() ->
        beamtalk_repl_loader_newclass:new_class(
            class_with_marker(N5, "newMarker"), list_to_binary(P5)
        )
    end),
    %% rewrite (the install half of a rename)
    N6 = "KillSiteRewrite" ++ Id,
    {_, _} = load_race_class(N6),
    Source = unicode:characters_to_binary(
        beamtalk_workspace_meta:get_class_source(list_to_binary(N6))
    ),
    {Start, 1} = binary:match(Source, <<"0">>, [{scope, {byte_size(Source) - 3, 3}}]),
    Site = #{
        class => list_to_binary(N6),
        source_file => undefined,
        span => #{start => Start, 'end' => Start + 1},
        new_text => <<"5">>
    },
    kill_site(N6, "\n    5\n", fun() ->
        beamtalk_repl_loader_rewrite:rewrite_sites(undefined, [Site])
    end).

class_with_marker(Name, Marker) ->
    list_to_binary("Object subclass: " ++ Name ++ "\n  v => 1\n  " ++ Marker ++ " => 2\n").

%% Kill the caller of `Install` at the start of `Name`'s source store, finish
%% the job, and check the stored source: it holds `Marker`, or (`{absent, M}`) no
%% longer holds it.
kill_site(Name, Expect, Install) ->
    NameBin = list_to_binary(Name),
    kill_caller_at(store, NameBin, list_to_atom(Name), Install),
    Stored = beamtalk_workspace_meta:get_class_source(NameBin),
    ?assertNotEqual(undefined, Stored),
    case Expect of
        {absent, M} -> ?assertEqual({Name, false}, {Name, string:find(Stored, M) =/= nomatch});
        M -> ?assertEqual({Name, true}, {Name, string:find(Stored, M) =/= nomatch})
    end.

%% The ChangeLog entries recorded for one class, so the test does not clear the
%% shared log other cases in this fixture read.
class_changelog_entries(NameBin) ->
    [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= NameBin
    ].

t_reload_method_definition_no_source() ->
    %% No class source recorded for this name → compile_error, empty binary.
    MethodInfo = #{class_name => <<"NoSuchClassForReload9999">>, selector => <<"foo">>},
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:reload_method_definition(
        MethodInfo, [<<"w">>], "foo => 1", State
    ),
    ?assertMatch({error, {compile_error, _}, <<>>, [<<"w">>], _}, Result).

t_reload_method_definition_compile_error(Proj) ->
    %% A class with recorded source, but a method body that fails to recompile,
    %% takes the {error, Reason} branch of install_method_with_source.
    Path = write_bt(Proj, "LoaderBadM.bt", <<"Object subclass: LoaderBadM\n  v => 1\n">>),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    MethodInfo = #{
        class_name => <<"LoaderBadM">>,
        selector => <<"broken">>,
        method_source => <<"broken => @@@ invalid @@@">>
    },
    Result = beamtalk_repl_loader:reload_method_definition(
        MethodInfo, [], "LoaderBadM >> broken => @@@ invalid @@@", State1
    ),
    ?assertMatch({error, _, <<>>, [], _}, Result).

%% Read the live workspace project_path so new-class targets land inside the
%% project tree that classify_source_file/1 actually checks (robust against any
%% workspace_meta restart between setup and test execution).
live_project_dir() ->
    {ok, #{project_path := PP}} = beamtalk_workspace_meta:get_metadata(),
    binary_to_list(PP).

t_new_class_success(_Proj) ->
    Proj = live_project_dir(),
    Name = "NewClassOk" ++ beamtalk_test_unique:id(),
    Path = filename:join(Proj, Name ++ ".bt"),
    file:delete(Path),
    Src = "Object subclass: " ++ Name ++ "\n  greet => 1\n",
    Result = beamtalk_repl_loader_newclass:new_class(list_to_binary(Src), list_to_binary(Path)),
    ?assertMatch({ok, [_ | _]}, Result).

t_new_class_target_exists(_Proj) ->
    Proj = live_project_dir(),
    Path = filename:join(Proj, "NewClassExists.bt"),
    ok = file:write_file(Path, <<"placeholder">>),
    {error, Err} = beamtalk_repl_loader_newclass:new_class(
        <<"Object subclass: NewClassExists">>, list_to_binary(Path)
    ),
    ?assertEqual(target_exists, Err#beamtalk_error.kind).

t_new_class_outside_project() ->
    %% A path outside the workspace project_path is rejected before compiling.
    Tmp = unicode:characters_to_list(element(2, beamtalk_file:'tempDirectory'())),
    Path =
        Tmp ++ "/bt_outside_" ++ beamtalk_test_unique:id() ++
            "/Outsider.bt",
    {error, Err} = beamtalk_repl_loader_newclass:new_class(
        <<"Object subclass: Outsider">>, list_to_binary(Path)
    ),
    ?assertEqual(target_outside_project, Err#beamtalk_error.kind).

t_new_class_name_mismatch(_Proj) ->
    Proj = live_project_dir(),
    %% Declared class name does not match the file basename.
    Path = filename:join(Proj, "MismatchFile.bt"),
    file:delete(Path),
    {error, Err} = beamtalk_repl_loader_newclass:new_class(
        <<"Object subclass: SomethingElse\n  v => 1\n">>, list_to_binary(Path)
    ),
    ?assertEqual(class_name_mismatch, Err#beamtalk_error.kind).

t_new_class_already_loaded(_Proj) ->
    Proj = live_project_dir(),
    %% Create a class, then attempt to create it again at a fresh path → the
    %% name is already loaded in the registry.
    Name = "NewClassDup" ++ beamtalk_test_unique:id(),
    Path1 = filename:join(Proj, Name ++ ".bt"),
    file:delete(Path1),
    Src = "Object subclass: " ++ Name ++ "\n  v => 1\n",
    {ok, _} = beamtalk_repl_loader_newclass:new_class(list_to_binary(Src), list_to_binary(Path1)),
    %% Second attempt at a different in-project path whose basename equals the
    %% class name (so the name check passes) reaches the already-loaded branch.
    Path3 = filename:join(filename:join(Proj, "sub"), Name ++ ".bt"),
    ok = filelib:ensure_dir(Path3),
    file:delete(Path3),
    {error, Err} = beamtalk_repl_loader_newclass:new_class(
        list_to_binary(Src), list_to_binary(Path3)
    ),
    ?assertEqual(class_already_loaded, Err#beamtalk_error.kind).

t_new_class_compile_error(_Proj) ->
    Proj = live_project_dir(),
    Path = filename:join(Proj, "BadNewClass.bt"),
    file:delete(Path),
    {error, Err} = beamtalk_repl_loader_newclass:new_class(
        <<"@@@ not valid beamtalk @@@">>, list_to_binary(Path)
    ),
    %% Compile failure is surfaced as a structured #beamtalk_error{}.
    ?assert(is_record(Err, beamtalk_error)).

t_compute_package_module_name(_Proj) ->
    %% With workspace_meta carrying a project_path AND a package name (from the
    %% beamtalk.toml written in setup), a file under src/ resolves to a
    %% package-qualified module name bt@loaderpkg@widget.
    Proj = live_project_dir(),
    Path = filename:join([Proj, "src", "Widget.bt"]),
    Result = beamtalk_repl_loader_reload:compute_package_module_name(Path),
    ?assertEqual({ok, <<"bt@loaderpkg@widget">>}, Result).

t_compute_package_module_name_test_dir(_Proj) ->
    %% A file under test/ resolves to bt@loaderpkg@test@<module>.
    Proj = live_project_dir(),
    Path = filename:join([Proj, "test", "WidgetTest.bt"]),
    Result = beamtalk_repl_loader_reload:compute_package_module_name(Path),
    ?assertEqual({ok, <<"bt@loaderpkg@test@widget_test">>}, Result).

t_compute_package_module_name_outside_subdirs(_Proj) ->
    %% A file in the project root but outside src/ and test/ falls back to the
    %% bt@<stem> form (the port's `none` root).
    Proj = live_project_dir(),
    Path = filename:join([Proj, "Widget.bt"]),
    Result = beamtalk_repl_loader_reload:compute_package_module_name(Path),
    ?assertEqual({ok, <<"bt@widget">>}, Result).

t_compute_package_module_name_fixture(_Proj) ->
    %% A package fixture (test/fixtures/) is named by its stem, as `beamtalk test`
    %% names it (BT-4868), not bt@loaderpkg@test@fixtures@helper.
    Proj = live_project_dir(),
    Path = filename:join([Proj, "test", "fixtures", "Helper.bt"]),
    ?assertEqual(
        {ok, <<"bt@helper">>}, beamtalk_repl_loader_reload:compute_package_module_name(Path)
    ),
    %% ...at any depth, as `beamtalk test test/http1` finds test/http1/fixtures/.
    Nested = filename:join([Proj, "test", "http1", "fixtures", "Helper.bt"]),
    ?assertEqual(
        {ok, <<"bt@helper">>}, beamtalk_repl_loader_reload:compute_package_module_name(Nested)
    ),
    %% A test file merely named fixtures.bt is not in a fixtures directory.
    NotDir = filename:join([Proj, "test", "fixtures.bt"]),
    ?assertEqual(
        {ok, <<"bt@loaderpkg@test@fixtures">>},
        beamtalk_repl_loader_reload:compute_package_module_name(NotDir)
    ).

%% White-box: plants and clears the `'$beamtalk_author'` / `'$beamtalk_author_kind'` process-dictionary stamp that the loader records as the changelog author.
t_new_class_agent_author(_Proj) ->
    %% When the submission boundary stamps $beamtalk_author / $beamtalk_author_kind
    %% into the process dictionary, emit_new_class_entry records them. This drives
    %% new_class_author/0 and new_class_author_kind/0's agent branches.
    Proj = live_project_dir(),
    Name = "AgentClass" ++ beamtalk_test_unique:id(),
    Path = filename:join(Proj, Name ++ ".bt"),
    file:delete(Path),
    erlang:put('$beamtalk_author', <<"agent">>),
    erlang:put('$beamtalk_author_kind', agent),
    try
        Src = "Object subclass: " ++ Name ++ "\n  v => 1\n",
        Result = beamtalk_repl_loader_newclass:new_class(list_to_binary(Src), list_to_binary(Path)),
        ?assertMatch({ok, [_ | _]}, Result)
    after
        erlang:erase('$beamtalk_author'),
        erlang:erase('$beamtalk_author_kind')
    end.

t_handle_load_protocol(Proj) ->
    %% A protocol definition file routes through load_protocol_module/3 instead
    %% of the class path (the {ok, protocol_definition, ...} compile result).
    Path = write_bt(
        Proj, "GreetableProto.bt", <<"Protocol define: GreetableProto\n  greet -> String\n">>
    ),
    State = beamtalk_repl_state:new(),
    {ok, ClassNames, NewState} = beamtalk_repl_loader:handle_load(
        Path, State, beamtalk_repl_compiler:build_class_indexes()
    ),
    ?assertEqual([#{name => "GreetableProto", superclass => "Object"}], ClassNames),
    %% Module state is workspace state (ADR 0157): the load leaves the session as is.
    ?assertEqual(State, NewState).

t_handle_load_3_protocol(Proj) ->
    %% Protocol routing through the /3 (prebuilt-indexes) arity.
    Path = write_bt(
        Proj, "Greetable3Proto.bt", <<"Protocol define: Greetable3Proto\n  hi -> String\n">>
    ),
    State = beamtalk_repl_state:new(),
    {ok, ClassNames, _NewState} = beamtalk_repl_loader:handle_load(Path, State, #{}),
    ?assertEqual([#{name => "Greetable3Proto", superclass => "Object"}], ClassNames).

%% White-box: plants and clears the `'$beamtalk_author_kind'` process-dictionary stamp that the loader records with the changelog author.
t_new_class_author_kind_only(_Proj) ->
    %% Only $beamtalk_author_kind is set (no explicit $beamtalk_author): the
    %% default-author path maps the agent kind to <<"agent">> (line in
    %% new_class_default_author/0).
    Proj = live_project_dir(),
    Name = "KindOnly" ++ beamtalk_test_unique:id(),
    Path = filename:join(Proj, Name ++ ".bt"),
    file:delete(Path),
    erlang:put('$beamtalk_author_kind', agent),
    try
        Src = "Object subclass: " ++ Name ++ "\n  v => 1\n",
        Result = beamtalk_repl_loader_newclass:new_class(list_to_binary(Src), list_to_binary(Path)),
        ?assertMatch({ok, [_ | _]}, Result)
    after
        erlang:erase('$beamtalk_author_kind')
    end.

t_handle_load_source_protocol() ->
    State = beamtalk_repl_state:new(),
    {ok, ClassNames, _NewState} = beamtalk_repl_loader:handle_load_source(
        <<"Protocol define: InlineProto\n  tick -> Integer\n">>, "inline-proto", State
    ),
    ?assertEqual([#{name => "InlineProto", superclass => "Object"}], ClassNames).

t_reload_class_file_protocol(Proj) ->
    %% Stateless reload of a protocol file → install_protocol/3.
    Path = write_bt(
        Proj, "ReloadProto.bt", <<"Protocol define: ReloadProto\n  ping -> Boolean\n">>
    ),
    Result = beamtalk_repl_loader_reload:reload_class_file(Path),
    ?assertMatch({ok, [#{name := "ReloadProto"}]}, Result).

%% ADR 0127 §11 / BT-3593: editing a protocol file and reloading it
%% recompiles+reinstalls every loaded, source-backed user too — not just the
%% protocol module itself. Proven here by checking the USER's own compiled
%% module binary actually changed (not merely that the reload "succeeded"),
%% since a stale-but-successful reload would otherwise look identical.
t_protocol_reload_fanout_reaches_user(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt3593Greeter" ++ N,
    UserName = "Bt3593GreeterUser" ++ N,
    ProtoPath = write_bt(
        Proj,
        ProtoName ++ ".bt",
        list_to_binary("Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hello\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _ProtoClasses, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserPath = write_bt(
        Proj,
        UserName ++ ".bt",
        list_to_binary("Value subclass: " ++ UserName ++ "\n  uses: " ++ ProtoName ++ "\n")
    ),
    {ok, _UserClasses, _State2} = beamtalk_repl_loader:handle_load(
        UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),

    UserNameAtom = list_to_atom(UserName),
    SrcBefore = stored_method_source(UserNameAtom, greet),
    ?assert(binary:match(SrcBefore, <<"hello">>) =/= nomatch),

    %% Edit the protocol: `greet` now returns "hi" instead of "hello".
    ok = file:write_file(
        ProtoPath, "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hi\"\n"
    ),

    Result = beamtalk_repl_loader_reload:reload_class_file(ProtoPath),
    ?assertMatch({ok, _}, Result),
    {ok, ReloadedClasses} = Result,
    ReloadedNames = [Name || #{name := Name} <- ReloadedClasses],
    ?assert(lists:member(ProtoName, ReloadedNames)),
    ?assert(lists:member(UserName, ReloadedNames)),

    %% The user's own flattened `greet` genuinely changed — proof the
    %% fan-out actually recompiled it against the NEW protocol source, not
    %% merely reinstalled the same old code.
    SrcAfter = stored_method_source(UserNameAtom, greet),
    ?assert(binary:match(SrcAfter, <<"hi">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(SrcAfter, <<"hello">>)).

%% BT-6236: the session path (a protocol defined at the REPL) and the stateless
%% path (`reload_class_file/1` on the protocol's file) both recompile a loaded
%% user against the new provisions: the user's own flattened method changes,
%% the reply names the protocol and then the user, and nothing is left on the
%% old code. Same user, same edit sequence, one step through each path.
t_inline_protocol_definition_fans_out(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt6236Greeter" ++ N,
    UserName = "Bt6236GreeterUser" ++ N,
    ProtoPath = write_bt(
        Proj,
        ProtoName ++ ".bt",
        list_to_binary("Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hello\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserPath = write_bt(
        Proj,
        UserName ++ ".bt",
        list_to_binary("Value subclass: " ++ UserName ++ "\n  uses: " ++ ProtoName ++ "\n")
    ),
    {ok, _, State2} = beamtalk_repl_loader:handle_load(
        UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserAtom = list_to_atom(UserName),
    ?assert(binary:match(stored_method_source(UserAtom, greet), <<"hello">>) =/= nomatch),

    %% Session path: the protocol is redefined at the REPL.
    InlineSource =
        "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hey\"\n",
    {ok, _, _, _, _State3} = beamtalk_repl_eval:do_eval(InlineSource, State2),
    InlineSrc = stored_method_source(UserAtom, greet),
    ?assert(binary:match(InlineSrc, <<"hey">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(InlineSrc, <<"hello">>)),

    %% Stateless path: the same edit through the protocol's file.
    ok = file:write_file(
        ProtoPath, "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hi\"\n"
    ),
    {ok, Reloaded} = beamtalk_repl_loader_reload:reload_class_file(ProtoPath),
    ?assertEqual(
        [ProtoName, UserName],
        [Name || #{name := Name} <- Reloaded]
    ),
    FileSrc = stored_method_source(UserAtom, greet),
    ?assert(binary:match(FileSrc, <<"hi">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(FileSrc, <<"hey">>)).

%% BT-4394: a protocol reload inside a `load_project` batch
%% (`reload_class_file/3`) tags every compile it issues — the protocol's own
%% and each fan-out user's recompile — with the batch's `project_batch`, so
%% a fan-out mid-batch never resets the compiler port's verified batch.
t_protocol_reload_fanout_carries_project_batch(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt4394Greeter" ++ N,
    UserName = "Bt4394GreeterUser" ++ N,
    ProtoPath = write_bt(
        Proj,
        ProtoName ++ ".bt",
        list_to_binary("Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hello\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserPath = write_bt(
        Proj,
        UserName ++ ".bt",
        list_to_binary("Value subclass: " ++ UserName ++ "\n  uses: " ++ ProtoName ++ "\n")
    ),
    {ok, _, _State2} = beamtalk_repl_loader:handle_load(
        UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    ok = file:write_file(
        ProtoPath, "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hi\"\n"
    ),

    Batch = #{project_batch => <<"bt4394-", (list_to_binary(N))/binary>>},
    meck:new(beamtalk_repl_compiler, [passthrough]),
    try
        Result = beamtalk_repl_loader_reload:reload_class_file(ProtoPath, undefined, Batch),
        ?assertMatch({ok, _}, Result),
        {ok, ReloadedClasses} = Result,
        ?assert(lists:member(UserName, [Name || #{name := Name} <- ReloadedClasses])),
        CompiledPaths = [
            {filename:basename(Path), maps:get(project_batch, Indexes, missing)}
         || {_Pid, {beamtalk_repl_compiler, compile_file, [_, Path, _, _, Indexes]}, _Ret} <-
                meck:history(beamtalk_repl_compiler)
        ],
        ExpectedBatch = maps:get(project_batch, Batch),
        ?assertEqual(
            lists:sort([{ProtoName ++ ".bt", ExpectedBatch}, {UserName ++ ".bt", ExpectedBatch}]),
            lists:sort(CompiledPaths)
        )
    after
        meck:unload(beamtalk_repl_compiler)
    end.

%% All-or-nothing: a protocol edit that a loaded user cannot satisfy (here,
%% a newly-added required method the user never implemented) is rejected
%% wholesale — neither the protocol nor the user is reinstalled — and the
%% error names the failing user.
t_protocol_reload_rejected_names_failing_user(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt3593Rej" ++ N,
    UserName = "Bt3593RejUser" ++ N,
    ProtoPath = write_bt(
        Proj,
        ProtoName ++ ".bt",
        list_to_binary("Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hello\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserPath = write_bt(
        Proj,
        UserName ++ ".bt",
        list_to_binary("Value subclass: " ++ UserName ++ "\n  uses: " ++ ProtoName ++ "\n")
    ),
    {ok, _, _State2} = beamtalk_repl_loader:handle_load(
        UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),

    UserNameAtom = list_to_atom(UserName),
    SrcBefore = stored_method_source(UserNameAtom, greet),

    %% Add a NEW required method (no body) the user does not implement — a
    %% static conformance error on the user's own recompile (ADR 0127 §3
    %% step 5), not merely a does-not-understand warning at call sites.
    ok = file:write_file(
        ProtoPath,
        "Protocol define: " ++ ProtoName ++
            "\n  shout -> String\n\n  greet -> String => \"hello\"\n"
    ),

    Result = beamtalk_repl_loader_reload:reload_class_file(ProtoPath),
    ?assertMatch({error, _}, Result),
    {error, Err} = Result,
    ?assert(is_record(Err, beamtalk_error)),
    Msg = Err#beamtalk_error.message,
    ?assertNotEqual(nomatch, binary:match(element(2, Msg), list_to_binary(UserName))),

    %% All-or-nothing: the user's flattened `greet` is untouched by the
    %% rejected reload — the protocol edit never installed anywhere.
    SrcAfter = stored_method_source(UserNameAtom, greet),
    ?assertEqual(SrcBefore, SrcAfter).

%% A fan-out user with no workspace-tracked source (never `:load`ed, so
%% `beamtalk_workspace_meta` never recorded a source for it — simulated here
%% by removing its tracked source after loading it) keeps its old code: the
%% reload still succeeds for the protocol and every OTHER, source-backed
%% user, and the untracked user is simply absent from the result.
t_protocol_reload_skips_user_without_tracked_source(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt3593Skip" ++ N,
    UserName = "Bt3593SkipUser" ++ N,
    ProtoPath = write_bt(
        Proj,
        ProtoName ++ ".bt",
        list_to_binary("Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hello\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UserPath = write_bt(
        Proj,
        UserName ++ ".bt",
        list_to_binary("Value subclass: " ++ UserName ++ "\n  uses: " ++ ProtoName ++ "\n")
    ),
    {ok, _, _State2} = beamtalk_repl_loader:handle_load(
        UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% Simulate "no workspace source" without a second, harder-to-construct
    %% loading path: drop the just-recorded tracked source directly.
    ok = beamtalk_workspace_meta:remove_class_source(list_to_binary(UserName)),

    ok = file:write_file(
        ProtoPath, "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hi\"\n"
    ),
    Result = beamtalk_repl_loader_reload:reload_class_file(ProtoPath),
    ?assertMatch({ok, _}, Result),
    {ok, ReloadedClasses} = Result,
    ReloadedNames = [Name || #{name := Name} <- ReloadedClasses],
    ?assert(lists:member(ProtoName, ReloadedNames)),
    ?assertNot(lists:member(UserName, ReloadedNames)).

%% Stdlib protocols are read-only in the workspace: reloading a protocol
%% file under a `stdlib/src/' path is refused outright, before compiling a
%% single user.
t_protocol_reload_refuses_stdlib(Proj) ->
    N = beamtalk_test_unique:id(),
    ProtoName = "Bt3593Stdlib" ++ N,
    StdlibDir = filename:join([Proj, "stdlib", "src"]),
    ok = filelib:ensure_dir(filename:join(StdlibDir, "anchor")),
    ProtoPath = filename:join(StdlibDir, ProtoName ++ ".bt"),
    ok = file:write_file(
        ProtoPath, "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hello\"\n"
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        ProtoPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),

    ok = file:write_file(
        ProtoPath, "Protocol define: " ++ ProtoName ++ "\n  greet -> String => \"hi\"\n"
    ),
    Result = beamtalk_repl_loader_reload:reload_class_file(ProtoPath),
    ?assertMatch({error, _}, Result),
    {error, Err} = Result,
    ?assert(is_record(Err, beamtalk_error)),
    Msg = Err#beamtalk_error.message,
    ?assertNotEqual(nomatch, binary:match(element(2, Msg), <<"read-only">>)).

%% Claude BeamTalk Review finding on BT-3593's PR: `rollback_one_install/2`'s
%% class branch must merge `beamtalk_workspace_meta:all_protocol_sources/0`
%% (the ambient snapshot) into its rollback `protocol_sources` map, not just
%% the reloaded file's own `OldProtocolSources` — otherwise a fan-out user
%% that `uses:` MORE THAN ONE protocol fails its OWN rollback recompile with
%% an "unknown protocol" diagnostic (the other protocol's source is simply
%% missing from the map), leaving it stuck on its NEW post-reload code while
%% every other rolled-back sibling correctly reverts to old code — exactly
%% the half-applied state the two-stage all-or-nothing design exists to
%% prevent.
%%
%% Reproduced by injecting a stage-2 install failure (via `meck`, mirroring
%% `beamtalk_repl_loader_rewrite_sites_tests.erl`'s `partial_install_failure`
%% — see that module's own doc for why `meck` is used at all) on a SECOND,
%% unrelated fan-out user, so a multi-protocol user installed just before it
%% is the one whose rollback must succeed. Install order is deterministic
%% regardless of `beamtalk_protocol_registry:users_of/1`'s own (unspecified)
%% `ets` `bag` ordering: `discover_fanout_targets/1` runs `lists:usort/1`
%% over the combined user-atom list before compiling/installing, so classes
%% always install in alphabetical order by name — `MultiName` sorts before
%% `SimpleName` (both share the `"Bt3593Rb"` prefix, differing only at
%% `"Multi"` vs. `"Simple"`).
t_protocol_reload_rollback_merges_ambient_protocol_sources(Proj) ->
    N = beamtalk_test_unique:id(),
    P1Name = "Bt3593RbP1" ++ N,
    P2Name = "Bt3593RbP2" ++ N,
    MultiName = "Bt3593RbMulti" ++ N,
    SimpleName = "Bt3593RbSimple" ++ N,
    SimpleFile = SimpleName ++ ".bt",
    P1Path = write_bt(
        Proj,
        P1Name ++ ".bt",
        list_to_binary("Protocol define: " ++ P1Name ++ "\n  foo -> String => \"old\"\n")
    ),
    P2Path = write_bt(
        Proj,
        P2Name ++ ".bt",
        list_to_binary("Protocol define: " ++ P2Name ++ "\n  bar -> String => \"bar\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        P1Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, State2} = beamtalk_repl_loader:handle_load(
        P2Path, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    MultiPath = write_bt(
        Proj,
        MultiName ++ ".bt",
        list_to_binary(
            "Value subclass: " ++ MultiName ++ "\n  uses: " ++ P1Name ++ "\n  uses: " ++
                P2Name ++ "\n"
        )
    ),
    {ok, _, State3} = beamtalk_repl_loader:handle_load(
        MultiPath, State2, beamtalk_repl_compiler:build_class_indexes()
    ),
    SimplePath = write_bt(
        Proj,
        SimpleFile,
        list_to_binary("Value subclass: " ++ SimpleName ++ "\n  uses: " ++ P1Name ++ "\n")
    ),
    {ok, _, _State4} = beamtalk_repl_loader:handle_load(
        SimplePath, State3, beamtalk_repl_compiler:build_class_indexes()
    ),

    MultiAtom = list_to_atom(MultiName),
    FooBefore = stored_method_source(MultiAtom, foo),
    ?assert(binary:match(FooBefore, <<"old">>) =/= nomatch),

    meck:new(beamtalk_repl_loader_reload, [passthrough]),
    meck:expect(beamtalk_repl_loader_reload, install_reload_result, fun(Compiled, LoadPath) ->
        case filename:basename(LoadPath) of
            SimpleFile -> {error, {injected_fault, install_anomaly}};
            _ -> meck:passthrough([Compiled, LoadPath])
        end
    end),
    try
        ok = file:write_file(
            P1Path, "Protocol define: " ++ P1Name ++ "\n  foo -> String => \"new\"\n"
        ),
        Result = beamtalk_repl_loader_reload:reload_class_file(P1Path),
        ?assertMatch({error, _}, Result),

        %% The rollback recompile must succeed even though Multi `uses:` TWO
        %% protocols — before the fix, this failed with "unknown protocol
        %% P2Name" (P2's source missing from the rollback's protocol_sources
        %% map), leaving Multi stuck on its NEW `foo`.
        FooAfter = stored_method_source(MultiAtom, foo),
        ?assertEqual(FooBefore, FooAfter)
    after
        meck:unload(beamtalk_repl_loader_reload)
    end.

%% BT-3773: `install_reload_result/2` now returns a bare `#beamtalk_error{}`
%% (e.g. `abi_mismatch`) as the failure reason, where it used to return
%% `{load_error, _}`. The protocol fan-out's rollback and its structured
%% wrapper error must handle that shape: the reload fails with a
%% `runtime_error` naming the abi_mismatch message, and the already-installed
%% protocol module is rolled back to its previous source.
t_protocol_reload_fanout_bare_structured_error(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt3773FoP" ++ N,
    UName = "Bt3773FoUser" ++ N,
    UFile = UName ++ ".bt",
    PPath = write_bt(
        Proj,
        PName ++ ".bt",
        list_to_binary("Protocol define: " ++ PName ++ "\n  foo -> String => \"old\"\n")
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    UPath = write_bt(
        Proj,
        UFile,
        list_to_binary("Value subclass: " ++ UName ++ "\n  uses: " ++ PName ++ "\n")
    ),
    {ok, _, _State2} = beamtalk_repl_loader:handle_load(
        UPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    UAtom = list_to_atom(UName),
    FooBefore = stored_method_source(UAtom, foo),
    ?assert(binary:match(FooBefore, <<"old">>) =/= nomatch),
    AbiError = beamtalk_error:with_hint(
        beamtalk_error:new(abi_mismatch, UAtom), <<"Recompile with the current compiler.">>
    ),
    meck:new(beamtalk_repl_loader_reload, [passthrough]),
    meck:expect(beamtalk_repl_loader_reload, install_reload_result, fun(Compiled, LoadPath) ->
        case filename:basename(LoadPath) of
            UFile -> {error, AbiError};
            _ -> meck:passthrough([Compiled, LoadPath])
        end
    end),
    try
        ok = file:write_file(
            PPath, "Protocol define: " ++ PName ++ "\n  foo -> String => \"new\"\n"
        ),
        Result = beamtalk_repl_loader_reload:reload_class_file(PPath),
        ?assertMatch({error, #beamtalk_error{kind = runtime_error}}, Result),
        {error, #beamtalk_error{message = Msg}} = Result,
        ?assert(binary:match(element(2, Msg), <<"abi_mismatch">>) =/= nomatch),
        ?assertEqual(FooBefore, stored_method_source(UAtom, foo))
    after
        meck:unload(beamtalk_repl_loader_reload)
    end.

t_new_class_multiple_classes(_Proj) ->
    %% A source declaring two classes is rejected by declared_class_name/1,
    %% surfacing through new_class_validate_and_install's NameErr passthrough.
    Proj = live_project_dir(),
    Path = filename:join(Proj, "MultiClass.bt"),
    file:delete(Path),
    Src = "Object subclass: MultiClass\n  v => 1\nObject subclass: SecondClass\n  w => 2\n",
    Result = beamtalk_repl_loader_newclass:new_class(list_to_binary(Src), list_to_binary(Path)),
    ?assertMatch({error, _}, Result).

t_reload_method_definition_existing(_Proj) ->
    Proj = live_project_dir(),
    %% Patch a method that already exists on disk. The flushability path then
    %% reads the disk source and resolves the method span (prev_source + span),
    %% exercising resolve_span_entry's success branch.
    Path = write_bt(
        Proj,
        "LoaderExisting.bt",
        <<"Object subclass: LoaderExisting\n  value => 1\n  doubled => self.value * 2\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    MethodInfo = #{
        class_name => <<"LoaderExisting">>,
        selector => <<"doubled">>,
        method_source => <<"doubled => self.value * 3">>
    },
    Result = beamtalk_repl_loader:reload_method_definition(
        MethodInfo, [], "LoaderExisting >> doubled => self.value * 3", State1
    ),
    ?assertMatch({ok, <<"LoaderExisting>>doubled">>, <<>>, _, _}, Result).

t_reload_method_definition_autoflush(Proj) ->
    %% With autoflush enabled, a durable method patch triggers do_autoflush/0.
    %% The flush is best-effort; we only assert the patch itself succeeds.
    ok = beamtalk_workspace_meta:set_setting(autoflush, true),
    try
        Path = write_bt(
            Proj, "LoaderFlush.bt", <<"Object subclass: LoaderFlush\n  value => 1\n">>
        ),
        State0 = beamtalk_repl_state:new(),
        {ok, _, State1} = beamtalk_repl_loader:handle_load(
            Path, State0, beamtalk_repl_compiler:build_class_indexes()
        ),
        MethodInfo = #{
            class_name => <<"LoaderFlush">>,
            selector => <<"tripled">>,
            method_source => <<"tripled => self.value * 3">>
        },
        Result = beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], "LoaderFlush >> tripled => self.value * 3", State1
        ),
        ?assertMatch({ok, <<"LoaderFlush>>tripled">>, <<>>, _, _}, Result)
    after
        beamtalk_workspace_meta:set_setting(autoflush, false)
    end.

%% A brand-new method (no prior on-disk span) flushed to a 2-space
%% indented class body is written at that indentation, NOT at column 0. The
%% install hook reshapes the compiler's canonical column-0 body to the class's
%% sibling-method indentation at store time (new_method_entry/3), so flush's
%% verbatim append lands an indented method.
t_new_method_appends_indented(_Proj) ->
    %% Use the live workspace project_path so the patched class's sourceFile is
    %% classified flushable (robust against any workspace_meta restart between
    %% setup and execution — same convention as t_reload_method_definition_existing).
    Proj = live_project_dir(),
    %% Start from a clean ChangeLog so flush/0 only acts on this test's entry
    %% (the integration fixture's log is shared across sub-tests).
    ok = beamtalk_workspace_changelog:clear(),
    %% A 2-space-indented class body with one sibling method. The brand-new
    %% method must be appended at that 2-space indentation, not at column 0.
    Path = write_bt_under(
        Proj,
        "src",
        "IndentAppend.bt",
        <<"Actor subclass: IndentAppend\n  state: v = 1\n\n  value -> Integer =>\n    self.v\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% `bumped' does not exist on disk → selector_not_found → new_method_entry/3.
    %% The structured install path carries a real method body (unlike the bare
    %% `>>' path), so the reshaped, appended source is non-empty.
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        <<"IndentAppend">>,
        <<"bumped">>,
        <<"bumped -> Integer =>\n  self.v + 1">>,
        durable,
        <<"test">>,
        human,
        [],
        State1
    ),
    {ok, _Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(Path),
    Lines = binary:split(Final, <<"\n">>, [global]),
    %% The appended method's signature line must carry the class body's 2-space
    %% indent — i.e. the column-0 bug is gone.
    SigLines = [L || L <- Lines, contains(L, <<"bumped -> Integer">>)],
    ?assertMatch([_ | _], SigLines),
    lists:foreach(
        fun(L) ->
            ?assertMatch(<<"  bumped", _/binary>>, L),
            %% And not be at column 0.
            ?assertNotMatch(<<"bumped", _/binary>>, L)
        end,
        SigLines
    ).

%% True iff Needle occurs anywhere in Haystack.
contains(Haystack, Needle) ->
    binary:match(Haystack, Needle) =/= nomatch.

%%====================================================================
%% 'class-def' ChangeLog entry for redefining an existing class
%%====================================================================

%% Compiling a changed class definition for an *existing* class (the cockpit
%% `:def` tab's "Compile" action — a plain eval that classifies as a class
%% definition and routes through load_class_module/3) must record a pending
%% `'class-def'` ChangeLog entry. The `:def` tab's resubmitted skeleton is
%% round-trip-safe (modifier keywords, `field:`/`state:` keyword choice, `::`
%% type annotations), so — for a class with no methods to worry about
%% clamping around — the entry is `flushable: true` with a resolved on-disk
%% span.
t_load_class_module_redefinition_emits_class_def_entry(_Proj) ->
    %% Use the live workspace project_path so the redefined class's sourceFile
    %% is populated (robust against any workspace_meta restart between setup
    %% and execution — same convention as t_new_method_appends_indented /
    %% t_new_class_success).
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Path = write_bt_under(
        Proj, "src", "DefRedefine.bt", <<"Actor subclass: DefRedefine\n  state: x = 0\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    NewSource = "Actor subclass: DefRedefine\n  state: x = 1\n",
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    {ok, <<"DefRedefine">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefRedefine">>
    ],
    ?assertEqual('class-def', beamtalk_workspace_changelog:entry_kind(Entry)),
    ?assertEqual(undefined, beamtalk_workspace_changelog:entry_selector(Entry)),
    ?assertEqual(true, beamtalk_workspace_changelog:entry_flushable(Entry)),
    ?assertEqual(
        list_to_binary(Path), beamtalk_workspace_changelog:entry_source_file(Entry)
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(1, maps:get(flushed, Summary)),
    ?assertEqual(
        {ok, <<"Actor subclass: DefRedefine\n  state: x = 1\n">>}, file:read_file(Path)
    ).

%% Regression guard: a `'class-def'` redefinition must never splice over an
%% already-installed method's source — naively resolving a whole-class span
%% (header through the last *method*) and marking such entries flushable
%% would splice the `:def` tab's header+state-only skeleton over the
%% header+state+methods region on flush, permanently deleting every
%% method's source from disk. `beamtalk_compiler:resolve_class_span/2`
%% (`class_span.rs`) avoids this: its span deliberately clamps to end
%% before the first method, so the entry becomes flushable while still
%% never touching the method — the resolved span covers only the header +
%% state region ahead of `double`, so splicing the redefined skeleton in
%% leaves the method's source byte-identical.
t_load_class_module_redefinition_preserves_existing_methods(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Original =
        <<
            "Actor subclass: DefWithMethod\n"
            "  state: x = 0\n"
            "\n"
            "  double -> Integer =>\n"
            "    self.x * 2\n"
        >>,
    Path = write_bt_under(Proj, "src", "DefWithMethod.bt", Original),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% The `:def` tab's synthesized skeleton — header + state only, exactly
    %% like `beamtalk_repl_ops_browse:class_definition_text/7` produces —
    %% carries no methods.
    NewSource = "Actor subclass: DefWithMethod\n  state: x = 1\n",
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    {ok, <<"DefWithMethod">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefWithMethod">>
    ],
    ?assertEqual(true, beamtalk_workspace_changelog:entry_flushable(Entry)),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(1, maps:get(flushed, Summary)),
    {ok, Final} = file:read_file(Path),
    ?assertEqual(
        <<
            "Actor subclass: DefWithMethod\n"
            "  state: x = 1\n"
            "\n"
            "  double -> Integer =>\n"
            "    self.x * 2\n"
        >>,
        Final
    ).

%% Acceptance criterion: a class with `sealed`/`typed` modifiers and a
%% typed instance var survives a `:def` tab edit + flush cycle unchanged apart
%% from the intended edit. `NewSource` is built via
%% `beamtalk_repl_ops_browse:class_definition_text/7` — the exact function the
%% `:def` tab's Compile action resubmits — rather than a hand-typed literal,
%% so this proves the real skeleton the cockpit generates round-trips, not
%% just a hand-crafted flush-layer fixture (that lower-level coverage already
%% exists in beamtalk_workspace_flush_tests.erl:
%% flush_kinds_by_class_def_entry_kind/1).
t_load_class_module_redefinition_sealed_typed_round_trips(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Original =
        <<
            "sealed typed Value subclass: DefSealedTyped\n"
            "  field: x :: Integer = 0\n"
            "\n"
            "  double -> Integer =>\n"
            "    self.x * 2\n"
        >>,
    Path = write_bt_under(Proj, "src", "DefSealedTyped.bt", Original),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    NewState = [#{<<"name">> => <<"x">>, <<"default">> => <<"1">>, <<"type">> => <<"Integer">>}],
    NewDefinition = beamtalk_repl_ops_browse:class_definition_text(
        'DefSealedTyped', 'Value', NewState, true, true, false, #{kind => value}
    ),
    NewSource = binary_to_list(iolist_to_binary([NewDefinition, <<"\n">>])),
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    {ok, <<"DefSealedTyped">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefSealedTyped">>
    ],
    ?assertEqual(true, beamtalk_workspace_changelog:entry_flushable(Entry)),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(1, maps:get(flushed, Summary)),
    {ok, Final} = file:read_file(Path),
    ?assertEqual(
        <<
            "sealed typed Value subclass: DefSealedTyped\n"
            "  field: x :: Integer = 1\n"
            "\n"
            "  double -> Integer =>\n"
            "    self.x * 2\n"
        >>,
        Final
    ).

%% Regression guard: `add_class_def_flushability/2` is reached from
%% ANY successful redefinition through `load_class_module/3`, not only the
%% cockpit `:def` tab's own header+state-only skeleton — a raw REPL eval that
%% redefines an existing class with a FULL body (header + state + a method)
%% routes through the exact same path. Splicing such a `source` into the
%% disk span (which, by `resolve_class_span/2`'s own guarantee, stops before
%% the file's first method) would jam the new method text into the
%% header/state region while leaving the file's real method stale and
%% duplicated right after it — the mirror image, on the resubmitted-text
%% side, of the disk-side bug the original `t_load_class_module_redefinition_
%% preserves_existing_methods` guards against. Proves the fix: such an entry
%% is `flushable: false` and flush leaves the file untouched.
t_load_class_module_redefinition_with_methods_in_source_not_flushable(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Original =
        <<
            "Actor subclass: DefFullBody\n"
            "  state: x = 0\n"
            "\n"
            "  double -> Integer =>\n"
            "    self.x * 2\n"
        >>,
    Path = write_bt_under(Proj, "src", "DefFullBody.bt", Original),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% A raw REPL-typed redefinition — the whole class body, methods
    %% included — unlike the `:def` tab's own header+state-only skeleton.
    NewSource =
        "Actor subclass: DefFullBody\n"
        "  state: x = 1\n"
        "\n"
        "  double -> Integer =>\n"
        "    self.x * 3\n",
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    {ok, <<"DefFullBody">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefFullBody">>
    ],
    ?assertEqual(false, beamtalk_workspace_changelog:entry_flushable(Entry)),
    ?assertEqual(
        <<"class_def_source_not_skeleton_shaped">>,
        beamtalk_workspace_changelog:entry_not_flushable_reason(Entry)
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(0, maps:get(flushed, Summary)),
    {ok, Final} = file:read_file(Path),
    ?assertEqual(Original, Final).

%% (The mirror image of the "methods in
%% source" guard above, on the LEADING side instead of the trailing side): a
%% raw REPL-typed redefinition that includes a NEW leading `///` doc comment
%% — unlike the `:def` tab's own skeleton, which never carries one — must
%% not be treated as skeleton-shaped either. `resolve_class_span`'s span
%% deliberately starts at the class's own declaration line, never backing up
%% across a doc comment, so splicing a `source` whose comment sits BEFORE
%% that span into the disk region (which itself starts only at the header,
%% excluding the disk's own doc comment) would duplicate/misplace the
%% comment rather than losing data outright — still a corruption this guard
%% must catch.
t_load_class_module_redefinition_with_leading_comment_not_flushable(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Original = <<
        "/// Original doc.\n"
        "Actor subclass: DefLeadingComment\n"
        "  state: x = 0\n"
    >>,
    Path = write_bt_under(Proj, "src", "DefLeadingComment.bt", Original),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    NewSource =
        "/// New doc.\n"
        "Actor subclass: DefLeadingComment\n"
        "  state: x = 1\n",
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    {ok, <<"DefLeadingComment">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefLeadingComment">>
    ],
    ?assertEqual(false, beamtalk_workspace_changelog:entry_flushable(Entry)),
    ?assertEqual(
        <<"class_def_source_not_skeleton_shaped">>,
        beamtalk_workspace_changelog:entry_not_flushable_reason(Entry)
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(0, maps:get(flushed, Summary)),
    {ok, Final} = file:read_file(Path),
    ?assertEqual(Original, Final).

%% (The field-defaults gap, distinct from
%% the modifier/method-safety findings above): a COMPILED class's field
%% default-value TEXT is not recoverable from live reflection at all — only
%% `beamtalk_class_builder`-created (file-less) classes populate
%% `field_defaults`; `__beamtalk_meta/0` for a real `.bt` class carries only
%% the `field_has_default` boolean. So the `:def` tab's OWN
%% skeleton generator (`class_definition_text/7`, fed by
%% `beamtalk_repl_ops_browse:browse_class_definition/1`'s LIVE reflection —
%% not a hand-fed `State` list like
%% `t_load_class_module_redefinition_sealed_typed_round_trips` above) always
%% renders `default => null` for a compiled class's defaulted field. Proves
%% the fix end-to-end through the REAL browse pane: resubmitting exactly what
%% the cockpit shows for a class with a defaulted field is refused —
%% `flushable: false` — rather than silently deleting that default from disk
%% on flush.
t_load_class_module_redefinition_drops_default_not_flushable(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Original = <<
        "Actor subclass: DefDroppedDefault\n"
        "  state: x :: Integer = 42\n"
        "\n"
        "  double -> Integer =>\n"
        "    self.x * 2\n"
    >>,
    Path = write_bt_under(Proj, "src", "DefDroppedDefault.bt", Original),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% Fetch the definition text the cockpit `:def` tab would actually show —
    %% the real browse-class-definition op, not a hand-built `State` list.
    {value, BrowseValue} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-class-definition">>, #{<<"class">> => <<"DefDroppedDefault">>}, undefined, self()
    ),
    Definition = maps:get(<<"definition">>, BrowseValue),
    %% Confirms the reflection gap this test guards against is real: the
    %% live-reflected skeleton for a compiled class does NOT carry the
    %% on-disk default, even though `x` was declared `= 42`.
    ?assertEqual(nomatch, binary:match(Definition, <<"= 42">>)),
    NewSource = binary_to_list(iolist_to_binary([Definition, <<"\n">>])),
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    {ok, <<"DefDroppedDefault">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefDroppedDefault">>
    ],
    ?assertEqual(false, beamtalk_workspace_changelog:entry_flushable(Entry)),
    ?assertEqual(
        <<"class_def_would_drop_field_default">>,
        beamtalk_workspace_changelog:entry_not_flushable_reason(Entry)
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(0, maps:get(flushed, Summary)),
    {ok, Final} = file:read_file(Path),
    ?assertEqual(Original, Final).

%% A `state:`/`field:`
%% declaration positioned AT OR AFTER a method (legal Beamtalk — see
%% `class_span.rs`'s `excludes_a_method_that_precedes_a_later_state_
%% declaration` test) is excluded from `resolve_class_span/2`'s clamped span
%% entirely, but the `:def` tab's skeleton is built from LIVE reflection
%% (`instance_variables`), which is position-agnostic and always includes
%% every current field. The field here (`b`) has NO default, so
%% `class_def_preserves_field_defaults/3` alone does not catch this — there
%% is nothing to "lose". Splicing the regenerated skeleton (`Actor subclass:
%% DefStateAfterMethod\n  state: b\n`) into the clamped span (`Actor
%% subclass: DefStateAfterMethod\n`, ending before `method1`) would
%% DUPLICATE `state: b` — once newly inserted before the method, once still
%% present, untouched, after it. Proves the fix: refused, not flushable.
t_load_class_module_redefinition_state_after_method_not_flushable(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Original = <<
        "Actor subclass: DefStateAfterMethod\n"
        "  method1 => 1\n"
        "\n"
        "  state: b\n"
    >>,
    Path = write_bt_under(Proj, "src", "DefStateAfterMethod.bt", Original),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% Fetch the definition text the cockpit `:def` tab would actually show —
    %% the real browse-class-definition op, not a hand-built `State` list.
    {value, BrowseValue} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-class-definition">>,
        #{<<"class">> => <<"DefStateAfterMethod">>},
        undefined,
        self()
    ),
    Definition = maps:get(<<"definition">>, BrowseValue),
    %% Confirms the reflection gap this test guards against is real: the
    %% live-reflected skeleton carries `b` even though it is declared after
    %% `method1` on disk — position-agnostic reflection, unlike the disk
    %% span.
    ?assert(binary:match(Definition, <<"state: b">>) =/= nomatch),
    NewSource = binary_to_list(iolist_to_binary([Definition, <<"\n">>])),
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    {ok, <<"DefStateAfterMethod">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefStateAfterMethod">>
    ],
    ?assertEqual(false, beamtalk_workspace_changelog:entry_flushable(Entry)),
    ?assertEqual(
        <<"class_def_state_after_method">>,
        beamtalk_workspace_changelog:entry_not_flushable_reason(Entry)
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(0, maps:get(flushed, Summary)),
    {ok, Final} = file:read_file(Path),
    ?assertEqual(Original, Final).

%% `add_class_def_span_or_downgrade/4`'s `file:read_file/1` branch —
%% the class's `sourceFile` classifies flushable (still resolves to a path
%% inside the project tree) and the resubmitted skeleton IS header+state-only,
%% but the file itself is gone from disk by the time this redefinition is
%% processed (deleted out from under the workspace — another session, git, an
%% external tool). Downgrades to memory-only with `disk_read_failed` rather
%% than raising or trusting a stale/absent disk span.
t_load_class_module_redefinition_disk_read_failed_not_flushable(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Path = write_bt_under(
        Proj,
        "src",
        "DefDiskReadFailed.bt",
        <<"Actor subclass: DefDiskReadFailed\n  state: x = 0\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    NewSource = "Actor subclass: DefDiskReadFailed\n  state: x = 1\n",
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        NewSource, Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    %% The class's BEAM module attribute already carries this `sourceFile` —
    %% deleting the file now makes the redefinition's flushability check
    %% (which re-reads it, not the attribute) fail.
    ok = file:delete(Path),
    {ok, <<"DefDiskReadFailed">>, no_trailing, _State2} = beamtalk_repl_loader:load_class_module(
        ClassInfo, NewSource, State1
    ),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefDiskReadFailed">>
    ],
    ?assertEqual(false, beamtalk_workspace_changelog:entry_flushable(Entry)),
    ?assertEqual(
        <<"disk_read_failed">>, beamtalk_workspace_changelog:entry_not_flushable_reason(Entry)
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(0, maps:get(flushed, Summary)),
    %% Never resurrected by flush — the class stays live in memory even
    %% though its own downgraded entry is not flushable.
    ?assertEqual(false, filelib:is_regular(Path)),
    ?assert(is_pid(beamtalk_class_registry:whereis_class('DefDiskReadFailed'))).

%% Redefining more than one class in a single eval (an unusual REPL-typed
%% multi-class expression, not the `:def` tab's own shape — that tab always
%% edits exactly one class) records no 'class-def' entry at all, rather than
%% logging N misleading entries that all share the same whole-expression
%% `source` text (see emit_class_def_entries/3's doc). Exercises
%% emit_class_def_entries/3 directly (exported for testing) since driving two
%% classes through one real eval is an orthogonal compiler-support question
%% this test isn't about.
t_load_class_module_multi_class_eval_no_class_def_entry(_Proj) ->
    ok = beamtalk_workspace_changelog:clear(),
    Classes = [#{name => "DefMultiA"}, #{name => "DefMultiB"}],
    PrevSources = #{
        <<"DefMultiA">> => "Object subclass: DefMultiA\n",
        <<"DefMultiB">> => "Object subclass: DefMultiB\n"
    },
    Expression = "Object subclass: DefMultiA\nObject subclass: DefMultiB\n",
    AnyEmitted = beamtalk_repl_loader:emit_class_def_entries(Classes, Expression, PrevSources),
    ?assertEqual(false, AnyEmitted),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()).

%% A brand-new class defined inline (never previously loaded, no prior
%% tracked source) is out of this issue's scope — see
%% emit_class_def_entries/3's doc — so no 'class-def' entry is recorded for
%% it. (It also doesn't get a 'new-class' entry either; that's the
%% pre-existing, unrelated gap this issue does not close.)
t_load_class_module_brand_new_inline_no_class_def_entry(_Proj) ->
    ok = beamtalk_workspace_changelog:clear(),
    Source = "Object subclass: DefBrandNew\n  v => 1\n",
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        Source, "inline", false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    State = beamtalk_repl_state:new(),
    {ok, <<"DefBrandNew">>, no_trailing, _NewState} = beamtalk_repl_loader:load_class_module(
        ClassInfo, Source, State
    ),
    ClassDefEntries = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"DefBrandNew">>
    ],
    ?assertEqual([], ClassDefEntries).
