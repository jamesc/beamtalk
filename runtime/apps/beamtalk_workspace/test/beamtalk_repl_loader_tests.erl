%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_tests).

-moduledoc "Unit tests for beamtalk_repl_loader module".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called from a class compiled by
%% `t_load_over_running_old_code_names_the_ended/0` and
%% `t_load_renames_a_running_method/0`.
-export([await/1]).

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

%% A source that is not UTF-8 has no text to hold (BT-6888).
load_of_a_file_that_is_not_utf8_test() ->
    Dir = beamtalk_test_fs:tmp_dir("bt6888_latin1"),
    File = filename:join(Dir, "latin1.bt"),
    ok = file:write_file(File, <<"\"caf", 16#E9, "\"">>),
    try
        Refused = {read_error, <<"it is not valid UTF-8">>},
        State = beamtalk_repl_state:new(),
        ?assertMatch(
            {error, Refused, _}, beamtalk_repl_loader:handle_load(File, State, #{})
        ),
        ?assertEqual({error, Refused}, beamtalk_repl_loader_reload:reload_class_file(File))
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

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
    [Name || {Name, _Module} <- beamtalk_class_registry:live_class_entries()].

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
                    beamtalk_test_class:stop(Name),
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
    ?assert(beamtalk_class_registry:class_exists(ClassName)),
    beamtalk_object_class:module_name(ClassName).

%% The tracked source of protocol `Name`.
protocol_source(Name) ->
    #{source := Source} = beamtalk_repl_loader_support:live_protocol_source(Name),
    Source.

%% The live `__source__' of a method, as the IDE reads it back after a save
%% (same channel `browse_method_source' uses: a `{method, Selector}' class call).
stored_method_source(ClassName, Selector) ->
    ?assert(beamtalk_class_registry:class_exists(ClassName)),
    #{'__source__' := Src} = beamtalk_object_class_read:compiled_method_safe(
        ClassName, instance, Selector
    ),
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

%% `browse-method-source`'s `links`: the classes that exist and the sent
%% selectors, at the compiler's byte ranges. A type parameter is no class.
t_links_name_what_a_reader_can_follow() ->
    Path = write_bt_under(
        live_project_dir(),
        "src",
        "LinksProbe.bt",
        <<"Value subclass: LinksProbe(E)\n\n  value -> E => LinksProbe new\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    #{<<"source">> := Source, <<"links">> := Links} = browse_method_value('LinksProbe'),
    ?assertEqual(
        [
            {<<"LinksProbe">>, <<"class">>, <<"LinksProbe">>},
            {<<"new">>, <<"selector">>, <<"new">>}
        ],
        [
            {binary:part(Source, From, To - From), Kind, Name}
         || #{<<"from">> := From, <<"to">> := To, <<"kind">> := Kind, <<"name">> := Name} <- Links
        ]
    ).

%% BT-6972: the image keeps a method without the indentation it has in the class
%% body, so the text of any method of several lines is not in the file verbatim.
t_disk_differs_ignores_layout(_Proj) ->
    Proj = live_project_dir(),
    ProtocolPath = write_bt_under(
        Proj,
        "src",
        "DiskDiffShared.bt",
        <<"Protocol define: DiskDiffShared\n  shared -> Integer =>\n    n := 1\n    n + 1\n">>
    ),
    Path = write_bt_under(
        Proj,
        "src",
        "DiskDiffLines.bt",
        <<
            "Actor subclass: DiskDiffLines\n  uses: DiskDiffShared\n  state: v = 1\n\n"
            "  /// The value.\n  value -> Integer =>\n    // why\n    n := self.v\n    n + 1\n\n"
            "  one -> Integer => 1\n\n"
            "  class make -> Integer =>\n    n := 2\n    n\n"
        >>
    ),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtocolPath, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, State2} = beamtalk_repl_loader:handle_load(
        Path, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    Differs = fun(Class, Side, Selector) ->
        maps:get(<<"disk_differs">>, browse_method_value(Class, Side, Selector))
    end,
    Methods = [
        {'DiskDiffLines', <<"instance">>, <<"value">>},
        {'DiskDiffLines', <<"instance">>, <<"one">>},
        {'DiskDiffLines', <<"class">>, <<"make">>},
        {'DiskDiffLines', <<"instance">>, <<"shared">>},
        {'DiskDiffShared', <<"instance">>, <<"shared">>}
    ],
    All = fun() -> [Differs(C, Side, Sel) || {C, Side, Sel} <- Methods] end,
    ?assertEqual([false, false, false, false, false], All()),
    %% A live patch differs, whatever its length, and only the patched method does.
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        <<"DiskDiffLines">>,
        <<"value">>,
        <<"value -> Integer =>\n  n := self.v\n  n + 2">>,
        durable,
        <<"test">>,
        human,
        [],
        State2
    ),
    ?assertEqual([true, false, false, false, false], All()),
    %% The protocol's file changes outside the workspace.
    ok = file:write_file(
        ProtocolPath, <<"Protocol define: DiskDiffShared\n  shared -> Integer => 5\n">>
    ),
    ?assertEqual([true, false, false, true, true], All()).

%% browse-method-source for the instance `value' selector, term form (the same
%% path the System Browser drives). `Msg' is unused by this op.
browse_method_value(Class) ->
    browse_method_value(Class, <<"instance">>, <<"value">>).

browse_method_value(Class, Side, Selector) ->
    {value, V} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-method-source">>,
        #{
            <<"class">> => atom_to_binary(Class, utf8),
            <<"side">> => Side,
            <<"selector">> => Selector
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
    NotLive = [
        Sel
     || {Sel, _} <- Results,
        not is_map(
            beamtalk_object_class_read:compiled_method_safe(
                'InstallRace', instance, binary_to_atom(Sel, utf8)
            )
        )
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
    Tracked = protocol_source(list_to_binary(ProtoName)),
    UserGreet = stored_method_source(list_to_atom(UserName), greet),
    [Version] = [V || V <- [<<"v1">>, <<"v2">>], binary:match(UserGreet, V) =/= nomatch],
    ?assertNotEqual(nomatch, binary:match(unicode:characters_to_binary(Tracked), Version)).

%% BT-6765: an actor waits inside its own method, so it runs the code of the
%% class it started with, and a second load needs that code's place. An actor that
%% finishes while the load waits for it survives. One that does not is ended by the
%% load, which succeeds and names it in the reply's warnings.
t_load_over_running_old_code_names_the_ended() ->
    Name = "OldCodeWaiter",
    Source = fun(Answer) ->
        iolist_to_binary([
            "Actor subclass: ",
            Name,
            "\n\n  wait: test => (Erlang beamtalk_repl_loader_tests await: test) + 0\n"
            "\n  answer => ",
            Answer,
            "\n"
        ])
    end,
    Path = write_bt_under(live_project_dir(), "src", Name ++ ".bt", Source("1")),
    Reload = fun(Answer) ->
        ok = file:write_file(Path, Source(Answer)),
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_reload:reload_class_file(Path)
        end)
    end,
    ?assertMatch({{ok, _}, []}, Reload("1")),
    Actor = beamtalk_object_class:class_send('OldCodeWaiter', spawn, []),
    ActorPid = Actor#beamtalk_object.pid,
    {ok, compiled, Binary, Classes, Module} =
        beamtalk_repl_loader_reload:compile_reload_source_by_path(
            binary_to_list(Source("1")), Path, 'OldCodeWaiter'
        ),
    Test = self(),
    %% The actor waits in what is then the older version. The load is a bare one:
    %% a reload would wait for the busy actor to upgrade it.
    WaitInOldCode = fun() ->
        {_, Mon} = spawn_monitor(fun() ->
            exit({answered, beamtalk_message_dispatch:send(Actor, 'wait:', [Test], infinity)})
        end),
        receive
            {waiting, ActorPid} -> ok
        end,
        {module, Module} = code:load_binary(Module, Path, Binary),
        ?assert(erlang:check_process_code(ActorPid, Module)),
        Mon
    end,
    Finishing = WaitInOldCode(),
    %% Within the load's wait of half a second. Nothing tells a test that the load
    %% has started to wait, so a timer lets the actor go.
    _ = erlang:send_after(100, ActorPid, {release, 42}),
    ?assertEqual(
        {{module, Module}, []},
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_support:load_binary_scoped(Module, Path, Binary, Classes)
        end)
    ),
    receive
        {'DOWN', Finishing, process, _, Reason} -> ?assertEqual({answered, 42}, Reason)
    end,
    Stuck = WaitInOldCode(),
    Pool = beamtalk_test_boot:ensure_server(beamtalk_eval_module_pool),
    {{ok, _}, [Warning]} = Reload("3"),
    ?assertNot(is_process_alive(ActorPid)),
    %% BT-7286: were the actor an evaluation, its session would say this, and not that it
    %% was most likely the heap limit.
    ?assertEqual(
        {ok, <<
            "Evaluation was ended by a load of OldCodeWaiter: it still ran code from before "
            "the previous load"
        >>},
        beamtalk_eval_module_pool:ending(ActorPid)
    ),
    ok = beamtalk_test_boot:stop_server(Pool),
    ?assertEqual(
        iolist_to_binary([
            "Loading OldCodeWaiter ended 1 process(es) that still ran its code from before "
            "the previous load: OldCodeWaiter ",
            pid_to_list(ActorPid),
            " in beamtalk_repl_loader_tests:await/1, called from OldCodeWaiter>>wait:"
        ]),
        Warning
    ),
    receive
        {'DOWN', Stuck, process, _, _} -> ok
    end,
    Replacement = beamtalk_object_class:class_send('OldCodeWaiter', spawn, []),
    ?assertEqual(3, beamtalk_message_dispatch:send(Replacement, answer, [])),
    beamtalk_test_proc:stop(Replacement#beamtalk_object.pid).

%% BT-7056: an actor's method is a function of its own. A load that renames one
%% method and removes another, while a call of the first runs and others wait:
%% the running call finishes, its self-send reaches the new code, and the waiting
%% calls get the class's answer as it is now. The same in a sealed class, whose
%% self-sends call the method's function directly.
t_load_renames_a_running_method() ->
    load_renames_a_running_method("RenamesOpen", ""),
    load_renames_a_running_method("RenamesSealed", "sealed ").

load_renames_a_running_method(Name, Modifier) ->
    Class = list_to_atom(Name),
    Wait = " test => (Erlang beamtalk_repl_loader_tests await: test) + self part\n\n",
    Source = fun(Methods) ->
        iolist_to_binary([Modifier, "Actor subclass: ", Name, "\n\n", Methods])
    end,
    Before = Source(["  work:", Wait, "  part => 1\n\n  removed => 0\n"]),
    After = Source(["  labour:", Wait, "  part => 2\n"]),
    Path = write_bt_under(live_project_dir(), "src", Name ++ ".bt", Before),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    Actor = beamtalk_object_class:class_send(Class, spawn, []),
    ActorPid = Actor#beamtalk_object.pid,
    {ok, compiled, Binary, _Classes, Module} =
        beamtalk_repl_loader_reload:compile_reload_source_by_path(
            binary_to_list(After), Path, Class
        ),
    Test = self(),
    Send = fun(Selector, Args) ->
        {_, Mon} = spawn_monitor(fun() ->
            exit(
                try
                    {answered, beamtalk_message_dispatch:send(Actor, Selector, Args, infinity)}
                catch
                    _:#{error := #beamtalk_error{kind = Kind, selector = Of}} -> {Kind, Of}
                end
            )
        end),
        Mon
    end,
    Answer = fun(Mon) ->
        receive
            {'DOWN', Mon, process, _, Reason} -> Reason
        end
    end,
    Running = Send('work:', [Test]),
    receive
        {waiting, ActorPid} -> ok
    end,
    %% The compiler's name of the method's function is not in what a trace shows.
    {current_stacktrace, Stack} = process_info(ActorPid, current_stacktrace),
    ?assertMatch(
        [_],
        [
            Shown
         || #{<<"display">> := Shown} <- beamtalk_stack_frame:structured_frames(Stack),
            string:prefix(Shown, [Name, ">>work: ("]) =/= nomatch
        ]
    ),
    Queued = [Send('work:', [Test]), Send(removed, []), Send(part, [])],
    ok = beamtalk_test_wait:until(fun() ->
        {message_queue_len, length(Queued)} =:= process_info(ActorPid, message_queue_len)
    end),
    {module, Module} = code:load_binary(Module, Path, Binary),
    ?assert(erlang:check_process_code(ActorPid, Module)),
    ActorPid ! {release, 40},
    ?assertEqual({answered, 42}, Answer(Running)),
    ?assertEqual(
        [
            {does_not_understand, 'work:'},
            {does_not_understand, removed},
            {answered, 2}
        ],
        [Answer(Mon) || Mon <- Queued]
    ),
    Renamed = Send('labour:', [Test]),
    receive
        {waiting, ActorPid} -> ActorPid ! {release, 5}
    end,
    ?assertEqual({answered, 7}, Answer(Renamed)),
    beamtalk_test_proc:stop(ActorPid).

await(Test) ->
    Test ! {waiting, self()},
    receive
        {release, Answer} -> Answer
    end.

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
        ?assertNot(beamtalk_class_registry:class_exists('RemoveRace')),
        ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"RemoveRace">>))
    after
        beamtalk_workspace_callback:uninstall()
    end.

%% A user's first load compiles against protocol v0 and is parked after its
%% module loads but before its class registers (as a user of the protocol);
%% meanwhile the protocol is reloaded as v1. The load's compile and install are
%% one edit (BT-6242), so the reload queues behind the whole load, finds the user
%% registered and fans out to it: the user ends on v1's provisions.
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
        ?assert(beamtalk_class_registry:class_exists('BusyRemove'))
    after
        beamtalk_workspace_callback:uninstall()
    end.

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
            beamtalk_repl_loader_methods:remove_method(<<"BusyEdit">>, base, instance, unlogged)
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
    Source = protocol_source(PBin),
    with_refusing_executor(fun() ->
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}, <<>>, [], _},
            beamtalk_repl_loader_protocol:patch_protocol_provision(
                PBin, <<"greet">>, <<"greet -> String => \"v1\"">>, #{}, [], State1
            )
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}},
            beamtalk_repl_loader_protocol:remove_protocol_provision(
                PBin, <<"greet">>, instance, unlogged
            )
        )
    end),
    %% Nothing changed.
    ?assertEqual(Source, protocol_source(PBin)).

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
    Source = protocol_source(PBin),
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
    ?assertEqual(Source, protocol_source(PBin)).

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

%% BT-6242: a file load compiles inside the writer, in an install job, so an
%% interrupt of the caller reaches it. The load is parked in its compile; the
%% interrupt arrives before the load has claimed its commit, so it is cancelled
%% and installs nothing.
t_interrupt_reaches_a_load_in_the_writer() ->
    Name = "IntrLoad" ++ beamtalk_test_unique:id(),
    Path = write_bt_under(live_project_dir(), "src", Name ++ ".bt", race_source(Name, <<>>)),
    Parent = self(),
    ok = meck:new(beamtalk_repl_compiler, [passthrough, no_link]),
    try
        meck:expect(beamtalk_repl_compiler, compile_file, fun(Source, P, Stdlib, Override, Indexes) ->
            Parent ! {in_compile, self()},
            receive
                go -> ok
            after 30000 -> error(compile_gate_timeout)
            end,
            meck:passthrough([Source, P, Stdlib, Override, Indexes])
        end),
        Loader = spawn(fun() ->
            Parent !
                {race_result, self(),
                    run_caught(fun() ->
                        beamtalk_repl_loader:handle_load(
                            Path,
                            beamtalk_repl_state:new(),
                            beamtalk_repl_compiler:build_class_indexes()
                        )
                    end)}
        end),
        Job =
            receive
                {in_compile, J} -> J
            after 30000 -> error(compile_not_reached)
            end,
        %% The compile runs in the writer's job, not in the load's caller.
        ?assertNotEqual(Loader, Job),
        ?assertEqual(cancelled, beamtalk_workspace_install_job:interrupt(Loader)),
        Job ! go,
        ?assertMatch({raised, error, install_interrupted, _}, race_result(Loader)),
        ?assertNot(beamtalk_class_registry:class_exists(list_to_atom(Name))),
        ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(list_to_binary(Name)))
    after
        meck:unload(beamtalk_repl_compiler)
    end.

%% BT-6242: a project load is one edit per file, so an edit queued behind it
%% runs between two files, not after the whole load. File A is parked in its
%% compile (inside the writer); an eval-like edit queues; the load then
%% submits file B only after A's reply, so the queued edit runs first.
t_edit_queued_behind_project_load_runs_between_files() ->
    N = beamtalk_test_unique:id(),
    NameA = "ProjLoadA" ++ N,
    NameB = "ProjLoadB" ++ N,
    Proj = live_project_dir(),
    PathA = write_bt_under(Proj, "src", NameA ++ ".bt", race_source(NameA, <<>>)),
    PathB = write_bt_under(Proj, "src", NameB ++ ".bt", race_source(NameB, <<>>)),
    FileAName = NameA ++ ".bt",
    {ok, Session} = beamtalk_repl_shell:start_link(list_to_binary("projload-" ++ N)),
    Parent = self(),
    ok = meck:new(beamtalk_repl_compiler, [passthrough, no_link]),
    try
        meck:expect(beamtalk_repl_compiler, compile_file, fun(Source, P, Stdlib, Override, Indexes) ->
            Parent ! {event, {compile, filename:basename(P)}, self()},
            case filename:basename(P) =:= NameA ++ ".bt" of
                true ->
                    receive
                        go -> ok
                    after 30000 -> error(compile_gate_timeout)
                    end;
                false ->
                    ok
            end,
            meck:passthrough([Source, P, Stdlib, Override, Indexes])
        end),
        ProjectLoad = spawn(fun() ->
            Indexes = beamtalk_repl_compiler:build_class_indexes(),
            [
                {ok, _, _} = beamtalk_repl_shell:load_file(Session, F, Indexes)
             || F <- [PathA, PathB]
            ],
            Parent ! {race_result, self(), done}
        end),
        GatedJob =
            receive
                {event, {compile, FileA}, J} when FileA =:= FileAName -> J
            after 60000 -> error(file_a_not_compiled)
            end,
        Eval = spawn(fun() ->
            {ok, ok} = beamtalk_workspace_edit_executor:run(#{keys => []}, fun() ->
                Parent ! {event, eval, self()},
                ok
            end),
            Parent ! {race_result, self(), done}
        end),
        wait_done_or_waiting(Eval, <<>>, 10000),
        GatedJob ! go,
        ?assertEqual(done, race_result(Eval)),
        ?assertEqual(done, race_result(ProjectLoad)),
        Events = collect_events([]),
        ?assertEqual(
            [eval, {compile, NameB ++ ".bt"}],
            [E || {event, E, _} <- Events, E =:= eval orelse E =:= {compile, NameB ++ ".bt"}]
        )
    after
        meck:unload(beamtalk_repl_compiler),
        unlink(Session),
        beamtalk_test_proc:shutdown(Session)
    end.

%% The `{event, _, _}` messages queued for the test process, oldest first.
collect_events(Acc) ->
    receive
        {event, _, _} = Event -> collect_events([Event | Acc])
    after 0 -> lists:reverse(Acc)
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
        beamtalk_workspace_edit_executor:run(#{keys => [Key]}, fun() ->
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
    ?assert(is_map(beamtalk_object_class_read:compiled_method_safe(ClassAtom, instance, Selector))).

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
    ?assert(lists:member(v, beamtalk_runtime_api:instance_variables('InstallAccum'))).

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
            {"Class >> sel names only a header comment not in the file (BT-7059)", fun() ->
                t_standalone_header_comments(Proj)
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
            {"links name the classes and selectors in the source", fun() ->
                t_links_name_what_a_reader_can_follow()
            end},
            {"disk_differs re-reads the on-disk file live (BT-2567)", fun() ->
                t_disk_differs_reflects_live_disk(Proj)
            end},
            {"disk_differs compares methods, not their layout (BT-6972)", fun() ->
                t_disk_differs_ignores_layout(Proj)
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
            {"a job killed at any step leaves class, stored source and ChangeLog in agreement (BT-5943, BT-7208)",
                kill_table_test_cases(Proj)},
            {"a class removal killed at any step is finished, or removed nothing (BT-7208)", [
                {
                    atom_to_list(Point),
                    {timeout, 60, fun() -> t_kill_job_class_removal(Proj, Point) end}
                }
             || Point <- [removal_marked, row_dropped, unloaded, purged, removal_logged]
            ]},
            {"an interrupted class removal says whether the class is gone (BT-7208)", [
                {
                    atom_to_list(Point),
                    {timeout, 60, fun() -> t_interrupt_class_removal(Proj, Point) end}
                }
             || Point <- [removal_marked, row_dropped]
            ]},
            {"a method removal that is cut off lands whole or not at all (BT-7208)", [
                {
                    lists:concat([Stop, " ", Point]),
                    {timeout, 60, fun() -> t_cut_off_method_removal(Proj, Stop, Point) end}
                }
             || {Stop, Point} <- [
                    {interrupt, before_claim},
                    {interrupt, store},
                    {kill, compiling},
                    {kill, after_load}
                ]
            ]},
            {"an edit of a protocol's method that is cut off lands whole or not at all (BT-7208)", [
                    {
                        lists:concat([Edit, " ", Stop, " ", Point]),
                        {timeout, 60, fun() ->
                            t_cut_off_provision_edit(Proj, Edit, Stop, Point)
                        end}
                    }
                 || Edit <- [removal, save],
                    {Stop, Point} <- [
                        {interrupt, before_load},
                        {interrupt, after_load},
                        {kill, compiling},
                        {kill, rechecking}
                    ]
                ]},
            {"an interrupted rename of a built class says that it landed (BT-7208)",
                {timeout, 60, fun() -> t_interrupt_built_class_rename() end}},
            {"an interrupted undo of such a rename lands whole or not at all (BT-7208)", [
                {
                    lists:concat([Point, " ", Uses]),
                    {timeout, 60, fun() ->
                        t_interrupt_built_class_rename_undo(Proj, Point, Uses)
                    end}
                }
             || Point <- [claiming, row_renamed], Uses <- [unused, used]
            ]},
            {"a cancelled load of the code that is live changes nothing (BT-7208)",
                {timeout, 60, fun() -> t_interrupt_load_of_same_code(Proj) end}},
            {"a cancelled save of the code that is live changes nothing (BT-7208)",
                {timeout, 60, fun() -> t_interrupt_save_of_same_code(Proj) end}},
            {"an interrupted registration says that it landed (BT-7208)",
                {timeout, 60, fun() -> t_interrupt_registration() end}},
            {"a class whose code still runs is removed all the same (BT-7208)",
                {timeout, 60, fun() -> t_remove_class_with_running_code(Proj) end}},
            {"a sync that removes a class whose code still runs is not refused (BT-7208)",
                {timeout, 60, fun() -> t_sync_removes_class_with_running_code(Proj) end}},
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
            {"a load over old code in use names the processes it ended (BT-6765)",
                {timeout, 30, fun() -> t_load_over_running_old_code_names_the_ended() end}},
            {"a load renames a method while a call of it runs (BT-7056)", fun() ->
                t_load_renames_a_running_method()
            end},
            {"a load that keeps finding old code names the class (BT-5724)",
                {timeout, 30, fun() -> t_not_purged_names_holders() end}},
            %% BT-5743: the paths BT-5724 left outside the single writer.
            {"removeFromSystem racing a method save leaves the class removed (BT-5743)",
                {timeout, 180, fun() -> t_remove_from_system_vs_save_method() end}},
            {"a user's first load racing a protocol reload gets the new provisions (BT-5743)",
                {timeout, 180, fun() -> t_first_load_vs_protocol_reload(Proj) end}},
            {"removeFromSystem the executor refuses raises a structured error (BT-5743)",
                {timeout, 60, fun() -> t_remove_from_system_busy_is_structured() end}},
            {"an interrupt reaches a file load that holds the writer (BT-6242)",
                {timeout, 60, fun() -> t_interrupt_reaches_a_load_in_the_writer() end}},
            {"an edit queued behind a project load runs between two files (BT-6242)",
                {timeout, 120, fun() -> t_edit_queued_behind_project_load_runs_between_files() end}},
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
            {"saves and checks know the protocols of other files (BT-6924)", fun() ->
                t_saves_and_checks_know_image_protocols(Proj)
            end},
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
            {"reload_method_definition records the caller's author", fun() ->
                t_reload_method_definition_caller_author(Proj)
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
            {"load_class_module/3 redefinition with methods is not flushable", fun() ->
                t_load_class_module_redefinition_with_methods_is_dynamic(Proj)
            end},
            {"load_class_module/3 multi-class eval logs no class-def entry", fun() ->
                t_load_class_module_multi_class_eval_no_class_def_entry(Proj)
            end},
            {"load_class_module/3 brand-new inline class has no class-def entry", fun() ->
                t_load_class_module_brand_new_inline_no_class_def_entry(Proj)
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
        method_source => <<"doubled => self v * 2">>
    },
    Result = beamtalk_repl_loader:reload_method_definition(
        MethodInfo, [], "LoaderMethod >> doubled => self v * 2", State1
    ),
    {ok, Display, EmptyBin, _Warnings, _NewState} = Result,
    ?assertEqual(<<"LoaderMethod>>doubled">>, Display),
    ?assertEqual(<<>>, EmptyBin).

t_standalone_header_comments(Proj) ->
    Path = write_bt(
        Proj, "LoaderHeader.bt", <<"Object subclass: LoaderHeader\n  // why\n  v => 1\n">>
    ),
    {ok, _, State0} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    Unsaved = fun(Input) ->
        {ok, _, _, Warnings, _} = beamtalk_repl_eval:do_eval(Input, State0),
        [M || #{message := M} <- Warnings, binary:match(M, <<"is not saved">>) =/= nomatch]
    end,
    ?assertEqual([], Unsaved("// why\nLoaderHeader >> v => 2")),
    ?assertMatch([_], Unsaved("// other\nLoaderHeader >> v => 3")).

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
    ),
    %% BT-6965: the process that would recover the job is killed as well: before the job
    %% (`wrapper_and_job`), or while it recovers, its replacement too (`recoverers`).
    kill_mid_install(Proj, activate, wrapper_and_job),
    kill_mid_install(Proj, store, wrapper_and_job),
    kill_mid_install(Proj, store, recoverers).

%% Killed inside hot reload (parked on entry to `trigger_code_changes/1`, with the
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
    Actors = [beamtalk_class_dispatch:class_send(NameAtom, spawn, []) || _ <- [1, 2]],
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
        method_source => <<"doubled => self v * 2">>
    },
    kill_at(before_load, job, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], Name ++ " >> doubled => self v * 2", State1
        )
    end),
    ?assertNot(beamtalk_object_class:has_method_local(NameAtom, doubled)),
    ?assertEqual(SourceBefore, beamtalk_workspace_meta:get_class_source(NameBin)),
    ?assertEqual(length(EntriesBefore), length(class_changelog_entries(NameBin))),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    %% The class still takes the next edit.
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        NameBin, <<"tripled">>, <<"tripled => self v * 3">>, durable, <<"test">>, human, [], State1
    ),
    ?assert(
        beamtalk_object_class:has_method_local(
            NameAtom, tripled
        )
    ).

%% BT-5943, BT-7208 (ADR 0157, A1b): every edit that the job installs is journaled, so a job
%% killed at any step is finished (the module is live) or leaves no trace (it is not).
%% The table: each kind of edit, killed at each state the journal can be left in:
%%   before_load             `journaled`, nothing loaded: discarded
%%   after_load              `journaled`, but the module is live
%%   {after_mark, M}         `M`, for each of the other markers
%%   {before_mark, stored}   `activated`, with the sources already stored
%%   {before_mark, logged}   `stored`, with the ChangeLog entry already written
%% The journal and its rule are the same code for all kinds, so a pull request runs three steps
%% of each: all is left to do, the store is not on record, the ChangeLog entry is not. The
%% nightly runs all of it
%% (`just test-edits-soak`, which sets `BT_KILL_TABLE=all`).
%% Two edits are not in it. A method save has its own test, at every step
%% (`t_kill_job_mid_install_recovers`), and a class removal loads nothing and has its own
%% steps (`t_kill_job_class_removal`).
kill_table_test_cases(Proj) ->
    [
        {
            lists:flatten(io_lib:format("~p killed at ~p", [Kind, Point])),
            {timeout, 60, fun() -> t_kill_job_table(Proj, Kind, Point) end}
        }
     || Kind <- [
            method_removal,
            added_method_removal,
            file_load,
            reload,
            inline_class,
            protocol_load,
            protocol_reload,
            rewrite,
            save_class
        ],
        Point <- kill_points(os:getenv("BT_KILL_TABLE"))
    ].

kill_points("all") ->
    [before_load, after_load] ++
        [{after_mark, M} || M <- tl(beamtalk_workspace_install_journal:markers())] ++
        [{before_mark, stored}, {before_mark, logged}];
kill_points(false) ->
    [{after_mark, loaded}, {before_mark, stored}, {before_mark, logged}].

t_kill_job_table(Proj, Kind, Point) ->
    #{name := NameBin, install := Install, selectors := Selectors, landed := Landed} =
        Case = kill_case(Kind, Proj),
    NameAtom = binary_to_atom(NameBin),
    Before = edit_state(NameBin, Selectors),
    LogBefore = class_changelog_entries(NameBin),
    {_, Registrations} = beamtalk_test_registrations:count(NameAtom, fun() ->
        kill_at(Point, job, NameBin, NameAtom, Install)
    end),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    LogAfter = class_changelog_entries(NameBin),
    Logged = [beamtalk_workspace_changelog:entry_kind(E) || E <- LogAfter -- LogBefore],
    Retired = maps:get(retires, Case, false) andalso Point =/= before_load,
    ?assertEqual([], [E || E <- LogBefore -- LogAfter, not Retired]),
    ?assertEqual([], [E || E <- LogAfter, Retired]),
    case Point of
        before_load ->
            ?assertEqual({Before, []}, {edit_state(NameBin, Selectors), Logged}),
            ?assertEqual(0, Registrations);
        _ ->
            #{state := State, log := Log} = Landed,
            ?assertEqual({State, Log}, {edit_state(NameBin, Selectors), Logged}),
            %% BT-6923: the load's own. Recovery loads nothing, so it registers nothing.
            ?assertEqual(1, Registrations)
    end.

%% What an edit changes of the class or protocol: whether it is live, which of `Selectors` it
%% has, and its stored source.
edit_state(NameBin, Selectors) ->
    NameAtom = binary_to_atom(NameBin),
    Live = beamtalk_class_registry:class_exists(NameAtom),
    Has = [S || Live, S <- Selectors, beamtalk_object_class:has_method_local(NameAtom, S)],
    Source =
        case beamtalk_workspace_meta:get_class_source(NameBin) of
            undefined ->
                case beamtalk_repl_loader_support:live_protocol_source(NameBin) of
                    undefined -> undefined;
                    #{source := Tracked} -> unicode:characters_to_binary(Tracked)
                end;
            Stored ->
                unicode:characters_to_binary(Stored)
        end,
    {Live, Has, Source}.

%% One edit of each kind: the class or protocol `name`, the edit `install`, the `selectors` it
%% may change, and what is there and what the ChangeLog gained once it has `landed`.
kill_case(method_removal, Proj) ->
    {Name, NameBin, _Path, _State} = kill_class(Proj, "KillRemove", "  v => 1\n  w => 2\n"),
    Install = fun() -> with_workspace(fun() -> remove_selector(NameBin, w) end) end,
    New = class_def(Name, "  v => 1\n"),
    kill_case_of(NameBin, Install, [v], New, ['remove-method']);
%% Of a method that no flush has written to the file: the removal retires the save's entry.
kill_case(added_method_removal, Proj) ->
    {Name, NameBin, _Path, State} = kill_class(Proj, "KillAdded", "\n  v => 1\n"),
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        NameBin, <<"w">>, <<"w => 2">>, durable, <<"test">>, human, [], State
    ),
    Install = fun() -> with_workspace(fun() -> remove_selector(NameBin, w) end) end,
    Case = kill_case_of(NameBin, Install, [v], class_def(Name, "\n  v => 1\n\n"), []),
    Case#{retires => true};
kill_case(file_load, Proj) ->
    {Name, NameBin, Path, State} = kill_class(Proj, "KillFile", "  v => 1\n"),
    New = class_def(Name, "  v => 1\n  w => 2\n"),
    ok = file:write_file(Path, New),
    Install = fun() ->
        beamtalk_repl_loader:handle_load(Path, State, beamtalk_repl_compiler:build_class_indexes())
    end,
    kill_case_of(NameBin, Install, [v, w], New, []);
kill_case(reload, Proj) ->
    {Name, NameBin, Path, _State} = kill_class(Proj, "KillReload", "  v => 1\n"),
    New = class_def(Name, "  v => 1\n  w => 2\n"),
    ok = file:write_file(Path, New),
    Install = fun() -> beamtalk_repl_loader_reload:reload_class_file(Path) end,
    kill_case_of(NameBin, Install, [v, w], New, []);
%% The cockpit `:def` tab's redefinition of a loaded class: the install writes a
%% `class-def` ChangeLog entry, which recovery must write exactly once.
kill_case(inline_class, Proj) ->
    {Name, NameBin, Path, State} = kill_class(Proj, "KillInline", "  v => 1\n"),
    New = class_def(Name, "  v => 1\n  w => 2\n"),
    {ok, Binary, ClassNames, ModuleName} = beamtalk_repl_compiler:compile_file(
        binary_to_list(New), Path, false, undefined
    ),
    ClassInfo = #{binary => Binary, module_name => ModuleName, classes => ClassNames},
    Install = fun() ->
        beamtalk_repl_loader:load_class_module(ClassInfo, binary_to_list(New), State)
    end,
    kill_case_of(NameBin, Install, [v, w], New, ['class-def']);
kill_case(protocol_load, Proj) ->
    {Name, NameBin, _} = path_class("KillProto"),
    New = list_to_binary("Protocol define: " ++ Name ++ "\n  greet -> String\n"),
    Path = write_bt(Proj, Name ++ ".bt", New),
    Install = fun() ->
        beamtalk_repl_loader:handle_load(
            Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
        )
    end,
    kill_case_of(NameBin, Install, [], New, []);
%% A protocol reload tracks its new source once the module is live (the track
%% is part of the journaled install).
kill_case(protocol_reload, Proj) ->
    {Name, NameBin, _} = path_class("KillProtoRe"),
    Proto = fun(Text) ->
        list_to_binary("Protocol define: " ++ Name ++ "\n  greet -> String => \"" ++ Text ++ "\"\n")
    end,
    Path = write_bt(Proj, Name ++ ".bt", Proto("v0")),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    New = Proto("v1"),
    ok = file:write_file(Path, New),
    Install = fun() -> beamtalk_repl_loader_reload:reload_class_file(Path) end,
    kill_case_of(NameBin, Install, [], New, []);
%% Rename a method through the multi-site rewrite. Its batch ChangeLog entry is
%% written by the caller once every group installed, never per group (the same
%% as a partial install failure), so the log stays as it was.
kill_case(rewrite, Proj) ->
    {Name, NameBin, Path, _State} = kill_class(Proj, "KillRewrite", "  v => 1\n"),
    {Start, _} = binary:match(stored_source(NameBin), <<"v =>">>),
    Site = #{
        class => NameBin,
        source_file => list_to_binary(Path),
        span => #{start => Start, 'end' => Start + 1},
        new_text => <<"w">>
    },
    Install = fun() -> beamtalk_repl_loader_rewrite:rewrite_sites(Site, []) end,
    kill_case_of(NameBin, Install, [w], class_def(Name, "  w => 1\n"), []);
%% `save-class` / `newClass:at:`: the new class's source and its `new-class`
%% ChangeLog entry both come from the journal.
kill_case(save_class, _Proj) ->
    {Name, NameBin, _} = path_class("KillSave"),
    Path = filename:join(live_project_dir(), Name ++ ".bt"),
    _ = file:delete(Path),
    New = class_def(Name, "  v => 1\n"),
    Install = fun() -> beamtalk_repl_loader_newclass:new_class(New, list_to_binary(Path)) end,
    %% A blank line below the header, as `beamtalk fmt` has it.
    Laid = class_def(Name, "\n  v => 1\n"),
    kill_case_of(NameBin, Install, [v], Laid, ['new-class']).

%% `Has`: which of the selectors `v` and `w` the class has afterwards.
kill_case_of(NameBin, Install, Has, Source, Log) ->
    #{
        name => NameBin,
        install => Install,
        selectors => [v, w],
        landed => #{state => {true, Has, Source}, log => Log}
    }.

%% A loaded class of the project, with a file.
kill_class(Proj, Prefix, Methods) ->
    kill_class(Proj, Prefix, "Object", Methods).

kill_class(Proj, Prefix, Super, Methods) ->
    {Name, NameBin, _} = path_class(Prefix),
    Path = write_bt_under(Proj, "src", Name ++ ".bt", class_def(Super, Name, Methods)),
    {ok, _, State} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    {Name, NameBin, Path, State}.

%% `aClass removeSelector: Selector`, with the workspace installed.
remove_selector(NameBin, Selector) ->
    beamtalk_class_refactor:classRemoveSelector(
        beamtalk_class_registry:resolve_class_object(binary_to_atom(NameBin)), Selector
    ).

with_workspace(Fun) ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl),
    try
        Fun()
    after
        ok = beamtalk_workspace_callback:uninstall(),
        ok = beamtalk_capability:clear()
    end.

%% BT-7208: `removeFromSystem`, killed at each of its steps. Until the class's row is dropped
%% nothing is removed; from there on the removal is finished: no stored source, the module
%% unloaded, and one `remove-class` entry.
t_kill_job_class_removal(Proj, Point) ->
    {_Name, NameBin, _Path, _State} = kill_class(Proj, "KillClass", "  v => 1\n"),
    NameAtom = binary_to_atom(NameBin),
    Module = beamtalk_object_class:module_name(NameAtom),
    Before = edit_state(NameBin, [v]),
    with_workspace(fun() ->
        kill_at(Point, job, NameBin, NameAtom, fun() ->
            beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(NameAtom)
        end)
    end),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    Log = [
        beamtalk_workspace_changelog:entry_kind(E)
     || E <- class_changelog_entries(NameBin)
    ],
    Seen = {edit_state(NameBin, [v]), erlang:module_loaded(Module), Log},
    case Point of
        removal_marked -> ?assertEqual({Before, true, []}, Seen);
        _ -> ?assertEqual({{false, [], undefined}, false, ['remove-class']}, Seen)
    end.

%% BT-7208: an interrupt says what became of the removal it interrupts: one that has dropped
%% the class's row is finished and in the ChangeLog, one that has not removes nothing.
t_interrupt_class_removal(Proj, Point) ->
    {_Name, NameBin, _Path, _State} = kill_class(Proj, "IntrClass", "Actor", "  v => 1\n"),
    NameAtom = binary_to_atom(NameBin),
    #beamtalk_object{pid = Actor} = beamtalk_class_dispatch:class_send(NameAtom, spawn, []),
    Verdict = with_workspace(fun() ->
        interrupt_at(Point, NameBin, NameAtom, fun() ->
            beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(NameAtom)
        end)
    end),
    Seen = {
        Verdict,
        beamtalk_class_registry:class_exists(NameAtom),
        is_process_alive(Actor),
        beamtalk_workspace_meta:get_class_source(NameBin) =/= undefined,
        length(class_changelog_entries(NameBin))
    },
    beamtalk_test_proc:stop(Actor),
    case Point of
        removal_marked -> ?assertEqual({cancelled, true, true, true, 0}, Seen);
        row_dropped -> ?assertEqual({committed, false, false, false, 1}, Seen)
    end.

%% BT-7208: the same for the removal of a method. Its ChangeLog entry was written by the
%% interrupted caller, so it was lost and the next flush left the method in the file. One that
%% ends before the load leaves the method's signature on record.
t_cut_off_method_removal(Proj, Stop, Point) ->
    {_Name, NameBin, _Path, _State} = kill_class(
        Proj, "IntrMethod", "  v => 1\n  w -> Integer => 2\n"
    ),
    NameAtom = binary_to_atom(NameBin),
    Signature = fun() ->
        beamtalk_workspace_signature_store:previous(NameBin, <<"w">>, instance)
    end,
    Verdict = with_workspace(fun() ->
        cut_off_at(Stop, Point, NameBin, NameAtom, fun() -> remove_selector(NameBin, w) end)
    end),
    Seen = {
        Verdict,
        beamtalk_object_class:has_method_local(NameAtom, w),
        Signature() =:= removed,
        [beamtalk_workspace_changelog:entry_kind(E) || E <- class_changelog_entries(NameBin)]
    },
    case Point of
        before_claim -> ?assertEqual({cancelled, true, false, []}, Seen);
        compiling -> ?assertEqual({killed, true, false, []}, Seen);
        store -> ?assertEqual({committed, false, true, ['remove-method']}, Seen);
        after_load -> ?assertEqual({killed, false, true, ['remove-method']}, Seen)
    end.

%% BT-7208: the same for a class made with `ClassBuilder`, whose rename moves its row and writes
%% no source of its own.
t_interrupt_built_class_rename() ->
    [Old, New] = [
        list_to_atom(Prefix ++ beamtalk_test_unique:id())
     || Prefix <- ["IntrBuilt", "IntrRenamed"]
    ],
    Verdict = with_workspace(fun() ->
        beamtalk_class_builder:register(#{
            className => Old, superclassRef => 'Object', builderPid => self()
        }),
        interrupt_at(row_renamed, atom_to_binary(Old), Old, fun() ->
            Class = beamtalk_class_registry:resolve_class_object(Old),
            beamtalk_class_refactor:classRenameTo(Class, New)
        end)
    end),
    ?assertEqual(
        {committed, false, true},
        {
            Verdict,
            beamtalk_class_registry:class_exists(Old),
            beamtalk_class_registry:class_exists(New)
        }
    ).

%% BT-7208: the same for the undo of such a rename, which moves the row back, without and with a
%% class that names it.
t_interrupt_built_class_rename_undo(Proj, Point, Uses) ->
    [Old, New] = [
        list_to_atom(Prefix ++ beamtalk_test_unique:id())
     || Prefix <- ["IntrUndoOld", "IntrUndoNew"]
    ],
    Users = [User || used <- [Uses], User <- [interrupted_undo_user(Proj, Old)]],
    Named = fun(Name) ->
        [binary:match(stored_source(U), atom_to_binary(Name)) =/= nomatch || U <- Users]
    end,
    Verdict = with_workspace(fun() ->
        beamtalk_class_builder:register(#{
            className => Old, superclassRef => 'Object', builderPid => self()
        }),
        _ = beamtalk_class_refactor:classRenameTo(
            beamtalk_class_registry:resolve_class_object(Old), New
        ),
        ?assertEqual([true || _ <- Users], Named(New)),
        interrupt_at(Point, atom_to_binary(New), New, fun() ->
            beamtalk_workspace_revert:revert_method(
                atom_to_binary(New), <<"rename-class">>, <<"undefined">>
            )
        end)
    end),
    {Expected, Name, Pending} =
        case Point of
            claiming -> {cancelled, New, ['rename-class']};
            row_renamed -> {committed, Old, []}
        end,
    ?assertEqual(
        {Expected, [Name], [true || _ <- Users], Pending},
        {
            Verdict,
            [C || C <- [Old, New], beamtalk_class_registry:class_exists(C)],
            Named(Name),
            [
                beamtalk_workspace_changelog:entry_kind(E)
             || E <- class_changelog_entries(atom_to_binary(New))
            ]
        }
    ).

interrupted_undo_user(Proj, Used) ->
    {_, NameBin, _, _} = kill_class(
        Proj, "IntrUndoUser", "  v => " ++ atom_to_list(Used) ++ " new\n"
    ),
    NameBin.

%% BT-7208: and for a registration with `ClassBuilder`.
t_interrupt_registration() ->
    Name = "IntrRegister" ++ beamtalk_test_unique:id(),
    Class = list_to_atom(Name),
    Verdict = beamtalk_test_boot:with_app_env(
        beamtalk_runtime, class_load_callback, bt7208_class_load_callback, fun() ->
            with_workspace(fun() ->
                interrupt_at(registered, list_to_binary(Name), Class, fun() ->
                    beamtalk_class_builder:register(#{
                        className => Class, superclassRef => 'Object', builderPid => self()
                    })
                end)
            end)
        end
    ),
    ?assertEqual({committed, true}, {Verdict, beamtalk_class_registry:class_exists(Class)}).

%% BT-7208: a cancelled load of code that is live already. The journal takes a live module of
%% that code for one that was loaded, but this load never ran.
t_interrupt_load_of_same_code(Proj) ->
    {Name, NameBin, Path, State} = kill_class(Proj, "IntrSame", "  v => 1\n"),
    Before = stored_source(NameBin),
    ok = file:write_file(Path, ["// Only a comment is new.\n", class_def(Name, "  v => 1\n")]),
    Verdict = interrupt_at(before_load, NameBin, binary_to_atom(NameBin), fun() ->
        beamtalk_repl_loader:handle_load(
            Path, State, beamtalk_repl_compiler:build_class_indexes()
        )
    end),
    ?assertEqual({cancelled, Before}, {Verdict, stored_source(NameBin)}).

%% The same for a method that is saved again as it is: the class's source, which the save would
%% replace, and the ChangeLog.
t_interrupt_save_of_same_code(Proj) ->
    {Name, NameBin, _Path, State} = kill_class(Proj, "IntrSave", "  v => 1\n"),
    Before = {stored_source(NameBin), class_changelog_entries(NameBin)},
    MethodInfo = #{class_name => NameBin, selector => <<"v">>, method_source => <<"v => 1">>},
    Verdict = interrupt_at(before_load, NameBin, binary_to_atom(NameBin), fun() ->
        beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], Name ++ " >> v => 1", State
        )
    end),
    ?assertEqual(
        {cancelled, Before},
        {Verdict, {stored_source(NameBin), class_changelog_entries(NameBin)}}
    ).

%% The same for an edit of a method that a protocol provides, which records the new signature
%% for each class that uses it.
t_cut_off_provision_edit(Proj, Edit, Stop, Point) ->
    {Proto, ProtoBin, ProtoAtom} = path_class("IntrProto"),
    {User, UserBin, _} = path_class("IntrProtoUser"),
    Files = [
        {Proto, "Protocol define: " ++ Proto ++ "\n  greet -> String => \"v0\"\n"},
        {User, "Value subclass: " ++ User ++ "\n  uses: " ++ Proto ++ "\n"}
    ],
    _ = lists:foldl(
        fun({Name, Source}, State) ->
            Path = write_bt(Proj, Name ++ ".bt", list_to_binary(Source)),
            {ok, _, Next} = beamtalk_repl_loader:handle_load(
                Path, State, beamtalk_repl_compiler:build_class_indexes()
            ),
            Next
        end,
        beamtalk_repl_state:new(),
        Files
    ),
    Seen = fun() ->
        {
            beamtalk_workspace_signature_store:previous(UserBin, <<"greet">>, instance),
            protocol_source(ProtoBin),
            length(class_changelog_entries(ProtoBin))
        }
    end,
    Before = Seen(),
    Verdict = with_workspace(fun() ->
        cut_off_at(Stop, Point, ProtoBin, ProtoAtom, fun() ->
            case Edit of
                removal ->
                    beamtalk_repl_loader_protocol:remove_protocol_provision(
                        ProtoBin, <<"greet">>, instance, {<<"test">>, human}
                    );
                save ->
                    beamtalk_repl_loader_protocol:patch_protocol_provision(
                        ProtoBin,
                        <<"greet">>,
                        <<"greet -> Integer => 1">>,
                        %% The save of an editor does not say the types.
                        case Stop of
                            interrupt -> #{return_type => <<"Integer">>};
                            kill -> #{}
                        end,
                        [],
                        beamtalk_repl_state:new()
                    )
            end
        end)
    end),
    case lists:member(Point, [before_load, compiling]) of
        true ->
            Expected = #{interrupt => cancelled, kill => killed},
            ?assertEqual({maps:get(Stop, Expected), Before}, {Verdict, Seen()});
        false ->
            Expected = #{interrupt => committed, kill => killed},
            {_, Source, 0} = Before,
            {SignatureNow, SourceNow, Logged} = Seen(),
            ?assertEqual({maps:get(Stop, Expected), 1}, {Verdict, Logged}),
            Saved = #{return_type => <<"Integer">>, param_types => []},
            ?assertEqual(maps:get(Edit, #{removal => removed, save => Saved}), SignatureNow),
            ?assertNotEqual(Source, SourceNow)
    end.

%% End `Edit` at `Point`: interrupt its caller, or kill its job. Answers what became of it.
cut_off_at(interrupt, Point, NameBin, NameAtom, Edit) ->
    interrupt_at(Point, NameBin, NameAtom, Edit);
cut_off_at(kill, Point, NameBin, NameAtom, Edit) ->
    _ = kill_at(Point, job, NameBin, NameAtom, Edit),
    killed.

%% Interrupt the caller of `Edit` while its job is parked at `Point`, as a shell does: ask what
%% became of the edit, then kill. Answers that verdict once the job is over.
interrupt_at(Point, NameBin, NameAtom, Edit) ->
    Test = self(),
    kill_at(
        Point,
        {interrupt, fun(Verdict) -> Test ! {verdict, Verdict} end},
        NameBin,
        NameAtom,
        Edit
    ),
    %% The job has sent its last message to its wrapper; the slot is free once that is done.
    {ok, ok} = beamtalk_workspace_edit_executor:run(#{keys => []}, fun() -> ok end),
    receive
        {verdict, Verdict} -> Verdict
    after 0 -> error(no_verdict)
    end.

%% BT-7208: a process still runs a method of the class (nothing stops it: it is no actor), so
%% the module cannot be unloaded. The class is removed all the same: the error says what is
%% left, and the source and the ChangeLog agree with the image.
t_remove_class_with_running_code(Proj) ->
    with_running_code(Proj, fun(NameBin, NameAtom) ->
        ?assertBtError(
            runtime_error, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(NameAtom)
        ),
        ?assertEqual({false, [], undefined}, edit_state(NameBin, [])),
        ?assertEqual(
            ['remove-class'],
            [beamtalk_workspace_changelog:entry_kind(E) || E <- class_changelog_entries(NameBin)]
        )
    end).

%% The same when a sync removes the class, whose file is gone: that is no refusal.
t_sync_removes_class_with_running_code(Proj) ->
    with_running_code(Proj, fun(NameBin, NameAtom) ->
        Module = beamtalk_object_class:module_name(NameAtom),
        ?assertEqual(
            ok, beamtalk_workspace_module_removal:remove_class(Module, #{Module => NameBin})
        ),
        ?assertEqual({false, [], undefined}, edit_state(NameBin, []))
    end).

with_running_code(Proj, Check) ->
    {_Name, NameBin, _Path, _State} = kill_class(
        Proj, "RemoveRunning", "  run: aBlock =>\n    aBlock value.\n    1\n"
    ),
    NameAtom = binary_to_atom(NameBin),
    Test = self(),
    Runner = spawn(fun() ->
        beamtalk_message_dispatch:send(
            beamtalk_class_dispatch:class_send(NameAtom, new, []), 'run:', [
                fun() -> await(Test) end
            ]
        )
    end),
    receive
        {waiting, Runner} -> ok
    after 5000 -> error(method_did_not_start)
    end,
    try
        with_workspace(fun() -> Check(NameBin, NameAtom) end)
    after
        beamtalk_test_proc:kill_and_wait(Runner)
    end.

path_class(Prefix) ->
    Name = Prefix ++ beamtalk_test_unique:id(),
    {Name, list_to_binary(Name), list_to_atom(Name)}.

%% The source `Name`'s stored source is, as a binary.
stored_source(NameBin) ->
    unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(NameBin)).

class_def(Name, Methods) ->
    class_def("Object", Name, Methods).

class_def(Super, Name, Methods) ->
    list_to_binary(Super ++ " subclass: " ++ Name ++ "\n" ++ Methods).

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
        method_source => <<"doubled => self v * 2">>
    },
    kill_at(Point, Victim, NameBin, NameAtom, fun() ->
        beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], Name ++ " >> doubled => self v * 2", State1
        )
    end),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()),
    %% Loaded code has the method, and the stored source and ChangeLog agree.
    ?assert(beamtalk_object_class:has_method_local(NameAtom, doubled)),
    SourceAfter = beamtalk_workspace_meta:get_class_source(NameBin),
    ?assertNotEqual(SourceBefore, SourceAfter),
    ?assertNotEqual(nomatch, string:find(SourceAfter, "doubled")),
    ?assertEqual(1, length(class_changelog_entries(NameBin)) - length(EntriesBefore)),
    %% The next save of another method merges into the stored source and keeps
    %% the method the killed caller installed.
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        NameBin, <<"tripled">>, <<"tripled => self v * 3">>, durable, <<"test">>, human, [], State1
    ),
    ?assert(beamtalk_object_class:has_method_local(NameAtom, tripled)),
    ?assert(beamtalk_object_class:has_method_local(NameAtom, doubled)).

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
%% recovery has run, and that is awaited. `wrapper_and_job` and `recoverers` kill
%% the processes that recover the job too (BT-6965).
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
            compiling -> beamtalk_repl_compiler;
            rechecking -> beamtalk_repl_loader_recheck;
            after_load -> beamtalk_repl_loader_support;
            hot_reload -> beamtalk_runtime_api;
            {before_mark, _} -> beamtalk_workspace_install_journal;
            {after_mark, _} -> beamtalk_workspace_install_journal;
            before_claim -> beamtalk_runtime_api;
            removal_marked -> beamtalk_class_removal;
            row_dropped -> beamtalk_class_removal;
            unloaded -> beamtalk_class_lifecycle;
            purged -> beamtalk_class_lifecycle;
            claiming -> beamtalk_workspace_callback_impl;
            row_renamed -> beamtalk_object_class;
            registered -> bt7208_class_load_callback;
            removal_logged -> beamtalk_repl_loader_changelog_entries
        end,
    ok = meck:new(GateModule, [passthrough] ++ [non_strict || Point =:= registered]),
    try
        case Point of
            registered ->
                ok = meck:expect(GateModule, on_class_loaded, fun(Name) ->
                    Name =:= NameAtom andalso Park(),
                    ok
                end);
            compiling ->
                ok = meck:expect(GateModule, compile_file, fun(Src, P, Mode, Mod) ->
                    Park(),
                    meck:passthrough([Src, P, Mode, Mod])
                end),
                ok = meck:expect(GateModule, compile_file, fun(Src, P, Mode, Mod, Indexes) ->
                    Park(),
                    meck:passthrough([Src, P, Mode, Mod, Indexes])
                end);
            rechecking ->
                ok = meck:expect(GateModule, maybe_trigger_recheck, fun(C, Sel, Side, Outcome) ->
                    Park(),
                    meck:passthrough([C, Sel, Side, Outcome])
                end);
            before_load ->
                park_class_load(GateModule, NameAtom, before, Park),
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
                park_class_load(GateModule, NameAtom, 'after', Park),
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
                %% Only a reload that has instances to migrate gets here.
                ok = meck:expect(GateModule, trigger_code_changes, fun(Changes) ->
                    Park(),
                    meck:passthrough([Changes])
                end);
            {before_mark, Marker} ->
                ok = meck:expect(GateModule, mark, fun(Id, M) ->
                    case M =:= Marker of
                        true -> Park();
                        false -> ok
                    end,
                    meck:passthrough([Id, M])
                end);
            {after_mark, Marker} ->
                ok = meck:expect(GateModule, mark, fun(Id, M) ->
                    ok = meck:passthrough([Id, M]),
                    M =:= Marker andalso Park(),
                    ok
                end);
            before_claim ->
                ok = meck:expect(GateModule, clear_pending_load_errors_by_names, fun(Names) ->
                    lists:member(NameAtom, Names) andalso Park(),
                    meck:passthrough([Names])
                end);
            %% The steps of a class removal (`beamtalk_behaviour_intrinsics`).
            removal_marked ->
                park_around(GateModule, mark, NameAtom, 'after', Park);
            row_dropped ->
                park_around(GateModule, row_dropped, NameAtom, before, Park);
            unloaded ->
                park_class_removed(GateModule, NameAtom, before, Park);
            purged ->
                park_class_removed(GateModule, NameAtom, 'after', Park);
            claiming ->
                ok = meck:expect(GateModule, claim_commit, fun() ->
                    Park(),
                    meck:passthrough([])
                end);
            row_renamed ->
                ok = meck:expect(GateModule, rename, fun(Old, New) ->
                    Result = meck:passthrough([Old, New]),
                    Old =:= NameAtom andalso Park(),
                    Result
                end);
            removal_logged ->
                ok = meck:expect(GateModule, emit_remove_class_change_entry, fun(N, S, A, K) ->
                    Result = meck:passthrough([N, S, A, K]),
                    N =:= NameBin andalso Park(),
                    Result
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
                {parked, ParkedPid} -> ParkedPid;
                {'DOWN', Mon, process, Worker, Early} -> {ended_before_the_kill, Early}
            after 50000 -> timeout
            end,
        ?assertMatch({true, _}, {is_pid(Parked), Parked}),
        case Victim of
            caller ->
                exit(Worker, kill),
                receive
                    {'DOWN', Mon, process, Worker, killed} -> ok
                after 5000 -> error(worker_not_killed)
                end;
            {interrupt, Report} ->
                Report(beamtalk_workspace_install_job:interrupt(Worker)),
                beamtalk_test_proc:kill_and_wait(Worker);
            _ ->
                ?assertNotEqual(Parked, Worker),
                ?assert(is_process_alive(Parked)),
                case Victim of
                    job ->
                        ok;
                    wrapper_and_job ->
                        Wrapper = beamtalk_test_repl:install_wrapper(Parked),
                        beamtalk_test_proc:kill_and_wait(Wrapper);
                    recoverers ->
                        ok = atomics:put(Armed, 1, 0)
                end,
                beamtalk_test_proc:kill_and_wait(Parked),
                case Victim of
                    recoverers -> kill_parked_recoverers(Armed, 2);
                    _ -> ok
                end,
                receive
                    {'DOWN', Mon, process, Worker, _} -> ok
                after 60000 -> error(recovery_did_not_finish)
                end
        end,
        CallerKilled = Victim =:= caller orelse is_tuple(Victim),
        case (not CallerKilled) orelse Parked =:= Worker of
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

%% The load of the paths that go through `install_step/2`, whose own call of
%% `load_binary_scoped/4` meck does not see.
park_class_load(GateModule, NameAtom, When, Park) ->
    ok = meck:expect(GateModule, load_class_binary, fun(Mod, P, Bin, Classes, Journal) ->
        Ours = lists:member(NameAtom, [list_to_atom(N) || #{name := N} <- Classes]),
        Ours andalso When =:= before andalso Park(),
        Result = meck:passthrough([Mod, P, Bin, Classes, Journal]),
        Ours andalso When =:= 'after' andalso Park(),
        Result
    end).

%% Park `before` or `after` the call `Function(NameAtom)`.
park_around(GateModule, Function, NameAtom, When, Park) ->
    ok = meck:expect(GateModule, Function, fun(Name) ->
        Name =:= NameAtom andalso When =:= before andalso Park(),
        Result = meck:passthrough([Name]),
        Name =:= NameAtom andalso When =:= 'after' andalso Park(),
        Result
    end).

park_class_removed(GateModule, NameAtom, When, Park) ->
    ok = meck:expect(GateModule, class_removed, fun(Name, Module) ->
        Name =:= NameAtom andalso When =:= before andalso Park(),
        Result = meck:passthrough([Name, Module]),
        Name =:= NameAtom andalso When =:= 'after' andalso Park(),
        Result
    end).

%% Kill the next `N` processes that reach the park point, one after the other; the one
%% after them passes it.
kill_parked_recoverers(_Armed, 0) ->
    ok;
kill_parked_recoverers(Armed, N) ->
    receive
        {parked, Pid} ->
            _ = N > 1 andalso atomics:put(Armed, 1, 0),
            beamtalk_test_proc:kill_and_wait(Pid),
            kill_parked_recoverers(Armed, N - 1)
    after 60000 -> error(recovery_did_not_park)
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
            NameAtom, doubled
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
            NameAtom, doubled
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
        method_source => <<"doubled => self v * 2">>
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
                MethodInfo, [], Name ++ " >> doubled => self v * 2", State1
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
        beamtalk_repl_loader_methods:remove_method(list_to_binary(N4), doomed, instance, unlogged)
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

%% BT-6260: the method save runs in an install job, which carries none of the
%% caller's process state, so the ChangeLog author is the one resolved in the
%% caller. A session's `author` metadata and an `agent` stamp must both reach
%% the entry.
%% White-box: plants and clears `beamtalk_session_meta` and the `'$beamtalk_author_kind'` stamp, which `current_author_context/0` reads in the caller.
t_reload_method_definition_caller_author(Proj) ->
    Name = "AuthorCaller" ++ beamtalk_test_unique:id(),
    NameBin = list_to_binary(Name),
    Path = write_bt(
        Proj,
        Name ++ ".bt",
        list_to_binary("Object subclass: " ++ Name ++ "\n  v => 1\n")
    ),
    {ok, _, State} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    Save = fun(Selector) ->
        beamtalk_repl_loader:reload_method_definition(
            #{
                class_name => NameBin,
                selector => Selector,
                method_source => <<Selector/binary, " => self v * 2">>
            },
            [],
            Name ++ " >> " ++ binary_to_list(Selector) ++ " => self v * 2",
            State
        )
    end,
    AuthorOf = fun() ->
        E = lists:last(class_changelog_entries(NameBin)),
        {
            beamtalk_workspace_changelog:entry_author(E),
            beamtalk_workspace_changelog:entry_author_kind(E)
        }
    end,
    PrevMeta = erase(beamtalk_session_meta),
    try
        put(beamtalk_session_meta, #{author => <<"liveview:alice">>}),
        {ok, _, _, _, _} = Save(<<"viaSession">>),
        ?assertEqual({<<"liveview:alice">>, human}, AuthorOf()),
        erase(beamtalk_session_meta),
        put('$beamtalk_author_kind', agent),
        {ok, _, _, _, _} = Save(<<"viaAgent">>),
        ?assertEqual({<<"agent">>, agent}, AuthorOf())
    after
        erase('$beamtalk_author_kind'),
        case PrevMeta of
            undefined -> ok;
            _ -> put(beamtalk_session_meta, PrevMeta)
        end
    end.

t_reload_method_definition_no_source() ->
    %% A name that no class has → class_not_found, empty binary (BT-7298).
    MethodInfo = #{class_name => <<"NoSuchClassForReload9999">>, selector => <<"foo">>},
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:reload_method_definition(
        MethodInfo, [<<"w">>], "foo => 1", State
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}, <<>>, [<<"w">>], _}, Result
    ),
    %% A class that is there, without a recorded source → compile_error.
    ok = beamtalk_test_class_row:insert(
        'ReloadNoSource9999', lists, undefined, undefined, undefined
    ),
    try
        ?assertMatch(
            {error,
                {compile_error, <<"Class source not available for ReloadNoSource9999", _/binary>>},
                <<>>, [<<"w">>], _},
            beamtalk_repl_loader:reload_method_definition(
                MethodInfo#{class_name => <<"ReloadNoSource9999">>}, [<<"w">>], "foo => 1", State
            )
        )
    after
        ok = beamtalk_test_class_row:delete('ReloadNoSource9999')
    end.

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
    %% A protocol definition file routes through load_protocol_module/4 instead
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

%% BT-6924: a method save and the editor's check compile a class with the protocols
%% the workspace has loaded, whose text can hold any character. A protocol that is
%% not loaded is an error in both.
t_saves_and_checks_know_image_protocols(Proj) ->
    N = beamtalk_test_unique:id(),
    PName = "Bt6924P" ++ N,
    UName = "Bt6924User" ++ N,
    PPath = write_bt(
        Proj,
        PName ++ ".bt",
        unicode:characters_to_binary([
            "Protocol define: ", PName, "\n  who -> String\n\n  arrow -> String => \"→é\"\n"
        ])
    ),
    UserSource = fun(Protocol) ->
        iolist_to_binary([
            "Value subclass: ", UName, "\n  uses: ", Protocol, "\n\n  who -> String => \"u\"\n"
        ])
    end,
    UPath = write_bt(Proj, UName ++ ".bt", UserSource(PName)),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        PPath, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, State2} = beamtalk_repl_loader:handle_load(
        UPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    MethodInfo = #{
        class_name => list_to_binary(UName),
        selector => <<"added">>,
        method_source => <<"added => 1">>
    },
    ?assertMatch(
        {ok, _, <<>>, _, _},
        beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], UName ++ " >> added => 1", State2
        )
    ),
    Arrow = stored_method_source(list_to_atom(UName), arrow),
    ?assertNotEqual(nomatch, binary:match(Arrow, <<"→é"/utf8>>)),

    Check = fun(Protocol) ->
        [
            Message
         || #{message := Message} <- beamtalk_repl_ops_dev:diagnostics_for(
                UserSource(Protocol), <<"expression">>, #{}
            ),
            binary:match(Message, <<"unknown protocol">>) =/= nomatch
        ]
    end,
    ?assertEqual([], Check(PName)),
    ?assertMatch([_ | _], Check("Bt6924Missing")),
    ?assertMatch(
        {error, _},
        beamtalk_repl_compiler:compile_method_reload(
            UserSource("Bt6924Missing"), <<"added => 1">>, #{}
        )
    ).

%% A tracked source is a list of code points, whatever it was read from.
source_form_test() ->
    Bytes = <<"→é"/utf8>>,
    ?assertEqual({ok, "→é"}, beamtalk_repl_loader_support:decode_source(Bytes)),
    ?assertEqual(Bytes, beamtalk_repl_loader_support:encode_source("→é")),
    ?assertEqual("→é", beamtalk_repl_loader_support:source_text(Bytes)),
    ?assertMatch({error, _}, beamtalk_repl_loader_support:decode_source(<<233>>)),
    ?assertEqual("é", beamtalk_repl_loader_support:source_text(<<233>>)).

t_reload_method_definition_existing(_Proj) ->
    Proj = live_project_dir(),
    %% Patch a method that already exists on disk. The flushability path then
    %% reads the disk source and resolves the method span (prev_source + span),
    %% exercising resolve_span_entry's success branch.
    Path = write_bt(
        Proj,
        "LoaderExisting.bt",
        <<"Object subclass: LoaderExisting\n  value => 1\n  doubled => self value * 2\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    MethodInfo = #{
        class_name => <<"LoaderExisting">>,
        selector => <<"doubled">>,
        method_source => <<"doubled => self value * 3">>
    },
    Result = beamtalk_repl_loader:reload_method_definition(
        MethodInfo, [], "LoaderExisting >> doubled => self value * 3", State1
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
            method_source => <<"tripled => self value * 3">>
        },
        Result = beamtalk_repl_loader:reload_method_definition(
            MethodInfo, [], "LoaderFlush >> tripled => self value * 3", State1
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

%% A whole new text for a class (here with its method) replaces the class. Its file
%% is no longer the class's, so a flush leaves it as it is. A text without methods
%% goes another way (`beamtalk_repl_loader_redefine_tests`).
t_load_class_module_redefinition_with_methods_is_dynamic(_Proj) ->
    Proj = live_project_dir(),
    ok = beamtalk_workspace_changelog:clear(),
    Original =
        <<"Actor subclass: DefFullBody\n  state: x = 0\n\n  double => self.x * 2\n">>,
    Path = write_bt_under(Proj, "src", "DefFullBody.bt", Original),
    State0 = beamtalk_repl_state:new(),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    NewSource = "Actor subclass: DefFullBody\n  state: x = 1\n\n  double => self.x * 3",
    ?assertMatch(
        {ok, <<"DefFullBody">>, _, _, _}, beamtalk_repl_eval:do_eval(NewSource, State1)
    ),
    [Entry] = class_changelog_entries(<<"DefFullBody">>),
    ?assertEqual('class-def', beamtalk_workspace_changelog:entry_kind(Entry)),
    ?assertEqual(false, beamtalk_workspace_changelog:entry_flushable(Entry)),
    ?assertEqual(<<"dynamic">>, beamtalk_workspace_changelog:entry_not_flushable_reason(Entry)),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    ?assertEqual(0, maps:get(flushed, Summary)),
    ?assertEqual({ok, Original}, file:read_file(Path)).

%% Redefining more than one class in a single eval (an unusual REPL-typed
%% multi-class expression, not the `:def` tab's own shape — that tab always
%% edits exactly one class) records no 'class-def' entry at all, rather than
%% logging N misleading entries that all share the same whole-expression
%% `source` text (see emit_class_def_entries/4's doc). Exercises
%% emit_class_def_entries/4 directly (exported for testing) since driving two
%% classes through one real eval is an orthogonal compiler-support question
%% this test isn't about.
t_load_class_module_multi_class_eval_no_class_def_entry(_Proj) ->
    ok = beamtalk_workspace_changelog:clear(),
    Classes = [#{name => "DefMultiA"}, #{name => "DefMultiB"}],
    PrevSources = #{
        <<"DefMultiA">> => {"Object subclass: DefMultiA\n", nil, undefined},
        <<"DefMultiB">> => {"Object subclass: DefMultiB\n", nil, undefined}
    },
    Expression = "Object subclass: DefMultiA\nObject subclass: DefMultiB\n",
    AnyEmitted = beamtalk_repl_loader:emit_class_def_entries(
        Classes, Expression, PrevSources, {<<"repl">>, human}
    ),
    ?assertEqual(false, AnyEmitted),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()).

%% A brand-new class defined inline (never previously loaded, no prior
%% tracked source) is out of this issue's scope — see
%% emit_class_def_entries/4's doc — so no 'class-def' entry is recorded for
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
