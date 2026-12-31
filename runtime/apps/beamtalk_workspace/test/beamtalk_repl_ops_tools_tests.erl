%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_tools_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Tests for `beamtalk_repl_ops_tools` (BT-7274): each op answers what evaluating
its message answers, and refuses bad params with a structured error.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

tools_ops_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"help answers what Beamtalk help: and erlangHelp: do", fun help_answers_as_message/0},
        {"help answers the message's error for an unknown name",
            fun help_for_unknown_names_is_the_messages_error/0},
        {"help answers an unknown class as the other ops do", fun help_for_an_unknown_class/0},
        {"every op reads a class with its package", fun ops_read_a_class_with_its_package/0},
        {"every op refuses a class of another package", fun ops_refuse_another_package/0},
        {"help answers for a type alias of the session", fun help_answers_for_session_alias/0},
        {"help takes one of class and module", fun help_takes_one_target/0},
        {"packages answers what Package all and named: do", fun packages_answers_details/0},
        {"package-classes answers what Package classes: does",
            fun package_classes_answers_as_message/0},
        {"package-readme answers the text", fun package_readme_answers_the_text/0},
        {"precheck-method reports without installing", fun precheck_installs_nothing/0},
        {"recheck-image answers what Workspace recheckImage does",
            fun recheck_image_answers_as_message/0},
        {"try-method installs, on either side", fun try_method_installs/0},
        {"try-method records its author on an entry that is not saved",
            fun try_method_records_author/0},
        {"reload-class loads the class's file again", fun reload_class_reloads/0},
        {"load-path loads a file", fun load_path_loads/0},
        {"nav-query text finds words in methods and comments", fun text_is_found/0},
        {"nav-query text needs a word", fun text_needs_a_word/0},
        {"each op names the missing param", fun missing_params/0},
        {"an unknown class is a structured error", fun unknown_class/0},
        {"looking up an unknown name makes no atom", fun lookups_make_no_atoms/0}
    ]}.

setup() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Session'),
    ok = beamtalk_test_wait:class('Object'),
    {WorkspaceId, Tmp, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, ClogPid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, MetaPid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Tmp),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_test_boot:ensure_server(beamtalk_workspace_signature_store),
    #{clog => ClogPid, meta => MetaPid, tmp => Tmp, old_home => OldHome}.

cleanup(#{clog := ClogPid, meta := MetaPid, tmp := Tmp, old_home := OldHome}) ->
    _ = application:stop(beamtalk_compiler),
    beamtalk_test_proc:shutdown(MetaPid),
    beamtalk_test_proc:shutdown(ClogPid),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_signature_store),
    beamtalk_test_fs:restore_home(OldHome),
    _ = file:del_dir_r(Tmp),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

%%% Helpers

request(Op, Params) ->
    beamtalk_repl_ops:request(Op, Params, self()).

eval(Code) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(
        %% Its bytes, as the `eval` op passes it on.
        binary_to_list(Code),
        beamtalk_repl_state:new()
    ),
    Value.

%% The op answers the value that evaluating `Code` does.
assert_same(Code, Op, Params) ->
    {ok, Value, <<>>, []} = request(Op, Params),
    ?assertEqual(eval(Code), Value).

define_class(Name) ->
    Source = iolist_to_binary(["Value subclass: ", Name, "\n  v => 1\n  class motto => 1"]),
    _ = eval(Source),
    ok = beamtalk_workspace_meta:set_class_source(Name, binary_to_list(Source)).

write_class(File, Name, V) ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    Path = filename:join([Project, "src", File]),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, ["Value subclass: ", Name, "\n  v => ", V, "\n"]),
    unicode:characters_to_binary(Path).

%%% Tests

text_is_found() ->
    _ = eval(<<
        "/// Quokka words: how a hint ends.\n"
        "Value subclass: ToolsOpsText\n"
        "  /// Ends with a quokka.\n"
        "  class rule =>\n"
        "    // First.\n"
        "    \"If your text ENDS  with '?', a quokka reads it\"\n",
        "  plain => \"[a-z]* costs 3 €, ends with one\"\n"/utf8,
        "  apart => \"ends\n"
        "with ?\""
    >>),
    Find = fun(Text) ->
        {value, #{<<"sites">> := Sites, <<"total">> := Total}} =
            request(<<"nav-query">>, #{<<"kind">> => <<"text">>, <<"text">> => Text}),
        ?assertEqual(Total, length(Sites)),
        [
            {Method, Side, Line, Comment, binary:part(Shown, From, To - From)}
         || #{
                <<"class">> := <<"ToolsOpsText">>,
                <<"method">> := Method,
                <<"class_side">> := Side,
                <<"line">> := Line,
                <<"comment">> := Comment,
                <<"text">> := Shown,
                <<"from">> := From,
                <<"to">> := To
            } <- Sites
        ]
    end,
    %% Signs and spaces may stand between the words, but no line may end there.
    ?assertEqual(
        [{<<"rule">>, true, 4, false, <<"ENDS  with '?">>}], Find(<<" ends with ? ">>)
    ),
    %% Each method once, with its first line, and the class for its own comment.
    ?assertEqual(
        [
            {null, false, null, true, <<"Quokka">>},
            {<<"rule">>, true, 1, true, <<"quokka">>}
        ],
        Find(<<"quokka">>)
    ),
    %% No character has a meaning of its own, and the place is in bytes.
    ?assertEqual([{<<"plain">>, false, 1, false, <<"[a-z]*">>}], Find(<<"[a-z]*">>)),
    ?assertEqual([{<<"plain">>, false, 1, false, <<"€, ends"/utf8>>}], Find(<<"€, ends"/utf8>>)),
    ?assertEqual([], Find(<<"no.such\\E(words">>)).

text_needs_a_word() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = argument_error}},
            request(<<"nav-query">>, Params#{<<"kind">> => <<"text">>})
        )
     || Params <- [#{}, #{<<"text">> => <<" \n">>}, #{<<"text">> => 3}]
    ].

help_answers_as_message() ->
    assert_same(<<"Beamtalk help: Integer">>, <<"help">>, #{<<"class">> => <<"Integer">>}),
    assert_same(<<"Beamtalk help: Integer selector: #+">>, <<"help">>, #{
        <<"class">> => <<"Integer">>, <<"selector">> => <<"+">>
    }),
    assert_same(<<"Beamtalk erlangHelp: \"lists\"">>, <<"help">>, #{<<"module">> => <<"lists">>}),
    assert_same(<<"Beamtalk erlangHelp: \"lists\" selector: #reverse">>, <<"help">>, #{
        <<"module">> => <<"lists">>, <<"selector">> => <<"reverse">>
    }).

help_for_unknown_names_is_the_messages_error() ->
    [
        begin
            {error, #beamtalk_error{kind = Kind, message = Message}} = request(<<"help">>, Params),
            {error, Reason, _, _, _} = beamtalk_repl_eval:do_eval(
                Code, beamtalk_repl_state:new()
            ),
            Raised = beamtalk_repl_errors:ensure_structured_error(Reason),
            ?assertEqual(
                {Raised#beamtalk_error.kind, Raised#beamtalk_error.message}, {Kind, Message}
            )
        end
     || {Params, Code} <- [
            {
                #{<<"class">> => <<"Integer">>, <<"selector">> => <<"toolsOpsNoSuchHelp">>},
                "Beamtalk help: Integer selector: #toolsOpsNoSuchHelp"
            },
            {
                #{<<"module">> => <<"tools_ops_no_such_module">>},
                "Beamtalk erlangHelp: \"tools_ops_no_such_module\""
            }
        ]
    ].

%% Once with a name that is an atom and once with one that is not.
help_for_an_unknown_class() ->
    IsAtom = atom_to_binary('ToolsOpsNoSuchClassAtom', utf8),
    [
        begin
            Expected = beamtalk_repl_errors:class_not_found(Class, repl),
            {error, Error} = request(<<"help">>, Params#{<<"class">> => Class}),
            ?assertEqual(
                Expected#beamtalk_error{details = #{}}, Error#beamtalk_error{details = #{}}
            )
        end
     || Class <- [IsAtom, <<"ToolsOpsNoSuchClassText">>],
        Params <- [#{}, #{<<"selector">> => <<"printString">>}]
    ].

ops_read_a_class_with_its_package() ->
    [
        ?assertEqual(
            request(Op, Params#{<<"class">> => <<"Integer">>}),
            request(Op, Params#{<<"class">> => <<"stdlib@Integer">>})
        )
     || {Op, Params} <- [
            {<<"help">>, #{}},
            {<<"help">>, #{<<"selector">> => <<"isEven">>}},
            {<<"methods">>, #{}},
            {<<"browse-protocols">>, #{<<"side">> => <<"instance">>}},
            {<<"nav-query">>, #{<<"kind">> => <<"references">>}}
        ]
    ],
    ListClasses = fun(Filter) -> request(<<"list-classes">>, #{<<"filter">> => Filter}) end,
    ?assertEqual(ListClasses(<<"Integer">>), ListClasses(<<"stdlib@Integer">>)).

ops_refuse_another_package() ->
    ?assertMatch(
        {error, #beamtalk_error{
            kind = argument_error,
            message = {beamtalk_string, <<"Unknown filter: 'json@Integer'", _/binary>>},
            hint = {beamtalk_string, <<"The loaded class Integer is not from package 'json'">>}
        }},
        request(<<"list-classes">>, #{<<"filter">> => <<"json@Integer">>})
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = argument_error, hint = undefined}},
        request(<<"list-classes">>, #{<<"filter">> => <<"json@ToolsOpsNoSuchClassText">>})
    ),
    Key = fun
        (<<"unload">>) -> <<"module">>;
        (_) -> <<"class">>
    end,
    [
        ?assertMatch(
            {Op,
                {error, #beamtalk_error{
                    kind = class_not_found,
                    message = {beamtalk_string, <<"No class is called `json@Integer`.">>},
                    hint =
                        {beamtalk_string, <<"The loaded class Integer is not from package 'json'">>}
                }}},
            {Op, request(Op, Params#{Key(Op) => <<"json@Integer">>})}
        )
     || {Op, Params} <- [
            {<<"help">>, #{}},
            {<<"methods">>, #{}},
            {<<"nav-query">>, #{<<"kind">> => <<"references">>}},
            {<<"remove-class">>, #{}},
            {<<"unload">>, #{}},
            {<<"flush">>, #{}},
            {<<"test">>, #{}},
            {<<"get-traces">>, #{}}
        ]
    ].

help_answers_for_session_alias() ->
    {ok, Session} = beamtalk_repl_shell:start_link(<<"tools-ops-alias">>, #{}),
    try
        {ok, Text, <<>>, []} = beamtalk_repl_ops:request(
            <<"help">>, #{<<"class">> => <<"SupervisionStrategy">>}, Session
        ),
        ?assertMatch(<<"type SupervisionStrategy = ", _/binary>>, Text)
    after
        beamtalk_test_proc:stop(Session)
    end.

help_takes_one_target() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}}, request(<<"help">>, Params)
        )
     || Params <- [#{}, #{<<"class">> => <<"Integer">>, <<"module">> => <<"lists">>}]
    ].

packages_answers_details() ->
    {value, #{<<"packages">> := Rows}} = request(<<"packages">>, #{}),
    ?assertEqual(length(eval(<<"Package all">>)), length(Rows)),
    [Stdlib] = [R || #{<<"name">> := <<"stdlib">>} = R <- Rows],
    ?assertMatch(#{<<"version">> := V, <<"dependencies">> := []} when is_binary(V), Stdlib),
    ?assertMatch(
        #{
            <<"description">> := <<_, _/binary>>,
            <<"licenses">> := [<<"Apache-2.0">>],
            <<"repository">> := <<"https://", _/binary>>,
            <<"documentation">> := <<"https://", _/binary>>,
            <<"fetched_from">> := null,
            <<"fetched_commit">> := null,
            <<"repository_directory">> := null
        },
        Stdlib
    ),
    ?assertEqual(
        eval(<<"(Package classes: \"stdlib\") size">>), maps:get(<<"class_count">>, Stdlib)
    ).

package_classes_answers_as_message() ->
    assert_same(<<"Package classes: \"stdlib\"">>, <<"package-classes">>, #{
        <<"package">> => <<"stdlib">>
    }),
    %% As the message, for a package that is not loaded too.
    ?assertMatch(
        {error, #beamtalk_error{kind = package_not_found, selector = 'classes:'}},
        request(<<"package-classes">>, #{<<"package">> => <<"noSuchPackage">>})
    ).

package_readme_answers_the_text() ->
    Read = fun(Name) -> request(<<"package-readme">>, #{<<"package">> => Name}) end,
    ?assertEqual(
        {value, #{
            <<"package">> => <<"stdlib">>, <<"text">> => null, <<"truncated">> => false
        }},
        Read(<<"stdlib">>)
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = package_not_found}}, Read(<<"noSuchPackage">>)
    ),
    Dir = beamtalk_test_fs:tmp_dir("package_readme"),
    App = bt_fake_ops_readme_pkg,
    Name = atom_to_binary(App),
    Env = [{type_aliases, [#{name => 'J', internal => false}]}],
    Spec = {application, App, [{vsn, "1.0.0"}, {modules, []}, {env, Env}]},
    ok = file:write_file(
        filename:join(Dir, "bt_fake_ops_readme_pkg.app"), io_lib:format("~tp.~n", [Spec])
    ),
    true = code:add_patha(Dir),
    try
        ok = application:load(App),
        ok = file:write_file(filename:join(Dir, "README.md"), <<"# Ok ", 255, "\n">>),
        ?assertEqual(
            {value, #{
                <<"package">> => Name,
                <<"text">> => <<"# Ok \x{FFFD}\n"/utf8>>,
                <<"truncated">> => false
            }},
            Read(Name)
        ),
        ok = file:write_file(filename:join(Dir, "README.md"), binary:copy(<<"a">>, 300_000)),
        {value, #{<<"text">> := Start, <<"truncated">> := true}} = Read(Name),
        ?assertEqual(262_144, byte_size(Start))
    after
        _ = application:unload(App),
        _ = code:del_path(Dir),
        beamtalk_test_fs:rm_rf(Dir)
    end.

precheck_installs_nothing() ->
    define_class(<<"ToolsOpsPrecheck">>),
    assert_same(
        <<"ToolsOpsPrecheck precheckCompile: #v source: \"v -> String => \"\"x\"\"\"">>,
        <<"precheck-method">>,
        #{
            <<"class">> => <<"ToolsOpsPrecheck">>,
            <<"selector">> => <<"v">>,
            <<"source">> => <<"v -> String => \"x\"">>
        }
    ),
    ?assertEqual(1, eval(<<"ToolsOpsPrecheck new v">>)),
    ?assertMatch(
        {error, #beamtalk_error{}},
        request(<<"precheck-method">>, #{
            <<"class">> => <<"ToolsOpsPrecheck">>,
            <<"selector">> => <<"v">>,
            <<"source">> => <<"v => (">>
        })
    ).

recheck_image_answers_as_message() ->
    assert_same(<<"Workspace recheckImage">>, <<"recheck-image">>, #{}).

try_method_installs() ->
    define_class(<<"ToolsOpsTry">>),
    Try = #{<<"class">> => <<"ToolsOpsTry">>},
    ?assertMatch(
        {ok, _, <<>>, _},
        request(<<"try-method">>, Try#{<<"selector">> => <<"v">>, <<"source">> => <<"2">>})
    ),
    ?assertMatch(
        {ok, _, <<>>, _},
        request(<<"try-method">>, Try#{
            <<"selector">> => <<"motto">>,
            <<"source">> => <<"class motto => 3">>,
            <<"side">> => <<"class">>
        })
    ),
    ?assertEqual(2, eval(<<"ToolsOpsTry new v">>)),
    ?assertEqual(3, eval(<<"ToolsOpsTry motto">>)),
    ?assertMatch(
        {error, #beamtalk_error{}},
        request(<<"try-method">>, Try#{
            <<"selector">> => <<"v">>, <<"source">> => <<"4">>, <<"side">> => <<"both">>
        })
    ).

try_method_records_author() ->
    define_class(<<"ToolsOpsAuthor">>),
    {ok, _, _, _} = request(<<"try-method">>, #{
        <<"class">> => <<"ToolsOpsAuthor">>,
        <<"selector">> => <<"v">>,
        <<"source">> => <<"2">>,
        <<"author">> => <<"mcp:try_method">>,
        <<"author_kind">> => <<"agent">>
    }),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"ToolsOpsAuthor">>
    ],
    ?assertEqual(agent, beamtalk_workspace_changelog:entry_author_kind(Entry)),
    ?assertNot(beamtalk_workspace_changelog:entry_flushable(Entry)).

reload_class_reloads() ->
    Path = write_class("tools_ops_reload.bt", "ToolsOpsReload", "1"),
    {ok, _, _, _} = request(<<"load-path">>, #{<<"path">> => Path}),
    _ = write_class("tools_ops_reload.bt", "ToolsOpsReload", "2"),
    {ok, _, <<>>, _} = request(<<"reload-class">>, #{<<"class">> => <<"ToolsOpsReload">>}),
    ?assertEqual(2, eval(<<"ToolsOpsReload new v">>)),
    ?assertMatch(
        {error, #beamtalk_error{}}, request(<<"reload-class">>, #{<<"class">> => <<"Integer">>})
    ).

load_path_loads() ->
    Path = write_class("tools_ops_load.bt", "ToolsOpsLoad", "7"),
    ?assertMatch({ok, _, <<>>, _}, request(<<"load-path">>, #{<<"path">> => Path})),
    ?assertEqual(7, eval(<<"ToolsOpsLoad new v">>)),
    ?assertMatch(
        {error, #beamtalk_error{}},
        request(<<"load-path">>, #{<<"path">> => <<"src/tools_ops_no_such.bt">>})
    ).

missing_params() ->
    [
        begin
            {error, #beamtalk_error{message = {beamtalk_string, Message}}} = request(Op, #{}),
            ?assertNotEqual(nomatch, binary:match(Message, Param), {Op, Message})
        end
     || {Op, Param} <- [
            {<<"package-classes">>, <<"package">>},
            {<<"package-readme">>, <<"package">>},
            {<<"precheck-method">>, <<"class">>},
            {<<"try-method">>, <<"class">>},
            {<<"reload-class">>, <<"class">>},
            {<<"load-path">>, <<"path">>}
        ]
    ].

unknown_class() ->
    Method = #{<<"selector">> => <<"v">>, <<"source">> => <<"1">>},
    [
        ?assertMatch(
            {error, #beamtalk_error{}}, request(Op, Params#{<<"class">> => <<"ToolsOpsNoSuch">>})
        )
     || {Op, Params} <- [
            {<<"help">>, #{}},
            {<<"precheck-method">>, Method},
            {<<"try-method">>, Method},
            {<<"reload-class">>, #{}}
        ]
    ].

lookups_make_no_atoms() ->
    [
        begin
            Unknown = <<"toolsOpsNoSuch", (integer_to_binary(I))/binary, "Name">>,
            _ = request(Op, Params(Unknown)),
            ?assertEqual({Op, error}, {Op, beamtalk_text:to_existing_atom(Unknown)})
        end
     || {I, {Op, Params}} <- lists:enumerate([
            {<<"help">>, fun(N) -> #{<<"class">> => N} end},
            {<<"help">>, fun(N) -> #{<<"class">> => <<"Integer">>, <<"selector">> => N} end},
            {<<"help">>, fun(N) -> #{<<"module">> => N} end},
            {<<"help">>, fun(N) -> #{<<"module">> => <<"lists">>, <<"selector">> => N} end},
            {<<"package-classes">>, fun(N) -> #{<<"package">> => N} end},
            {<<"package-readme">>, fun(N) -> #{<<"package">> => N} end},
            {<<"precheck-method">>, fun(N) ->
                #{<<"class">> => N, <<"selector">> => <<"v">>, <<"source">> => <<"1">>}
            end}
        ])
    ].
