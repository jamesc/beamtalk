%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_build_parity_tests).

-moduledoc """
`beamtalk build` and the sync of a workspace compile a class to the same code (BT-7296).

The build reads a small project from its files, the sync has the loaded classes as well, and what
one of them knows and the other doesn't has shown up in the code: types that were not inferred,
FFI calls through the proxy, a class that seemed not to be the one that is loaded. A case that
differs names the class and the first line that does. The project has one of each kind that differed;
add a class to it for a new one.

What is compared is a sync of classes that are loaded. The first load of a project differs, and must:
until a class is loaded, the code for its callers doesn't rely on it
(`beamtalk_workspace_sync_interfaces_tests:nothing_is_relied_on_too_early/1`). A constructor of a
class of a dependency differs too, and is not in the project: the metadata of a loaded class does not
say that its generated constructor may be called directly, so a sync sends the message.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(NATIVE, bt7296_native).
-define(BUILT_CLASS, 'Bt7296FromABuilder').
-define(PROMPT_PROTOCOL, 'Bt7296AtThePrompt').

parity_test_() ->
    {setup, fun setup/0, fun teardown/1, fun({Ctx, Built, Synced}) ->
        [
            {"every class is compared", fun() ->
                ?assertEqual(lists:sort(maps:keys(files())), lists:sort(maps:keys(Built))),
                ?assertEqual(maps:keys(Built), maps:keys(Synced))
            end},
            {"every class has the same code", fun() -> same_code(Built, Synced) end},
            {"the code has what the cases are about", fun() -> interesting(Built) end},
            {"the path of a protocol of a dependency leads to its file", fun() ->
                a_path_out_of_the_package(Ctx)
            end},
            {"the prompt knows a constructor longer than an atom", fun() ->
                a_long_constructor_at_the_prompt()
            end},
            {"a native function that answers something else after a sync", fun() ->
                a_native_function_changes(Ctx)
            end}
        ]
    end}.

%%% The project

files() ->
    #{
        "Shape" => [
            "Protocol define: Shape\n  sides -> Integer\n\n  corners -> Integer => self sides\n"
        ],
        "Square" => [
            "typed Value subclass: Square\n  uses: Shape\n  field: side :: Integer = 1\n\n",
            "  sides -> Integer => 4\n"
        ],
        "Rank" => [
            "typed Value subclass: Rank\n  uses: Comparable\n  field: level :: Integer = 0\n\n",
            "  < other :: Rank -> Boolean => self.level < other level\n"
        ],
        "Horn" => [
            "typed Value subclass: Horn\n  uses: Loud\n\n  sound -> String => \"toot\"\n"
        ],
        "Mode" => [
            "type SwitchMode = #on | #off\n\n",
            "typed Value subclass: Mode\n  field: mode :: SwitchMode = #off\n"
        ],
        "Wide" => [
            "typed Value subclass: Wide\n",
            [["  field: ", Field, " :: Integer = 0\n"] || Field <- wide_fields()]
        ],
        "Lamp" => [
            "typed Actor subclass: Lamp\n  state: mode :: SwitchMode = #off\n\n",
            "  mode -> SwitchMode => self.mode\n",
            "  turn: mode :: SwitchMode -> SwitchMode => self.mode := mode\n"
        ],
        "User" => [
            "typed Object subclass: User\n",
            "  class corners: shape :: Shape -> Integer => shape corners\n",
            "  class describe: shape :: Shape -> String => \"has {shape corners} corners\"\n",
            "  class isOn: mode :: Mode -> Boolean => mode mode =:= #on\n",
            "  class label: found :: Integer | Nil -> String =>\n",
            "    found isNil ifTrue: [^\"none\"]\n    found asString\n",
            "  class hash: n :: Integer -> Integer => Erlang erlang phash2: n\n",
            "  class twice: n :: Integer -> Object => Erlang bt7296_native twice: n\n",
            "  class next: n :: Integer -> Object => (Erlang bt7296_native twice: n) + 1\n",
            "  class first: wide :: Wide -> Integer => wide ",
            hd(wide_fields()),
            "\n  class wide -> Wide => Wide ",
            wide_arguments("1"),
            "\n"
        ]
    }.

%% Together longer than the 255 characters of an atom, as the selector of the constructor.
wide_fields() ->
    [lists:concat(["aFieldWithAVeryLongNameIndeed", N]) || N <- lists:seq(10, 19)].

wide_arguments(Last) ->
    [
        [[Field, ": 1 "] || Field <- lists:droplast(wide_fields())],
        lists:last(wide_fields()),
        ": ",
        Last
    ].

native(Answer) ->
    [
        "-module(bt7296_native).\n-export([twice/1]).\n",
        "-spec twice(integer()) -> ",
        case Answer of
            plain -> "integer().\ntwice(N) -> 2 * N.\n";
            tagged -> "{ok, integer()}.\ntwice(N) -> {ok, 2 * N}.\n"
        end
    ].

%%% The compiles

setup() ->
    %% The build's: read before `HOME` is another one, so the OTP modules' types are read once.
    Cache = os:getenv("BEAMTALK_CACHE_DIR", filename:basedir(user_cache, "")),
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Actor'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    %% As the command that starts a workspace does: the package is in the names of the modules.
    ok = application:set_env(beamtalk_runtime, root_package, <<"bt7296">>),
    #{project := Project} =
        Ctx0 = beamtalk_test_fs:start_project_workspace("sync_parity", "bt7296"),
    Dependency = beamtalk_test_fs:tmp_dir("sync_parity_dep"),
    Ctx = Ctx0#{dependency => Dependency},
    ok = file:write_file(
        filename:join(Project, "beamtalk.toml"),
        [
            "[package]\nname = \"bt7296\"\nversion = \"0.1.0\"\n\n",
            ["[dependencies]\nbt7296_dep = { path = \"../", filename:basename(Dependency), "\" }\n"]
        ]
    ),
    ok = write_dependency(Dependency),
    ok = filelib:ensure_path(filename:join(Project, "native")),
    ok = write_native(Project, plain),
    write(Project, ""),
    Built = build(Project, Cache),
    %% No file has it, so no compile of the sync is given its text.
    {ok, _, _, _, _} = do_eval([
        "Protocol define: ", atom_to_list(?PROMPT_PROTOCOL), "\n  ping -> Integer"
    ]),
    ?assert(
        is_map_key(
            atom_to_binary(?PROMPT_PROTOCOL), beamtalk_repl_compiler:build_class_superclass_index()
        )
    ),
    %% The compiler knows its superclass, and has no metadata of it (BT-7300).
    _ = eval(["Object classBuilder name: #", atom_to_list(?BUILT_CLASS), "; register"]),
    ?assertNot(is_map_key(?BUILT_CLASS, beamtalk_compiler_server:get_classes())),
    ?assert(
        is_map_key(
            atom_to_binary(?BUILT_CLASS), beamtalk_repl_compiler:build_class_superclass_index()
        )
    ),
    write(Project, "\n"),
    ?assertEqual(maps:keys(Built), maps:keys(sync(Project))),
    write(Project, ""),
    {Ctx, Built, sync(Project)}.

teardown({#{dependency := Dependency} = Ctx, _Built, _Synced}) ->
    ok = beamtalk_test_class:stop(?BUILT_CLASS),
    ok = file:del_dir_r(Dependency),
    #{module := AtThePrompt} = beamtalk_protocol_registry:protocol_info(?PROMPT_PROTOCOL),
    ok = beamtalk_protocol_registry:unregister_protocol(?PROMPT_PROTOCOL, AtThePrompt),
    ok = beamtalk_test_class:stop(?PROMPT_PROTOCOL),
    ok = beamtalk_test_fs:stop_project_workspace(Ctx),
    ok = application:unset_env(beamtalk_runtime, root_package),
    beamtalk_test_module:unload(?NATIVE),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

%% `End` changes the files, and nothing in their code.
write(Project, End) ->
    maps:foreach(
        fun(Name, Text) ->
            ok = file:write_file(filename:join([Project, "src", Name ++ ".bt"]), [Text, End])
        end,
        files()
    ).

%% A package with a protocol, whose methods `Horn` has.
write_dependency(Dir) ->
    ok = filelib:ensure_path(filename:join(Dir, "src")),
    ok = file:write_file(
        filename:join(Dir, "beamtalk.toml"),
        "[package]\nname = \"bt7296_dep\"\nversion = \"0.1.0\"\n"
    ),
    file:write_file(
        filename:join([Dir, "src", "Loud.bt"]),
        "Protocol define: Loud\n  sound -> String\n\n  louder -> String => self sound ++ \"!\"\n"
    ).

write_native(Project, Answer) ->
    file:write_file(filename:join([Project, "native", "bt7296_native.erl"]), native(Answer)).

%% The Core Erlang that `beamtalk build` leaves beside each module.
build(Project, Cache) ->
    {ok, Cli} = beamtalk_compiler_port:cli_binary(),
    Options = #{
        dir => unicode:characters_to_binary(Project),
        env => #{<<"NO_COLOR">> => <<"1">>, <<"BEAMTALK_CACHE_DIR">> => list_to_binary(Cache)}
    },
    {ok, Status, _, Said} =
        beamtalk_exec_port:run(unicode:characters_to_binary(Cli), [<<"build">>], Options),
    Status =:= 0 orelse error({build_failed, unicode:characters_to_list(Said)}),
    maps:from_list([
        {class_of(File), element(2, {ok, _} = file:read_file(File))}
     || File <- filelib:wildcard(filename:join([Project, "_build", "dev", "ebin", "bt@*.core"]))
    ]).

%% The Core Erlang that the compiler answers while the project is synced.
sync(Project) ->
    ok = meck:new(beamtalk_compiler, [passthrough]),
    try
        {ok, Result} = beamtalk_workspace_project_sync:sync_project(Project, #{}),
        ?assertMatch(#{errors := [], warnings := []}, Result),
        maps:from_list([
            {class_of(binary_to_list(Module)), Code}
         || {_Pid, {_, compile, [_, _]}, Answer} <- meck:history(beamtalk_compiler),
            #{core_erlang := Code, module_name := Module} <- [element(tuple_size(Answer), Answer)]
        ])
    after
        meck:unload(beamtalk_compiler)
    end.

%% The file of a module, which has the name of the class in it.
class_of(File) ->
    Module = lists:last(string:split(filename:basename(File, ".core"), "@", all)),
    [Class] = [Name || Name <- maps:keys(files()), string:lowercase(Name) =:= Module],
    Class.

%%% The comparison

same_code(Built, Synced) ->
    Differences = [
        {Class, Difference}
     || {Class, Code} <- lists:sort(maps:to_list(Built)),
        Difference <- first_difference(lines(Code), lines(maps:get(Class, Synced)), 1)
    ],
    ?assertEqual([], Differences).

first_difference([Line | Build], [Line | Sync], N) ->
    first_difference(Build, Sync, N + 1);
first_difference([], [], _N) ->
    [];
first_difference(Build, Sync, N) ->
    First = fun(Lines) -> hd(Lines ++ [<<"(no more lines)">>]) end,
    {InBuild, InSync} = {First(Build), First(Sync)},
    %% The lines are long, and a report cuts them: start shortly before the difference.
    Start = max(0, binary:longest_common_prefix([InBuild, InSync]) - 60),
    From = fun(Line) -> binary:part(Line, Start, min(400, byte_size(Line) - Start)) end,
    [#{line => N, column => Start, build => From(InBuild), sync => From(InSync)}].

%% Without the toolchain that built the module, which only the build notes.
lines(Code) ->
    [
        Line
     || Line <- binary:split(Code, <<"\n">>, [global]),
        re:run(Line, "^ *'(beamtalk_version|otp_release)' => ") =:= nomatch
    ].

%% Without these the comparison would find two equal files that say nothing.
interesting(Built) ->
    lists:foreach(
        fun({Class, Part}) ->
            ?assertMatch(
                {Class, Part, {_, _}}, {Class, Part, binary:match(maps:get(Class, Built), Part)}
            )
        end,
        [
            {"User", <<"= call 'erlang':'phash2'(">>},
            {"User", <<"= call 'bt7296_native':'twice'(">>},
            {"User", <<"'bt_class_guard@Wide':'changed'()">>},
            {"Wide", <<"'long_selectors' => ">>},
            {"Square", <<"{'file', \"src/Shape.bt\"}">>},
            {"Horn", <<"{'file', \"../bt_sync_parity_dep">>},
            {"Rank", <<"{'file', \"stdlib/src/comparable.bt\"}">>},
            {"Shape", <<"'beamtalk_source'">>}
        ]
    ).

%%% Behaviour

%% What a stack trace reads the lines of `Horn louder` from (BT-7302).
a_path_out_of_the_package(#{dependency := Dependency}) ->
    Noted = filename:join(["..", filename:basename(Dependency), "src", "Loud.bt"]),
    {ok, File} = beamtalk_source_path:resolve_strict('bt@bt7296@horn', Noted),
    ?assertEqual(
        file:read_file(filename:join([Dependency, "src", "Loud.bt"])), file:read_file(File)
    ),
    ?assertMatch({ok, _}, file:read_file(File)).

%% The metadata of the loaded `Wide` names it by a hash.
a_long_constructor_at_the_prompt() ->
    Wide = fun(Last) ->
        {ok, _Value, _Output, Warnings, _State} = do_eval(["Wide ", wide_arguments(Last)]),
        Warnings
    end,
    ?assertEqual([], Wide("1")),
    ?assertMatch([_], Wide("\"one\"")).

%% `User` calls the function itself, and is not compiled again.
a_native_function_changes(#{project := Project}) ->
    ?assertEqual({4, 5}, {eval("User twice: 2"), eval("User next: 2")}),
    ok = write_native(Project, tagged),
    ?assertEqual(#{}, sync(Project)),
    ?assertMatch(#{'$beamtalk_class' := 'Result', okValue := 4}, eval("User twice: 2")),
    ?assertMatch(
        {error, {eval_error, error, #{error := #beamtalk_error{kind = does_not_understand}}}, _, _,
            _},
        do_eval("User next: 2")
    ).

eval(Code) ->
    {ok, Value, _Output, _Warnings, _State} = do_eval(Code),
    Value.

do_eval(Code) ->
    beamtalk_repl_eval:do_eval(lists:flatten(Code), beamtalk_repl_state:new()).
