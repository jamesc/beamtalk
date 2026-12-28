%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_interfaces_tests).

-moduledoc """
A sync compiles each file against the new version of the other files, also of those that it loads
later, and code that it does not compile again follows a class that became another kind (BT-7240).

Every case runs without a session and in one: the two load the files in their own ways.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

interfaces_test_() ->
    Cases = [
        fun a_circle_has_no_false_warnings/1,
        fun nothing_is_relied_on_too_early/1,
        fun a_real_mistake_still_warns/1,
        fun a_class_of_another_kind/1,
        fun callers_that_did_not_change/1,
        fun a_block_of_the_class_itself/1,
        fun a_file_with_an_error/1,
        fun a_subclass_fits_the_superclass_that_is_loaded/1,
        fun a_file_that_does_not_parse/1,
        fun a_method_from_a_protocol/1,
        fun an_unsaved_edit/1,
        fun a_new_class_in_a_folder/1,
        fun a_new_class_with_the_old_name_of_another/1,
        fun a_running_actor_finds_a_new_class/1,
        fun new_and_changed_need_each_other/1,
        fun a_new_subclass_of_a_changed_class/1,
        fun new_subclasses_of_changed_classes/1,
        fun a_new_class_with_an_error/1,
        fun a_new_protocol_with_an_error/1,
        fun a_new_subclass_with_an_error/1,
        fun the_answer_keeps_its_order/1
    ],
    {setup, fun suite_setup/0, fun suite_teardown/1, [
        {foreach, fun case_setup/0, fun case_teardown/1, [
            in_mode(Mode, Case)
         || Case <- Cases
        ]}
     || Mode <- [stateless, session]
    ]}.

in_mode(Mode, Case) ->
    {name, Name} = erlang:fun_info(Case, name),
    fun(Ctx) ->
        {lists:concat([Name, " (", Mode, ")"]), fun() ->
            case Mode of
                stateless ->
                    Case(Ctx#{options => #{}});
                session ->
                    {ok, Session} = beamtalk_repl_shell:start_link(<<"sync-interfaces">>),
                    try
                        Case(Ctx#{options => #{session_pid => Session}})
                    after
                        beamtalk_repl_shell:stop(Session)
                    end
            end
        end}
    end.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

case_setup() ->
    Workspace = beamtalk_test_fs:start_project_workspace("sync_interfaces", "bt7240"),
    Workspace#{id => beamtalk_test_unique:id()}.

%% Also when a case fails: its actors would be in the actor lists of every later module (BT-7331).
%% No other test has classes with these names.
case_teardown(Workspace) ->
    Classes = [list_to_atom(named(Workspace, Name)) || Name <- ["Aaa", "Thing"]],
    [
        ok = beamtalk_test_proc:stop(Pid)
     || Instances <- maps:values(beamtalk_actor_scan:scan_marked_classes(Classes)),
        {Pid, _StartedAt} <- Instances
    ],
    beamtalk_test_fs:stop_project_workspace(Workspace).

%% The reproduction of the issue: whichever file is first, the other one is loaded later.
a_circle_has_no_false_warnings(Ctx) ->
    write(Ctx, "Walk", "typed Object subclass: Walk\n  class go -> Integer => 1\n"),
    write(Ctx, "Outcome", "typed Object subclass: Outcome\n  class make -> Integer => 1\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    write(Ctx, "Walk", [
        "typed Object subclass: Walk\n",
        "  class go -> String => (Outcome from: 1) label\n",
        "  class name: n :: Integer -> String => \"r{n}\"\n"
    ]),
    write(Ctx, "Outcome", [
        "typed Value subclass: Outcome\n",
        "  field: n :: Integer = 0\n",
        "  class from: n :: Integer -> Outcome => self n: n\n",
        "  label -> String => Walk name: self.n\n"
    ]),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual(<<"r1">>, eval(Ctx, "Walk go")).

%% `Aaa` is compiled for a field that the `Zed` which is loaded does not have yet. Code that relied
%% on it would have made every later caller of `Zed` look things up for good (BT-7120).
nothing_is_relied_on_too_early(Ctx) ->
    Zed = fun(Field) ->
        write(Ctx, "Zed", ["typed Value subclass: Zed\n  field: ", Field, " :: Integer = 3\n"])
    end,
    Aaa = fun(Body) ->
        write(Ctx, "Aaa", [
            "typed Object subclass: Aaa\n  class of: z :: Zed -> Integer => ", Body, "\n"
        ])
    end,
    Zed("m"),
    write(Ctx, "Aaa", "typed Object subclass: Aaa\n  class one -> Integer => 1\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    Zed("n"),
    Aaa("z n"),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual(3, eval(Ctx, "Aaa of: Zed new")),
    %% Now `Zed` is loaded, and the code relies on it.
    Aaa("z n + 1"),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual(4, eval(Ctx, "Aaa of: Zed new")),
    ?assertEqual(false, (list_to_existing_atom("bt_class_guard@" ++ named(Ctx, "Zed"))):changed()).

a_real_mistake_still_warns(Ctx) ->
    write(Ctx, "Walk", "typed Object subclass: Walk\n  class go -> Integer => Outcome make\n"),
    write(Ctx, "Outcome", "typed Object subclass: Outcome\n  class make -> Integer => 1\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    %% The old `Outcome`, still loaded when `Walk` is compiled, has `make`.
    write(Ctx, "Walk", "typed Object subclass: Walk\n  class go -> Integer => 1 + Outcome make\n"),
    write(Ctx, "Outcome", "typed Object subclass: Outcome\n  class build -> Integer => 1\n"),
    {[], Warnings} = sync(Ctx),
    ?assertMatch([_ | _], [W || W <- Warnings, contains(W, "does not understand 'make'")]).

%% `new:` of a class that is an `Object` until its own file is loaded was an error.
a_class_of_another_kind(Ctx) ->
    Caller = fun(Body) ->
        write(Ctx, "Asker", ["Object subclass: Asker\n  class ask => ", Body, "\n"])
    end,
    Caller("1"),
    write(Ctx, "Thing", kind(object)),
    ?assertEqual({[], []}, sync(Ctx)),
    lists:foreach(
        fun({Kind, Body, Answer}) ->
            Caller(Body),
            write(Ctx, "Thing", kind(Kind)),
            ?assertEqual({Kind, {[], []}}, {Kind, sync(Ctx)}),
            ?assertEqual({Kind, Answer}, {Kind, eval(Ctx, "Asker ask")})
        end,
        [
            {value, "(Thing new: #{#n => 4}) n", 4},
            {actor, "[:t | r := t n. t stop. r] value: Thing spawn", 0},
            {object, "Thing answer", 7},
            {value, "Thing new n", 0}
        ]
    ).

%% The code of `Asker` is the one that was compiled for the first kind.
callers_that_did_not_change(Ctx) ->
    write(Ctx, "Asker", [
        "Object subclass: Asker\n",
        "  class is: x => x match: [_ :: Thing -> 1; _ -> 0]\n",
        "  class start => Thing spawn\n"
    ]),
    write(Ctx, "Thing", kind(actor)),
    ?assertMatch({[], _}, sync(Ctx)),
    Started = "[:t | r := Asker is: t. t stop. r] value: Asker start",
    ?assertEqual(1, eval(Ctx, Started)),
    write(Ctx, "Thing", kind(value)),
    ?assertMatch({[], _}, sync(Ctx)),
    ?assertEqual(1, eval(Ctx, "Asker is: Thing new")),
    ?assertEqual(0, eval(Ctx, "Asker is: 3")),
    ?assertEqual(does_not_understand, failure(Ctx, "Asker start")),
    write(Ctx, "Thing", kind(actor)),
    ?assertMatch({[], _}, sync(Ctx)),
    ?assertEqual(1, eval(Ctx, Started)).

%% The block has the code of the actor that `Thing` was.
a_block_of_the_class_itself(Ctx) ->
    write(Ctx, "Thing", [kind(actor), "  class maker => [Thing spawn]\n"]),
    ?assertEqual({[], []}, sync(Ctx)),
    Maker = eval(Ctx, "Thing maker"),
    #beamtalk_object{pid = Pid} = Maker(),
    ok = beamtalk_test_proc:stop(Pid),
    write(Ctx, "Thing", kind(value)),
    ?assertMatch({[], _}, sync(Ctx)),
    ?assertBtError(does_not_understand, Maker()).

%% The other files are checked against the version with the error, as `beamtalk build` checks
%% them, and the error says that the old one stays. `Alone`'s file has the class `Renamed` now, of
%% which no version is loaded.
a_file_with_an_error(Ctx) ->
    write(Ctx, "Walk", "Object subclass: Walk\n  class go => 1\n"),
    write(Ctx, "Outcome", "Object subclass: Outcome\n  class make => 1\n"),
    write(Ctx, "Alone", "Object subclass: Alone\n  class make => 1\n"),
    write(Ctx, "Caller", "Object subclass: Caller\n  class go => 1\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    Outcome = fun(Body) ->
        write(Ctx, "Outcome", ["Object subclass: Outcome\n  class build => ", Body, "\n"])
    end,
    write(Ctx, "Walk", [
        "Object subclass: Walk\n  class go => Outcome build\n  class other => Renamed make\n"
    ]),
    write(Ctx, "Caller", "Object subclass: Caller\n  class go => Outcome build\n"),
    Outcome("^missing"),
    write(Ctx, "Alone", "Object subclass: Renamed\n  class make => missing\n"),
    {Errors, []} = sync(Ctx),
    Old = ["The old version of ", named(Ctx, "Outcome"), " stays loaded"],
    ?assertEqual(
        [{"Alone", false}, {"Outcome", true}],
        lists:sort([
            {Class, contains(Message, Old)}
         || Class <- ["Alone", "Outcome"],
            #{<<"path">> := Path, <<"message">> := Message} <- Errors,
            contains(Path, named(Ctx, Class))
        ])
    ),
    ?assertEqual(1, eval(Ctx, "Outcome make")),
    ?assertEqual(does_not_understand, failure(Ctx, "Caller go")),
    %% It needs `Renamed`, which is new and has an error (BT-7303).
    ?assertEqual(1, eval(Ctx, "Walk go")),
    Outcome("2"),
    write(Ctx, "Alone", "Object subclass: Renamed\n  class make => 3\n"),
    %% It warns that the file of `Alone` has no such class now.
    ?assertMatch({[], [_]}, sync(Ctx)),
    ?assertEqual([2, 3], eval(Ctx, "#(Walk go, Walk other)")).

%% `Child` has the fields of the `Base` that is loaded, whose methods read them.
a_subclass_fits_the_superclass_that_is_loaded(Ctx) ->
    Base = fun(Field, Body) ->
        write(Ctx, "Base", [
            "Value subclass: Base\n  field: ", Field, " = 5\n  read => ", Body, "\n"
        ])
    end,
    Child = fun(N) ->
        write(Ctx, "Child", ["Base subclass: Child\n  own => ", N, "\n"])
    end,
    Base("a", "self.a"),
    Child("1"),
    ?assertEqual({[], []}, sync(Ctx)),
    Base("b", "self.b + missing"),
    Child("2"),
    ?assertMatch({[_], _}, sync(Ctx)),
    ?assertEqual([2, 5], eval(Ctx, "#(Child new own, Child new read)")),
    Base("b", "self.b + 1"),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual([2, 6], eval(Ctx, "#(Child new own, Child new read)")).

%% The parser can lose methods of such a file, so nothing is said about sends to its class.
a_file_that_does_not_parse(Ctx) ->
    write(Ctx, "Walk", "typed Object subclass: Walk\n  class go -> Integer => 1\n"),
    write(Ctx, "Outcome", "typed Object subclass: Outcome\n  class make -> Integer => 1\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    write(Ctx, "Walk", "typed Object subclass: Walk\n  class go -> Integer => Outcome build\n"),
    write(Ctx, "Outcome", "typed Object subclass: Outcome\n  class build -> Integer => (1 +\n"),
    {[_ | _], Warnings} = sync(Ctx),
    ?assertEqual([], [W || W <- Warnings, contains(W, "does not understand")]).

%% `Aaa` calls what `Zzz` gets from a protocol whose method is new.
a_method_from_a_protocol(Ctx) ->
    Protocol = fun(Methods) ->
        write(Ctx, "Proto", ["Protocol define: Proto\n  one -> Integer\n\n", Methods])
    end,
    Protocol("  odd -> Integer => 3\n"),
    write(Ctx, "Zzz", "typed Value subclass: Zzz\n  uses: Proto\n\n  one -> Integer => 1\n"),
    write(Ctx, "Aaa", "typed Object subclass: Aaa\n  class go -> Integer => Zzz new odd\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    Protocol("  even -> Integer => 4\n"),
    write(Ctx, "Aaa", "typed Object subclass: Aaa\n  class go -> Integer => Zzz new even\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual(4, eval(Ctx, "Aaa go")).

%% `Live` is compiled again for its protocol, from what the workspace has and not from its file.
an_unsaved_edit(Ctx) ->
    Protocol = fun(N) ->
        write(Ctx, "Proto", [
            "Protocol define: Proto\n  one -> Integer\n\n  odd -> Integer => ", N, "\n"
        ])
    end,
    Protocol("3"),
    write(Ctx, "Live", "typed Value subclass: Live\n  uses: Proto\n\n  one -> Integer => 1\n"),
    write(Ctx, "Caller", "typed Object subclass: Caller\n  class go -> Integer => 1\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    _ = eval(Ctx, "Live >> extra -> Integer => 8"),
    Protocol("5"),
    write(
        Ctx, "Caller", "typed Object subclass: Caller\n  class go -> Integer => Live new extra\n"
    ),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual([8, 5], eval(Ctx, "#(Caller go, Live new odd)")).

%% Nothing of `Zed` is loaded when `Aaa` is compiled, and its module has another name than the
%% one its class alone would give.
a_new_class_in_a_folder(Ctx) ->
    write(Ctx, "Aaa", [
        "typed Object subclass: Aaa\n",
        "  class go -> Integer => (Zed new: #{#n => 6}) n\n",
        "  class made -> Integer => Zed made n\n"
    ]),
    write(Ctx, "deep/Zed", [
        "typed Value subclass: Zed\n  field: n :: Integer = 0\n",
        "  class made -> Zed => self new: #{#n => 7}\n"
    ]),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual([6, 7], eval(Ctx, "#(Aaa go, Aaa made)")).

%% `Renamed` is in the module that a class `Zed` normally gets.
a_new_class_with_the_old_name_of_another(Ctx) ->
    write(Ctx, "Zed", "Value subclass: Zed\n  field: n = 1\n  class who => \"old\"\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    _ = eval(Ctx, "Zed renameTo: #Renamed"),
    write(Ctx, "Aaa", [
        "typed Object subclass: Aaa\n",
        "  class go -> Integer => (Zed new: #{#n => 6}) n\n",
        "  class who -> String => Zed who\n"
    ]),
    write(Ctx, "Zed", [
        "typed Value subclass: Zed\n  field: n :: Integer = 0\n  class who -> String => \"new\"\n",
        "  n -> Integer => self.n + 100\n"
    ]),
    {[], _} = sync(Ctx),
    ?assertEqual(106, eval(Ctx, "Aaa go")),
    ?assertEqual(<<"new">>, eval(Ctx, "Aaa who")).

%%% Helpers

%% BT-7303: the class that the new code of a running actor needs is there before that code, also when
%% the order of the files is another one.
a_running_actor_finds_a_new_class(Ctx) ->
    Actor = start_ticking(Ctx),
    write(Ctx, "Aaa", ticking("Zed new size")),
    write(Ctx, "Zed", "typed Value subclass: Zed\n  field: size :: Integer = 1000\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    ok = until_ticked(Actor, 1000).

new_and_changed_need_each_other(Ctx) ->
    Actor = start_ticking(Ctx),
    write(Ctx, "Aaa", [ticking("Zed size"), "  class big -> Integer => 1000\n"]),
    write(Ctx, "Zed", "typed Object subclass: Zed\n  class size -> Integer => Aaa big\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    ok = until_ticked(Actor, 1000).

%% `Thing` has to be loaded before the new class, which has to be loaded before `Aaa`.
a_new_subclass_of_a_changed_class(Ctx) ->
    write(Ctx, "Thing", "typed Value subclass: Thing\n  size -> Integer => 1\n"),
    Actor = start_ticking(Ctx),
    write(Ctx, "Aaa", ticking("Zed new size")),
    write(Ctx, "Thing", "typed Value subclass: Thing\n  size -> Integer => 1000\n"),
    write(Ctx, "Zed", "Thing subclass: Zed\n  other -> Integer => 1\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    ok = until_ticked(Actor, 1000).

%% Each changed class has a new subclass, and needs the new one of the next class. So it is loaded
%% before its subclass, but after the next two. The order in which the file system lists them can't
%% be right for all by chance.
new_subclasses_of_changed_classes(Ctx) ->
    Actor = start_ticking(Ctx),
    New = fun(Name) -> [named(Ctx, Name), "New"] end,
    With = fun(Name, Class) ->
        write(Ctx, Name, Class),
        write(Ctx, lists:flatten(New(Name)), [Name, " subclass: ", New(Name), "\n"])
    end,
    With("Aaa", ticking([New("Walk"), " size"])),
    lists:foldl(
        fun(Name, Size) ->
            With(Name, ["Object subclass: ", Name, "\n  class size -> Integer => ", Size, "\n"]),
            [New(Name), " size"]
        end,
        "1000",
        ["Child", "Outcome", "Base", "Walk"]
    ),
    ?assertEqual({[], []}, sync(Ctx)),
    ok = until_ticked(Actor, 1000).

%% `Aaa` needs `Zed` through another new class. What runs stays as it is, and the answer says why.
a_new_class_with_an_error(Ctx) ->
    Actor = start_ticking(Ctx),
    write(Ctx, "Aaa", ticking("Live size")),
    write(Ctx, "Live", "typed Object subclass: Live\n  class size -> Integer => Zed new size\n"),
    write(Ctx, "Zed", "typed Value subclass: Zed\n  size -> Integer => missing\n"),
    {Errors, _} = sync(Ctx),
    [_] = [E || #{<<"path">> := Path} = E <- Errors, contains(Path, named(Ctx, "Zed"))],
    [Held] = [
        M
     || #{<<"path">> := Path, <<"message">> := M} <- Errors, contains(Path, named(Ctx, "Aaa"))
    ],
    ?assert(contains(Held, ["needs ", named(Ctx, "Zed")]), Held),
    ?assertEqual(2, length(Errors)),
    Ticks = ticks(Actor),
    ok = until_ticked(Actor, Ticks + 2),
    ?assert(ticks(Actor) < 1000),
    write(Ctx, "Zed", "typed Value subclass: Zed\n  size -> Integer => 1000\n"),
    ?assertEqual({[], []}, sync(Ctx)),
    ok = until_ticked(Actor, 1000).

%% Code can name a protocol as it does a class. The file that is left out has nothing to fix, although
%% `Caller`, which is loaded, names its class.
a_new_protocol_with_an_error(Ctx) ->
    Actor = start_ticking(Ctx),
    write(Ctx, "Aaa", ticking("Zed requiredMethods size * 1000")),
    write(Ctx, "Caller", "Object subclass: Caller\n  class go => Aaa\n"),
    Zed = fun(Body) ->
        write(Ctx, "Zed", [
            "Protocol define: Zed\n  one -> Integer\n\n  odd -> Integer => ", Body, "\n"
        ])
    end,
    Zed("missing"),
    {Errors, _} = sync(Ctx),
    [Held] = [
        M
     || #{<<"path">> := Path, <<"message">> := M} <- Errors, contains(Path, named(Ctx, "Aaa"))
    ],
    ?assert(contains(Held, ["needs ", named(Ctx, "Zed")]), Held),
    ?assert(contains(Held, ["against the new version of ", named(Ctx, "Aaa")]), Held),
    ?assertNot(contains(Held, "The old version"), Held),
    Ticks = ticks(Actor),
    ok = until_ticked(Actor, Ticks + 2),
    ?assert(ticks(Actor) < 1000),
    Zed("3"),
    ?assertEqual({[], []}, sync(Ctx)),
    ok = until_ticked(Actor, 1000).

%% The changed superclass has to be loaded first, and refers to the new class. It can't be left out,
%% so the answer names it.
a_new_subclass_with_an_error(Ctx) ->
    Thing = fun(Body) ->
        write(Ctx, "Thing", ["Object subclass: Thing\n  class answer => ", Body, "\n"])
    end,
    Thing("1"),
    ?assertEqual({[], []}, sync(Ctx)),
    Thing("Zed one"),
    Zed = fun(Body) ->
        write(Ctx, "Zed", ["Thing subclass: Zed\n  class one => ", Body, "\n"])
    end,
    Zed("missing"),
    {[#{<<"message">> := Message}], _} = sync(Ctx),
    ?assert(
        contains(Message, [named(Ctx, "Thing"), " is loaded and needs ", named(Ctx, "Zed")]),
        Message
    ),
    Zed("2"),
    ?assertEqual({[], []}, sync(Ctx)),
    ?assertEqual(2, eval(Ctx, "Thing answer")).

%% What a person reads is in the order of the files, not in that of the loads.
the_answer_keeps_its_order(#{project := Project, options := Options} = Ctx) ->
    Text = fun(Name, Body) -> ["Object subclass: ", Name, "\n  class go => ", Body, "\n"] end,
    write(Ctx, "Aaa", Text("Aaa", "1")),
    write(Ctx, "Walk", Text("Walk", "1")),
    ?assertEqual({[], []}, sync(Ctx)),
    Changed = ["Aaa", "Outcome", "Walk", "Zed"],
    [write(Ctx, Name, Text(Name, [Name, " nope"])) || Name <- Changed],
    {ok, #{classes := Classes, warnings := Warnings}} =
        beamtalk_workspace_project_sync:sync_project(Project, Options),
    #{files := Files} =
        beamtalk_workspace_project_files:scan(filename:join(Project, "src"), ".bt"),
    InOrder = [unicode:characters_to_binary(filename:basename(F, ".bt")) || #{path := F} <- Files],
    ?assertEqual(4, length(Classes)),
    ?assertEqual([C || C <- InOrder, lists:member(C, Classes)], Classes),
    ?assertEqual(Classes, [C || W <- Warnings, C <- Classes, contains(W, [C, ".bt"])]).

%% An actor that adds to its count every millisecond, and files that give a sync some length.
start_ticking(Ctx) ->
    write(Ctx, "Aaa", ticking("1")),
    Others = fun(N) ->
        [
            write(Ctx, Name, ["Object subclass: ", Name, "\n  class go => ", N, "\n"])
         || Name <- ["Base", "Child", "Outcome", "Walk"]
        ]
    end,
    Others("1"),
    ?assertEqual({[], []}, sync(Ctx)),
    #beamtalk_object{pid = Actor} = eval(Ctx, "Aaa spawn"),
    Others("2"),
    ok = until_ticked(Actor, 1),
    Actor.

ticking(Step) ->
    [
        "typed Server subclass: Aaa\n",
        "  state: looks :: Integer = 0\n",
        "  initialize -> Nil =>\n    self continueWith: #look\n    nil\n",
        "  look -> Nil =>\n",
        "    self.looks := self.looks + ",
        Step,
        "\n",
        "    Timer send: #look to: self after: 1\n    nil\n",
        "  handleInfo: _m :: Object -> Nil => self look\n"
    ].

%% White-box: the count is the actor's state, which it changes without being asked.
ticks(Actor) ->
    #{looks := Looks} = sys:get_state(Actor),
    Looks.

%% The actor must live.
until_ticked(Actor, Count) ->
    beamtalk_test_wait:until(fun() ->
        ?assert(is_process_alive(Actor)),
        ticks(Actor) >= Count
    end).

kind(object) -> "Object subclass: Thing\n  class answer => 7\n";
kind(value) -> "Value subclass: Thing\n  field: n = 0\n";
kind(actor) -> "Actor subclass: Thing\n  state: n = 0\n  n => self.n\n".

%% The names of the cases' classes are as they are in no other case.
named(#{id := Id}, Text) ->
    re:replace(
        Text,
        "\\b(Walk|Outcome|Asker|Thing|Alone|Base|Child|Proto|Aaa|Zzz|Zed|Renamed|Live|Caller)\\b",
        ["\\1", "X", Id],
        [global, {return, list}]
    ).

write(#{project := Project} = Ctx, Name, Text) ->
    Path = filename:join([Project, "src", named(Ctx, Name) ++ ".bt"]),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, named(Ctx, Text)).

%% The errors and the warnings of a sync.
sync(#{project := Project, options := Options}) ->
    {ok, #{errors := Errors, warnings := Warnings}} =
        beamtalk_workspace_project_sync:sync_project(Project, Options),
    {Errors, Warnings}.

eval(Ctx, Code) ->
    {ok, Value, _Output, _Warnings, _State} = do_eval(Ctx, Code),
    case Value of
        {beamtalk_string, Text} -> Text;
        _ -> Value
    end.

%% The kind of the structured error that the code raises.
failure(Ctx, Code) ->
    {error, {eval_error, error, #{error := #beamtalk_error{kind = Kind}}}, _, _, _} =
        do_eval(Ctx, Code),
    Kind.

do_eval(Ctx, Code) ->
    beamtalk_repl_eval:do_eval(named(Ctx, Code), beamtalk_repl_state:new()).

contains(Text, Part) ->
    binary:match(Text, iolist_to_binary(Part)) =/= nomatch.
