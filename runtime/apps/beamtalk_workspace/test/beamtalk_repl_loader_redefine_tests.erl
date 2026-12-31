%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_redefine_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
A definition typed for a class that has a file changes its header and fields and
keeps its methods (BT-6973, BT-6977): in the image, in the file after a flush, and
back again with an undo. Every class here is compiled from a real file.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

redefine_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            with_case("keeps the methods and the file", fun keeps_methods_and_file/1),
            with_case("flush writes the header and fields only", fun flush_writes_definition/1),
            with_case("every header part survives op and flush", fun header_parts_survive/1),
            with_case("the op's text changes nothing when sent back", fun op_text_round_trips/1),
            with_case("the op names defaults without a source", fun skeleton_has_default/1),
            with_case("a doc comment is kept or replaced", fun doc_comment/1),
            with_case("save-class-comment changes the comment only", fun comment_only/1),
            with_case("save-class-comment adds a first comment", fun first_comment/1),
            with_case("save-class-comment from an old copy", fun comment_from_an_old_copy/1),
            with_case("save-class-comment after doc:", fun comment_of_the_source/1),
            with_case("a comment that can't be read", fun comment_unreadable/1),
            with_case("no text of a comment becomes code", fun comment_stays_a_comment/1),
            with_case("what save-class-comment refuses", fun comment_refused/1),
            with_case("a comment of a class with an unusual layout", fun comment_and_layout/1),
            with_case("left out parts are named", fun left_out_parts_are_named/1),
            with_case("two redefinitions before one flush", fun two_before_a_flush/1),
            with_case("a compile error changes nothing", fun compile_error_changes_nothing/1),
            with_case("a removed field that a method uses", fun removed_field_in_use/1),
            with_case("a method of a field with a new type stays", fun changed_type_in_use/1),
            with_case("live instances get the new field", fun live_instances/1),
            with_case("a field below a method", fun state_below_a_method/1),
            with_case("a file changed since the load", fun changed_on_disk/1),
            with_case("a file that is gone", fun file_is_gone/1),
            with_case("undo brings the definition back", fun undo/1),
            with_case("undo takes back all pending ones", fun undo_all_pending/1),
            with_case("undo of one that is not flushable", fun undo_not_flushable/1),
            with_case(
                "undo of a replacement keeps an earlier change",
                fun undo_a_replacement_after_a_definition/1
            ),
            with_case("undo undoes a definition that came first", fun undo_after_another/1),
            with_case("undo leaves a definition that comes after", fun undo_before_another/1),
            with_case("a set is undone, a method edited since stays", fun set_and_later_method/1),
            with_case("a set goes back to an unsaved definition", fun set_after_a_definition/1),
            with_case("a set leaves a definition changed since", fun set_before_a_definition/1),
            with_case("a set with a method and the field it uses", fun set_with_method/1),
            with_case(
                "a set with a field that several methods use", fun set_with_a_shared_field/1
            ),
            with_case(
                "a set without a field that several methods used", fun set_removes_a_shared_field/1
            ),
            with_case(
                "a set with a method that no longer compiles", fun set_with_an_impossible_method/1
            ),
            with_case("a set that gave a class a new superclass", fun set_with_a_superclass/1),
            with_case("a set with a field of the superclass", fun set_with_an_inherited_field/1),
            with_case("a set of definitions no flush writes", fun set_not_flushable/1),
            with_case("a set with a class comment", fun set_with_comment/1),
            with_case("a set that added the class comment", fun set_adds_a_comment/1),
            with_case("a set undoes a definition and a replacement", fun set_with_replacement/1),
            with_case(
                "a set forgets a header from before the load",
                fun set_with_header_from_before_the_load/1
            ),
            with_case("no difference shown for a doc comment", fun changes_view/1),
            with_case("trace mode answers one step", fun trace_mode/1),
            with_case("expressions after a definition", fun then_expressions/1),
            with_case("an error in the expressions after it", fun then_an_error/1),
            with_case("trace mode with expressions", fun trace_then_expressions/1),
            with_case("an expression before a definition", fun expression_first/1),
            with_case(
                "an expression after a protocol or a method",
                fun expression_after_another_definition/1
            ),
            with_case(
                "a file with an expression first still loads", fun expression_first_in_a_file/1
            ),
            with_case("an assignment after a new class", fun assignment_after_a_new_class/1),
            with_case("a class without a file is replaced", fun without_a_file/1),
            with_case("a text with methods warns that the file is lost", fun whole_class/1),
            with_case("no answer from the compiler", fun compiler_is_gone/1)
        ]}}.

%% The answer is not `none`, with which the text could replace the whole class.
compiler_is_gone(_) ->
    ok = application:stop(beamtalk_compiler),
    try
        ?assertMatch(
            {error, <<_/binary>>},
            beamtalk_repl_loader_redefine:target("Value subclass: A\n  field: x = 1")
        )
    after
        beamtalk_test_boot:compiler()
    end.

%% One EUnit case per scenario.
with_case(Name, Fun) ->
    fun(Ctx) -> {Name, fun() -> Fun(Ctx) end} end.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('ErlangModule'),
    ok = beamtalk_test_wait:class('Object'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    _ = application:stop(beamtalk_compiler),
    ok.

case_setup() ->
    {WorkspaceId, Tmp, OldHome} = beamtalk_test_fs:changelog_workspace(),
    beamtalk_test_proc:stop(whereis(beamtalk_workspace_changelog)),
    beamtalk_test_proc:stop(whereis(beamtalk_workspace_meta)),
    {ok, Clog} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    {ok, Meta} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Tmp),
        created_at => erlang:system_time(second),
        last_activity => erlang:system_time(second)
    }),
    #{
        clog => Clog,
        meta => Meta,
        tmp => Tmp,
        old_home => OldHome,
        name => list_to_binary("Redef" ++ beamtalk_test_unique:id())
    }.

case_teardown(#{clog := Clog, meta := Meta, tmp := Tmp, old_home := OldHome}) ->
    beamtalk_test_proc:shutdown(Meta),
    beamtalk_test_proc:shutdown(Clog),
    beamtalk_test_fs:restore_home(OldHome),
    _ = file:del_dir_r(Tmp),
    ok.

%%====================================================================
%% The change
%%====================================================================

-define(METHODS, "\n  x => self.x\n\n  double =>\n    self.x * 2\n").

keeps_methods_and_file(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    ?assertEqual(
        {<<N/binary, " redefined, 2 methods kept">>, []},
        eval(["Value subclass: ", N, "\n  field: x = 4\n  field: y = 1"])
    ),
    ?assertMatch({8, _}, eval([N, " new double"])),
    ?assertEqual(
        list_to_binary(Path), beamtalk_repl_loader_changelog_entries:class_source_file(N)
    ),
    %% A method save goes on from the new definition.
    {ok, _} = beamtalk_repl_eval:compile_method(
        N, <<"triple">>, <<"triple => self.x * 3 + self.y">>, durable, <<"t">>, human, instance
    ),
    ?assertMatch({13, _}, eval([N, " new triple"])).

flush_writes_definition(#{name := N} = Ctx) ->
    Path = load(Ctx, ["// Top.\n\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    %% The type checker now asks for return types, as in a reload.
    {_, [_, _]} = eval(["typed Value subclass: ", N, "\n  field: x :: Integer = 4"]),
    [Entry] = pending(N),
    ?assertEqual('class-def', beamtalk_workspace_changelog:entry_kind(Entry)),
    ?assertEqual(1, flushed()),
    ?assertEqual(
        bin(["// Top.\n\ntyped Value subclass: ", N, "\n  field: x :: Integer = 4\n" ?METHODS]),
        read(Path)
    ),
    ?assertEqual([], pending(N)).

header_parts_survive(#{name := N} = Ctx) ->
    Header = ["internal typed Value subclass: ", N, "(T)\n  shapeVersion: 3\n"],
    Path = load(Ctx, [Header, "  field: x :: Integer = 21\n" ?METHODS]),
    Text = maps:get(<<"definition">>, browse(N)),
    ?assertEqual(bin([Header, "  field: x :: Integer = 21"]), Text),
    {_, _} = eval(binary:replace(Text, <<"= 21">>, <<"= 22">>)),
    ?assertEqual(1, flushed()),
    ?assertEqual(bin([Header, "  field: x :: Integer = 22\n" ?METHODS]), read(Path)).

op_text_round_trips(#{name := N} = Ctx) ->
    Source = [
        "Actor subclass: ",
        N,
        "\n  // why\n  state: x = #(1, 2)\n  state: y\n  state: z = \"é\"\n" ?METHODS
    ],
    Path = load(Ctx, Source),
    #{<<"definition">> := Text, <<"state">> := State} = browse(N),
    ?assertEqual(
        [
            {<<"x">>, <<"#(1, 2)">>, true},
            {<<"y">>, null, false},
            {<<"z">>, <<"\"é\""/utf8>>, true}
        ],
        lists:sort([
            {Name, Default, Has}
         || #{<<"name">> := Name, <<"default">> := Default, <<"has_default">> := Has} <- State
        ])
    ),
    ?assertEqual({<<N/binary, " redefined, 2 methods kept">>, []}, eval(Text)),
    _ = beamtalk_workspace_flush:flush(),
    ?assertEqual(bin(Source), read(Path)),
    ?assertEqual(Text, maps:get(<<"definition">>, browse(N))).

%% The file and the stored source are gone: the text of a default is not known, and
%% the answer says that there is one.
skeleton_has_default(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n  field: y\n" ?METHODS]),
    #{name := Other} = Ctx2 = Ctx#{name := <<N/binary, "B">>},
    _ = load(Ctx2, ["Value subclass: ", Other, "\n  field: q\n"]),
    ok = beamtalk_workspace_meta:set_class_source(N, "Value subclass: Unrelated\n"),
    ok = file:delete(Path),
    #{<<"state">> := State} = browse(N),
    ?assertEqual(
        [{<<"x">>, null, true}, {<<"y">>, null, false}],
        lists:sort([
            {Name, Default, Has}
         || #{<<"name">> := Name, <<"default">> := Default, <<"has_default">> := Has} <- State
        ])
    ).

doc_comment(#{name := N} = Ctx) ->
    Path = load(Ctx, ["/// Old.\nValue subclass: ", N, "\n  field: x = 1\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 2"]),
    ?assertEqual(<<"Old.">>, maps:get(<<"comment">>, browse(N))),
    {_, []} = eval(["/// New.\nValue subclass: ", N, "\n  field: x = 3"]),
    ?assertEqual(<<"New.">>, maps:get(<<"comment">>, browse(N))),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 4"]),
    {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush(),
    ?assertEqual(
        bin(["/// New.\nValue subclass: ", N, "\n  field: x = 4\n" ?METHODS]), read(Path)
    ).

%% The header, the fields, the methods and the other comments stay as they are, also when
%% `beamtalk fmt` would write them in another way.
comment_only(#{name := N} = Ctx) ->
    Rest = ["internal Value subclass:  ", N, "\n  // why\n  field: x=21\n" ?METHODS],
    Path = load(Ctx, ["// Licence.\n\n/// Old.\n/// Gone.\n", Rest]),
    #{<<"comment">> := <<"Old.\nGone.">>, <<"comment_version">> := Read} = browse(N),
    {value, #{<<"class">> := N, <<"replaced">> := Read, <<"version">> := Now} = Reply} =
        comment(N, <<"\nNew.\r\n\r\n    indented  \n\n">>, Read),
    ?assertNot(is_map_key(<<"warnings">>, Reply)),
    New = <<"New.\n\n    indented">>,
    ?assertMatch(#{<<"comment">> := New, <<"comment_version">> := Now}, browse(N)),
    ?assertMatch({42, _}, eval([N, " new double"])),
    [Entry] = pending(N),
    ?assertEqual(<<"bot">>, beamtalk_workspace_changelog:entry_author(Entry)),
    ?assertEqual(1, flushed()),
    ?assertEqual(
        bin(["// Licence.\n\n/// New.\n///\n///     indented\n", Rest]), read(Path)
    ).

first_comment(#{name := N} = Ctx) ->
    Source = ["// A note.\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS],
    Path = load(Ctx, Source),
    ?assertMatch(#{<<"comment">> := null, <<"comment_version">> := <<"none">>}, browse(N)),
    {value, #{<<"replaced">> := <<"none">>}} = comment(N, <<"First.">>, <<"none">>),
    ?assertMatch(#{<<"comment">> := <<"First.">>}, browse(N)),
    {ok, _} = revert(N),
    ?assertMatch(#{<<"comment">> := null}, browse(N)),
    ?assertEqual([], pending(N)),
    ?assertEqual(bin(Source), bin(beamtalk_workspace_meta:get_class_source(N))),
    {value, _} = comment(N, <<"First.">>, null),
    ?assertEqual(1, flushed()),
    ?assertEqual(
        bin(["// A note.\n/// First.\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
        read(Path)
    ).

comment_from_an_old_copy(#{name := N} = Ctx) ->
    _ = load(Ctx, ["/// Old.\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    #{<<"comment_version">> := Read} = browse(N),
    {value, _} = comment(N, <<"Theirs.">>, Read),
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = stale_edit}}, comment(N, <<"Mine.">>, Version)
        )
     || Version <- [Read, <<"none">>]
    ],
    ?assertMatch(#{<<"comment">> := <<"Theirs.">>}, browse(N)),
    ?assertMatch([_], pending(N)).

%% `doc:` changes the running class only. A save replaces the comment of the source, so that
%% is the one to show and to compare.
comment_of_the_source(#{name := N} = Ctx) ->
    _ = load(Ctx, ["/// Old.\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    #{<<"comment_version">> := Read} = browse(N),
    {_, _} = eval([N, " doc: \"Runs.\""]),
    ?assertMatch(#{<<"comment">> := <<"Old.">>, <<"comment_version">> := Read}, browse(N)),
    ?assertMatch(
        {error, #beamtalk_error{kind = stale_edit}}, comment(N, <<"New.">>, <<"none">>)
    ),
    ?assertMatch({value, #{<<"replaced">> := Read}}, comment(N, <<"New.">>, Read)).

%% A failed lookup is not a class without a comment.
comment_unreadable(#{name := N} = Ctx) ->
    _ = load(Ctx, ["/// Old.\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    ok = beamtalk_workspace_meta:set_class_source(N, "Value subclass: Other\n"),
    ?assertMatch(#{<<"comment">> := <<"Old.">>, <<"comment_version">> := null}, browse(N)),
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = version_unreadable}}, comment(N, <<"New.">>, Version)
        )
     || Version <- [<<"none">>, <<"0123456789abcdef">>]
    ].

comment_stays_a_comment(#{name := N} = Ctx) ->
    Rest = ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS],
    Path = load(Ctx, Rest),
    lists:foreach(
        fun(Break) ->
            Text = bin(["One.", Break, "Object subclass: ", N, "Evil", Break, "  class one => 1"]),
            {value, _} = comment(N, Text, null),
            ?assertMatch({error, _}, eval([N, "Evil one"])),
            ?assertEqual(1, flushed()),
            Lines = binary:split(read(Path), <<"\n">>, [global]),
            Written = lists:takewhile(fun(L) -> L =/= bin(["Value subclass: ", N]) end, Lines),
            [?assertMatch(<<"/// ", _/binary>>, L) || L <- Written]
        end,
        ["\n", "\r\n", "\r", [16#2028], [16#85], "\f", "\v"]
    ).

comment_refused(#{name := N} = Ctx) ->
    Refused = fun(Kind, Result) ->
        ?assertMatch({error, #beamtalk_error{}}, Result),
        {error, #beamtalk_error{kind = Got}} = Result,
        ?assertEqual(Kind, Got)
    end,
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    [
        Refused(invalid_argument, comment(N, Bad, null))
     || Bad <- [<<>>, <<" \n\t\n">>, <<255>>, 7, binary:copy(<<"a">>, 65537)]
    ],
    Refused(invalid_argument, comment(N, <<"A.">>, <<>>)),
    Refused(class_not_found, comment(<<"NoSuchClassAtAll">>, <<"A.">>, null)),
    {_, _} = eval(["Value subclass: ", N, "Bare\n  one => 1"]),
    Refused(compile_error, comment(<<N/binary, "Bare">>, <<"A.">>, null)),
    Refused(compile_error, comment(<<"Object">>, <<"A.">>, null)),
    {_, _} = eval(["Protocol define: ", N, "Named\n  name -> String"]),
    Refused(invalid_argument, comment(<<N/binary, "Named">>, <<"A.">>, null)),
    ?assertEqual([], pending(N)),
    ?assertEqual(bin(["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]), read(Path)).

%% As for any other new definition, the answer says that the file doesn't get it.
%% A field below a method, and fields that aren't indented: only the comment changes, in the image
%% and in the file, and an undo puts back what was there.
comment_and_layout(#{name := N} = Ctx) ->
    [
        begin
            Path = load(Ctx, Source),
            {value, Reply} = comment(N, <<"New.">>, null),
            ?assertNot(is_map_key(<<"warnings">>, Reply)),
            ?assertMatch({2, _}, eval([N, " new b"])),
            Commented = bin(["/// New.\n", Source]),
            ?assertEqual(Commented, bin(beamtalk_workspace_meta:get_class_source(N))),
            {ok, _} = revert(N),
            ?assertEqual(bin(Source), bin(beamtalk_workspace_meta:get_class_source(N))),
            {value, _} = comment(N, <<"First.">>, null),
            {value, _} = comment(N, <<"New.">>, null),
            ?assertEqual(1, flushed()),
            ?assertEqual(Commented, read(Path)),
            ?assertEqual([], pending(N))
        end
     || Source <- [
            ["Value subclass: ", N, "\n  one => 1\n\n  field: b = 2\n\n  b => self.b\n"],
            ["Value subclass: ", N, "\nfield: a = 1\nfield: b = 2\n\n  b => self.b\n"]
        ]
    ].

left_out_parts_are_named(#{name := N} = Ctx) ->
    Path = load(Ctx, ["internal Value subclass: ", N, "\n  field: x = 1\n" ?METHODS]),
    {Answer, []} = eval(["Value subclass: ", N, "\n  field: x"]),
    ?assertEqual(
        <<N/binary, " redefined, 2 methods kept; left out: internal, default value of x">>, Answer
    ),
    ?assertEqual(1, flushed()),
    ?assertEqual(bin(["Value subclass: ", N, "\n  field: x\n" ?METHODS]), read(Path)).

two_before_a_flush(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 1\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 2\n  field: y = 2"]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 3"]),
    {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush(),
    ?assertEqual(bin(["Value subclass: ", N, "\n  field: x = 3\n" ?METHODS]), read(Path)),
    ?assertEqual([], pending(N)).

compile_error_changes_nothing(#{name := N} = Ctx) ->
    Source = ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS],
    Path = load(Ctx, Source),
    Before = beamtalk_workspace_meta:get_class_source(N),
    ?assertMatch(
        {error, _},
        eval(["NoSuchSuperclass", N, " subclass: ", N, "\n  field: x = (1 +"])
    ),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertEqual(Before, beamtalk_workspace_meta:get_class_source(N)),
    ?assertEqual([], pending(N)),
    ?assertEqual(bin(Source), read(Path)).

%% A field that the class does not declare is a compile error, here as in a reload
%% of the file.
removed_field_in_use(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = eval([
        "Value subclass: ", N, "\n  field: y = 1"
    ]),
    ?assertMatch({match, _}, re:run(Message, "so nothing changed")),
    ?assertMatch({match, _}, re:run(Message, "the field `x` is used by `double`, `x`\\.")),
    ?assertMatch({match, _}, re:run(Message, "Change those methods first")),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertEqual([], pending(N)).

%% What the type checker says about the kept methods is a warning.
changed_type_in_use(#{name := N} = Ctx) ->
    Methods = "\n  double -> Integer => self.x * 2\n",
    _ = load(Ctx, ["typed Value subclass: ", N, "\n  field: x :: Integer = 21\n", Methods]),
    {Answer, Warnings} = eval(["typed Value subclass: ", N, "\n  field: x :: String = \"a\""]),
    ?assertEqual(<<N/binary, " redefined, 1 method kept">>, Answer),
    ?assertNotEqual([], Warnings).

live_instances(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Actor subclass: ", N, "\n  state: x = 21\n\n  x => self.x\n"]),
    {Actor, _} = eval([N, " spawn"]),
    #beamtalk_object{pid = Pid} = Actor,
    {<<_/binary>>, _} = eval(["Actor subclass: ", N, "\n  state: x = 4\n  state: y = 5"]),
    %% White-box: the fields of an instance made before the change.
    State = sys:get_state(Pid),
    ?assertMatch(#{x := 21, y := 5}, State),
    beamtalk_test_proc:stop(Pid).

%%====================================================================
%% What a flush does not write
%%====================================================================

state_below_a_method(#{name := N} = Ctx) ->
    Source = ["Value subclass: ", N, "\n  one => 1\n\n  field: b = 2\n"],
    Path = load(Ctx, Source),
    {_, [Warning]} = eval(["Value subclass: ", N, "\n  field: b = 3"]),
    ?assertMatch({match, _}, re:run(Warning, "below a method")),
    ?assertEqual(<<"class_def_state_after_method">>, reason(N)),
    ?assertMatch({1, _}, eval([N, " new one"])),
    ?assertEqual(0, flushed()),
    ?assertEqual(bin(Source), read(Path)).

changed_on_disk(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 1\n" ?METHODS]),
    Edited = bin(["internal Value subclass: ", N, "\n  field: x = 9\n" ?METHODS]),
    ok = file:write_file(Path, Edited),
    {_, [Warning]} = eval(["Value subclass: ", N, "\n  field: x = 2"]),
    ?assertMatch({match, _}, re:run(Warning, "the file also has: internal")),
    ?assertEqual(<<"class_def_changed_on_disk:internal">>, reason(N)),
    ?assertEqual(0, flushed()),
    ?assertEqual(Edited, read(Path)).

file_is_gone(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 1\n" ?METHODS]),
    ok = file:delete(Path),
    {_, [_]} = eval(["Value subclass: ", N, "\n  field: x = 2"]),
    ?assertEqual(<<"disk_read_failed">>, reason(N)),
    ?assertMatch({4, _}, eval([N, " new double"])),
    ?assertEqual(0, flushed()),
    ?assertNot(filelib:is_regular(Path)).

%%====================================================================
%% Undo and the views
%%====================================================================

undo(#{name := N} = Ctx) ->
    Source = ["/// Old.\ninternal Value subclass: ", N, "\n  field: x = 21\n" ?METHODS],
    Path = load(Ctx, Source),
    {Answer, []} = eval(["/// New.\nValue subclass: ", N, "\n  field: x\n  field: y"]),
    ?assertMatch({match, _}, re:run(Answer, "left out: internal, default value of x$")),
    {ok, _} = revert(N),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertEqual(<<"Old.">>, maps:get(<<"comment">>, browse(N))),
    ?assertEqual([], pending(N)),
    ?assertEqual(bin(Source), bin(beamtalk_workspace_meta:get_class_source(N))),
    ?assertEqual(0, flushed()),
    ?assertEqual(bin(Source), read(Path)).

undo_all_pending(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 2"]),
    {ok, _} = revert(N),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertEqual([], pending(N)).

%% A text with methods replaces the class, so its undo gives the whole class back; the
%% change of the definition before it is a change of its own.
undo_a_replacement_after_a_definition(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    [First] = pending(N),
    Changed = beamtalk_workspace_meta:get_class_source(N),
    {_, _} = eval(["Value subclass: ", N, "\n  only => 7"]),
    ?assertMatch({7, _}, eval([N, " new only"])),
    ?assertMatch([_, _], pending(N)),
    {ok, _} = revert(N),
    ?assertMatch({2, _}, eval([N, " new double"])),
    ?assertEqual(bin(Changed), bin(beamtalk_workspace_meta:get_class_source(N))),
    ?assertEqual([First], pending(N)),
    ?assertEqual(1, flushed()),
    ?assertEqual(bin(["Value subclass: ", N, "\n  field: x = 1\n" ?METHODS]), read(Path)).

undo_not_flushable(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  one => 1\n\n  field: b = 2\n\n  b => self.b\n"]),
    {_, [_]} = eval(["Value subclass: ", N, "\n  field: b = 3"]),
    {_, [_]} = eval(["Value subclass: ", N, "\n  field: b = 4"]),
    {ok, _} = revert(N),
    ?assertMatch({3, _}, eval([N, " new b"])),
    {ok, _} = revert(N),
    ?assertMatch({2, _}, eval([N, " new b"])),
    ?assertEqual([], pending(N)).

%% Another session's definition is installed while the undo waits for its turn. Neither
%% definition is flushable, so the undo is of the last one only.
undo_after_another(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  one => 1\n\n  field: b = 2\n\n  b => self.b\n"]),
    {_, [_]} = eval(["Value subclass: ", N, "\n  field: b = 3"]),
    [{_, [_]}, {ok, _}] = in_order([
        fun() -> eval(["Value subclass: ", N, "\n  field: b = 4"]) end, fun() -> revert(N) end
    ]),
    ?assertMatch({3, _}, eval([N, " new b"])),
    ?assertEqual(
        [bin(["Value subclass: ", N, "\n  field: b = 3"])],
        [string:trim(body(E)) || E <- pending(N)]
    ).

undo_before_another(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    [{ok, _}, {_, []}] = in_order([
        fun() -> revert(N) end, fun() -> eval(["Value subclass: ", N, "\n  field: x = 5"]) end
    ]),
    ?assertMatch({5, _}, eval([N, " new x"])),
    ?assertEqual(1, flushed()),
    ?assertEqual(bin(["Value subclass: ", N, "\n  field: x = 5\n" ?METHODS]), read(Path)).

%% `ChangeLog revertAll:` takes a definition as one part of the class, like a method.
set_and_later_method(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 2"]),
    Set = seqs(N),
    ok = method(N, <<"triple">>, <<"triple => self.x * 3">>),
    ?assertEqual({ok, #{reverted => 2, left => []}}, revert_set(Set)),
    ?assertMatch({63, _}, eval([N, " new triple"])),
    ?assertEqual(1, flushed()),
    ?assertEqual(
        bin(["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS "\n  triple => self.x * 3\n"]),
        read(Path)
    ).

set_after_a_definition(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    [Mine] = seqs(N),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 2"]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 3"]),
    ?assertEqual({ok, #{reverted => 2, left => []}}, revert_set(seqs(N) -- [Mine])),
    ?assertMatch({2, _}, eval([N, " new double"])),
    ?assertEqual([Mine], seqs(N)),
    ?assertEqual(1, flushed()),
    ?assertEqual(bin(["Value subclass: ", N, "\n  field: x = 1\n" ?METHODS]), read(Path)).

set_before_a_definition(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    ok = method(N, <<"double">>, <<"double => 0">>),
    Set = seqs(N),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 5"]),
    ?assertMatch(
        {ok, #{
            reverted := 1, left := [#{selector := nil, reason := <<"it was edited after that">>}]
        }},
        revert_set(Set)
    ),
    ?assertMatch({10, _}, eval([N, " new double"])).

set_with_method(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n\n  double => self.x * 2\n"]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 21\n  field: y = 2"]),
    ok = method(N, <<"double">>, <<"double => self.x * self.y">>),
    ?assertEqual({ok, #{reverted => 2, left => []}}, revert_set(seqs(N))),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertEqual([], pending(N)),
    ?assertEqual(read(Path), bin(beamtalk_workspace_meta:get_class_source(N))).

%% Only the class as a whole compiles, no step on the way to it.
set_with_a_shared_field(#{name := N} = Ctx) ->
    Path = load(Ctx, [
        "Value subclass: ",
        N,
        "\n  field: x = 21\n\n  double => self.x * 2\n\n"
        "  triple => self.x * 3\n\n  class four => 4\n"
    ]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 21\n  field: y = 2"]),
    ok = method(N, <<"double">>, <<"double => self.x * self.y">>),
    ok = method(N, <<"triple">>, <<"triple => self.x + self.y">>),
    ok = method(N, <<"added">>, <<"added => self.y">>),
    {ok, _} = beamtalk_repl_eval:compile_method(
        N, <<"four">>, <<"four => 5">>, durable, <<"t">>, human, class
    ),
    ?assertEqual({ok, #{reverted => 5, left => []}}, revert_set(seqs(N))),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertMatch({63, _}, eval([N, " new triple"])),
    ?assertMatch({4, _}, eval([N, " four"])),
    ?assertMatch({false, _}, eval([N, " new respondsTo: #added"])),
    ?assertEqual([], pending(N)),
    ?assertEqual(lines(read(Path)), lines(beamtalk_workspace_meta:get_class_source(N))).

set_removes_a_shared_field(#{name := N} = Ctx) ->
    Path = load(Ctx, [
        "Value subclass: ",
        N,
        "\n  field: x = 21\n  field: y = 2\n\n"
        "  double => self.x * self.y\n\n  triple => self.x + self.y\n"
    ]),
    ok = method(N, <<"double">>, <<"double => self.x">>),
    {_, []} = eval([N, " removeSelector: #triple"]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 21"]),
    ?assertMatch({ok, #{reverted := 3, left := []}}, revert_set(seqs(N))),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertMatch({23, _}, eval([N, " new triple"])),
    ?assertEqual([], pending(N)),
    ?assertEqual(lines(read(Path)), lines(beamtalk_workspace_meta:get_class_source(N))).

%% Someone else took the field away that the earlier `triple' uses.
set_with_an_impossible_method(#{name := N} = Ctx) ->
    _ = load(Ctx, [
        "Value subclass: ",
        N,
        "\n  field: x = 21\n  field: y = 2\n\n"
        "  double => self.x * 2\n\n  triple => self.x + self.y\n"
    ]),
    ok = method(N, <<"double">>, <<"double => 0">>),
    ok = method(N, <<"triple">>, <<"triple => 0">>),
    Set = seqs(N),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 21"]),
    ?assertMatch(
        {ok, #{reverted := 1, left := [#{selector := triple, reason := _}]}}, revert_set(Set)
    ),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertMatch({0, _}, eval([N, " new triple"])).

%% The set changed the class before it made the superclass, and after.
set_with_a_superclass(#{name := N, tmp := Tmp} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    Base = <<N/binary, "Base">>,
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    {ok, _} = beamtalk_repl_loader_newclass:new_class(
        bin(["Value subclass: ", Base, "\n  base => 1\n"]),
        bin(filename:join(Tmp, binary_to_list(Base) ++ ".bt"))
    ),
    {_, []} = eval([Base, " subclass: ", N, "\n  field: x = 2"]),
    ?assertMatch({1, _}, eval([N, " new base"])),
    Set = seqs(N) ++ seqs(Base),
    ?assertEqual(3, length(Set)),
    ?assertEqual({ok, #{reverted => length(Set), left => []}}, revert_set(Set)),
    ?assertEqual([], pending(N) ++ pending(Base)),
    ?assertEqual(read(Path), bin(beamtalk_workspace_meta:get_class_source(N))),
    ?assertNot(beamtalk_runtime_api:class_exists(binary_to_atom(Base))).

%% The earlier `m' compiles only once the superclass has its field back, which comes after
%% the first try, in which `k' is undone.
set_with_an_inherited_field(#{name := N, tmp := Tmp} = Ctx) ->
    Base = <<N/binary, "Base">>,
    _ = load(#{name => Base, tmp => Tmp}, ["Value subclass: ", Base, "\n  field: y = 2\n"]),
    Path = load(Ctx, [Base, " subclass: ", N, "\n\n  m => self.y\n\n  k => 1\n"]),
    {_, _} = eval(["Value subclass: ", Base, "\n  field: z = 3"]),
    ok = method(N, <<"m">>, <<"m => 0">>),
    ok = method(N, <<"k">>, <<"k => 0">>),
    Set = seqs(N) ++ seqs(Base),
    ?assertEqual(3, length(Set)),
    ?assertEqual({ok, #{reverted => 3, left => []}}, revert_set(Set)),
    ?assertMatch({2, _}, eval([N, " new m"])),
    ?assertEqual(lines(read(Path)), lines(beamtalk_workspace_meta:get_class_source(N))).

%% Taking a method out and putting it back moves methods and blank lines.
lines(Text) ->
    lists:sort([L || L <- binary:split(bin(Text), <<"\n">>, [global]), L =/= <<>>]).

set_not_flushable(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  one => 1\n\n  field: b = 2\n\n  b => self.b\n"]),
    {_, [_]} = eval(["Value subclass: ", N, "\n  field: b = 3"]),
    [Mine] = seqs(N),
    {_, [_]} = eval(["Value subclass: ", N, "\n  field: b = 4"]),
    {_, [_]} = eval(["Value subclass: ", N, "\n  field: b = 5"]),
    ?assertEqual({ok, #{reverted => 2, left => []}}, revert_set(seqs(N) -- [Mine])),
    ?assertMatch({3, _}, eval([N, " new b"])),
    ?assertEqual([Mine], seqs(N)).

%% A definition typed without the class comment keeps the one there is.
set_with_comment(#{name := N} = Ctx) ->
    Text = ["/// Old.\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS],
    Path = load(Ctx, Text),
    {_, []} = eval(["/// New.\nValue subclass: ", N, "\n  field: x = 1"]),
    ?assertEqual({ok, #{reverted => 1, left => []}}, revert_set(seqs(N))),
    ?assertEqual(read(Path), bin(beamtalk_workspace_meta:get_class_source(N))),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    {_, []} = eval(["/// New.\nValue subclass: ", N, "\n  field: x = 2"]),
    ?assertEqual({ok, #{reverted => 2, left => []}}, revert_set(seqs(N))),
    ?assertEqual(read(Path), bin(beamtalk_workspace_meta:get_class_source(N))).

%% The comment goes with the edit that added it.
set_adds_a_comment(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    [Mine] = seqs(N),
    Before = bin(beamtalk_workspace_meta:get_class_source(N)),
    {_, []} = eval(["/// New.\nValue subclass: ", N, "\n  field: x = 2"]),
    ?assertEqual({ok, #{reverted => 1, left => []}}, revert_set(seqs(N) -- [Mine])),
    ?assertEqual(Before, bin(beamtalk_workspace_meta:get_class_source(N))),
    ?assertEqual([Mine], seqs(N)).

set_with_replacement(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    {_, _} = eval(["Value subclass: ", N, "\n  only => 7"]),
    ?assertEqual({ok, #{reverted => 2, left => []}}, revert_set(seqs(N))),
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertEqual(
        list_to_binary(Path), beamtalk_repl_loader_changelog_entries:class_source_file(N)
    ),
    ?assertEqual([], pending(N)).

%% The header changed, a whole new text evaluated, the file loaded, the header changed
%% again: undoing that goes back to the file's header.
set_with_header_from_before_the_load(#{name := N} = Ctx) ->
    Text = ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS],
    Path = load(Ctx, Text),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    {_, _} = eval(["Value subclass: ", N, "\n  only => 7"]),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    Older = seqs(N),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 5"]),
    ?assertEqual({ok, #{reverted => 1, left => []}}, revert_set(seqs(N) -- Older)),
    ?assertMatch({42, _}, eval([N, " new double"])).

revert_set(Seqs) -> beamtalk_workspace_revert_set:revert_entries(Seqs).

seqs(Name) -> lists:sort([beamtalk_workspace_changelog:entry_seq(E) || E <- pending(Name)]).

method(Name, Selector, Source) ->
    {ok, _} = beamtalk_repl_eval:compile_method(
        Name, Selector, Source, durable, <<"t">>, human, instance
    ),
    ok.

body(Entry) ->
    {ok, Text} = beamtalk_workspace_changelog:read_source_body(Entry),
    Text.

%% Run `Funs` in a process each, queued in this order behind an edit that ends only
%% when all of them wait. Answers their results.
in_order(Funs) ->
    Test = self(),
    {ok, Executor} = beamtalk_workspace_edit_executor:start_link(),
    spawn_link(fun() ->
        beamtalk_workspace_edit_executor:run(#{keys => [<<"Blocker">>]}, fun() ->
            Test ! {blocking, self()},
            receive
                go -> ok
            end
        end)
    end),
    Job =
        receive
            {blocking, Pid} -> Pid
        end,
    Waiting = lists:map(
        fun({Count, Fun}) ->
            Ref = make_ref(),
            spawn_link(fun() -> Test ! {Ref, Fun()} end),
            ok = beamtalk_test_wait:until(fun() ->
                length(beamtalk_workspace_edit_executor:queued()) =:= Count
            end),
            Ref
        end,
        lists:enumerate(Funs)
    ),
    Job ! go,
    Results = [
        receive
            {Ref, Result} -> Result
        end
     || Ref <- Waiting
    ],
    beamtalk_test_proc:stop(Executor),
    Results.

changes_view(#{name := N} = Ctx) ->
    Source = ["/// Doc.\nValue subclass: ", N, "\n  field: x = 21"],
    _ = load(Ctx, [Source, "\n" ?METHODS]),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 1"]),
    ?assertMatch(#{clean := false, diff := <<_/binary>>}, last_change(N)),
    {_, []} = eval(["Value subclass: ", N, "\n  field: x = 21"]),
    ?assertMatch(#{clean := true, diff := nil}, last_change(N)).

trace_mode(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    Text = bin(["Value subclass: ", N, "\n  field: x = 1"]),
    Answer = <<N/binary, " redefined, 2 methods kept">>,
    ?assertMatch(
        {ok, [{Text, Answer}], _, _, _},
        beamtalk_repl_eval:do_eval_trace(binary_to_list(Text), beamtalk_repl_state:new())
    ).

%% BT-6981.
then_expressions(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {Value, [Kept]} = eval([
        "Value subclass: ", N, "\n  field: x = 4\n\n// Then.\np := ", N, " new.\np double"
    ]),
    ?assertEqual(8, Value),
    ?assertEqual(<<N/binary, " redefined, 2 methods kept">>, Kept),
    ?assertEqual(1, flushed()),
    ?assertEqual(bin(["Value subclass: ", N, "\n  field: x = 4\n" ?METHODS]), read(Path)).

then_an_error(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    Definition = ["Value subclass: ", N, "\n  field: x = 4\n\n"],
    Eval = fun(Text) ->
        beamtalk_repl_eval:do_eval(binary_to_list(bin(Text)), beamtalk_repl_state:new())
    end,
    %% The class is changed, so the error says so.
    {error, _, _, [Kept | _], _} = Eval([Definition, N, " new nope"]),
    ?assertEqual(<<N/binary, " redefined, 2 methods kept">>, Kept),
    ?assertMatch({4, _}, eval([N, " new x"])),
    %% A refused definition runs nothing after it.
    {error, _, _, [], _} = Eval(["Value subclass: ", N, "\n\nnil foo"]),
    ?assertMatch({4, _}, eval([N, " new x"])).

trace_then_expressions(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    Definition = bin(["Value subclass: ", N, "\n  field: x = 4\n"]),
    Text = bin([Definition, "1 + 1.\n", N, " new double"]),
    {ok, Steps, _, _, _} =
        beamtalk_repl_eval:do_eval_trace(binary_to_list(Text), beamtalk_repl_state:new()),
    ?assertMatch([{Definition, <<_/binary>>}, {_, 2}, {_, 8}], Steps).

%% Refused for a class with a file, for one without and for a new one, for the other
%% kinds of definition, and between a class and a method of it. No part takes effect.
expression_first(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, _} = eval(["Value subclass: ", N, "Bare\n  one => 1"]),
    WithFile = ["Value subclass: ", N, "\n  field: x = 4"],
    New = ["Value subclass: ", N, "New\n  field: x = 4"],
    Protocol = ["Protocol define: ", N, "Named\n  name -> String"],
    Expression = "\n\n1 + 1.\n\n",
    lists:foreach(
        fun(Text) -> refused(Text, "cannot come before a definition") end,
        [
            [Expression, WithFile],
            [Expression, "Value subclass: ", N, "Bare\n  field: x = 4"],
            [Expression, New],
            [Expression, N, " >> double => 0"],
            [Expression, Protocol],
            [WithFile, Expression, N, " >> double => 0"],
            [New, Expression, N, "New >> double => 0"],
            [New, Expression, N, "New class >> double => 0"]
        ]
    ),
    nothing_changed(N).

%% Only a class definition has the expressions after it run.
expression_after_another_definition(#{name := N} = Ctx) ->
    _ = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    {_, _} = eval(["Value subclass: ", N, "Bare\n  one => 1"]),
    lists:foreach(
        fun(Text) -> refused(Text, "cannot follow a protocol or method definition") end,
        [
            ["Protocol define: ", N, "Named\n  name -> String\n\n1 + 1"],
            [N, " >> double => 0\n\n1 + 1"]
        ]
    ),
    nothing_changed(N).

refused(Text, Expected) ->
    [
        begin
            {error, Error, _, _, _} =
                beamtalk_repl_eval:Eval(binary_to_list(bin(Text)), beamtalk_repl_state:new()),
            #beamtalk_error{kind = compile_error, message = Message, hint = Hint} = Error,
            ?assertNotEqual({Text, nomatch}, {Text, string:find(text(Message), Expected)}),
            ?assertNotEqual({Text, nomatch}, {Text, string:find(text(Hint), "on its own first")})
        end
     || Eval <- [do_eval, do_eval_trace]
    ].

nothing_changed(N) ->
    ?assertMatch({42, _}, eval([N, " new double"])),
    ?assertMatch({1, _}, eval([N, "Bare new one"])),
    ?assertMatch({error, _}, eval([N, "New new"])),
    ?assertMatch({error, _}, eval([N, "Named requiredMethods"])).

%% The refusal is about evaluated texts. A file loads as before, also into a class that
%% is there.
expression_first_in_a_file(#{name := N} = Ctx) ->
    Source = ["1 + 1.\nValue subclass: ", N, "\n  field: x = 21\n" ?METHODS],
    _ = load(Ctx, Source),
    ?assertMatch({42, _}, eval([N, " new double"])),
    _ = load(Ctx, Source),
    ?assertMatch({42, _}, eval([N, " new double"])).

%% `p` keeps its value, for one statement as for several, and an awaited one too.
assignment_after_a_new_class(#{name := N}) ->
    [
        begin
            Text = bin(["Value subclass: ", N, "\n  one => 1\n\n", Statements]),
            {ok, Answer, _, _, State} =
                beamtalk_repl_eval:do_eval(binary_to_list(Text), beamtalk_repl_state:new()),
            ?assertEqual({Statements, Expected}, {Statements, Answer}),
            ?assertMatch({ok, 1, _, _, _}, beamtalk_repl_eval:do_eval("p", State))
        end
     || {Statements, Expected} <- [
            {["p := ", N, " new one"], 1},
            {["p := ", N, " new one.\np + 1"], 2},
            {["2 + 2.\np := ", N, " new one"], 1}
        ]
    ].

text({beamtalk_string, Text}) -> Text;
text(Text) when is_binary(Text) -> Text.

without_a_file(#{name := N}) ->
    {N, _} = eval(["Value subclass: ", N, "\n  one => 1"]),
    ?assertMatch({N, _}, eval(["Value subclass: ", N, "\n  field: x = 1"])),
    ?assertMatch({error, _}, eval([N, " new one"])).

%%====================================================================
%% Helpers
%%====================================================================

%% Write `Source` as the class's file and load it as `:load` does.
whole_class(#{name := N} = Ctx) ->
    Path = load(Ctx, ["Value subclass: ", N, "\n  field: x = 21\n" ?METHODS]),
    Whole = ["Value subclass: ", N, "\n  field: x = 1\n\n  x => self.x\n"],
    {_, [Warning]} = eval(Whole),
    ?assertMatch({_, _}, binary:match(Warning, bin(["replaced the whole class ", N]))),
    ?assertMatch({_, _}, binary:match(Warning, list_to_binary(Path))),
    %% The class has no file now, so there is nothing to lose the second time.
    ?assertMatch({_, []}, eval(Whole)).

load(#{tmp := Tmp, name := Name}, Source) ->
    Path = filename:join(Tmp, binary_to_list(Name) ++ ".bt"),
    ok = file:write_file(Path, bin(Source)),
    ?assertEqual(
        ok,
        element(
            1,
            beamtalk_repl_loader:handle_load(
                Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
            )
        )
    ),
    Path.

%% Without the session state, which would drown a failure's report.
eval(Text) ->
    case beamtalk_repl_eval:do_eval(binary_to_list(bin(Text)), beamtalk_repl_state:new()) of
        {ok, Value, _Output, Warnings, _State} -> {Value, Warnings};
        {error, Reason, _Output, _Warnings, _State} -> {error, Reason}
    end.

browse(Name) ->
    {value, Value} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-class-definition">>, #{<<"class">> => Name}, undefined, self()
    ),
    Value.

comment(Name, Comment, Version) ->
    beamtalk_repl_ops_edit:handle_term(
        <<"save-class-comment">>,
        #{
            <<"class">> => Name,
            <<"comment">> => Comment,
            <<"base_version">> => Version,
            <<"author">> => <<"bot">>,
            <<"author_kind">> => <<"agent">>
        },
        undefined,
        self()
    ).

revert(Name) ->
    beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>).

pending(Name) ->
    [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= Name
    ].

last_change(Name) ->
    Class = binary_to_existing_atom(Name),
    lists:last([
        C
     || #{className := N} = C <- beamtalk_workspace_changelog_views:change_entries(), N =:= Class
    ]).

reason(Name) ->
    [Entry] = pending(Name),
    beamtalk_workspace_changelog:entry_not_flushable_reason(Entry).

flushed() ->
    {ok, #{flushed := Flushed, conflicts := []}} = beamtalk_workspace_flush:flush(),
    Flushed.

read(Path) ->
    {ok, Source} = file:read_file(Path),
    Source.

bin(Text) ->
    unicode:characters_to_binary(Text).
