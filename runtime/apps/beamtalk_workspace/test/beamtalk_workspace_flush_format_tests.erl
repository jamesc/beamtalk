%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_format_tests).

-moduledoc """
What is saved passes `beamtalk fmt` (BT-7486).

Each case edits a class of a project through the operations that the IDE, MCP and the
language server send, flushes, and runs the real `beamtalk fmt-check` on the project, whose
`[format] line-length` is not the default. A file that was formatted before still is; in one
that was not, only the edit changes.
""".

-include_lib("eunit/include/eunit.hrl").
-import(beamtalk_workspace_flush_test_helpers, [eval/1, load/2, with_failing/4]).

-define(LINE_LENGTH, "60").

format_test_() ->
    beamtalk_workspace_flush_test_helpers:fixture([
        fun new_classes/1,
        fun method_edits/1,
        fun definitions/1,
        fun renames/1,
        fun every_kind_at_once/1,
        fun unformatted_files/1,
        fun refused_texts/1,
        fun answers/1,
        fun lint_findings/1,
        fun evaluated_classes/1,
        fun names_in_use/1,
        fun written_and_not_marked/1
    ]).

%%====================================================================
%% A new class
%%====================================================================

new_classes(Ctx) ->
    [
        {"a new class that is typed badly", fun() ->
            {Class, Path} = new(Ctx, "New", badly_typed()),
            flush(),
            ?assertEqual(laid_out(Class), read(Path)),
            ?assertEqual(clean, fmt_check(Ctx))
        end},
        {"the class, its pending change and the file have one text", fun() ->
            {Class, Path} = new(Ctx, "Same", badly_typed()),
            Laid = laid_out(Class),
            [Entry] = beamtalk_workspace_changelog:active_entries(),
            ?assertEqual({ok, Laid}, beamtalk_workspace_changelog:read_source_body(Entry)),
            ?assertEqual(
                Laid,
                unicode:characters_to_binary(
                    beamtalk_workspace_class_source:find(list_to_binary(Class))
                )
            ),
            flush(),
            ?assertEqual(Laid, read(Path))
        end},
        {"later edits fit the text as it was laid out", fun() ->
            {Class, Path} = new(Ctx, "Later", badly_typed()),
            save(Class, "two", "two=>22"),
            save(Class, "four", "four=>4"),
            remove(Class, one),
            definition(Class, "field: size::Integer=5\n field: more=6"),
            flush(),
            ?assertEqual(clean, fmt_check(Ctx)),
            ?assertEqual(
                bin([
                    "// Before.\n",
                    "/// Counts.\n",
                    "Value subclass: ",
                    Class,
                    "\n",
                    "  field: size :: Integer = 5\n",
                    "  field: more = 6\n\n",
                    long_method(),
                    "\n",
                    "  // Two.\n",
                    "  two => 22\n\n",
                    "  four => 4\n"
                ]),
                read(Path)
            ),
            ?assertEqual({22, 5}, {eval([Class, " new two"]), eval([Class, " new size"])})
        end},
        {"the class is saved before its edits", fun() ->
            {Class, _Path} = new(Ctx, "First", badly_typed()),
            save(Class, "two", "two=>22"),
            {ok, #{flushed := 1, conflicts := []}} = beamtalk_workspace_flush:flush('new-class'),
            ?assertEqual(clean, fmt_check(Ctx)),
            flush(),
            ?assertEqual(clean, fmt_check(Ctx))
        end},
        {"a class that uses the old name of a renamed one", fun() ->
            {Old, _} = file(Ctx, "Named", ["\n  one => 1\n"]),
            New = Old ++ "WithAMuchLongerNameThanBefore",
            rename_class(Old, New),
            _ = new(Ctx, "Uses", fun(Class) ->
                ["Value subclass: ", Class, "\n  field: a :: ", Old, " | Nil = nil\n"]
            end),
            flush(),
            ?assertEqual(clean, fmt_check(Ctx))
        end},
        {"a syntax error says the line that was typed", fun() ->
            #{unique := U} = Ctx,
            Class = "FormatError" ++ U,
            Source = bin(["\n\n\nValue subclass: ", Class, "\n one => ((1\n"]),
            {error, Error} = op(<<"save-class">>, #{
                <<"source">> => Source, <<"path">> => bin(path(Ctx, Class))
            }),
            ?assertMatch(<<"Line 6: ", _/binary>>, bin(beamtalk_error:format(Error)))
        end}
    ].

badly_typed() ->
    fun(Class) ->
        [
            "// Before.\n/// Counts.\nValue subclass: ",
            Class,
            "\n\n\n    field: size::Integer=1\n\n\n",
            "    long: first with: second=>first printString ++ second printString ++ "
            "first printString\n",
            "    one=>1   // why\n\n\n\n",
            "    // Two.\n    two=>\n          2"
        ]
    end.

laid_out(Class) ->
    bin([
        "// Before.\n/// Counts.\nValue subclass: ",
        Class,
        "\n  field: size :: Integer = 1\n\n",
        long_method(),
        "\n  one => 1  // why\n\n",
        "  // Two.\n  two => 2\n"
    ]).

long_method() ->
    "  long: first with: second =>\n"
    "    first printString ++ second printString\n"
    "      ++ first printString\n".

%%====================================================================
%% Methods
%%====================================================================

method_edits(Ctx) ->
    Three = "\n  one => 1\n\n  two => 2\n\n  three => 3\n",
    [
        {Name, fun() ->
            {Class, Path} = file(Ctx, "Edit", Members),
            ?assertEqual(clean, fmt_check(Ctx)),
            Edit(Class),
            flush(),
            ?assertEqual(header(Class, Expected), read(Path)),
            ?assertEqual(clean, fmt_check(Ctx))
        end}
     || {Name, Members, Edit, Expected} <- [
            {"several methods of one file", Three,
                fun(C) ->
                    save(C, "one", "one=>11"),
                    save(C, "three", "three=>   33"),
                    save(C, "two", "two=>\n\n\n 22")
                end,
                "\n  one => 11\n\n  two => 22\n\n  three => 33\n"},
            {"a long line in a changed method", Three,
                fun(C) ->
                    save(
                        C, "two", "two => self one printString ++ self three printString ++ \"!!\""
                    )
                end,
                "\n  one => 1\n\n"
                "  two =>\n"
                "    self one printString ++ self three printString ++ \"!!\"\n\n"
                "  three => 3\n"},
            {"one method saved and another later", Three,
                fun(C) ->
                    save(C, "three", "three=>33"),
                    save(C, "one", "one=>self two + 1111"),
                    {ok, #{conflicts := []}} =
                        beamtalk_workspace_flush:flush_method(bin(C), <<"one">>, false)
                end,
                "\n  one => self two + 1111\n\n  two => 2\n\n  three => 33\n"},
            {"a class method saved and an instance method later", Three,
                fun(C) ->
                    save(C, "three", "three=>33"),
                    {value, _} = op(<<"save-method">>, #{
                        <<"class">> => bin(C),
                        <<"selector">> => <<"make">>,
                        <<"side">> => <<"class">>,
                        <<"source">> => <<"class make=>4">>
                    }),
                    {ok, #{conflicts := []}} =
                        beamtalk_workspace_flush:flush_method(bin(C), <<"make">>, false),
                    ?assertEqual(clean, fmt_check(Ctx))
                end,
                "\n  class make => 4\n\n  one => 1\n\n  two => 2\n\n  three => 33\n"},
            {"methods added at the end", Three,
                fun(C) ->
                    save(C, "four", "four=>4"),
                    save(C, "five", "/// Five.\nfive=>5")
                end,
                [Three, "\n  four => 4\n\n  /// Five.\n  five => 5\n"]},
            {"the first method", "  field: a = 1\n", fun(C) -> save(C, "one", "one=>1") end,
                "  field: a = 1\n\n  one => 1\n"},
            {"the first method of a class without fields", "",
                fun(C) -> save(C, "one", "one=>1") end, "\n  one => 1\n"},
            {"the first method taken out", Three, fun(C) -> remove(C, one) end,
                "\n  two => 2\n\n  three => 3\n"},
            {"a method in the middle taken out", Three, fun(C) -> remove(C, two) end,
                "\n  one => 1\n\n  three => 3\n"},
            {"the last method taken out", Three, fun(C) -> remove(C, three) end,
                "\n  one => 1\n\n  two => 2\n"},
            {"the only method taken out", "\n  one => 1\n", fun(C) -> remove(C, one) end, ""}
        ]
    ] ++
        [
            {"a method in the form `Class >> selector`", fun() ->
                {Class, Path} = file(Ctx, "Extended", ["\n  one => 1\n\nCLASS >> two => 2\n"]),
                ?assertEqual(clean, fmt_check(Ctx)),
                save(Class, "two", "two=>\n\n   22"),
                save(Class, "three", "three=>3"),
                flush(),
                ?assertEqual(
                    header(Class, [
                        "\n  one => 1\n\n  three => 3\n\n", Class, " >> two => 22\n"
                    ]),
                    read(Path)
                ),
                ?assertEqual(clean, fmt_check(Ctx))
            end},
            {"a file with CRLF line endings", fun() ->
                {Class, Path} = file(Ctx, "Crlf", ["\n  one => 1\n\n  two => 2\n"], fun(Text) ->
                    binary:replace(Text, <<"\n">>, <<"\r\n">>, [global])
                end),
                ?assertEqual(clean, fmt_check(Ctx)),
                save(Class, "one", "one=>\n // why\n 11"),
                save(Class, "three", "three=>3"),
                flush(),
                ?assertEqual(clean, fmt_check(Ctx)),
                ?assertEqual(nomatch, re:run(read(Path), "[^\r]\n"))
            end}
        ].

%%====================================================================
%% The definition of a class
%%====================================================================

definitions(Ctx) ->
    Long = "field: names::List(String)=#(\"first\",\"second\",\"third\",\"fourth\")",
    LongLaidOut =
        "  field: names :: List(String) = #(\n"
        "    \"first\", \"second\", \"third\", \"fourth\"\n"
        "  )\n",
    [
        {Name, fun() ->
            {Class, Path} = file(Ctx, "Def", Members),
            ?assertEqual(clean, fmt_check(Ctx)),
            Edit(Class),
            flush(),
            ?assertEqual(clean, fmt_check(Ctx)),
            ?assertEqual(header(Class, Expected), read(Path)),
            %% The next one is written too: the class knows its definition in the file.
            definition(Class, "field: last=9"),
            flush(),
            ?assertEqual(clean, fmt_check(Ctx)),
            ?assertNotEqual(nomatch, binary:match(read(Path), <<"  field: last = 9\n">>))
        end}
     || {Name, Members, Edit, Expected} <- [
            {"a field added", "  field: a = 1\n\n  one => 1\n",
                fun(C) -> definition(C, "    field: a=1\n    field: b::Integer=2") end,
                "  field: a = 1\n  field: b :: Integer = 2\n\n  one => 1\n"},
            {"the first field", "\n  one => 1\n", fun(C) -> definition(C, "field: a=1") end,
                "  field: a = 1\n\n  one => 1\n"},
            {"the fields taken out", "  field: a = 1\n\n  one => 1\n",
                fun(C) -> definition(C, "") end, "\n  one => 1\n"},
            {"a long default value", "\n  one => 1\n", fun(C) -> definition(C, Long) end, [
                LongLaidOut, "\n  one => 1\n"
            ]},
            {"a definition after a method", "\n  one => 1\n",
                fun(C) ->
                    save(C, "one", "one=>2"),
                    definition(C, "field: a=1")
                end,
                "  field: a = 1\n\n  one => 2\n"}
        ]
    ] ++
        [
            {"a class comment", fun() ->
                {Class, Path} = file(Ctx, "Comment", ["\n  one => 1\n"]),
                eval([
                    "///   A comment that is so long that it does not fit in a line of this project.\n",
                    "Value   subclass: ",
                    Class
                ]),
                flush(),
                ?assertEqual(
                    bin([
                        "///   A comment that is so long that it does not fit in a\n"
                        "///   line of this project.\nValue subclass: ",
                        Class,
                        "\n\n  one => 1\n"
                    ]),
                    read(Path)
                ),
                ?assertEqual(clean, fmt_check(Ctx))
            end}
        ].

%%====================================================================
%% Renames
%%====================================================================

renames(Ctx) ->
    [
        {Name, fun() ->
            {Class, _Path} = file(Ctx, "Rename", Members),
            ?assertEqual(clean, fmt_check(Ctx)),
            Edit(Class),
            flush(),
            ?assertEqual(clean, fmt_check(Ctx))
        end}
     || {Name, Members, Edit} <- [
            {"a longer selector", "\n  aa => 1\n\n  sum => self aa + self aa + self aa + self aa\n",
                fun(C) -> rename(C, aa, aLongerSelectorThanBefore) end},
            {"a shorter selector",
                "\n  aSelectorThatIsLong => 1\n\n"
                "  sum =>\n    self aSelectorThatIsLong + self aSelectorThatIsLong\n", fun(C) ->
                    rename(C, aSelectorThatIsLong, a)
                end},
            {"an edit after a rename", "\n  aa => 1\n\n  sum => self aa + self aa + self aa\n", fun(
                    C
                ) ->
                    rename(C, aa, aLongerSelectorThanBefore),
                    save(C, "aLongerSelectorThanBefore", "aLongerSelectorThanBefore=>2")
                end},
            {"an edit after a rename, saved later",
                "\n  aa => 1\n\n  sum => self aa + self aa + self aa\n", fun(C) ->
                    rename(C, aa, aLongerSelectorThanBefore),
                    save(C, "sum", "sum=>self aLongerSelectorThanBefore + 5"),
                    {ok, #{conflicts := []}} =
                        beamtalk_workspace_flush:flush('rename-method', true)
                end}
        ]
    ] ++
        [
            {"two renames of one method, saved one after the other", fun() ->
                {Class, Path} = file(Ctx, "Twice", [
                    "\n  aa => 1\n\n  bb => 2\n\n  sum => self aa + self bb\n"
                ]),
                rename(Class, aa, aLongerSelectorThanBefore),
                rename(Class, bb, anotherLongerSelector),
                Saved = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                    beamtalk_workspace_flush:flush_method(
                        bin(Class), <<"aLongerSelectorThanBefore">>, true
                    )
                end),
                ?assertMatch({{ok, #{conflicts := []}}, [_]}, Saved),
                {_, Warnings} = Saved,
                ?assert(says(Warnings, <<"another rename in this file is still pending">>)),
                flush(),
                ?assertNotEqual(
                    nomatch, binary:match(read(Path), <<"self anotherLongerSelector">>)
                ),
                ?assertEqual(3, eval([Class, " new sum"]))
            end},
            {"a longer class name", fun() ->
                {Class, _Path} = file(Ctx, "Thing", [
                    "  field: next :: CLASS | Nil = nil\n\n  class pair => CLASS new\n"
                ]),
                {User, _} = file(Ctx, "User", ["\n  one => ", Class, " new\n"]),
                ?assertEqual(clean, fmt_check(Ctx)),
                New = Class ++ "WithAMuchLongerName",
                rename_class(Class, New),
                flush(),
                ?assertEqual(clean, fmt_check(Ctx)),
                definition(New, "field: more=1"),
                save(User, "two", "two=>2"),
                flush(),
                ?assertEqual(clean, fmt_check(Ctx))
            end}
        ].

%%====================================================================
%% All of them
%%====================================================================

every_kind_at_once(Ctx) ->
    {"every kind of edit in one flush", fun() ->
        {Edited, _} = file(Ctx, "All", [
            "  field: a = 1\n\n  class make => 3\n\n  one => 1\n\n  two => 2\n\nCLASS >> ext => 4\n"
        ]),
        {Moved, _} = file(Ctx, "Moved", ["\n  class make => CLASS new\n"]),
        {Sender, _} = file(Ctx, "Sender", ["\n  aa => 1\n\n  sum => self aa + self aa\n"]),
        ?assertEqual(clean, fmt_check(Ctx)),
        {New, _} = new(Ctx, "Created", badly_typed()),
        save(New, "two", "two=>5"),
        save(Edited, "one", "one=>\n\n   11"),
        save(Edited, "added", "added=>6"),
        save(Edited, "ext", "ext=>7"),
        remove(Edited, two),
        eval(["/// New.\nValue subclass: ", Edited, "\n  field: a=1\n\n  field: b=2"]),
        rename_class(Moved, Moved ++ "WithAMuchLongerNameThanBefore"),
        rename(Sender, aa, aLongerSelectorThanBefore),
        flush(),
        ?assertEqual(clean, fmt_check(Ctx))
    end}.

%%====================================================================
%% A file that was not formatted
%%====================================================================

%% Nobody's diff gets lines that they did not edit.
unformatted_files(Ctx) ->
    [
        {Name, fun() ->
            {Class, Path} = file(Ctx, "Ugly", Members),
            ?assertNotEqual(clean, fmt_check(Ctx)),
            Edit(Class),
            flush(),
            ?assertEqual(header(Class, Expected), read(Path))
        end}
     || {Name, Members, Edit, Expected} <- [
            {"a changed method", "\n\n  one=>1\n\n\n  two=>2\n",
                fun(C) -> save(C, "two", "two=>3") end, "\n\n  one=>1\n\n\n  two => 3\n"},
            {"a new method", "\n\n  one=>1\n\n\n  two=>2\n",
                fun(C) -> save(C, "three", "three=>3") end,
                "\n\n  one=>1\n\n\n  two=>2\n\n  three => 3\n"},
            {"a removed method", "\n\n  one=>1\n\n\n  two=>2\n", fun(C) -> remove(C, one) end,
                "\n\n\n\n  two=>2\n"},
            {"a definition", "  field: a=1\n\n\n  one=>1\n",
                fun(C) -> definition(C, "field: a=2") end, "  field: a = 2\n\n\n  one=>1\n"},
            {"a rename", "\n\n  one=>1\n\n\n  two=>self one\n", fun(C) -> rename(C, one, uno) end,
                "\n\n  uno=>1\n\n\n  two=>self uno\n"},
            {"no line break at the end, the last method changed", "\n  one => 1\n\n  two => 2",
                fun(C) -> save(C, "two", "two=>3") end, "\n  one => 1\n\n  two => 3"},
            {"no line break at the end, a method added", "\n  one => 1",
                fun(C) -> save(C, "two", "two=>3") end, "\n  one => 1\n\n  two => 3\n"}
        ]
    ].

%%====================================================================
%% A text that the formatter refuses
%%====================================================================

%% `fmt` has no place for a comment inside an interpolation. The text is saved with it, and
%% the person is told.
refused_texts(Ctx) ->
    [
        {"a new class is saved as it was typed", fun() ->
            #{unique := U} = Ctx,
            Class = "FormatRefused" ++ U,
            Path = path(Ctx, Class),
            Typed = bin(["Value subclass: ", Class, "\n    one=>\n      \"a{1 // why\n}b\""]),
            {value, #{<<"warnings">> := Warnings}} = op(<<"save-class">>, #{
                <<"source">> => Typed, <<"path">> => bin(Path)
            }),
            ?assert(says(Warnings, <<"The new class is not laid out">>)),
            ?assert(says(Warnings, <<"// why">>)),
            flush(),
            ?assertEqual(Typed, read(Path)),
            ?assert(eval([Class, " new one =:= \"a1b\""]))
        end},
        {"a method is saved as it was typed, and stays so", fun() ->
            {Class, Path} = file(Ctx, "RefusedMethod", ["\n  one => 1\n\n  two => 2\n"]),
            {value, #{<<"warnings">> := Warnings}} = op(<<"save-method">>, #{
                <<"class">> => bin(Class),
                <<"selector">> => <<"one">>,
                <<"source">> => <<"one=>\n  \"a{1 // why\n}b\"">>
            }),
            ?assert(says(Warnings, <<"`one` is saved as you typed it">>)),
            ?assert(says(Warnings, <<"`// why`">>)),
            save(Class, "two", "two=>22"),
            One = "\n  one =>\n      \"a{1 // why\n    }b\"\n",
            Flushed = beamtalk_repl_ops_state:handle_term(<<"flush">>, #{}, undefined, self()),
            {value, #{<<"warnings">> := NotLaidOut}} = Flushed,
            ?assert(says(NotLaidOut, <<"// why">>)),
            ?assertEqual(header(Class, [One, "\n  two => 22\n"]), read(Path)),
            ?assert(eval([Class, " new one =:= \"a1b\""])),
            %% What a browser shows, and sends back when the method is saved again.
            ?assert(eval(["(", Class, " >> #one) source includesSubstring: \"// why\""])),
            save(Class, "three", "three=>3"),
            flush(),
            ?assertEqual(header(Class, [One, "\n  two => 22\n\n  three => 3\n"]), read(Path))
        end},
        {"another save keeps equal comments in the live class", fun() ->
            Refused = [
                ["\n  ", Name, " => \"a{1 // why\n    }b\"\n"]
             || Name <- ["one", "two"]
            ],
            {Class, Path} = file(Ctx, "RefusedTwice", Refused),
            save(Class, "three", "three=>3"),
            [
                ?assert(
                    eval(["(", Class, " >> #", Name, ") source includesSubstring: \"// why\""])
                )
             || Name <- ["one", "two"]
            ],
            flush(),
            ?assertEqual(header(Class, [Refused, "\n  three => 3\n"]), read(Path))
        end},
        {"a definition is saved as it was typed", fun() ->
            {Class, Path} = file(Ctx, "RefusedDefinition", ["\n  one => 1\n"]),
            Typed = ["Value   subclass: ", Class, "\nfield: a=\"a{1 // why\n}b\""],
            {ok, _, _, Warnings, _} = beamtalk_repl_eval:do_eval(
                lists:flatten(Typed), beamtalk_repl_state:new()
            ),
            ?assert(says(Warnings, <<"// why">>)),
            flush(),
            ?assertEqual(
                bin([
                    "Value   subclass: ", Class, "\n  field: a=\"a{1 // why\n  }b\"\n\n  one => 1\n"
                ]),
                read(Path)
            )
        end}
    ].

%%====================================================================
%% What a surface answers
%%====================================================================

%% The recorded text, when it is not the one that was sent: the next edit starts from it.
answers(Ctx) ->
    Save = fun(Class, Source) ->
        {value, Reply} = op(<<"save-method">>, #{
            <<"class">> => bin(Class), <<"selector">> => <<"one">>, <<"source">> => Source
        }),
        #{<<"version">> := Version} = Reply,
        ?assertEqual(
            Version, beamtalk_repl_ops_browse:method_version(bin(Class), instance, <<"one">>)
        ),
        maps:get(<<"source">>, Reply, as_sent)
    end,
    [
        {"a method", fun() ->
            {Class, _} = file(Ctx, "Answer", ["\n  one => 1\n"]),
            ?assertEqual(<<"one => 2">>, Save(Class, <<"one=>  2">>)),
            ?assertEqual(as_sent, Save(Class, <<"one => 3">>)),
            ?assertEqual(as_sent, Save(Class, <<"4">>)),
            %% The comment that the class has stays, so the text is another.
            ?assertEqual(as_sent, Save(Class, <<"/// One.\none => 5">>)),
            ?assertEqual(<<"/// One.\none => 6">>, Save(Class, <<"one => 6">>))
        end},
        {"a class", fun() ->
            #{unique := U} = Ctx,
            Class = "FormatAnswerNew" ++ U,
            {value, Reply} = op(<<"save-class">>, #{
                <<"source">> => bin((badly_typed())(Class)), <<"path">> => bin(path(Ctx, Class))
            }),
            ?assertEqual(laid_out(Class), maps:get(<<"source">>, Reply))
        end},
        {"a person who evaluates a method gets no note", fun() ->
            {Class, _} = file(Ctx, "AnswerEval", ["\n  one => 1\n"]),
            {ok, _, _, Warnings, _} = beamtalk_repl_eval:do_eval(
                Class ++ " >> one=>  2", beamtalk_repl_state:new()
            ),
            ?assertEqual([], Warnings)
        end}
    ].

%%====================================================================
%% What `beamtalk lint` finds in an edit (BT-7491)
%%====================================================================

lint_findings(Ctx) ->
    Parens = fun(Where) ->
        <<"Lint, line ", Where/binary, ": unnecessary parentheses\nHint: ">>
    end,
    Save = fun(Class, Source) ->
        {value, Reply} = op(<<"save-method">>, #{
            <<"class">> => bin(Class), <<"selector">> => <<"one">>, <<"source">> => Source
        }),
        maps:get(<<"lints">>, Reply, [])
    end,
    [
        {"only what the edit brought is named", fun() ->
            {Class, _} = file(Ctx, "Lint", ["\n  one => 1\n\n  two => (2)\n"]),
            [Finding] = Save(Class, <<"one =>\n  (1)">>),
            ?assertMatch({0, _}, binary:match(Finding, Parens(<<"1 of the method">>))),
            ?assertEqual(
                [<<"Lint: the method has 1 finding from before this edit.">>],
                Save(Class, <<"/// One.\none => (1)">>)
            ),
            ?assertEqual([], Save(Class, <<"one => 1">>)),
            flush()
        end},
        {"a new class", fun() ->
            #{unique := U} = Ctx,
            Class = "FormatLintNew" ++ U,
            {value, #{<<"lints">> := [Finding]}} = op(<<"save-class">>, #{
                <<"source">> => bin(["Value subclass: ", Class, "\n\n  one => (1)\n"]),
                <<"path">> => bin(path(Ctx, Class))
            }),
            ?assertMatch({0, _}, binary:match(Finding, Parens(<<"3 of the class">>))),
            flush()
        end},
        {"a renamed class is in its new file", fun() ->
            {Old, OldPath} = file(Ctx, "Moves", ["\n  one => 1\n"]),
            New = Old ++ "Now",
            rename_class(Old, New),
            save(New, "two", "two => 2"),
            NewPath = path(Ctx, New),
            Files = fun() ->
                {value, #{<<"files">> := Files}} = op(<<"unsaved-files">>, #{}),
                #{P => maps:remove(<<"path">>, F) || #{<<"path">> := P} = F <- Files}
            end,
            #{} = Planned = Files(),
            ?assertEqual(#{<<"source">> => null}, maps:get(bin(OldPath), Planned)),
            #{<<"source">> := Text} = maps:get(bin(NewPath), Planned),
            ?assertEqual([bin(OldPath), bin(NewPath)], maps:keys(Planned)),
            flush(),
            ?assertEqual({error, enoent}, file:read_file(OldPath)),
            ?assertEqual(Text, read(NewPath))
        end},
        {"the files as they would be written", fun() ->
            {Class, Path} = file(Ctx, "Unsaved", ["\n  one => 1\n"]),
            Text = fun() ->
                {value, #{<<"files">> := Files}} = op(<<"unsaved-files">>, #{}),
                [maps:remove(<<"path">>, F) || #{<<"path">> := P} = F <- Files, P =:= bin(Path)]
            end,
            ?assertEqual([], Text()),
            save(Class, "one", "one => 2"),
            Before = read(Path),
            [#{<<"source">> := Pending}] = Text(),
            ?assertEqual(Before, read(Path)),
            flush(),
            ?assertEqual(Pending, read(Path)),
            save(Class, "one", "one => 3"),
            ok = file:write_file(Path, [Before, "// By hand.\n"]),
            ?assertMatch([#{<<"error">> := _}], Text()),

            %% Nor does a flush delete a file that has other edits.
            {Gone, GonePath} = file(Ctx, "Gone", ["\n  one => 1\n"]),
            save(Gone, "one", "one => 2"),
            {value, _} = op(<<"remove-class">>, #{<<"class">> => bin(Gone)}),
            {value, #{<<"files">> := All}} = op(<<"unsaved-files">>, #{}),
            ?assertMatch(
                [_], [E || #{<<"path">> := P, <<"error">> := E} <- All, P =:= bin(GonePath)]
            )
        end},
        %% Last: a try stays in the list of changes.
        {"an agent that evaluates or tries a method gets them, a person doesn't", fun() ->
            {Class, _} = file(Ctx, "LintEval", ["\n  one => 1\n"]),
            Try = fun(Kind, Source) ->
                {ok, _, _, Notes} = op(<<"try-method">>, #{
                    <<"class">> => bin(Class),
                    <<"selector">> => <<"one">>,
                    <<"source">> => Source,
                    <<"author">> => <<"a">>,
                    <<"author_kind">> => Kind
                }),
                Notes
            end,
            ?assert(says(Try(<<"agent">>, <<"one => (2)">>), <<"unnecessary parentheses">>)),
            ?assertEqual([], Try(<<"human">>, <<"one => (3)">>)),
            {ok, _, _, Warnings, _} = beamtalk_repl_eval:do_eval(
                Class ++ " >> one => (4)", beamtalk_repl_state:new()
            ),
            ?assertEqual([], Warnings)
        end}
    ].

%% BT-7539: a class that an agent defines with `evaluate` has no file, so `lint` can't see it.
%% White-box: plants and clears the `'$beamtalk_author_kind'` process-dictionary stamp, which the submission of an input sets; it has no public setter.
evaluated_classes(#{unique := U}) ->
    Eval = fun(Kind, Code) ->
        put('$beamtalk_author_kind', Kind),
        try
            {ok, _, _, Warnings, _} = beamtalk_repl_eval:do_eval(
                lists:flatten(Code), beamtalk_repl_state:new()
            ),
            Texts = [bin(message(W)) || W <- Warnings],
            [T || T <- Texts, binary:match(T, <<"Lint">>) =/= nomatch]
        after
            erase('$beamtalk_author_kind')
        end
    end,
    Text = fun(Class, Body) -> ["Value subclass: ", Class, "\n\n  one => ", Body, "\n"] end,
    [
        {"an agent gets the findings of a class that it defines", fun() ->
            Class = "FormatEvalNew" ++ U,
            [Finding] = Eval(agent, Text(Class, "(1)")),
            ?assertMatch(
                {0, _},
                binary:match(Finding, <<"Lint, line 3 of the class: unnecessary parentheses">>)
            ),
            %% The class again, with the finding that it had.
            ?assertEqual(
                [<<"Lint: the class has 1 finding from before this edit.">>],
                Eval(agent, [Text(Class, "(1)"), "\n  two => 2\n"])
            ),
            ?assertEqual([], Eval(agent, Text(Class, "1")))
        end},
        {"also with expressions after the class", fun() ->
            Class = "FormatEvalMore" ++ U,
            ?assertMatch([_], Eval(agent, [Text(Class, "(1)"), "\n", Class, " new one\n"]))
        end},
        {"a person gets none", fun() ->
            ?assertEqual([], Eval(human, Text("FormatEvalHuman" ++ U, "(1)")))
        end}
    ].

%%====================================================================
%% A file name that something else uses (BT-7538)
%%====================================================================

%% A flush writes none of these. What `lint` checks must say so, not leave a class out.
names_in_use(Ctx) ->
    %% The file of `Class` is answered once, and `Says` is why it can't be written.
    Refused = fun(Path, Says) ->
        {value, #{<<"files">> := Files}} = op(<<"unsaved-files">>, #{}),
        [File] = [F || #{<<"path">> := P} = F <- Files, P =:= bin(Path)],
        ?assertMatch(#{<<"error">> := _}, File),
        ?assertNotEqual({File, nomatch}, {File, binary:match(maps:get(<<"error">>, File), Says)}),
        ?assertNot(is_map_key(<<"source">>, File)),
        {ok, #{flushed := 0, conflicts := [_ | _]}} =
            beamtalk_workspace_flush:flush_including_destructive()
    end,
    Remove = fun(Class) ->
        {value, _} = op(<<"remove-class">>, #{<<"class">> => bin(Class)})
    end,
    Removed = fun(RenamedLabel, RemovedLabel) ->
        {Gone, GonePath} = file(Ctx, RemovedLabel, ["\n  one => 1\n"]),
        {Class, _} = file(Ctx, RenamedLabel, ["\n  one => 2\n"]),
        Remove(Gone),
        rename_class(Class, Gone),
        Refused(GonePath, <<"Undo the removal of the class">>)
    end,
    each_alone([
        {"of a removed class, which sorts last", fun() -> Removed("NameA", "NameB") end},
        {"of a removed class, which sorts first", fun() -> Removed("NameB", "NameA") end},
        {"of a class that was renamed too", fun() ->
            {First, FirstPath} = file(Ctx, "NameFirst", ["\n  one => 1\n"]),
            {Second, _} = file(Ctx, "NameSecond", ["\n  one => 2\n"]),
            rename_class(First, First ++ "Now"),
            rename_class(Second, First),
            Refused(FirstPath, <<"two class renames">>)
        end},
        {"of a file that is on disk", fun() ->
            {Class, _} = file(Ctx, "NameOnDisk", ["\n  one => 1\n"]),
            New = Class ++ "Now",
            Path = path(Ctx, New),
            ok = file:write_file(Path, header(New, "\n  other => 1\n")),
            rename_class(Class, New),
            Refused(Path, <<"a file already exists at that path">>)
        end},
        {"of a new class whose file has appeared", fun() ->
            {Class, Path} = new(Ctx, "NameNew", badly_typed()),
            ok = file:write_file(Path, header(Class, "\n  other => 1\n")),
            Refused(Path, <<"already exists on disk">>),
            save(Class, "two", "two => 2"),
            Refused(Path, <<"already exists on disk">>)
        end}
    ]).

%%====================================================================
%% A rename that was written and not marked as flushed (BT-7515)
%%====================================================================

%% The longer name breaks a line, so the names after it are not where the lengths say.
%% The labels are short: a file with a line that is too long already would not be laid out.
written_and_not_marked(Ctx) ->
    Uses = fun(Name) ->
        ["\n  class make => ", Name, " new\n\n  one => 1\n\n  two => ", Name, " new one\n"]
    end,
    Senders = "\n  aa => 1\n\n  sum => self aa + self aa + self aa\n",
    RenameClass = fun(Label, UserLabel) ->
        {Class, _} = file(Ctx, Label, Uses("CLASS")),
        {_, UserPath} = file(Ctx, UserLabel, Uses(Class)),
        New = Class ++ "WithAMuchLongerNameThanBefore",
        rename_class(Class, New),
        {path(Ctx, New), UserPath}
    end,
    each_alone([
        {"a class and one that uses it", fun() ->
            {Path, UserPath} = RenameClass("WA", "WB"),
            unmarked(),
            Texts = [read(P) || P <- [Path, UserPath]],
            [?assertMatch({_, _}, binary:match(T, <<"=>\n    Format">>)) || T <- Texts],
            flush(),
            ?assertEqual(Texts, [read(P) || P <- [Path, UserPath]])
        end},
        {"a method", fun() ->
            {Class, Path} = file(Ctx, "WrittenMethod", Senders),
            rename(Class, aa, aaWithALongerNameThanItHad),
            unmarked(),
            Text = read(Path),
            ?assertMatch({_, _}, binary:match(Text, <<"sum =>\n">>)),
            flush(),
            ?assertEqual(Text, read(Path))
        end},
        {"a class with an edit after the rename", fun() ->
            {Path, _} = RenameClass("EA", "EB"),
            save(filename:basename(Path, ".bt"), "one", "one => 11"),
            unmarked(),
            Text = read(Path),
            flush(),
            ?assertEqual(Text, read(Path))
        end},
        {"a method with an edit after the rename", fun() ->
            {Class, Path} = file(Ctx, "WrittenEdit", Senders),
            rename(Class, aa, aaWithALongerNameThanItHad),
            save(Class, "sum", "sum => self aaWithALongerNameThanItHad + 1"),
            unmarked(),
            Text = read(Path),
            flush(),
            ?assertEqual(Text, read(Path))
        end},
        %% Nothing is written yet here: a sender that says what it will say in the end is no
        %% reason to leave out one of several renames, or the edit after one.
        {"not a sender whose renames end where they began", fun() ->
            {Class, Path} = file(Ctx, "Chain", "\n  aa => 1\n\n  sum => self aa\n"),
            Text = read(Path),
            rename(Class, aa, a),
            rename(Class, a, b),
            rename(Class, b, aa),
            flush(),
            ?assertEqual(Text, read(Path))
        end},
        {"not a sender that an edit gave its old text", fun() ->
            {Class, Path} = file(Ctx, "Reverted", "\n  aa => 1\n\n  sum => self aa\n"),
            rename(Class, aa, a),
            save(Class, "sum", "sum => self aa"),
            flush(),
            ?assertEqual(header(Class, "\n  a => 1\n\n  sum => self aa\n"), read(Path))
        end},
        {"a class file that somebody changed", fun() ->
            {Path, _} = RenameClass("CA", "CB"),
            unmarked(),
            changed(Path, <<"new one">>, <<"new two">>, <<"rename_target_mismatch">>)
        end},
        {"a user of the class that somebody changed", fun() ->
            {_, UserPath} = RenameClass("UA", "UB"),
            unmarked(),
            changed(UserPath, <<"new one">>, <<"new two">>, <<"external_edit">>)
        end},
        {"a sender that somebody changed", fun() ->
            {Class, Path} = file(Ctx, "ChangedSender", Senders),
            rename(Class, aa, aaWithALongerNameThanItHad),
            unmarked(),
            changed(
                Path,
                <<"self aaWithALongerNameThanItHad +">>,
                <<"self aaWithALongerNameThanItHad -">>,
                <<"external_edit">>
            )
        end}
    ]).

%% What such a test leaves pending would stop the flush of the next one.
each_alone(Tests) ->
    [
        {Name, fun() ->
            ok = beamtalk_workspace_changelog:clear(),
            Test()
        end}
     || {Name, Test} <- Tests
    ].

%% Flush, and fail to record it.
unmarked() ->
    {ok, #{conflicts := [#{reason := <<"flush_marker_failed">>} | _]}} =
        with_failing(beamtalk_workspace_changelog_log, rewrite_log, any, fun() ->
            beamtalk_workspace_flush:flush_including_destructive()
        end).

%% The file with `New` for the first `Old` is a conflict, and stays as it is.
changed(Path, Old, New, Reason) ->
    Changed = binary:replace(read(Path), Old, New),
    ?assertNotEqual(Changed, read(Path)),
    ok = file:write_file(Path, Changed),
    {ok, #{conflicts := Conflicts}} = beamtalk_workspace_flush:flush_including_destructive(),
    ?assertEqual([Reason], [R || #{reason := R} <- Conflicts]),
    ?assertEqual(Changed, read(Path)).

says(Warnings, Text) ->
    lists:any(fun(W) -> binary:match(bin(message(W)), Text) =/= nomatch end, Warnings).

message(#{message := Message}) -> Message;
message(#{<<"message">> := Message}) -> Message;
message(Message) -> Message.

%%====================================================================
%% The edits
%%====================================================================

%% A class that is not there yet, sent as a surface sends it.
new(Ctx, Label, Text) ->
    #{unique := U} = Ctx,
    Class = "Format" ++ Label ++ U,
    Path = path(Ctx, Class),
    {value, Reply} = op(<<"save-class">>, #{
        <<"source">> => bin(Text(Class)), <<"path">> => bin(Path)
    }),
    ?assertNot(is_map_key(<<"warnings">>, Reply)),
    {Class, Path}.

%% A class that was loaded from its file. `CLASS` stands for its name.
file(Ctx, Label, Members) ->
    file(Ctx, Label, Members, fun(Text) -> Text end).

file(#{unique := U} = Ctx, Label, Members, As) ->
    Class = "Format" ++ Label ++ U,
    Path = path(Ctx, Class),
    load(Path, As(header(Class, string:replace(lists:flatten(Members), "CLASS", Class, all)))),
    {Class, Path}.

header(Class, Members) ->
    bin(["Value subclass: ", Class, "\n", Members]).

path(#{project := Project}, Class) ->
    ok = file:write_file(
        filename:join(Project, "beamtalk.toml"),
        "[package]\nname = \"bt7486\"\nversion = \"0.1.0\"\n\n"
        "[format]\nline-length = "
        ?LINE_LENGTH
        "\n"
    ),
    ok = filelib:ensure_path(filename:join(Project, "src")),
    filename:join([Project, "src", Class ++ ".bt"]).

save(Class, Selector, Source) ->
    {value, _} = op(<<"save-method">>, #{
        <<"class">> => bin(Class), <<"selector">> => bin(Selector), <<"source">> => bin(Source)
    }),
    ok.

remove(Class, Selector) ->
    {value, _} = op(<<"remove-method">>, #{
        <<"class">> => bin(Class), <<"selector">> => atom_to_binary(Selector)
    }),
    ok.

rename(Class, Old, New) ->
    _ = beamtalk_workspace_flush_test_helpers:step(Class, instance, {rename, Old, New}, 0),
    ok.

rename_class(Class, New) ->
    _ = beamtalk_workspace_flush_test_helpers:rename_class(Class, New),
    ok.

definition(Class, Fields) ->
    _ = eval(["Value   subclass: ", Class, "\n", Fields]),
    ok.

op(Op, Params) ->
    {ok, #{handler := Handler}} = beamtalk_repl_op_table:lookup(Op),
    Handler:handle_term(Op, Params, undefined, self()).

flush() ->
    {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush_including_destructive(),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()).

%% What the command says about the project: `clean`, or its output.
fmt_check(#{project := Project}) ->
    {ok, Cli} = beamtalk_compiler_port:cli_binary(),
    {ok, Status, Out, Err} = beamtalk_exec_port:run(
        unicode:characters_to_binary(Cli),
        [<<"fmt-check">>, <<"src">>],
        #{dir => bin(Project), env => #{<<"NO_COLOR">> => <<"1">>}}
    ),
    case Status of
        0 -> clean;
        _ -> bin([Out, Err])
    end.

read(Path) ->
    {ok, Text} = file:read_file(Path),
    Text.

bin(Text) ->
    unicode:characters_to_binary(Text).
