%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_edit_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The code-editing ops (BT-5203): `save-method`, `save-class`, `revert-method`,
`reload-file`.

These are driven through `beamtalk_repl_ops:request/3`, the entry point
LiveView and MCP use, so this is the one runtime test of "save this method":
validation, install, ChangeLog recording and the structured error all happen
here, once, for every surface that calls the op.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

edit_ops_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"save-method installs a method the live image runs", fun save_method_installs/0},
        {"save-method with side class patches the class-side method", fun save_method_class_side/0},
        {"save-method rejects an unrecognised side", fun save_method_bad_side/0},
        {"save-method refuses an edit made from an out-of-date copy",
            fun save_method_refuses_stale_edit/0},
        {"save-method refuses a new method that someone else has added",
            fun save_method_refuses_taken_name/0},
        {"save-method takes an inherited class method as no method of the class",
            fun save_method_overrides_inherited_class_method/0},
        {"save-method refuses to replace a protocol's method that changed meanwhile",
            fun save_method_refuses_stale_protocol_edit/0},
        {"save-method with a base_version refuses a class that is not loaded",
            fun save_method_from_version_of_unknown_class/0},
        {"save-method rejects a base_version that is not a String",
            fun save_method_bad_base_version/0},
        {"save-method takes quotes, braces and backslashes as a value",
            fun save_method_special_characters/0},
        {"save-method stamps the ChangeLog entry with the given author",
            fun save_method_records_author/0},
        {"save-method reports a ChangeLog append failure as a warning",
            fun save_method_reports_changelog_warning/0},
        {"a single-method save and `>>` report the TestCase `// =>` warning (BT-6757)",
            fun single_method_edits_report_assertion_comment/0},
        {"save-class stamps the ChangeLog entry with the given author",
            fun save_class_records_author/0},
        {"save-class rejects a bad author_kind and leaves the caller unstamped",
            fun save_class_bad_author_kind/0},
        {"every save op caps an over-long author at 256 bytes", fun every_save_op_caps_author/0},
        {"every save op cuts a long multi-byte author on a character boundary",
            fun every_save_op_cuts_author_on_character_boundary/0},
        {"every save op refuses a non-String author",
            fun every_save_op_refuses_non_string_author/0},
        {"every save op reads a null author as absent",
            fun every_save_op_reads_null_author_as_absent/0},
        {"save-method answers an unknown class as the other ops do",
            fun save_method_unknown_class/0},
        {"save-method of a class without source says so", fun save_method_without_source/0},
        {"save-method rejects a bad author_kind", fun save_method_bad_author_kind/0},
        {"each op names the missing param in a structured error", fun missing_params/0},
        {"revert-method answers what the revert chokepoint answers", fun revert_undoes_save/0},
        {"revert-method with nothing to revert is a structured error",
            fun revert_nothing_to_revert/0},
        {"save-class refuses a path outside the project", fun save_class_bad_path/0},
        {"reload-file reloads a file's classes", fun reload_file_reloads/0},
        {"reload-file returns the warnings its reload queued (BT-5776)",
            fun reload_file_reports_warnings/0},
        {"save-class returns no warnings key when the ChangeLog append is clean",
            fun save_class_clean_has_no_warnings/0},
        {"collect_changelog_warnings returns the queue and cleans up after a raise",
            fun collect_changelog_warnings_returns_queued_and_cleans_up/0},
        {"revert-entries undoes a set and says what it left alone", fun revert_entries_op/0},
        {"revert-entries refuses anything but a list of numbers", fun revert_entries_bad_seqs/0},
        {"put-back-entries makes undone edits of methods again (BT-7507)", fun() ->
            with_workspace_callback(fun put_back_entries_op/0)
        end},
        {"put-back-entries keeps the question of an edit (BT-7507)", fun put_back_keeps_turn/0},
        {"put-back-entries brings an edit back with the try on top of it (BT-7507)", fun() ->
            with_workspace_callback(fun put_back_under_a_try/0)
        end},
        {"put-back-entries after two undos in a row (BT-7507)", fun put_back_after_two_undos/0},
        {"put-back-entries makes an edit undone by revert-method again (BT-7555)", fun() ->
            with_workspace_callback(fun put_back_one_undo/0)
        end},
        {"put-back-entries leaves alone what was undone by itself before (BT-7555)",
            fun put_back_leaves_what_was_undone_before/0},
        {"an edit that was put back can be undone with others (BT-7555)",
            fun put_back_one_undone_with_others/0},
        {"put-back-entries leaves a method alone that was edited since revert-method (BT-7555)",
            fun put_back_one_edited_since/0},
        {"put-back-entries takes no edit that is not undone (BT-7555)", fun put_back_not_undone/0},
        {"put-back-entries leaves alone what can't be read, and goes on (BT-7507)", fun() ->
            with_workspace_callback(fun put_back_unreadable/0)
        end},
        {"revert-method rejects an unrecognised side", fun revert_bad_side/0},
        {"reload-file refuses absolute, escaping and non-.bt paths", fun reload_file_bad_paths/0},
        {"reload-file of a missing file is a structured error", fun reload_file_missing/0},
        {"reload-file refuses a symlink out of the project",
            fun reload_file_refuses_symlink_out_of_project/0},
        {"an eval in a session started with an author records that author (BT-5805)",
            {timeout, 60, fun eval_in_authored_session_records_its_author/0}},
        {"an eval in a session started without an author records repl (BT-5805)",
            {timeout, 60, fun eval_in_plain_session_records_repl/0}},
        {"a session's author meta is bounded, and a non-String one dropped (BT-5805)",
            fun session_author_meta_is_bounded/0},
        {"a session's author is not shown by Session info (BT-5805)",
            {timeout, 60, fun session_info_hides_the_author/0}},
        {"the author context falls back to the session meta's author (BT-5805)",
            fun author_context_reads_session_meta/0},
        {"an actor a session's eval sends to records the session's author (BT-5842)",
            {timeout, 60, fun actor_edit_records_session_author/0}},
        {"a block a session's eval forks records the session's author (BT-5842)",
            {timeout, 60, fun forked_edit_records_session_author/0}},
        {"a compiled actor's handleInfo: after an authored message records repl (BT-5842)",
            {timeout, 60, fun handle_info_edit_after_authored_message_records_repl/0}},
        {"a continueWith: step keeps its message's author (BT-5842)",
            {timeout, 60, fun continuation_edit_records_session_author/0}},
        {"a compiled actor's terminate: after an authored stop records repl (BT-5842)",
            {timeout, 60, fun terminate_edit_after_authored_stop_records_repl/0}},
        {"an actor's initialize and its continueWith: steps record the spawner's author (BT-5856)",
            {timeout, 60, fun initialize_edit_records_spawning_session_author/0}},
        {"a remote spawn's initialize records the origin's session author (BT-5861)",
            {timeout, 60, fun remote_spawn_initialize_records_origin_author/0}}
    ]}.

setup() ->
    beamtalk_test_boot:compiler(),
    %% Boot the runtime and the real stdlib: the session tests eval `Session info`
    %% and the actor tests spawn stdlib-backed classes, so none of them can run
    %% unless the stdlib is loaded. Must not depend on an earlier suite having
    %% loaded it (BT-6369, as BT-6347).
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
    ok.

%%% Helpers

request(Op, Params) ->
    beamtalk_repl_ops:request(Op, Params, self()).

%% Define `Name` (an `Object subclass:` with `v => 1`) and record its source, the
%% way `Workspace load:` does for a file-backed class.
define_class(Name) ->
    Source = iolist_to_binary(["Value subclass: ", Name, "\n  v => 1"]),
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        binary_to_list(Source), beamtalk_repl_state:new()
    ),
    ok = beamtalk_workspace_meta:set_class_source(Name, binary_to_list(Source)),
    ok.

%% The value `Name new v` answers right now.
current_v(Name) ->
    Code = binary_to_list(iolist_to_binary([Name, " new v"])),
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(Code, beamtalk_repl_state:new()),
    Value.

%% The value `Name motto` (a class-side send) answers right now.
class_motto(Name) ->
    Code = binary_to_list(iolist_to_binary([Name, " motto"])),
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(Code, beamtalk_repl_state:new()),
    Value.

%%% Tests

save_method_installs() ->
    define_class(<<"EditOpsInstall">>),
    ?assertEqual(1, current_v(<<"EditOpsInstall">>)),
    ?assertMatch(
        {value, #{<<"class">> := <<"EditOpsInstall">>, <<"selector">> := <<"v">>}},
        request(<<"save-method">>, #{
            <<"class">> => <<"EditOpsInstall">>,
            <<"selector">> => <<"v">>,
            <<"source">> => <<"2">>
        })
    ),
    ?assertEqual(2, current_v(<<"EditOpsInstall">>)).

%% BT-5421: the IDE saves a class-side method as its full definition with
%% `side => class`. It used to compile onto the instance side, leaving the
%% class-side method unchanged.
save_method_class_side() ->
    Name = <<"EditOpsClassSide">>,
    Source = <<"Value subclass: EditOpsClassSide\n  class motto => 1">>,
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        binary_to_list(Source), beamtalk_repl_state:new()
    ),
    ok = beamtalk_workspace_meta:set_class_source(Name, binary_to_list(Source)),
    ?assertEqual(1, class_motto(Name)),
    ?assertMatch(
        {value, #{<<"class">> := Name, <<"selector">> := <<"motto">>}},
        request(<<"save-method">>, #{
            <<"class">> => Name,
            <<"selector">> => <<"motto">>,
            <<"source">> => <<"class motto => 2">>,
            <<"side">> => <<"class">>
        })
    ),
    ?assertEqual(2, class_motto(Name)),
    %% Without the side, a `class` header is refused rather than installed on
    %% the instance side.
    ?assertMatch(
        {error, #beamtalk_error{}},
        request(<<"save-method">>, #{
            <<"class">> => Name,
            <<"selector">> => <<"motto">>,
            <<"source">> => <<"class motto => 3">>
        })
    ),
    ?assertEqual(2, class_motto(Name)).

%% ADR 0169: two editors of one method. The second save names the version it
%% started from, which no longer runs, so it must not replace the first.
save_method_refuses_stale_edit() ->
    Name = <<"EditOpsStale">>,
    define_class(Name),
    Read = version(Name, <<"instance">>, <<"v">>),
    {value, #{<<"version">> := First, <<"replaced">> := Read}} =
        save_from(Name, <<"v">>, <<"v => 2">>, Read),
    ?assertEqual(First, version(Name, <<"instance">>, <<"v">>)),
    ?assertMatch(
        {error, #beamtalk_error{kind = stale_edit}},
        save_from(Name, <<"v">>, <<"v => 3">>, Read)
    ),
    ?assertEqual(2, current_v(Name)),
    %% From what runs now it is saved, and so is an edit that names no version.
    {value, #{<<"version">> := Third}} = save_from(Name, <<"v">>, <<"v => 3">>, First),
    ?assertMatch(
        {value, #{<<"replaced">> := Third}}, save_from(Name, <<"v">>, <<"v => 4">>, null)
    ),
    ?assertEqual(4, current_v(Name)).

save_method_refuses_taken_name() ->
    Name = <<"EditOpsTaken">>,
    define_class(Name),
    ?assertEqual(<<"none">>, version(Name, <<"instance">>, <<"editOpsFresh">>)),
    ?assertMatch(
        {value, #{<<"replaced">> := <<"none">>}},
        save_from(Name, <<"editOpsFresh">>, <<"8">>, <<"none">>)
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = stale_edit}},
        save_from(Name, <<"editOpsFresh">>, <<"9">>, <<"none">>)
    ).

save_method_overrides_inherited_class_method() ->
    Parent = <<"Object subclass: EditOpsMottoParent\n  class motto => 1">>,
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        binary_to_list(Parent), beamtalk_repl_state:new()
    ),
    Name = <<"EditOpsMottoChild">>,
    Source = <<"EditOpsMottoParent subclass: EditOpsMottoChild\n  v => 1">>,
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        binary_to_list(Source), beamtalk_repl_state:new()
    ),
    ok = beamtalk_workspace_meta:set_class_source(Name, binary_to_list(Source)),
    ?assertEqual(<<"none">>, version(Name, <<"class">>, <<"motto">>)),
    ?assertMatch(
        {value, _},
        request(<<"save-method">>, #{
            <<"class">> => Name,
            <<"selector">> => <<"motto">>,
            <<"source">> => <<"class motto => 2">>,
            <<"side">> => <<"class">>,
            <<"base_version">> => <<"none">>
        })
    ),
    ?assertEqual(2, class_motto(Name)).

%% A protocol provides methods from its source, not from a class of its own.
save_method_refuses_stale_protocol_edit() ->
    Name = <<"EditOpsProvider">>,
    Source = <<"Protocol define: EditOpsProvider\n  greet -> String => \"v0\"\n">>,
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        binary_to_list(Source), beamtalk_repl_state:new()
    ),
    #{module := Module} = beamtalk_protocol_registry:protocol_info(binary_to_atom(Name)),
    ok = beamtalk_repl_loader_support:track_protocol_source(
        #{protocols => [Name], module_name => Module}, binary_to_list(Source), undefined
    ),
    {value, #{<<"source">> := Text, <<"version">> := Read}} =
        request(<<"browse-method-source">>, #{
            <<"class">> => Name, <<"side">> => <<"instance">>, <<"selector">> => <<"greet">>
        }),
    ?assertEqual(<<"greet -> String => \"v0\"">>, Text),
    Greet = fun(N) -> <<"greet -> String => \"v", N, "\"">> end,
    {value, #{<<"version">> := First}} = save_from(Name, <<"greet">>, Greet($1), Read),
    ?assertEqual(First, version(Name, <<"instance">>, <<"greet">>)),
    ?assertMatch(
        {error, #beamtalk_error{kind = stale_edit}},
        save_from(Name, <<"greet">>, Greet($2), Read)
    ),
    %% BT-6902: a protocol's keyword method without its header says what to send.
    {error, #beamtalk_error{message = {beamtalk_string, NoHeader}}} = request(<<"save-method">>, #{
        <<"class">> => Name, <<"selector">> => <<"at:put:">>, <<"source">> => <<"self foo">>
    }),
    ?assertNotEqual(nomatch, binary:match(NoHeader, <<"at: arg1 put: arg2 => ...">>)),
    %% A new one, by two editors at once.
    New = <<"editOpsProvided">>,
    ?assertEqual(<<"none">>, version(Name, <<"instance">>, New)),
    ?assertMatch(
        {value, _}, save_from(Name, New, <<"editOpsProvided -> Integer => 1">>, <<"none">>)
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = stale_edit}},
        save_from(Name, New, <<"editOpsProvided -> Integer => 2">>, <<"none">>)
    ),
    ?assertMatch({value, _}, save_from(Name, <<"greet">>, Greet($3), First)),
    %% A failed lookup is not a method that is not there.
    ok = beamtalk_repl_loader_support:track_protocol_source(
        #{protocols => [Name], module_name => Module}, "Protocol define: Other\n", undefined
    ),
    ?assertEqual(null, version(Name, <<"instance">>, New)),
    ?assertMatch(
        {error, #beamtalk_error{kind = version_unreadable}},
        save_from(Name, New, <<"editOpsProvided -> Integer => 3">>, <<"none">>)
    ).

save_method_from_version_of_unknown_class() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}},
        save_from(<<"EditOpsNobody">>, <<"v">>, <<"v => 1">>, <<"none">>)
    ).

save_method_bad_base_version() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            save_from(<<"C">>, <<"v">>, <<"1">>, Bad)
        )
     || Bad <- [<<>>, 7]
    ].

version(Class, Side, Selector) ->
    {value, #{<<"version">> := Version}} = request(<<"browse-method-source">>, #{
        <<"class">> => Class, <<"side">> => Side, <<"selector">> => Selector
    }),
    Version.

save_from(Class, Selector, Source, BaseVersion) ->
    request(<<"save-method">>, #{
        <<"class">> => Class,
        <<"selector">> => Selector,
        <<"source">> => Source,
        <<"base_version">> => BaseVersion
    }).

save_method_bad_side() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(<<"save-method">>, #{
                <<"class">> => <<"C">>,
                <<"selector">> => <<"v">>,
                <<"source">> => <<"1">>,
                <<"side">> => Side
            })
        )
     || Side <- [<<"Class">>, <<>>, <<"meta">>]
    ].

save_method_special_characters() ->
    %% The body rides as a value, so nothing in it needs escaping: a quote, a
    %% brace and a backslash in a leading comment reach the compiler untouched.
    define_class(<<"EditOpsSpecial">>),
    Body = <<"// he said \"hi\" {x} \\ end\nv => 5">>,
    ?assertMatch(
        {value, #{<<"class">> := <<"EditOpsSpecial">>}},
        request(<<"save-method">>, #{
            <<"class">> => <<"EditOpsSpecial">>,
            <<"selector">> => <<"v">>,
            <<"source">> => Body
        })
    ),
    ?assertEqual(5, current_v(<<"EditOpsSpecial">>)).

save_method_records_author() ->
    %% Without author params the entry is a human REPL patch; with them it
    %% carries the caller's kind, the way LiveView / MCP identify themselves.
    define_class(<<"EditOpsAuthor">>),
    {value, _} = request(<<"save-method">>, #{
        <<"class">> => <<"EditOpsAuthor">>,
        <<"selector">> => <<"v">>,
        <<"source">> => <<"3">>,
        <<"author">> => <<"mcp">>,
        <<"author_kind">> => <<"agent">>
    }),
    {value, _} = request(<<"save-method">>, #{
        <<"class">> => <<"EditOpsAuthor">>,
        <<"selector">> => <<"v">>,
        <<"source">> => <<"4">>
    }),
    Kinds = [
        beamtalk_workspace_changelog:entry_author_kind(E)
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"EditOpsAuthor">>
    ],
    ?assertEqual([agent, human], lists:sort(Kinds)).

%% BT-5206: a ChangeLog append that fails for a patch that is already live is
%% returned as `warnings`, as `save-class` does, instead of being dropped. The
%% ChangeLog server is unregistered for the call, so the append exits `noproc`.
%% White-box: reads the `'$beamtalk_changelog_eval'` process-dictionary queue to check the warning is consumed; the queue is private to the changelog.
save_method_reports_changelog_warning() ->
    define_class(<<"EditOpsClogWarn">>),
    Clog = whereis(beamtalk_workspace_changelog),
    true = erlang:unregister(beamtalk_workspace_changelog),
    try
        {value, Value} = request(<<"save-method">>, #{
            <<"class">> => <<"EditOpsClogWarn">>,
            <<"selector">> => <<"v">>,
            <<"source">> => <<"5">>
        }),
        ?assertMatch(
            #{<<"class">> := <<"EditOpsClogWarn">>, <<"warnings">> := [_ | _]},
            Value
        ),
        [Warning | _] = maps:get(<<"warnings">>, Value),
        ?assertMatch(<<"The change is live", _/binary>>, Warning),
        %% The patch itself is live, and the process is left unmarked.
        ?assertEqual(5, current_v(<<"EditOpsClogWarn">>)),
        ?assertEqual(undefined, erlang:get('$beamtalk_changelog_eval'))
    after
        true = erlang:register(beamtalk_workspace_changelog, Clog)
    end.

%% BT-6757: both single-method paths report the compiler's warnings.
single_method_edits_report_assertion_comment() ->
    {ok, _, _, _, State} = beamtalk_repl_eval:do_eval(
        "TestCase subclass: EditOpsNoteTest\n  testA => 1", beamtalk_repl_state:new()
    ),
    {value, #{<<"warnings">> := Saved}} = request(<<"save-method">>, #{
        <<"class">> => <<"EditOpsNoteTest">>,
        <<"selector">> => <<"testA">>,
        <<"source">> => <<"testA => 1 // => 1">>
    }),
    ?assert(lists:any(fun is_assertion_comment_warning/1, Saved)),
    %% The hint, which says what to write instead, comes with it.
    ?assert(lists:any(fun(W) -> binary:match(W, <<"self assert:">>) =/= nomatch end, Saved)),
    {ok, _, _, Typed, _} = beamtalk_repl_eval:do_eval(
        "EditOpsNoteTest >> testB => 2 // => 2", State
    ),
    ?assert(
        lists:any(fun(#{message := M}) -> is_assertion_comment_warning(M) end, Typed)
    ).

is_assertion_comment_warning(Text) ->
    binary:match(Text, <<"not checked inside a TestCase method">>) =/= nomatch.

%% BT-5206: MCP stamps its saves `agent` (ADR 0082); `save-class` takes the same
%% `author` / `author_kind` params as `save-method`, so a new class is recorded
%% as the agent's too, and the stamp does not leak onto the calling process.
%% White-box: reads the `'$beamtalk_author'` / `'$beamtalk_author_kind'` process-dictionary stamp the op leaves; there is no public reader.
save_class_records_author() ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    Path = filename:join(Project, <<"EditOpsAuthorNew.bt">>),
    {value, _} = request(<<"save-class">>, #{
        <<"source">> => <<"Value subclass: EditOpsAuthorNew">>,
        <<"path">> => Path,
        <<"author">> => <<"mcp:save_class">>,
        <<"author_kind">> => <<"agent">>
    }),
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"EditOpsAuthorNew">>
    ],
    ?assertEqual(agent, beamtalk_workspace_changelog:entry_author_kind(Entry)),
    ?assertEqual(undefined, erlang:get('$beamtalk_author_kind')),
    ?assertEqual(undefined, erlang:get('$beamtalk_author')),
    %% Without the params the caller's own (human) author is recorded.
    Path2 = filename:join(Project, <<"EditOpsHumanNew.bt">>),
    {value, _} = request(<<"save-class">>, #{
        <<"source">> => <<"Value subclass: EditOpsHumanNew">>,
        <<"path">> => Path2
    }),
    [Human] = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= <<"EditOpsHumanNew">>
    ],
    ?assertEqual(human, beamtalk_workspace_changelog:entry_author_kind(Human)).

save_class_bad_author_kind() ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request(<<"save-class">>, #{
            <<"source">> => <<"Value subclass: EditOpsBadKind">>,
            <<"path">> => filename:join(Project, <<"EditOpsBadKind.bt">>),
            <<"author_kind">> => <<"robot">>
        })
    ).

%% BT-5728: the audit author is client-supplied, so the op layer bounds it for
%% every op that records a ChangeLog entry: the ones the op table says take
%% `author` (the saves and the remove / rename refactors). `save_op_params/2`
%% must know each of them, so a new authored op cannot skip this check.
save_ops() ->
    Ops = lists:sort([
        Op
     || #{op := Op, optional := Optional} <- beamtalk_repl_op_table:ops(),
        lists:member(<<"author">>, Optional)
    ]),
    ?assertEqual(
        [
            <<"remove-class">>,
            <<"remove-method">>,
            <<"rename-class">>,
            <<"rename-method">>,
            <<"save-class">>,
            <<"save-class-comment">>,
            <<"save-file">>,
            <<"save-method">>,
            <<"try-method">>
        ],
        Ops
    ),
    Ops.

%% The authored ops whose entry this module's fixtures can read back: the
%% saves. The remove / rename refactors need a running workspace, which
%% `beamtalk_repl_ops_refactor_tests` sets up; here every authored op is checked
%% for refusing a bad author, which happens before anything runs, so each is
%% shown to read its author through the same `author/2` that caps it.
recorded_ops() ->
    [Op || <<"save-", _/binary>> = Op <- save_ops()].

%% Params for one `Op` whose ChangeLog entry is recorded against class `Name`.
save_op_params(<<"save-method">>, Name) ->
    define_class(Name),
    #{<<"class">> => Name, <<"selector">> => <<"v">>, <<"source">> => <<"7">>};
save_op_params(<<"try-method">>, Name) ->
    save_op_params(<<"save-method">>, Name);
save_op_params(<<"remove-method">>, Name) ->
    #{<<"class">> => Name, <<"selector">> => <<"v">>};
save_op_params(<<"remove-class">>, Name) ->
    #{<<"class">> => Name};
save_op_params(<<"rename-method">>, Name) ->
    #{<<"class">> => Name, <<"selector">> => <<"v">>, <<"new_selector">> => <<"w">>};
save_op_params(<<"rename-class">>, Name) ->
    #{<<"class">> => Name, <<"new_name">> => <<Name/binary, "Renamed">>};
save_op_params(<<"save-class">>, Name) ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    #{
        <<"source">> => <<"Value subclass: ", Name/binary>>,
        <<"path">> => filename:join(Project, <<Name/binary, ".bt">>)
    };
%% A class with a file, which is what the op takes.
save_op_params(<<"save-class-comment">>, Name) ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    Path = binary_to_list(filename:join(Project, <<Name/binary, ".bt">>)),
    ok = file:write_file(Path, ["Value subclass: ", Name, "\n  v => 1\n"]),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    #{<<"class">> => Name, <<"comment">> => <<"A comment.">>};
save_op_params(<<"save-file">>, Name) ->
    #{<<"path">> => <<Name/binary, ".md">>, <<"text">> => <<"A guide.">>}.

%% A per-op class name, so each op's entry is found on its own.
save_op_class(Prefix, Op) ->
    Suffix = binary:replace(Op, <<"-">>, <<>>, [global]),
    <<Prefix/binary, Suffix/binary>>.

%% The authors of the entries recorded against `Class` (or, for a class
%% rename, its new name, which starts with `Class`; for a file, its path).
recorded_authors(Class) ->
    Size = byte_size(Class),
    [
        beamtalk_workspace_changelog:entry_author(E)
     || E <- beamtalk_workspace_changelog:entries(),
        binary:longest_common_prefix([recorded_name(E), Class]) =:= Size
    ].

recorded_name(Entry) ->
    case beamtalk_workspace_changelog:entry_kind(Entry) of
        file -> beamtalk_workspace_changelog:entry_name(Entry);
        _ -> beamtalk_workspace_changelog:entry_class(Entry)
    end.

every_save_op_caps_author() ->
    Long = binary:copy(<<"a">>, 1000),
    lists:foreach(
        fun(Op) ->
            Class = save_op_class(<<"EditOpsCap">>, Op),
            Params = save_op_params(Op, Class),
            ?assertMatch({value, _}, request(Op, Params#{<<"author">> => Long})),
            ?assertEqual({Op, [binary:part(Long, 0, 256)]}, {Op, recorded_authors(Class)})
        end,
        recorded_ops()
    ).

every_save_op_cuts_author_on_character_boundary() ->
    %% "é" is two bytes, so byte 256 falls inside the 129th character.
    Long = <<"x", (binary:copy(<<"é"/utf8>>, 200))/binary>>,
    lists:foreach(
        fun(Op) ->
            Class = save_op_class(<<"EditOpsCut">>, Op),
            Params = save_op_params(Op, Class),
            ?assertMatch({value, _}, request(Op, Params#{<<"author">> => Long})),
            [Author] = recorded_authors(Class),
            ?assertEqual(255, byte_size(Author)),
            ?assertEqual(<<"x", (binary:copy(<<"é"/utf8>>, 127))/binary>>, Author)
        end,
        recorded_ops()
    ).

%% JSON `null` reads as absent, as an empty author does: the caller's own.
every_save_op_reads_null_author_as_absent() ->
    lists:foreach(
        fun(Op) ->
            Class = save_op_class(<<"EditOpsNull">>, Op),
            Params = save_op_params(Op, Class),
            ?assertMatch(
                {value, _},
                request(Op, Params#{<<"author">> => null, <<"author_kind">> => null})
            ),
            ?assertEqual({Op, [<<"repl">>]}, {Op, recorded_authors(Class)})
        end,
        recorded_ops()
    ).

every_save_op_refuses_non_string_author() ->
    lists:foreach(
        fun(Op) ->
            lists:foreach(
                fun({Tag, Bad}) ->
                    Class = save_op_class(<<"EditOpsBad", Tag/binary>>, Op),
                    Params = save_op_params(Op, Class),
                    ?assertMatch(
                        {error, #beamtalk_error{kind = invalid_argument}},
                        request(Op, Params#{<<"author">> => Bad})
                    ),
                    ?assertEqual({Op, []}, {Op, recorded_authors(Class)})
                end,
                [{<<"Int">>, 42}, {<<"Utf">>, <<255, 254>>}]
            )
        end,
        save_ops()
    ).

save_method_unknown_class() ->
    %% Once with a name that is an atom and once with one that is not.
    IsAtom = atom_to_binary('EditOpsNoSuchClass', utf8),
    [
        begin
            Expected = beamtalk_repl_errors:class_not_found(Class, repl),
            {error, Error} = request(<<"save-method">>, #{
                <<"class">> => Class, <<"selector">> => <<"v">>, <<"source">> => <<"1">>
            }),
            ?assertEqual(
                Expected#beamtalk_error{details = #{}}, Error#beamtalk_error{details = #{}}
            )
        end
     || Class <- [IsAtom, <<"EditOpsNoSuchClassText">>]
    ].

%% A class that is there keeps the refusal that names its missing source.
save_method_without_source() ->
    define_class(<<"EditOpsNoSource">>),
    ok = beamtalk_workspace_meta:remove_class_source(<<"EditOpsNoSource">>),
    {error, #beamtalk_error{kind = Kind, message = {beamtalk_string, Message}}} =
        request(<<"save-method">>, #{
            <<"class">> => <<"EditOpsNoSource">>, <<"selector">> => <<"v">>, <<"source">> => <<"1">>
        }),
    ?assertEqual(compile_error, Kind),
    ?assertEqual(
        <<"Class source not available for EditOpsNoSource (source not recorded or workspace metadata unavailable)">>,
        Message
    ).

save_method_bad_author_kind() ->
    define_class(<<"EditOpsKind">>),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request(<<"save-method">>, #{
            <<"class">> => <<"EditOpsKind">>,
            <<"selector">> => <<"v">>,
            <<"source">> => <<"3">>,
            <<"author_kind">> => <<"robot">>
        })
    ),
    %% Refused before any install: the method is unchanged.
    ?assertEqual(1, current_v(<<"EditOpsKind">>)).

missing_params() ->
    %% BT-6243: an absent param is `dispatch/4`'s `missing_parameter`, naming the
    %% op and the param; a blank one is present, so the handler's own
    %% `invalid_argument` stays.
    [
        ?assertMatch(
            {error, #beamtalk_error{
                kind = missing_parameter, details = #{op := Op, parameter := Key}
            }},
            request(Op, Params)
        )
     || {Op, Key, Params} <- [
            {<<"save-method">>, <<"source">>, #{<<"class">> => <<"C">>, <<"selector">> => <<"v">>}},
            {<<"save-class">>, <<"path">>, #{<<"source">> => <<"Object subclass: Foo">>}},
            {<<"save-class-comment">>, <<"comment">>, #{<<"class">> => <<"C">>}},
            {<<"read-file">>, <<"path">>, #{}},
            {<<"save-file">>, <<"path">>, #{<<"text">> => <<"A guide.">>}},
            {<<"revert-method">>, <<"selector">>, #{<<"class">> => <<"C">>}},
            {<<"reload-file">>, <<"path">>, #{}}
        ]
    ],
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request(<<"save-method">>, #{
            <<"class">> => <<>>, <<"selector">> => <<"v">>, <<"source">> => <<"1">>
        })
    ),
    {error, Err} = request(<<"save-class">>, #{<<"source">> => <<"Object subclass: Foo">>}),
    ?assertNotEqual(nomatch, binary:match(element(2, Err#beamtalk_error.message), <<"path">>)).

revert_undoes_save() ->
    Name = <<"EditOpsRevert">>,
    define_class(Name),
    Revert = #{<<"class">> => Name, <<"selector">> => <<"v">>, <<"side">> => <<"instance">>},
    Before = version(Name, <<"instance">>, <<"v">>),
    {value, _} = request(<<"save-method">>, #{
        <<"class">> => Name,
        <<"selector">> => <<"v">>,
        <<"source">> => <<"9">>
    }),
    ?assertNotEqual(Before, version(Name, <<"instance">>, <<"v">>)),
    ?assertMatch({value, _}, request(<<"revert-method">>, Revert)),
    ?assertEqual(Before, version(Name, <<"instance">>, <<"v">>)),
    %% A refusal is the revert chokepoint's own error, with the formatted text (BT-5801).
    Nothing = Revert#{<<"side">> := <<"class">>},
    {error, #beamtalk_error{details = Details} = DirectErr} =
        beamtalk_workspace_interface_primitives:revert_method(Name, <<"v">>, <<"class">>),
    ?assertEqual(
        {error, DirectErr#beamtalk_error{
            details = Details#{formatted => beamtalk_error:format(DirectErr)}
        }},
        request(<<"revert-method">>, Nothing)
    ).

revert_entries_op() ->
    Name = <<"EditOpsUndoSet">>,
    define_class(Name),
    Save = fun(Selector, Body, Kind) -> save_as(Name, Selector, Body, Kind) end,
    %% `v` goes back to an unsaved edit.
    Save(<<"v">>, <<"5">>, <<"human">>),
    Before = version(Name, <<"instance">>, <<"v">>),
    Save(<<"v">>, <<"6">>, <<"agent">>),
    Save(<<"editOpsSetKept">>, <<"1">>, <<"agent">>),
    Save(<<"editOpsSetKept">>, <<"2">>, <<"human">>),
    [Undone | _] = Seqs = agent_seqs(Name),
    ?assertEqual(
        {value, #{
            <<"reverted">> => 1,
            <<"put_back">> => [Undone],
            <<"left">> => [
                #{
                    <<"class">> => Name,
                    <<"selector">> => <<"editOpsSetKept">>,
                    <<"reason">> => <<"it was edited after that">>,
                    <<"edited_by">> => <<"human">>
                }
            ]
        }},
        request(<<"revert-entries">>, #{<<"seqs">> => Seqs})
    ),
    ?assertEqual(Before, version(Name, <<"instance">>, <<"v">>)),
    ?assertNotEqual(<<"none">>, version(Name, <<"instance">>, <<"editOpsSetKept">>)).

revert_entries_bad_seqs() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(Op, #{<<"seqs">> => Bad})
        )
     || Op <- [<<"revert-entries">>, <<"put-back-entries">>],
        Bad <- [[], <<"1">>, [<<"1">>], null]
    ].

%% One method that was changed twice, one that was added, one of the file that was removed, and
%% one that somebody edits after the undo.
put_back_entries_op() ->
    Name = <<"EditOpsPutBack">>,
    define_class(Name),
    save_as(Name, <<"putBackTwice">>, <<"5">>, <<"agent">>),
    save_as(Name, <<"putBackTwice">>, <<"6">>, <<"agent">>),
    save_as(Name, <<"putBackNew">>, <<"1">>, <<"agent">>),
    save_as(Name, <<"putBackLater">>, <<"1">>, <<"agent">>),
    {value, _} = request(<<"remove-method">>, #{
        <<"class">> => Name,
        <<"selector">> => <<"v">>,
        <<"author">> => <<"someone">>,
        <<"author_kind">> => <<"agent">>
    }),
    Version = fun(Selector) -> version(Name, <<"instance">>, Selector) end,
    {Twice, New} = {Version(<<"putBackTwice">>), Version(<<"putBackNew">>)},
    Seqs = agent_seqs(Name),
    {value, #{<<"left">> := []}} = request(<<"revert-entries">>, #{<<"seqs">> => Seqs}),
    ?assertEqual(<<"none">>, Version(<<"putBackNew">>)),
    ?assertNotEqual(<<"none">>, Version(<<"v">>)),
    save_as(Name, <<"putBackLater">>, <<"2">>, <<"human">>),
    Later = Version(<<"putBackLater">>),
    ?assertEqual(
        {value, #{
            <<"put_back">> => 3,
            <<"left">> => [
                #{
                    <<"class">> => Name,
                    <<"selector">> => <<"putBackLater">>,
                    <<"reason">> => <<"it was edited after the undo">>,
                    <<"edited_by">> => <<"human">>
                }
            ]
        }},
        request(<<"put-back-entries">>, #{<<"seqs">> => Seqs})
    ),
    ?assertEqual(
        {Twice, New, <<"none">>, Later},
        {
            Version(<<"putBackTwice">>),
            Version(<<"putBackNew">>),
            Version(<<"v">>),
            Version(<<"putBackLater">>)
        }
    ),
    %% They are the agent's again, and can be undone once more.
    Again = agent_seqs(Name),
    ?assertEqual(3, length(Again)),
    ?assertMatch(
        {value, #{<<"reverted">> := 3, <<"left">> := []}},
        request(<<"revert-entries">>, #{<<"seqs">> => Again})
    ),
    {error, #beamtalk_error{}} = request(<<"put-back-entries">>, #{<<"seqs">> => [1000000]}).

put_back_keeps_turn() ->
    Name = <<"EditOpsPutBackTurn">>,
    define_class(Name),
    beamtalk_refactor_support:with_save_mark({no_save, <<"a question">>}, fun() ->
        save_as(Name, <<"v">>, <<"5">>, <<"agent">>)
    end),
    Turns = fun() ->
        {value, #{<<"entries">> := Entries}} = request(<<"changes">>, #{}),
        [
            maps:get(<<"turn">>, E, none)
         || #{<<"seq">> := Seq} = E <- Entries, lists:member(Seq, agent_seqs(Name))
        ]
    end,
    ?assertEqual([<<"a question">>], Turns()),
    Seqs = agent_seqs(Name),
    {value, _} = request(<<"revert-entries">>, #{<<"seqs">> => Seqs}),
    ?assertEqual([], Turns()),
    {value, #{<<"put_back">> := 1}} = request(<<"put-back-entries">>, #{<<"seqs">> => Seqs}),
    ?assertEqual([<<"a question">>], Turns()).

%% A save writes the edit, not the try.
put_back_under_a_try() ->
    Name = <<"EditOpsPutBackTry">>,
    define_class(Name),
    save_as(Name, <<"v">>, <<"5">>, <<"agent">>),
    save_as(Name, <<"v">>, <<"6">>, <<"agent">>),
    Try = #{
        <<"class">> => Name,
        <<"selector">> => <<"v">>,
        <<"author">> => <<"someone">>,
        <<"author_kind">> => <<"agent">>
    },
    [{ok, _, _, _} = request(<<"try-method">>, Try#{<<"source">> => B}) || B <- [<<"7">>, <<"8">>]],
    Tried = version(Name, <<"instance">>, <<"v">>),
    Pending = fun() ->
        {value, #{<<"entries">> := Entries}} = request(<<"changes">>, #{}),
        [
            Intent
         || #{<<"seq">> := Seq, <<"intent">> := Intent} <- Entries,
            lists:member(Seq, agent_seqs(Name))
        ]
    end,
    Seqs = agent_seqs(Name),
    {value, #{<<"left">> := []}} = request(<<"revert-entries">>, #{<<"seqs">> => Seqs}),
    ?assertEqual([], Pending()),
    ?assertEqual(
        {value, #{<<"put_back">> => 1, <<"left">> => []}},
        request(<<"put-back-entries">>, #{<<"seqs">> => Seqs})
    ),
    ?assertEqual([<<"durable">>, <<"ephemeral">>], Pending()),
    ?assertEqual(Tried, version(Name, <<"instance">>, <<"v">>)),
    %% Without the try, the last edit under it is there.
    [_, Again] = agent_seqs(Name),
    {value, _} = request(<<"revert-entries">>, #{<<"seqs">> => [Again]}),
    ?assertEqual([<<"durable">>], Pending()),
    ?assertNotEqual(Tried, version(Name, <<"instance">>, <<"v">>)).

%% The undo of a later edit doesn't stand in the way.
put_back_after_two_undos() ->
    Name = <<"EditOpsPutBackTwo">>,
    define_class(Name),
    save_as(Name, <<"v">>, <<"5">>, <<"agent">>),
    First = agent_seqs(Name),
    Version = version(Name, <<"instance">>, <<"v">>),
    save_as(Name, <<"v">>, <<"6">>, <<"agent">>),
    save_as(Name, <<"w">>, <<"6">>, <<"agent">>),
    Second = agent_seqs(Name) -- First,
    [
        {value, #{<<"left">> := []}} = request(<<"revert-entries">>, #{<<"seqs">> => Seqs})
     || Seqs <- [Second, First]
    ],
    ?assertEqual(
        {value, #{<<"put_back">> => 1, <<"left">> => []}},
        request(<<"put-back-entries">>, #{<<"seqs">> => First})
    ),
    ?assertEqual(Version, version(Name, <<"instance">>, <<"v">>)).

%% An edited, an added and a removed method, and a try over an edit.
put_back_one_undo() ->
    Name = <<"EditOpsPutBackOne">>,
    define_class(Name),
    Version = fun(Selector) -> version(Name, <<"instance">>, Selector) end,
    InFile = Version(<<"v">>),
    Asked = fun(Fun) ->
        beamtalk_refactor_support:with_save_mark({no_save, <<"a question">>}, Fun)
    end,
    PutBack = fun(Selector) ->
        Now = Version(Selector),
        Seqs = undo_one(Name, Selector),
        ?assertNotEqual(Now, Version(Selector)),
        ?assertEqual(
            {value, #{<<"put_back">> => 1, <<"left">> => []}},
            request(<<"put-back-entries">>, #{<<"seqs">> => Seqs})
        ),
        ?assertEqual(Now, Version(Selector)),
        Edit = newest_edit(Name, Selector),
        {
            beamtalk_workspace_changelog:entry_author(Edit),
            beamtalk_workspace_changelog:entry_author_kind(Edit),
            beamtalk_workspace_changelog:entry_save_mark(Edit),
            beamtalk_workspace_changelog:entry_intent(Edit)
        }
    end,
    Mark = {no_save, <<"a question">>},
    Asked(fun() -> save_as(Name, <<"v">>, <<"5">>, <<"agent">>) end),
    ?assertEqual({<<"someone">>, agent, Mark, durable}, PutBack(<<"v">>)),
    %% It can be undone and put back once more.
    ?assertEqual({<<"someone">>, agent, Mark, durable}, PutBack(<<"v">>)),
    Asked(fun() -> save_as(Name, <<"putBackAdded">>, <<"1">>, <<"agent">>) end),
    ?assertEqual({<<"someone">>, agent, Mark, durable}, PutBack(<<"putBackAdded">>)),
    {ok, _, _, _} = request(<<"try-method">>, #{
        <<"class">> => Name,
        <<"selector">> => <<"v">>,
        <<"source">> => <<"7">>,
        <<"author">> => <<"someone">>,
        <<"author_kind">> => <<"human">>
    }),
    ?assertEqual({<<"someone">>, human, may_save, ephemeral}, PutBack(<<"v">>)),
    _ = undo_one(Name, <<"v">>),
    _ = undo_one(Name, <<"v">>),
    ?assertEqual(InFile, Version(<<"v">>)),
    {value, _} = request(<<"remove-method">>, #{
        <<"class">> => Name,
        <<"selector">> => <<"v">>,
        <<"author">> => <<"someone">>,
        <<"author_kind">> => <<"human">>
    }),
    ?assertEqual({<<"someone">>, human, may_save, durable}, PutBack(<<"v">>)),
    ?assertEqual(<<"none">>, Version(<<"v">>)).

%% The undo of a set says which it undid, so what was undone by itself before stays undone.
put_back_leaves_what_was_undone_before() ->
    Name = <<"EditOpsPutBackBefore">>,
    define_class(Name),
    [save_as(Name, Selector, <<"5">>, <<"agent">>) || Selector <- [<<"v">>, <<"w">>]],
    Seqs = [_, OfW] = agent_seqs(Name),
    Version = fun(Selector) -> version(Name, <<"instance">>, Selector) end,
    W = Version(<<"w">>),
    _ = undo_one(Name, <<"v">>),
    V = Version(<<"v">>),
    {value, #{<<"put_back">> := Undone}} =
        request(<<"revert-entries">>, #{<<"seqs">> => Seqs}),
    ?assertEqual([OfW], Undone),
    ?assertEqual(
        {value, #{<<"put_back">> => 1, <<"left">> => []}},
        request(<<"put-back-entries">>, #{<<"seqs">> => Undone})
    ),
    ?assertEqual({V, W}, {Version(<<"v">>), Version(<<"w">>)}).

%% It is the agent's only edit of the method again, over what was there before it.
put_back_one_undone_with_others() ->
    Name = <<"EditOpsPutBackOthers">>,
    define_class(Name),
    save_as(Name, <<"v">>, <<"4">>, <<"human">>),
    Before = version(Name, <<"instance">>, <<"v">>),
    save_as(Name, <<"v">>, <<"5">>, <<"agent">>),
    save_as(Name, <<"w">>, <<"5">>, <<"agent">>),
    Edited = version(Name, <<"instance">>, <<"v">>),
    Undone = undo_one(Name, <<"v">>),
    {value, #{<<"put_back">> := 1}} = request(<<"put-back-entries">>, #{<<"seqs">> => Undone}),
    ?assertEqual(Edited, version(Name, <<"instance">>, <<"v">>)),
    Seqs = agent_seqs(Name),
    ?assertMatch([_, _], Seqs),
    ?assertMatch(
        {value, #{<<"reverted">> := 2, <<"left">> := []}},
        request(<<"revert-entries">>, #{<<"seqs">> => Seqs})
    ),
    ?assertEqual(Before, version(Name, <<"instance">>, <<"v">>)).

put_back_one_edited_since() ->
    [
        begin
            define_class(Name),
            save_as(Name, Selector, <<"5">>, <<"agent">>),
            Seqs = undo_one(Name, Selector),
            save_as(Name, Selector, <<"6">>, <<"human">>),
            Now = version(Name, <<"instance">>, Selector),
            ok = beamtalk_workspace_changelog:retire_entries(Retired(Name, Seqs)),
            ?assertMatch(
                {value, #{
                    <<"put_back">> := 0,
                    <<"left">> := [
                        #{
                            <<"selector">> := Selector,
                            <<"reason">> := <<"it was edited after the undo">>,
                            <<"edited_by">> := <<"human">>
                        }
                    ]
                }},
                request(<<"put-back-entries">>, #{<<"seqs">> => Seqs})
            ),
            ?assertEqual(Now, version(Name, <<"instance">>, Selector))
        end
     || {Name, Selector, Retired} <- [
            {<<"EditOpsPutBackSince">>, <<"v">>, fun(_, _) -> [] end},
            {<<"EditOpsPutBackSinceAdded">>, <<"putBackSince">>, fun(_, _) -> [] end},
            %% What a save of the later edit does to the earlier ones.
            {<<"EditOpsPutBackSinceSaved">>, <<"v">>, fun(_, Undone) -> Undone end},
            %% What loading the file does that has the later edit.
            {<<"EditOpsPutBackSinceLoaded">>, <<"v">>, fun(Class, _) ->
                [
                    beamtalk_workspace_changelog:entry_seq(E)
                 || E <- beamtalk_workspace_changelog:entries(),
                    beamtalk_workspace_changelog:entry_class(E) =:= Class,
                    beamtalk_workspace_changelog:entry_selector(E) =:= <<"v">>
                ]
            end}
        ]
    ].

put_back_not_undone() ->
    Name = <<"EditOpsPutBackNot">>,
    define_class(Name),
    save_as(Name, <<"v">>, <<"5">>, <<"agent">>),
    save_as(Name, <<"v">>, <<"6">>, <<"agent">>),
    Now = version(Name, <<"instance">>, <<"v">>),
    [
        ?assertMatch(
            {error, #beamtalk_error{}}, request(<<"put-back-entries">>, #{<<"seqs">> => [Seq]})
        )
     || Seq <- agent_seqs(Name)
    ],
    ?assertEqual(Now, version(Name, <<"instance">>, <<"v">>)).

%% Undo the newest change of a method, and answer what puts it back.
undo_one(Name, Selector) ->
    {value, #{<<"put_back">> := [_ | _] = Seqs}} = request(<<"revert-method">>, #{
        <<"class">> => Name, <<"selector">> => Selector, <<"side">> => <<"instance">>
    }),
    Seqs.

newest_edit(Name, Selector) ->
    lists:last(
        lists:sort(
            fun(A, B) ->
                beamtalk_workspace_changelog:entry_seq(A) =<
                    beamtalk_workspace_changelog:entry_seq(B)
            end,
            [
                E
             || E <- beamtalk_workspace_changelog:entries(),
                beamtalk_workspace_changelog:entry_class(E) =:= Name,
                beamtalk_workspace_changelog:entry_selector(E) =:= Selector
            ]
        )
    ).

%% The text of the try can't be compiled: the edit under it isn't made again either, and the
%% other method is.
put_back_unreadable() ->
    Name = <<"EditOpsPutBackUnread">>,
    define_class(Name),
    save_as(Name, <<"v">>, <<"5">>, <<"agent">>),
    {ok, _, _, _} = request(<<"try-method">>, #{
        <<"class">> => Name,
        <<"selector">> => <<"v">>,
        <<"source">> => <<"7">>,
        <<"author">> => <<"someone">>,
        <<"author_kind">> => <<"agent">>
    }),
    [_, Try] = agent_seqs(Name),
    save_as(Name, <<"w">>, <<"6">>, <<"agent">>),
    Seqs = agent_seqs(Name),
    {value, #{<<"left">> := []}} = request(<<"revert-entries">>, #{<<"seqs">> => Seqs}),
    Before = version(Name, <<"instance">>, <<"v">>),
    {ok, #{workspace_id := WorkspaceId}} = beamtalk_workspace_meta:get_metadata(),
    [Ref] = [
        beamtalk_workspace_changelog:entry_source_ref(E)
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_seq(E) =:= Try
    ],
    ok = file:delete(
        filename:join([beamtalk_workspace_changelog_log:changes_dir(WorkspaceId), "sources", Ref])
    ),
    ?assertMatch(
        {value, #{<<"put_back">> := 1, <<"left">> := [#{<<"selector">> := <<"v">>}]}},
        request(<<"put-back-entries">>, #{<<"seqs">> => Seqs})
    ),
    ?assertEqual(Before, version(Name, <<"instance">>, <<"v">>)).

save_as(Name, Selector, Body, Kind) ->
    {value, _} = request(<<"save-method">>, #{
        <<"class">> => Name,
        <<"selector">> => Selector,
        <<"source">> => Body,
        <<"author">> => <<"someone">>,
        <<"author_kind">> => Kind
    }).

agent_seqs(Name) ->
    {value, #{<<"entries">> := Entries}} = request(<<"changes">>, #{}),
    [
        Seq
     || #{
            <<"seq">> := Seq,
            <<"className">> := C,
            <<"authorKind">> := <<"agent">>,
            <<"active">> := true
        } <- Entries,
        C =:= Name
    ].

revert_nothing_to_revert() ->
    ?assertMatch(
        {error, #beamtalk_error{}},
        request(<<"revert-method">>, #{
            <<"class">> => <<"EditOpsNeverSaved">>, <<"selector">> => <<"v">>
        })
    ).

save_class_bad_path() ->
    %% The loader's own validation answers: a path outside the project tree is
    %% refused with a structured error and nothing is created.
    Result = request(<<"save-class">>, #{
        <<"source">> => <<"Object subclass: EditOpsOutside">>,
        <<"path">> => <<"../outside/EditOpsOutside.bt">>
    }),
    ?assertMatch({error, #beamtalk_error{}}, Result).

%% BT-5727: the path is relative to the project root, the form git-status
%% reports, never to the node's cwd (the project here is a temp directory the
%% node does not run in).
reload_file_reloads() ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    {ok, Cwd} = file:get_cwd(),
    ?assertNotEqual(filename:absname(Project), list_to_binary(Cwd)),
    File = filename:join([Project, "src", "edit_ops_reload_tmp.bt"]),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, <<"Value subclass: EditOpsReloaded\n  v => 11\n">>),
    try
        ?assertEqual(
            {value, #{<<"classes">> => [<<"EditOpsReloaded">>]}},
            request(<<"reload-file">>, #{<<"path">> => <<"src/edit_ops_reload_tmp.bt">>})
        ),
        ?assertEqual(11, current_v(<<"EditOpsReloaded">>))
    after
        _ = file:delete(File)
    end.

%% BT-5776: a reload whose protocol recheck kept its classes on the old
%% provisions queues a warning; the op returns it with the reloaded classes.
reload_file_reports_warnings() ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    File = filename:join([Project, "src", "edit_ops_reload_warn.bt"]),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, <<"Value subclass: EditOpsReloadWarn\n  v => 1\n">>),
    Warning = <<"Loaded, but EditOpsReloadWarn kept the old provisions of P.">>,
    meck:new(beamtalk_repl_eval, [passthrough]),
    meck:expect(beamtalk_repl_eval, reload_file, fun(Path) ->
        beamtalk_refactor_support:note_changelog_result({warning, Warning}),
        meck:passthrough([Path])
    end),
    try
        ?assertEqual(
            {value, #{
                <<"classes">> => [<<"EditOpsReloadWarn">>], <<"warnings">> => [Warning]
            }},
            request(<<"reload-file">>, #{<<"path">> => <<"src/edit_ops_reload_warn.bt">>})
        )
    after
        meck:unload(beamtalk_repl_eval),
        _ = file:delete(File)
    end.

%% BT-5727: a symlink inside the project that leads outside it cannot carry a
%% reload out of the project.
reload_file_refuses_symlink_out_of_project() ->
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    Outside = beamtalk_test_fs:tmp_dir("bt5727_reload_outside"),
    ok = file:write_file(
        filename:join(Outside, "Escaped.bt"), <<"Value subclass: EditOpsEscaped\n  v => 1\n">>
    ),
    Link = filename:join(Project, "escape"),
    try
        case file:make_symlink(Outside, Link) of
            ok ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = invalid_argument}},
                    request(<<"reload-file">>, #{<<"path">> => <<"escape/Escaped.bt">>})
                );
            {error, _} ->
                %% No symlink privilege (Windows without developer mode).
                ok
        end
    after
        _ = file:delete(Link),
        _ = file:del_dir_r(Outside)
    end.

reload_file_missing() ->
    ?assertMatch(
        {error, #beamtalk_error{}},
        request(<<"reload-file">>, #{<<"path">> => <<"no/such/file.bt">>})
    ).

revert_bad_side() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(<<"revert-method">>, #{
                <<"class">> => <<"C">>, <<"selector">> => <<"v">>, <<"side">> => Side
            })
        )
     || Side <- [<<"Instance">>, <<>>, <<"meta">>]
    ].

reload_file_bad_paths() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(<<"reload-file">>, #{<<"path">> => Path})
        )
     || Path <- [<<"/etc/passwd">>, <<"../x.bt">>, <<"src/../../x.bt">>, <<"src/Counter.erl">>]
    ].

%% White-box: reads the `'$beamtalk_changelog_eval'` process-dictionary queue to check it was left empty; the queue is private to the changelog.
save_class_clean_has_no_warnings() ->
    %% A clean create replies with the path alone: no `warnings` key.
    {ok, #{project_path := Project}} = beamtalk_workspace_meta:get_metadata(),
    Path = filename:join(Project, <<"EditOpsWarn.bt">>),
    ?assertEqual(
        {value, #{<<"path">> => Path}},
        request(<<"save-class">>, #{
            <<"source">> => <<"Value subclass: EditOpsWarn">>,
            <<"path">> => Path
        })
    ),
    %% A refused create leaves the process unmarked as collecting.
    {error, _} = request(<<"save-class">>, #{
        <<"source">> => <<"Value subclass: EditOpsWarn2">>,
        <<"path">> => <<"../outside/EditOpsWarn2.bt">>
    }),
    ?assertEqual(undefined, erlang:get('$beamtalk_changelog_eval')).

%% White-box: reads the `'$beamtalk_changelog_eval'` process-dictionary queue to check it is emptied; the queue is private to the changelog.
collect_changelog_warnings_returns_queued_and_cleans_up() ->
    ?assertEqual(
        {done, [<<"w1">>, <<"w2">>]},
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            ok = beamtalk_refactor_support:note_changelog_result({warning, <<"w1">>}),
            ok = beamtalk_refactor_support:note_changelog_result({warning, <<"w2">>}),
            done
        end)
    ),
    ?assertError(
        boom,
        beamtalk_refactor_support:collect_changelog_warnings(fun() -> erlang:error(boom) end)
    ),
    ?assertEqual(undefined, erlang:get('$beamtalk_changelog_eval')).

%%% BT-5805: the author a session's evals record

%% A session under the session supervisor, as LiveView starts one.
with_session(Meta, Fun) ->
    ok = beamtalk_session_table:new(),
    %% Stop only a supervisor this helper started.
    {SupKind, Sup} = beamtalk_test_boot:ensure_server(beamtalk_session_sup, [], #{unlink => true}),
    Owned = SupKind =:= started,
    {ok, Session} = beamtalk_repl_ops:start_session(
        iolist_to_binary(["edit-author-", beamtalk_test_unique:id()]), Meta
    ),
    try
        Fun(Session)
    after
        case Owned of
            true -> beamtalk_test_proc:shutdown(Sup);
            false -> beamtalk_session_sup:stop_session(Session)
        end
    end.

%% `Name >> v => 9` evaluated in `Session`, then the authors recorded on `Name`.
patch_in_session(Name, Session) ->
    define_class(Name),
    Code = <<Name/binary, " >> v => 9">>,
    ?assertMatch(
        {ok, _, _, _}, beamtalk_repl_ops:request(<<"eval">>, #{<<"code">> => Code}, Session)
    ),
    ?assertEqual(9, current_v(Name)),
    recorded_authors(Name).

eval_in_authored_session_records_its_author() ->
    Author = <<"liveview:alice@example.com">>,
    with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
        ?assertEqual([Author], patch_in_session(<<"EditOpsSessionAuthor">>, Session))
    end).

eval_in_plain_session_records_repl() ->
    with_session(#{kind => <<"repl">>}, fun(Session) ->
        ?assertEqual([<<"repl">>], patch_in_session(<<"EditOpsSessionPlain">>, Session))
    end).

session_author_meta_is_bounded() ->
    Long = binary:copy(<<"a">>, 1000),
    with_session(#{author => Long}, fun(Session) ->
        {ok, #{author := Bounded}} = session_meta(Session),
        ?assertEqual(binary:part(Long, 0, 256), Bounded)
    end),
    with_session(#{author => 42}, fun(Session) ->
        {ok, Meta} = session_meta(Session),
        ?assertNot(maps:is_key(author, Meta))
    end).

session_meta(Session) ->
    {ok, _Id, Meta} = beamtalk_repl_shell:get_session_meta(Session),
    {ok, Meta}.

session_info_hides_the_author() ->
    with_session(#{kind => <<"liveview">>, author => <<"liveview:alice@example.com">>}, fun(
        Session
    ) ->
        {ok, Info, _, _} = beamtalk_repl_ops:request(
            <<"eval">>, #{<<"code">> => <<"Session current info">>}, Session
        ),
        ?assertNot(maps:is_key(author, Info)),
        ?assertEqual(<<"liveview">>, maps:get(kind, Info))
    end).

%% The author of an edit that no op has stamped with `'$beamtalk_author'`: the
%% `beamtalk_session_meta` alone must name it.
%% White-box: plants the `'$beamtalk_author'` stamp and `beamtalk_session_meta` process-dictionary entries that `current_author_context/0` reads, which is the behaviour under test.
author_context_reads_session_meta() ->
    Prev = erase(beamtalk_session_meta),
    try
        ?assertEqual({<<"repl">>, human}, beamtalk_refactor_support:current_author_context()),
        put(beamtalk_session_meta, #{author => <<"liveview:alice@example.com">>}),
        ?assertEqual(
            {<<"liveview:alice@example.com">>, human},
            beamtalk_refactor_support:current_author_context()
        ),
        %% An explicit stamp (an op's `author` param) still wins.
        put('$beamtalk_author', <<"mcp:save_method">>),
        ?assertEqual(
            {<<"mcp:save_method">>, human}, beamtalk_refactor_support:current_author_context()
        )
    after
        erase('$beamtalk_author'),
        case Prev of
            undefined -> erase(beamtalk_session_meta);
            _ -> put(beamtalk_session_meta, Prev)
        end
    end.

%%% BT-5842: edits made by an actor or a forked block on the session's behalf

%% `removeSelector:` needs what a running workspace sets up: its recorded
%% capability (ADR 0129) and its callback module.
with_workspace_callback(Fun) ->
    PrevCaps = beamtalk_capability:recorded(),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl),
    try
        Fun()
    after
        beamtalk_workspace_callback:uninstall(),
        case PrevCaps of
            {ok, Caps} -> beamtalk_capability:set(Caps);
            none -> beamtalk_capability:clear()
        end
    end.

eval_ok(Session, Code) ->
    ?assertMatch(
        {ok, _, _, _}, beamtalk_repl_ops:request(<<"eval">>, #{<<"code">> => Code}, Session)
    ).

actor_edit_records_session_author() ->
    Author = <<"liveview:alice@example.com">>,
    Name = <<"EditOpsActorAuthor">>,
    with_workspace_callback(fun() ->
        with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
            define_class(Name),
            eval_ok(
                Session,
                <<"Actor subclass: EditOpsAuthorPatcher\n  run => ", Name/binary,
                    " removeSelector: #v. 1">>
            ),
            %% Stopped afterwards, so no later test sees a leftover actor.
            eval_ok(Session, <<"p := EditOpsAuthorPatcher spawn. p run. p stop">>),
            ?assertEqual([Author], recorded_authors(Name))
        end)
    end).

%% The author a message carries covers that one dispatch. A compiled
%% Server's `handleInfo:` runs later on a raw message no session sent, so
%% its edit records `repl`, not the author of the message before it.
handle_info_edit_after_authored_message_records_repl() ->
    Author = <<"liveview:alice@example.com">>,
    Name = <<"EditOpsInfoAuthor">>,
    with_workspace_callback(fun() ->
        with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
            define_class(Name),
            eval_ok(
                Session,
                <<"Server subclass: EditOpsInfoPatcher\n  ping => 1\n  handleInfo: _msg => ",
                    Name/binary, " removeSelector: #v">>
            ),
            %% The second `ping` queues behind the raw message, so the
            %% `handleInfo:` edit is done before the actor stops.
            eval_ok(
                Session,
                <<"p := EditOpsInfoPatcher spawn. p ping. p pid send: #go. p ping. p stop">>
            ),
            ?assertEqual([<<"repl">>], recorded_authors(Name))
        end)
    end).

%% A shutdown is no session's message: `terminate:` runs without the author of
%% the `stop` (or any earlier message) that led to it, so its edit records `repl`.
terminate_edit_after_authored_stop_records_repl() ->
    Author = <<"liveview:alice@example.com">>,
    Name = <<"EditOpsTermAuthor">>,
    with_workspace_callback(fun() ->
        with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
            define_class(Name),
            eval_ok(
                Session,
                <<"Actor subclass: EditOpsTermPatcher\n  ping => 1\n  terminate: _reason => ",
                    Name/binary, " removeSelector: #v">>
            ),
            eval_ok(Session, <<"p := EditOpsTermPatcher spawn. p ping. p stop">>),
            ?assertEqual([<<"repl">>], recorded_authors(Name))
        end)
    end).

%% A `continueWith:` step is the follow-on of the message that queued it, so
%% its edit records that message's author.
continuation_edit_records_session_author() ->
    Author = <<"liveview:alice@example.com">>,
    Name = <<"EditOpsContAuthor">>,
    with_workspace_callback(fun() ->
        with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
            define_class(Name),
            eval_ok(
                Session,
                <<
                    "Server subclass: EditOpsContPatcher\n  apply =>\n    self continueWith: #patch\n"
                    "    1\n  patch => ",
                    Name/binary,
                    " removeSelector: #v\n  ping => 1"
                >>
            ),
            %% `ping` queues behind the continuation step.
            eval_ok(Session, <<"p := EditOpsContPatcher spawn. p apply. p ping. p stop">>),
            ?assertEqual([Author], recorded_authors(Name))
        end)
    end).

%% Spawning carries the spawner's author into `initialize` and the
%% `continueWith:` step it queues. The first message callback then drops it
%% (covered by the callback-clearing tests above).
initialize_edit_records_spawning_session_author() ->
    Author = <<"liveview:alice@example.com">>,
    Name = <<"EditOpsInitAuthor">>,
    Name2 = <<"EditOpsStepAuthor">>,
    with_workspace_callback(fun() ->
        with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
            define_class(Name),
            define_class(Name2),
            eval_ok(
                Session,
                <<
                    "Server subclass: EditOpsInitPatcher\n  initialize =>\n",
                    "    ",
                    Name/binary,
                    " removeSelector: #v\n",
                    "    self continueWith: #again\n  again => ",
                    Name2/binary,
                    " removeSelector: #v\n  ping => 1"
                >>
            ),
            %% `ping` queues behind the continuation step.
            eval_ok(Session, <<"p := EditOpsInitPatcher spawn. p ping. p stop">>),
            ?assertEqual([Author], recorded_authors(Name)),
            ?assertEqual([Author], recorded_authors(Name2))
        end)
    end).

%% The erpc worker on a spawn's target node has no session; the origin's
%% author arrives as the target's last argument (BT-5861). Run the target
%% from a plain process, as the erpc worker is.
remote_spawn_initialize_records_origin_author() ->
    Author = <<"liveview:alice@example.com">>,
    Name = <<"EditOpsRemoteAuthor">>,
    with_workspace_callback(fun() ->
        with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
            define_class(Name),
            eval_ok(
                Session,
                <<"Server subclass: EditOpsRemoteInit\n  initialize =>\n    ", Name/binary,
                    " removeSelector: #v">>
            ),
            Self = self(),
            spawn(fun() ->
                Self !
                    {spawned,
                        beamtalk_actor_remote:remote_spawn_target(
                            'EditOpsRemoteInit', undefined, Author
                        )}
            end),
            receive
                {spawned, {ok, Pid}} -> gen_server:stop(Pid)
            after 10000 -> error(remote_spawn_timeout)
            end,
            ?assertEqual([Author], recorded_authors(Name))
        end)
    end).

forked_edit_records_session_author() ->
    Author = <<"liveview:alice@example.com">>,
    Name = <<"EditOpsForkAuthor">>,
    with_workspace_callback(fun() ->
        with_session(#{kind => <<"liveview">>, author => Author}, fun(Session) ->
            define_class(Name),
            eval_ok(Session, <<"[", Name/binary, " removeSelector: #v] fork">>),
            ok = beamtalk_test_wait:until(fun() -> recorded_authors(Name) =/= [] end),
            ?assertEqual([Author], recorded_authors(Name))
        end)
    end).
