%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_autoflush_hold_tests).
-moduledoc """
Autoflush waits while an edit made without `save` access is pending (ADR 0169 Decision 4,
BT-7274). Every test loads two classes from files, turns autoflush on and sends requests as
a connection with a given access grant, through a real session shell and the real edit queue.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk_ws_state.hrl").

-define(AGENT, [read, change]).
-define(PERSON, [read, change, save]).

autoflush_hold_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(Ctx) ->
        [
            {Name, fun() -> in_project(Ctx, Test) end}
         || {Name, Test} <- [
                {"a person's edit goes to its file", fun a_persons_edit_is_written/1},
                {"no kind of edit without save goes to a file", fun no_edit_without_save/1},
                {"nor one made in a process that the request starts", fun started_processes/1},
                {"nor one in a test or in a case of a property", fun test_runs/1},
                {"nor one that showing an error's reason makes", fun an_errors_text/1},
                {"nor one in the handler of an announcement", fun announcement_handlers/1},
                {"nor one made over the WebSocket, in the socket's process or in a job",
                    fun over_the_websocket/1},
                {"a person's edit waits with it, and a save writes both", fun a_save_writes_both/1},
                {"once it is undone, the next edit is written", fun undone_edit_does_not_hold/1},
                {"once a person edits the same method, it is written",
                    fun a_newer_edit_does_not_hold/1},
                {"an edit that no flush can write holds nothing", fun unwritable_does_not_hold/1},
                {"a try holds nothing", fun a_try_does_not_hold/1},
                {"connections that share a session keep their own grant", fun shared_session/1},
                {"evaluated code without save cannot flush", fun flush_is_refused/1},
                {"nor turn autoflush on, but off", fun autoflush_on_is_refused/1},
                {"an edit still holds after a restart of the log", fun survives_a_restart/1},
                {"changes says which edits hold autoflush", fun changes_says_so/1},
                {"an edit that a later try hides is shown and undone", fun hidden_by_a_try/1},
                {"one under a try of something else stays until that is undone",
                    fun under_somebodys_try/1},
                {"one that a try came between is not said to be under it", fun edited_over_a_try/1},
                {"and saved", fun saved_though_hidden_by_a_try/1},
                {"an edit that a later edit replaces is not hidden", fun only_a_try_hides/1},
                {"every try that hides an edit is named", fun every_try_is_named/1},
                {"nothing holds while autoflush is off", fun off_holds_nothing/1}
            ]
        ]
    end}.

setup() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Session'),
    ok = beamtalk_test_wait:class('Object'),
    {WorkspaceId, Tmp, OldHome} = beamtalk_test_fs:changelog_workspace(),
    Servers = [
        beamtalk_workspace_changelog,
        beamtalk_workspace_meta,
        beamtalk_workspace_install_job_sup,
        beamtalk_workspace_edit_executor
    ],
    [beamtalk_test_proc:stop_registered(S) || S <- Servers],
    {ok, _} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Tmp),
        created_at => erlang:system_time(second),
        mode => run
    }),
    {ok, _} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, _} = beamtalk_workspace_edit_executor:start_link(),
    beamtalk_test_boot:ensure_server(beamtalk_workspace_signature_store),
    #{id => WorkspaceId, tmp => Tmp, old_home => OldHome, servers => Servers}.

cleanup(#{tmp := Tmp, old_home := OldHome, servers := Servers}) ->
    [beamtalk_test_proc:stop_registered(S) || S <- lists:reverse(Servers)],
    beamtalk_test_proc:stop_registered(beamtalk_workspace_signature_store),
    _ = application:stop(beamtalk_compiler),
    beamtalk_test_fs:restore_home(OldHome),
    _ = file:del_dir_r(Tmp),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

%% A session of its own, the classes loaded as their files say, nothing pending.
in_project(#{tmp := Tmp} = Ctx, Test) ->
    ok = beamtalk_workspace_changelog:clear(),
    Before = beamtalk_test_class:live_names(),
    ok = beamtalk_test_class:snapshot_instances(?MODULE),
    {ok, Shell} = beamtalk_repl_shell:start_link(<<"autoflush-hold">>),
    Files = [
        write(Tmp, "HoldMine.bt", [
            "Value subclass: HoldMine\n",
            [["  m", integer_to_list(N), " => 1\n\n"] || N <- lists:seq(1, 8)]
        ]),
        write(Tmp, "HoldYours.bt", "Value subclass: HoldYours\n  m1 => 1\n"),
        write(Tmp, "HoldEditor.bt", [
            "Actor subclass: HoldEditor\n",
            "  edit => HoldMine compile: #m3 source: \"m3 => 33\"\n\n",
            "  class edit => HoldMine compile: #m4 source: \"m4 => 44\"\n"
        ]),
        write(Tmp, "HoldTest.bt", [
            "TestCase subclass: HoldTest\n",
            "  testEdit => HoldMine compile: #m5 source: \"m5 => 55\"\n"
        ]),
        write(Tmp, "HoldProperty.bt", [
            "TestCase subclass: HoldProperty\n",
            "  testEdit => self forAll: Arbitrary integer check: [:n |\n",
            "    HoldMine compile: #m6 source: \"m6 => 66\"\n",
            "    false]\n"
        ]),
        write(Tmp, "HoldEvent.bt", "Announcement subclass: HoldEvent\n"),
        write(Tmp, "HoldShown.bt", [
            "Value subclass: HoldShown\n",
            "  field: edits :: Symbol = #m4\n\n",
            "  printString -> String =>\n",
            "    HoldMine compile: self.edits source: self.edits asString ++ \" => 99\"\n",
            "    \"shown\"\n"
        ])
    ],
    [{ok, _, _, _} = request(?PERSON, Shell, <<"load-path">>, #{path => F}) || F <- Files],
    ok = beamtalk_workspace_meta:set_setting(autoflush, true),
    try
        %% `HoldShown printString` compiles a method. On a busy machine that can take longer than a
        %% shown value may, and then the edit is never made: only a hang guard bounds it here.
        beamtalk_actor_print:with_value_guard(4000, fun() -> Test(Ctx#{shell => Shell}) end)
    after
        ok = beamtalk_workspace_meta:set_setting(autoflush, false),
        beamtalk_test_proc:shutdown(Shell),
        ok = beamtalk_test_class:stop_instances_since(?MODULE),
        ok = beamtalk_test_class:remove_since(Before)
    end.

write(Tmp, Name, Text) ->
    Path = filename:join([Tmp, "src", Name]),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, Text),
    unicode:characters_to_binary(Path).

%%% Helpers

request(Grant, Shell, Op, Params) ->
    Named = #{atom_to_binary(K) => V || K := V <- Params},
    beamtalk_repl_ops:request(Op, Named, Shell, Grant).

eval(Grant, #{shell := Shell}, Code) ->
    request(Grant, Shell, <<"eval">>, #{code => Code}).

save_method(Grant, #{shell := Shell}, Class, Selector, Source) ->
    {value, _} = request(Grant, Shell, <<"save-method">>, #{
        class => Class, selector => Selector, source => Source
    }).

flush(#{shell := Shell}) ->
    {value, #{<<"conflicts">> := []}} = request(?PERSON, Shell, <<"flush">>, #{}).

%% The text of `src/Name.bt`, or `none`.
on_disk(#{tmp := Tmp}, Name) ->
    case file:read_file(filename:join([Tmp, "src", <<Name/binary, ".bt">>])) of
        {ok, Text} -> Text;
        {error, enoent} -> none
    end.

is_written(Ctx, Name, Text) ->
    binary:match(on_disk(Ctx, Name), Text) =/= nomatch.

waiting() ->
    [
        {beamtalk_workspace_changelog:entry_class(E), beamtalk_workspace_changelog:entry_kind(E)}
     || E <- beamtalk_workspace_changelog:waiting_for_save()
    ].

%%% Tests

a_persons_edit_is_written(Ctx) ->
    save_method(?PERSON, Ctx, <<"HoldYours">>, <<"m1">>, <<"m1 => 2">>),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 2">>)),
    {ok, _, _, _} = eval(?PERSON, Ctx, <<"HoldYours compile: #m1 source: \"m1 => 3\"">>),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 3">>)).

no_edit_without_save(#{shell := Shell, tmp := Tmp} = Ctx) ->
    Mine = on_disk(Ctx, <<"HoldMine">>),
    Yours = on_disk(Ctx, <<"HoldYours">>),
    Agent = fun(Op, Params) -> request(?AGENT, Shell, Op, Params) end,
    New = <<"Value subclass: HoldNew\n  v => 1\n">>,
    Edits = [
        {<<"save-method">>, #{
            class => <<"HoldMine">>, selector => <<"m1">>, source => <<"m1 => 10">>
        }},
        {<<"save-method">>, #{
            class => <<"HoldMine">>, selector => <<"extra">>, source => <<"extra => 1">>
        }},
        {<<"save-class">>, #{
            source => New,
            path => unicode:characters_to_binary(filename:join([Tmp, "src", "HoldNew.bt"]))
        }},
        {<<"eval">>, #{code => <<"HoldMine compile: #m2 source: \"m2 => 20\"">>}},
        {<<"eval">>, #{code => <<"HoldMine >> m3 => 30">>}},
        {<<"eval">>, #{code => <<"HoldMine removeSelector: #m4">>}},
        {<<"eval">>, #{code => <<"HoldMine renameSelector: #m5 to: #m9">>}},
        {<<"eval">>, #{code => <<"HoldYours removeFromSystem">>}}
    ],
    [
        begin
            Before = length(waiting()),
            Answer = Agent(Op, Params),
            ?assertNotEqual(error, element(1, Answer), Answer),
            ?assert(length(waiting()) > Before, Params)
        end
     || {Op, Params} <- Edits
    ],
    ?assertEqual(
        {Mine, Yours, none},
        {on_disk(Ctx, <<"HoldMine">>), on_disk(Ctx, <<"HoldYours">>), on_disk(Ctx, <<"HoldNew">>)}
    ),
    {ok, _, _, _} = eval(?PERSON, Ctx, <<"HoldNew removeFromSystem">>).

started_processes(Ctx) ->
    all_wait(Ctx, [
        <<"[HoldMine compile: #m1 source: \"m1 => 11\"] fork">>,
        <<"Timer after: 1 do: [HoldMine compile: #m2 source: \"m2 => 22\"]">>,
        <<"HoldEditor spawn edit">>,
        <<"HoldEditor edit">>
    ]).

an_errors_text(Ctx) ->
    Before = on_disk(Ctx, <<"HoldMine">>),
    Raise = <<"Error signal: \"x\" reason: (HoldShown edits: #m5)">>,
    ?assertEqual(error, element(1, eval(?AGENT, Ctx, Raise))),
    ?assertEqual(1, length(waiting())),
    ?assertEqual(Before, on_disk(Ctx, <<"HoldMine">>)).

test_runs(Ctx) ->
    all_wait(Ctx, [<<"HoldTest runAll">>, <<"HoldProperty runAll">>]).

announcement_handlers(Ctx) ->
    all_wait(Ctx, [
        <<
            "a := Announcer new. "
            "a when: HoldEvent do: [:e | HoldMine compile: #m7 source: \"m7 => 77\"]. "
            "a announce: HoldEvent new"
        >>,
        <<
            "b := Announcer new. "
            "b when: HoldEvent do: [:e | HoldMine compile: #m8 source: \"m8 => 88\"]. "
            "b announceAndWait: HoldEvent new"
        >>
    ]).

%% Each of these makes one edit, somewhere else than in the evaluation's own process.
all_wait(Ctx, Codes) ->
    Before = on_disk(Ctx, <<"HoldMine">>),
    lists:foreach(
        fun({N, Code}) ->
            {ok, _, _, _} = eval(?AGENT, Ctx, Code),
            beamtalk_test_wait:until(fun() -> length(waiting()) =:= N end)
        end,
        lists:enumerate(Codes)
    ),
    ?assertEqual(Before, on_disk(Ctx, <<"HoldMine">>)).

over_the_websocket(#{shell := Shell} = Ctx) ->
    Before = on_disk(Ctx, <<"HoldMine">>),
    Send = fun(Jobs, Op, Params) ->
        State = #ws_state{
            authenticated = true,
            session_id = <<"autoflush-hold">>,
            session_pid = Shell,
            peer = {{127, 0, 0, 1}, 54321},
            request_jobs = Jobs,
            grant = ?AGENT
        },
        Frame = iolist_to_binary(json:encode(Params#{op => Op, id => Op})),
        beamtalk_ws_handler:websocket_handle({text, Frame}, State)
    end,
    Edit = fun(Selector) ->
        #{class => <<"HoldMine">>, selector => Selector, source => <<Selector/binary, " => 99">>}
    end,
    {[_ | _], _} = Send(false, <<"save-method">>, Edit(<<"m1">>)),
    ?assertEqual(1, length(waiting())),
    {ok, _} = Send(true, <<"save-method">>, Edit(<<"m2">>)),
    ?awaitMessage({request_job_done, _, _}, 5000),
    ?assertEqual(2, length(waiting())),
    {ok, _} = Send(true, <<"eval">>, #{code => <<"HoldMine compile: #m3 source: \"m3 => 99\"">>}),
    ?awaitMessage({eval_done, _, _, _}, 5000),
    ?assertEqual(3, length(waiting())),
    %% Showing a value can run user code too.
    {ok, Evaluating} = Send(true, <<"eval">>, #{code => <<"HoldShown new">>}),
    ?awaitMessage({eval_done, Shown, Output, Warnings}, 5000),
    {[_ | _], _} = beamtalk_ws_handler:websocket_info(
        {eval_done, Shown, Output, Warnings}, Evaluating
    ),
    ?assertEqual(4, length(waiting())),
    %% So can showing what an error carries.
    Raise = <<"Error signal: \"x\" reason: (HoldShown edits: #m5)">>,
    {ok, Raising} = Send(true, <<"eval">>, #{code => Raise}),
    ?awaitMessage({eval_error, Reason, Output1, Warnings1}, 5000),
    {[_ | _], _} = beamtalk_ws_handler:websocket_info(
        {eval_error, Reason, Output1, Warnings1}, Raising
    ),
    ?assertEqual(5, length(waiting())),
    ?assert(beamtalk_refactor_support:may_save()),
    ?assertEqual(Before, on_disk(Ctx, <<"HoldMine">>)).

a_save_writes_both(Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    save_method(?PERSON, Ctx, <<"HoldYours">>, <<"m1">>, <<"m1 => 2">>),
    ?assertNot(is_written(Ctx, <<"HoldYours">>, <<"m1 => 2">>)),
    flush(Ctx),
    ?assert(is_written(Ctx, <<"HoldMine">>, <<"m1 => 10">>)),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 2">>)),
    save_method(?PERSON, Ctx, <<"HoldYours">>, <<"m1">>, <<"m1 => 3">>),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 3">>)).

undone_edit_does_not_hold(#{shell := Shell} = Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    {value, _} = request(?PERSON, Shell, <<"revert-method">>, #{
        class => <<"HoldMine">>, selector => <<"m1">>
    }),
    ?assertEqual([], waiting()),
    save_method(?PERSON, Ctx, <<"HoldYours">>, <<"m1">>, <<"m1 => 2">>),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 2">>)),
    ?assertNot(is_written(Ctx, <<"HoldMine">>, <<"m1 => 10">>)),
    %% Or put back by hand, to what the file says: Changes does not list that either.
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 1">>),
    ?assertEqual([], waiting()).

a_newer_edit_does_not_hold(Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    save_method(?PERSON, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 12">>),
    ?assert(is_written(Ctx, <<"HoldMine">>, <<"m1 => 12">>)).

unwritable_does_not_hold(Ctx) ->
    {ok, _, _, _} = eval(?PERSON, Ctx, <<"Value subclass: HoldFileless\n  v => 1">>),
    save_method(?AGENT, Ctx, <<"HoldFileless">>, <<"v">>, <<"v => 2">>),
    save_method(?PERSON, Ctx, <<"HoldYours">>, <<"m1">>, <<"m1 => 2">>),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 2">>)),
    {ok, _, _, _} = eval(?PERSON, Ctx, <<"HoldFileless removeFromSystem">>).

a_try_does_not_hold(#{shell := Shell} = Ctx) ->
    {ok, _, _, _} = request(?AGENT, Shell, <<"try-method">>, #{
        class => <<"HoldMine">>, selector => <<"m1">>, source => <<"m1 => 10">>
    }),
    save_method(?PERSON, Ctx, <<"HoldYours">>, <<"m1">>, <<"m1 => 2">>),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 2">>)).

%% The mark is on the request: it is gone from the shell once that request is answered, also
%% when the two are evaluated at the same time.
shared_session(#{shell := Shell} = Ctx) ->
    {ok, _} = beamtalk_repl_shell:join(Shell, self()),
    Async = fun(Grant, Id, Code) ->
        beamtalk_repl_ops:with_grant(Grant, fun() ->
            beamtalk_repl_shell:eval_async(Shell, Code, self(), #{msg_id => Id})
        end)
    end,
    Async(?PERSON, <<"1">>, "HoldYours compile: #m1 source: \"m1 => 2\""),
    Async(?AGENT, <<"2">>, "HoldMine compile: #m1 source: \"m1 => 10\""),
    Async(?PERSON, <<"3">>, "HoldMine compile: #m2 source: \"m2 => 12\""),
    [?awaitMessage({eval_done, _, _, _}, 5000) || _ <- [1, 2, 3]],
    ?assertEqual([{<<"HoldMine">>, instance}], waiting()),
    ?assert(is_written(Ctx, <<"HoldYours">>, <<"m1 => 2">>)),
    ?assertNot(is_written(Ctx, <<"HoldMine">>, <<"m2 => 12">>)).

flush_is_refused(Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    [
        assert_needs_save(eval(?AGENT, Ctx, Code))
     || Code <- [
            <<"Workspace flush">>,
            <<"Workspace flush: HoldMine">>,
            <<"Workspace flush: HoldMine confirmDestructive: false">>,
            <<"Workspace flushIncludingDestructive">>,
            <<"Workspace changes flushKinds: #(#agent)">>,
            <<"Workspace changes flushKinds: #(#agent) confirmDestructive: false">>
        ]
    ],
    ?assertNot(is_written(Ctx, <<"HoldMine">>, <<"m1 => 10">>)),
    {ok, _, _, _} = eval(?PERSON, Ctx, <<"Workspace flush">>),
    ?assert(is_written(Ctx, <<"HoldMine">>, <<"m1 => 10">>)).

assert_needs_save(Answer) ->
    {error, Reason, _, _} = Answer,
    Error = beamtalk_repl_errors:ensure_structured_error(Reason),
    ?assertMatch(#beamtalk_error{kind = permission_denied}, Error),
    {beamtalk_string, Message} = Error#beamtalk_error.message,
    ?assertNotEqual(nomatch, binary:match(Message, <<"needs save access">>)).

autoflush_on_is_refused(Ctx) ->
    {ok, false, _, _} = eval(?AGENT, Ctx, <<"Workspace autoflush: false">>),
    assert_needs_save(eval(?AGENT, Ctx, <<"Workspace autoflush: true">>)),
    ?assertNot(beamtalk_workspace_meta:get_setting(autoflush, undefined)).

survives_a_restart(#{id := WorkspaceId} = Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    Entries = fun() ->
        [
            {
                beamtalk_workspace_changelog:entry_seq(E),
                beamtalk_workspace_changelog_codec:entry_to_json(E)
            }
         || E <- beamtalk_workspace_changelog:entries()
        ]
    end,
    Before = Entries(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_changelog),
    {ok, _} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    ?assertEqual(Before, Entries()),
    {_, Line} = lists:last(Before),
    ?assertMatch(#{<<"without_save">> := true}, json:decode(Line)).

changes_says_so(#{shell := Shell} = Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    save_method(?PERSON, Ctx, <<"HoldYours">>, <<"m1">>, <<"m1 => 2">>),
    {value, #{<<"entries">> := Entries}} = request([read], Shell, <<"changes">>, #{}),
    ?assertEqual([{<<"HoldMine">>, true}, {<<"HoldYours">>, false}], [
        {C, H}
     || #{<<"className">> := C, <<"holdsAutoflush">> := H} <- Entries
    ]).

%% Somebody tries out what the file says, which hides an edit that is not saved. It is the same
%% whoever made the edit, and whether or not autoflush waits for it.
hidden_by_a_try(Ctx) ->
    hidden_by_a_try(?AGENT, true, Ctx),
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    hidden_by_a_try(?AGENT, false, Ctx),
    hidden_by_a_try(?PERSON, false, Ctx).

hidden_by_a_try(Grant, Holds, #{shell := Shell} = Ctx) ->
    save_method(Grant, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    try_method(Ctx, <<"m1 => 1">>),
    {value, #{<<"entries">> := Entries}} = request([read], Shell, <<"changes">>, #{}),
    [Edit, Try] = [E || #{<<"active">> := true} = E <- Entries],
    ?assertMatch(#{<<"shadowed">> := true, <<"holdsAutoflush">> := Holds}, Edit),
    ?assertEqual([maps:get(<<"seq">>, Try)], maps:get(<<"hiddenByTries">>, Edit)),
    ?assertNotEqual(nomatch, binary:match(maps:get(<<"diff">>, Edit), <<"m1 => 10">>)),
    ?assertMatch(#{<<"clean">> := true, <<"hiddenByTries">> := []}, Try),
    %% Undoing both at once takes the edit back; undoing the method alone would bring it back.
    {value, #{<<"reverted">> := 2, <<"left">> := []}} =
        request(?PERSON, Shell, <<"revert-entries">>, #{
            seqs => [maps:get(<<"seq">>, E) || E <- [Edit, Try]]
        }),
    ?assertEqual([], beamtalk_workspace_changelog:hidden_by_tries()),
    ?assertMatch({ok, 1, _, _}, eval(?PERSON, Ctx, <<"HoldMine new m1">>)),
    ?assertNot(is_written(Ctx, <<"HoldMine">>, <<"m1 => 10">>)).

%% What somebody tried is their work, so the edit under it stays, and the answer says what to do.
under_somebodys_try(#{shell := Shell} = Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    try_method(Ctx, <<"m1 => 11">>),
    [{Edit, [_]}] = beamtalk_workspace_changelog:hidden_by_tries(),
    Undo = fun() ->
        {value, Answer} = request(?PERSON, Shell, <<"revert-entries">>, #{
            seqs => [beamtalk_workspace_changelog:entry_seq(Edit)]
        }),
        Answer
    end,
    ?assertMatch(
        #{
            <<"reverted">> := 0,
            <<"left">> := [
                #{<<"reason">> := <<"a later try of it runs in its place; undo that first">>}
            ]
        },
        Undo()
    ),
    ?assertMatch({ok, 11, _, _}, eval(?PERSON, Ctx, <<"HoldMine new m1">>)),
    {value, _} = request(?PERSON, Shell, <<"revert-method">>, #{
        class => <<"HoldMine">>, selector => <<"m1">>
    }),
    ?assertMatch({ok, 10, _, _}, eval(?PERSON, Ctx, <<"HoldMine new m1">>)),
    ?assertMatch(#{<<"reverted">> := 1, <<"left">> := []}, Undo()),
    ?assertMatch({ok, 1, _, _}, eval(?PERSON, Ctx, <<"HoldMine new m1">>)).

%% That try is no longer what runs, so nothing asks to undo it.
edited_over_a_try(#{shell := Shell} = Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    try_method(Ctx, <<"m1 => 11">>),
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 12">>),
    [First, _Try, Second] = [
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- beamtalk_workspace_changelog:active_entries()
    ],
    ?assertMatch(
        {value, #{<<"left">> := [#{<<"reason">> := <<"it was edited after that">>}]}},
        request(?PERSON, Shell, <<"revert-entries">>, #{seqs => [First, Second]})
    ).

saved_though_hidden_by_a_try(Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    try_method(Ctx, <<"m1 => 1">>),
    flush(Ctx),
    ?assertEqual([], waiting()),
    ?assertEqual([], beamtalk_workspace_changelog:hidden_by_tries()),
    ?assert(is_written(Ctx, <<"HoldMine">>, <<"m1 => 10">>)).

%% Every try of that method is named, and none of another.
every_try_is_named(Ctx) ->
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    try_method(Ctx, <<"m1 => 11">>),
    try_method(Ctx, <<"m2">>, <<"m2 => 3">>),
    try_method(Ctx, <<"m1 => 1">>),
    [{Edit, Tries}] = beamtalk_workspace_changelog:hidden_by_tries(),
    Seq = beamtalk_workspace_changelog:entry_seq(Edit),
    ?assertEqual([Seq + 1, Seq + 3], Tries).

%% A later edit replaces the one before it, so a save does not write that one.
only_a_try_hides(Ctx) ->
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    save_method(?PERSON, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 11">>),
    ?assertEqual([], beamtalk_workspace_changelog:hidden_by_tries()).

try_method(Ctx, Source) ->
    try_method(Ctx, <<"m1">>, Source).

try_method(#{shell := Shell}, Selector, Source) ->
    {ok, _, _, _} = request(?PERSON, Shell, <<"try-method">>, #{
        class => <<"HoldMine">>, selector => Selector, source => Source
    }).

off_holds_nothing(#{shell := Shell} = Ctx) ->
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    save_method(?AGENT, Ctx, <<"HoldMine">>, <<"m1">>, <<"m1 => 10">>),
    {value, #{<<"entries">> := Entries}} = request([read], Shell, <<"changes">>, #{}),
    ?assertMatch([#{<<"holdsAutoflush">> := false}], Entries).
