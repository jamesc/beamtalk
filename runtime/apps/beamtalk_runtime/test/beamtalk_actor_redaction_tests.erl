%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_actor_redaction_tests).
-moduledoc """
BT-4567: `beamtalk_actor_redaction`, unit-level and through OTP.

This module doubles as a throwaway `gen_server` that speaks the compiled
actor's message shapes and whose `format_status/1` is the compiled actor's
(`beamtalk_actor_redaction:format_status(?MODULE, Status)`), with
`'__beamtalk_secrets'/0` declaring slot `token` and selector `login:`. It
also serves as a logger handler that forwards events to a test process, to
capture crash reports.
""".

-behaviour(gen_server).

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, format_status/1]).
-export(['__beamtalk_secrets'/0]).

-define(R, <<"[redacted]">>).
-define(SECRETS_OVERRIDE, bt5334_secrets_override).

%% Secret markers for the compiled-actor tests. Deliberately long and
%% non-numeric: the `~p` dumps they are searched in also hold pids and refs,
%% whose digits would match a short numeric secret by chance (BT-4855).
-define(UNLOCK_ARG_STR, "zqxv-unlock-arg-marker").
-define(UNLOCK_ARG, {beamtalk_string, <<?UNLOCK_ARG_STR>>}).
-define(UNLOCK_REPLY_STR, "reply-for-zqxv-unlock-arg-marker").
-define(UNLOCK_REPLY, {beamtalk_string, <<?UNLOCK_REPLY_STR>>}).

%%% ----------------------------------------------------------------------
%%% The throwaway actor
%%% ----------------------------------------------------------------------

'__beamtalk_secrets'() ->
    case get(?SECRETS_OVERRIDE) of
        undefined -> beamtalk_actor_redaction:merge_secrets({[token], []}, [], ['login:']);
        {raise, Reason} -> error(Reason);
        Secrets -> Secrets
    end.

%% BT-5334: the crash filter calls `Module:'__beamtalk_secrets'()` in the
%% calling process, so a test can make this module declare other secrets (or
%% raise) by setting this process-dictionary key, with no `meck` and no code
%% loading. (`meck:new`/`unload` compile, load and purge through the code
%% server, which under load blew EUnit's 5s per-test timeout.)
with_secrets_override(Override, Fun) ->
    put(?SECRETS_OVERRIDE, Override),
    try
        Fun()
    after
        erase(?SECRETS_OVERRIDE)
    end.

format_status(Status) ->
    beamtalk_actor_redaction:format_status(?MODULE, Status).

init(State) ->
    {ok, State}.

handle_call({'login:', [Pw], _Ctx}, _From, State) ->
    {reply, {ok, <<"session-for-", Pw/binary>>}, State#{token := Pw}};
handle_call({count, [], _Ctx}, _From, #{count := N} = State) ->
    {reply, {ok, N}, State}.

handle_cast({cast, 'login:', [_Pw], _Ctx}, _State) ->
    error(boom);
handle_cast({cast, bump, [], _Ctx}, #{count := N} = State) ->
    {noreply, State#{count := N + 1}}.

handle_info(_Msg, State) ->
    {noreply, State}.

start() ->
    {ok, Pid} = gen_server:start(?MODULE, #{token => <<"tok-s3cret">>, count => 7}, []),
    Pid.

%%% ----------------------------------------------------------------------
%%% Unit: format_status/2
%%% ----------------------------------------------------------------------

state_secret_slots_redacted_test() ->
    #{state := State} = beamtalk_actor_redaction:format_status(
        ?MODULE, #{state => #{token => <<"x">>, count => 1}}
    ),
    ?assertEqual(#{token => ?R, count => 1}, State).

message_shapes_test_() ->
    Ctx = #{},
    Fut = self(),
    Cases = [
        {{'login:', [pw], Ctx}, {'login:', ?R, Ctx}},
        {{'login:', [pw]}, {'login:', ?R}},
        {{cast, 'login:', [pw], Ctx}, {cast, 'login:', ?R, Ctx}},
        {{cast, 'login:', [pw]}, {cast, 'login:', ?R}},
        {{'login:', [pw], Fut, Ctx}, {'login:', ?R, Fut, Ctx}},
        {
            {'$beamtalk_wire', 1, call, 'login:', w, Ctx},
            {'$beamtalk_wire', 1, call, 'login:', ?R, Ctx}
        },
        {
            {'$beamtalk_wire', 1, cast, 'login:', w, Ctx},
            {'$beamtalk_wire', 1, cast, 'login:', ?R, Ctx}
        },
        {{'$gen_cast', {cast, 'login:', [pw], Ctx}}, {'$gen_cast', {cast, 'login:', ?R, Ctx}}},
        {
            {continue, {?BT_CONTINUE_TAG, [{'login:', [pw]}, {count, []}]}},
            {continue, {?BT_CONTINUE_TAG, [{'login:', ?R}, {count, []}]}}
        },
        {{'perform:withArguments:', ['login:', [pw]], Ctx}, {'perform:withArguments:', ?R, Ctx}},
        {
            {'perform:withArguments:', ['perform:withArguments:', ['login:', [pw]]], Ctx},
            {'perform:withArguments:', ?R, Ctx}
        },
        %% non-secret sends and foreign messages pass through
        {{count, [], Ctx}, {count, [], Ctx}},
        {{'perform:', [count], Ctx}, {'perform:', [count], Ctx}},
        {{'EXIT', self(), normal}, {'EXIT', self(), normal}}
    ],
    [
        ?_assertEqual(
            #{message => Want},
            beamtalk_actor_redaction:format_status(?MODULE, #{message => In})
        )
     || {In, Want} <- Cases
    ].

log_reply_to_secret_call_redacted_test() ->
    F1 = {self(), tag1},
    F2 = {self(), tag2},
    Log = [
        {in, {'$gen_call', F1, {'login:', [pw], #{}}}},
        {out, {ok, session}, F1, #{token => pw}},
        {in, {'$gen_call', F2, {count, [], #{}}}},
        {out, {ok, 3}, F2, #{token => pw}},
        {noreply, #{token => pw}}
    ],
    #{log := Out} = beamtalk_actor_redaction:format_status(?MODULE, #{log => Log}),
    ?assertEqual(
        [
            {in, {'$gen_call', F1, {'login:', ?R, #{}}}},
            {out, ?R, F1, #{token => ?R}},
            {in, {'$gen_call', F2, {count, [], #{}}}},
            {out, {ok, 3}, F2, #{token => ?R}},
            {noreply, #{token => ?R}}
        ],
        Out
    ).

log_reply_without_its_call_redacted_test() ->
    %% The call dropped out of the bounded log: the reply may be secret.
    Log = [{out, {ok, session}, {self(), gone}, #{}}],
    #{log := Out} = beamtalk_actor_redaction:format_status(?MODULE, #{log => Log}),
    ?assertEqual([{out, ?R, {self(), gone}, #{}}], Out).

reason_untouched_test() ->
    Status = #{reason => {secret, in, reason}},
    ?assertEqual(Status, beamtalk_actor_redaction:format_status(?MODULE, Status)).

fails_closed_when_metadata_unreadable_test() ->
    %% `missing_actor_mod` is not loaded, so its metadata cannot be read.
    Status = #{state => #{token => x}, message => m, log => [e], reason => r},
    ?assertEqual(
        #{state => ?R, message => ?R, log => [], reason => r},
        beamtalk_actor_redaction:format_status(missing_actor_mod, Status)
    ).

%%% ----------------------------------------------------------------------
%%% Through OTP
%%% ----------------------------------------------------------------------

get_status_redacts_state_and_log_test() ->
    Pid = start(),
    try
        ok = sys:log(Pid, true),
        {ok, <<"session-for-hunter2">>} = gen_server:call(Pid, {'login:', [<<"hunter2">>], #{}}),
        {ok, 7} = gen_server:call(Pid, {count, [], #{}}),
        %% Only the formatted part (`Misc`) goes through format_status/1:
        %% OTP hands back the raw `Debug` term, which holds the raw sys log,
        %% alongside it (see the beamtalk_actor_redaction moduledoc).
        {status, Pid, {module, gen_server}, [_PDict, _SysState, _Parent, _Debug, Misc]} =
            sys:get_status(Pid),
        Text = lists:flatten(io_lib:format("~p", [Misc])),
        ?assertEqual(nomatch, string:find(Text, "hunter2")),
        ?assertEqual(nomatch, string:find(Text, "tok-s3cret")),
        %% the selector, the other slot and the non-secret reply are kept
        ?assertNotEqual(nomatch, string:find(Text, "login:")),
        ?assertNotEqual(nomatch, string:find(Text, "count")),
        ?assertNotEqual(nomatch, string:find(Text, "{ok,7}"))
    after
        exit(Pid, kill)
    end.

crash_report_redacts_message_and_state_test() ->
    Capture = beamtalk_test_log:start_capture(error),
    Pid = start(),
    MRef = monitor(process, Pid),
    try
        gen_server:cast(Pid, {cast, 'login:', [<<"hunter2">>], #{}}),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        Report = await_terminate_report(Pid),
        #{last_message := LastMsg, state := State} = Report,
        ?assertEqual({'$gen_cast', {cast, 'login:', ?R, #{}}}, LastMsg),
        ?assertEqual(#{token => ?R, count => 7}, State)
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

await_terminate_report(Pid) ->
    Matches = fun
        (#{msg := {report, #{label := {gen_server, terminate}, name := Name}}}) -> Name =:= Pid;
        (_) -> false
    end,
    case beamtalk_test_log:await(Matches, 5000) of
        {ok, #{msg := {report, Report}}} -> Report;
        timeout -> error(no_terminate_report)
    end.

%%% ----------------------------------------------------------------------
%%% A compiled actor (test_fixtures/secret_vault_actor.bt)
%%% ----------------------------------------------------------------------

compiled_secrets_metadata_test() ->
    ?assertEqual(
        {[verifier], ['unlock:', 'explode:']},
        'bt@secret_vault_actor':'__beamtalk_secrets'()
    ).

compiled_actor_get_status_redacts_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Pid = element(4, 'bt@secret_vault_actor':spawn()),
    try
        ok = sys:log(Pid, true),
        ?assertEqual(
            {ok, ?UNLOCK_REPLY},
            gen_server:call(Pid, {'unlock:', [?UNLOCK_ARG], #{}})
        ),
        ?assertEqual({ok, 7}, gen_server:call(Pid, {count, [], #{}})),
        {status, Pid, {module, gen_server}, [_PDict, _SysState, _Parent, _Debug, Misc]} =
            sys:get_status(Pid),
        Text = lists:flatten(io_lib:format("~p", [Misc])),
        ?assertEqual(nomatch, string:find(Text, ?UNLOCK_ARG_STR)),
        ?assertEqual(nomatch, string:find(Text, ?UNLOCK_REPLY_STR)),
        ?assertEqual(nomatch, string:find(Text, "vault-s3cret")),
        ?assertNotEqual(nomatch, string:find(Text, "unlock:")),
        ?assertNotEqual(nomatch, string:find(Text, "{ok,7}"))
    after
        gen_server:stop(Pid)
    end.

compiled_actor_crash_report_redacts_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Capture = beamtalk_test_log:start_capture(error),
    Pid = element(4, 'bt@secret_vault_actor':spawn()),
    MRef = monitor(process, Pid),
    try
        %% A fire-and-forget cast that raises crashes the actor (ADR 0134).
        gen_server:cast(Pid, {cast, 'explode:', [<<"hunter2">>], #{}}),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        #{last_message := LastMsg, state := State} = await_terminate_report(Pid),
        ?assertEqual({'$gen_cast', {cast, 'explode:', ?R, #{}}}, LastMsg),
        ?assertMatch(#{verifier := ?R, count := 7}, State)
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

%%% ----------------------------------------------------------------------
%%% proc_lib crash report filter (BT-4666)
%%% ----------------------------------------------------------------------

%% A `{proc_lib, crash}` log event as proc_lib:crash_report/4 builds it.
crash_event(InitialCall, Messages, Dict) ->
    Info = [
        {initial_call, InitialCall},
        {pid, self()},
        {error_info, {error, boom, []}},
        {messages, Messages},
        {dictionary, Dict}
    ],
    #{
        level => error,
        msg => {report, #{label => {proc_lib, crash}, report => [Info, []]}},
        meta => #{}
    }.

crash_info(#{msg := {report, #{report := [Info, _Linked]}}}) ->
    Info.

crash_filter_redacts_queued_secret_sends_test() ->
    Call = {'$gen_call', {self(), tag}, {'login:', [pw], #{}}},
    Other = {'$gen_call', {self(), tag2}, {count, [], #{}}},
    Event = crash_event({?MODULE, init, ['Argument__1']}, [Call, Other, stray], []),
    Info = crash_info(beamtalk_actor_redaction:crash_report_filter(Event, [])),
    ?assertEqual(
        [{'$gen_call', {self(), tag}, {'login:', ?R, #{}}}, Other, stray],
        proplists:get_value(messages, Info)
    ).

crash_filter_redacts_pending_continuations_test() ->
    Pending = {'$bt_pending_continue', [{'login:', [pw]}, {count, []}]},
    Event = crash_event({?MODULE, init, ['Argument__1']}, [], [Pending, {other, kept}]),
    Info = crash_info(beamtalk_actor_redaction:crash_report_filter(Event, [])),
    ?assertEqual(
        [{'$bt_pending_continue', [{'login:', ?R}, {count, []}]}, {other, kept}],
        proplists:get_value(dictionary, Info)
    ).

crash_filter_ignores_non_actor_processes_test() ->
    Event = crash_event({some_server, init, ['Argument__1']}, [{'login:', [pw], #{}}], []),
    ?assertEqual(ignore, beamtalk_actor_redaction:crash_report_filter(Event, [])).

crash_filter_ignores_other_events_test() ->
    Event = #{level => error, msg => {string, "hello"}, meta => #{}},
    ?assertEqual(ignore, beamtalk_actor_redaction:crash_report_filter(Event, [])).

crash_filter_fails_closed_test() ->
    with_secrets_override({raise, boom}, fun() ->
        Event = crash_event({?MODULE, init, ['Argument__1']}, [m], [{k, v}]),
        Info = crash_info(beamtalk_actor_redaction:crash_report_filter(Event, [])),
        ?assertEqual(?R, proplists:get_value(messages, Info)),
        ?assertEqual(?R, proplists:get_value(dictionary, Info)),
        ?assertMatch({error, boom, _}, proplists:get_value(error_info, Info))
    end).

compiled_actor_proc_lib_report_redacts_queued_send_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Capture = beamtalk_test_log:start_capture(error),
    Pid = element(4, 'bt@secret_vault_actor':spawn()),
    MRef = monitor(process, Pid),
    try
        %% Queue a secret call behind the cast that crashes the actor, so it
        %% is still in the mailbox when proc_lib writes its crash report.
        true = erlang:suspend_process(Pid),
        gen_server:cast(Pid, {cast, 'explode:', [1], #{}}),
        Pid ! {'$gen_call', {self(), make_ref()}, {'unlock:', [?UNLOCK_ARG], #{}}},
        true = erlang:resume_process(Pid),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        Info = await_proc_lib_report(Pid),
        Messages = proplists:get_value(messages, Info),
        ?assertMatch([{'$gen_call', _, {'unlock:', ?R, _}}], Messages),
        ?assertEqual(
            nomatch, string:find(lists:flatten(io_lib:format("~p", [Info])), ?UNLOCK_ARG_STR)
        )
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

%% BT-4477: an actor started by `safe_spawn_monitored_async/2` (a `proc_lib`
%% fun, not `gen_server:start*`) is redacted in the crash report like any other.
async_spawned_actor_proc_lib_report_redacts_queued_send_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Capture = beamtalk_test_log:start_capture(error),
    {ok, {Pid, MonRef}} =
        beamtalk_actor:safe_spawn_monitored_async('bt@secret_vault_actor', #{}),
    try
        true = erlang:suspend_process(Pid),
        gen_server:cast(Pid, {cast, 'explode:', [1], #{}}),
        Pid ! {'$gen_call', {self(), make_ref()}, {'unlock:', [?UNLOCK_ARG], #{}}},
        true = erlang:resume_process(Pid),
        ?awaitMessage({'DOWN', MonRef, process, Pid, _}),
        Info = await_proc_lib_report(Pid),
        Messages = proplists:get_value(messages, Info),
        ?assertMatch([{'$gen_call', _, {'unlock:', ?R, _}}], Messages),
        ?assertEqual(
            nomatch, string:find(lists:flatten(io_lib:format("~p", [Info])), ?UNLOCK_ARG_STR)
        )
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

await_proc_lib_report(Pid) ->
    Matches = fun
        (#{msg := {report, #{label := {proc_lib, crash}, report := [Info, _]}}}) ->
            proplists:get_value(pid, Info) =:= Pid;
        (_) ->
            false
    end,
    case beamtalk_test_log:await(Matches, 5000) of
        {ok, #{msg := {report, #{report := [Info, _]}}}} -> Info;
        timeout -> error(no_proc_lib_report)
    end.

crash_filter_redacts_installed_state_cell_test() ->
    %% Defense in depth: a crash path that left the cell installed must not
    %% put secret slots in the report.
    Cell = {'$bt_actor_state', {self(), #{token => <<"tok">>, count => 1}}},
    Event = crash_event({?MODULE, init, ['Argument__1']}, [], [Cell]),
    Info = crash_info(beamtalk_actor_redaction:crash_report_filter(Event, [])),
    ?assertEqual(
        [{'$bt_actor_state', {self(), #{token => ?R, count => 1}}}],
        proplists:get_value(dictionary, Info)
    ).

crash_filter_secret_state_only_actor_test() ->
    %% An actor declaring only secretState still has its cell redacted;
    %% its queued messages pass unchanged.
    with_secrets_override({[pin], []}, fun() ->
        Cell = {'$bt_actor_state', {self(), #{pin => 1234}}},
        Msg = {'$gen_call', {self(), tag}, {'login:', [pw], #{}}},
        Event = crash_event({?MODULE, init, ['Argument__1']}, [Msg], [Cell]),
        Info = crash_info(beamtalk_actor_redaction:crash_report_filter(Event, [])),
        ?assertEqual([Msg], proplists:get_value(messages, Info)),
        ?assertEqual(
            [{'$bt_actor_state', {self(), #{pin => ?R}}}],
            proplists:get_value(dictionary, Info)
        )
    end).

%% BT-5191: secret_slots/1 fails closed. A module that cannot be loaded raises
%% (JsonMapping must not emit a secret because the metadata was unreachable);
%% a loadable module without secret metadata has none.
secret_slots_fails_closed_for_unloadable_module_test() ->
    ?assertError(
        {secret_metadata_unavailable, bt5191_no_such_module, _},
        beamtalk_actor_redaction:secret_slots(bt5191_no_such_module)
    ).

secret_slots_empty_without_metadata_test() ->
    ?assertEqual([], beamtalk_actor_redaction:secret_slots(lists)).

%%% ----------------------------------------------------------------------
%%% Plain messages, and Beamtalk's own views (BT-6762)
%%% ----------------------------------------------------------------------

plain_message_test_() ->
    Str = {beamtalk_string, <<"tok">>},
    Cases = [
        %% kept: a bare atom, and the tag of a tuple or a Value
        {tick, tick},
        {{loaded, Str}, {loaded, ?R}},
        {{'DOWN', make_ref(), process, self(), Str}, {'DOWN', ?R}},
        {#{'$beamtalk_class' => 'Definition', body => Str}, {'Definition', ?R}},
        %% has the shape of a request, but came without an envelope
        {{loaded, [Str]}, {loaded, ?R}},
        {{loaded, [Str], #{}}, {loaded, ?R}},
        %% nothing kept
        {{Str, x}, ?R},
        {Str, ?R},
        {<<"tok">>, ?R},
        {[loaded, Str], ?R},
        {{tok}, ?R},
        {{}, ?R},
        {#{key => Str}, ?R},
        {42, ?R}
    ],
    [
        ?_assertEqual(
            {Want, [{in, Want}]},
            with_secrets_override({[], ['handleInfo:']}, fun() ->
                #{message := Msg, log := Log} = beamtalk_actor_redaction:format_status(
                    ?MODULE, #{message => In, log => [{in, In}]}
                ),
                {Msg, Log}
            end)
        )
     || {In, Want} <- Cases
    ].

plain_message_kept_unless_listed_test() ->
    Status = #{message => {loaded, <<"x">>}, log => [{in, {loaded, <<"x">>}}]},
    ?assertEqual(Status, beamtalk_actor_redaction:format_status(?MODULE, Status)).

enveloped_requests_stay_readable_with_handle_info_listed_test() ->
    Call = {'$gen_call', {self(), tag}, {count, [], #{}}},
    Cast = {'$gen_cast', {cast, bump, [1], #{}}},
    Log = [{in, Call}, {in, Cast}],
    with_secrets_override({[], ['handleInfo:']}, fun() ->
        ?assertEqual(
            #{log => Log},
            beamtalk_actor_redaction:format_status(?MODULE, #{log => Log})
        )
    end).

redact_actor_state_test() ->
    State = #{'__class_mod__' => ?MODULE, token => <<"tok">>, count => 1},
    ?assertEqual(State#{token := ?R}, beamtalk_actor_redaction:redact_actor_state(State)).

redact_actor_state_leaves_others_unchanged_test_() ->
    [
        ?_assertEqual(S, beamtalk_actor_redaction:redact_actor_state(S))
     || S <- [#{token => 1}, #{'__class_mod__' => lists, token => 1}, {state, token}]
    ].

redact_actor_state_fails_closed_test() ->
    State = #{'__class_mod__' => bt6762_no_such_module, token => <<"tok">>, count => 1},
    ?assertEqual(
        State#{token := ?R, count := ?R}, beamtalk_actor_redaction:redact_actor_state(State)
    ).

-define(PLANTED_PLAIN, "zqxv-plain-message-marker").

assert_nothing_planted(Term) ->
    Text = lists:flatten(io_lib:format("~p", [Term])),
    [
        ?assertEqual({Marker, nomatch}, {Marker, string:find(Text, Marker)})
     || Marker <- [?PLANTED_PLAIN, ?UNLOCK_ARG_STR]
    ],
    Text.

%% A SecretInboxServer with `sys:log` on that holds a planted value in its
%% secret slot, and logged one as a secret argument and in plain messages.
start_planted_inbox() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Pid = element(4, 'bt@secret_inbox_server':spawn()),
    ok = sys:log(Pid, true),
    {ok, ?UNLOCK_REPLY} = gen_server:call(Pid, {'unlock:', [?UNLOCK_ARG], #{}}),
    Pid ! {beamtalk_string, <<?PLANTED_PLAIN>>},
    Pid ! {{beamtalk_string, <<?PLANTED_PLAIN>>}, x},
    Pid ! {loaded, {beamtalk_string, <<?PLANTED_PLAIN>>}},
    {ok, 7} = gen_server:call(Pid, {count, [], #{}}),
    Pid.

running_actor_shows_no_planted_value_test() ->
    Pid = start_planted_inbox(),
    try
        {status, Pid, {module, gen_server}, [_PDict, _SysState, _Parent, _Debug, Misc]} =
            sys:get_status(Pid),
        Text = assert_nothing_planted(Misc),
        ?assertNotEqual(nomatch, string:find(Text, "loaded")),
        ?assertNotEqual(nomatch, string:find(Text, "{ok,7}")),
        Cursor = beamtalk_inspector:on(Pid),
        _ = assert_nothing_planted(Cursor),
        _ = assert_nothing_planted(beamtalk_inspector:refresh(Cursor)),
        Fields = beamtalk_inspector:fieldsOf(Cursor),
        ?assertEqual([7, ?R], [V || #{value := V} <- Fields]),
        %% an actor inspecting itself seeds the cursor from the state in hand
        {ok, Own} = gen_server:call(Pid, {inspect, [], #{}}),
        _ = assert_nothing_planted(Own),
        assert_nothing_planted(beamtalk_process_navigation:status(Pid))
    after
        gen_server:stop(Pid)
    end.

crashed_actor_logs_no_planted_value_test() ->
    Capture = beamtalk_test_log:start_capture(debug),
    Pid = start_planted_inbox(),
    MRef = monitor(process, Pid),
    try
        %% The second message is still in the mailbox when the first crashes it.
        true = erlang:suspend_process(Pid),
        Pid ! {crash, {beamtalk_string, <<?PLANTED_PLAIN>>}},
        Pid ! {queued, {beamtalk_string, <<?PLANTED_PLAIN>>}},
        true = erlang:resume_process(Pid),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        #{last_message := Last, log := Log} = Terminate = await_terminate_report(Pid),
        ?assertEqual({crash, ?R}, Last),
        ?assert(lists:member({in, {loaded, ?R}}, Log)),
        ProcLib = await_proc_lib_report(Pid),
        ?assertEqual([{queued, ?R}], proplists:get_value(messages, ProcLib)),
        assert_nothing_planted([Terminate, ProcLib, beamtalk_test_log:drain()])
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

%% An actor that declares no secrets shows its log and its slots as they are.
actor_without_secrets_shows_everything_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Pid = element(4, 'bt@arithmetic_actor':spawn()),
    try
        ok = sys:log(Pid, true),
        Pid ! {loaded, <<?PLANTED_PLAIN>>},
        %% White-box: the raw state is what the views must show unchanged
        State = sys:get_state(Pid),
        {ok, Raw} = sys:log(Pid, get),
        ?assertMatch([{in, {loaded, <<?PLANTED_PLAIN>>}} | _], Raw),
        {status, Pid, _, [_PDict, _SysState, _Parent, _Debug, Misc]} = sys:get_status(Pid),
        ?assertEqual(
            [Raw], [L || {data, Items} <- Misc, {"Logged events", L} <- Items]
        ),
        ?assertEqual(State, beamtalk_inspector:subjectOf(beamtalk_inspector:on(Pid)))
    after
        gen_server:stop(Pid)
    end.
