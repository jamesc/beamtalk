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
-include("beamtalk_supervisor_internal.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, format_status/1]).
-export(['__beamtalk_secrets'/0]).
%% BT-6768: the backing module of the SecretNativeActor fixture.
-export([start_link/1]).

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

%% BT-6768: this module is also the callback module of the supervisors whose
%% reports are searched.
init({supervise, Strategy, Start, MaxChildren}) ->
    Spec = #{id => child, start => Start, restart => permanent},
    Capacity = beamtalk_supervisor_capacity:init_child_capacity(MaxChildren),
    Wrapped = beamtalk_supervisor_capacity:wrap_capped_child_spec(Spec, MaxChildren, Capacity),
    {ok, {#{strategy => Strategy, intensity => 1, period => 60}, [Wrapped]}};
init({pool, Class, Module, Start}) ->
    %% As `beamtalk_supervisor:dynamic_init/3` records the child class.
    %% White-box: the crash filter reads the child class from this entry of the report.
    put(?CHILD_CLASS_KEY, {Class, Module, actor}),
    init({supervise, simple_one_for_one, Start, infinity});
init(#{token := _, mode := fail} = Args) ->
    %% The start arguments are in the failing stack frame.
    fail_without_clause(Args);
init({marked, State}) ->
    %% As a backing module that registers itself as an actor.
    put('$beamtalk_actor', 'SecretNativeActor'),
    {ok, State};
init(State) ->
    {ok, State}.

fail_without_clause(no_such_args) -> ok.

start_link(Config) ->
    gen_server:start_link(?MODULE, Config, []).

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
    Ref = make_ref(),
    Cases = [
        {{'login:', [pw], Ctx}, {'login:', ?R, Ctx}},
        {{'login:', [pw]}, {'login:', ?R}},
        {{cast, 'login:', [pw], Ctx}, {cast, 'login:', ?R, Ctx}},
        {{cast, 'login:', [pw]}, {cast, 'login:', ?R}},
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
        %% ADR 0172: the reason of a watched actor's end is an argument of the selector
        {
            {{?BT_ENDED_TAG, 'login:'}, Ref, process, self(), {bad, pw}},
            {{?BT_ENDED_TAG, 'login:'}, Ref, process, self(), ?R}
        },
        {
            {{?BT_ENDED_TAG, count}, Ref, process, self(), {bad, pw}},
            {{?BT_ENDED_TAG, count}, Ref, process, self(), {bad, pw}}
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
    ok = start_runtime(),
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
    ok = start_runtime(),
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

%% ADR 0172: redacted per entry, and the message in the mailbox names a selector only.
crash_filter_redacts_messages_to_come_test() ->
    [Secret, Plain] = [make_ref(), make_ref()],
    Waits = {?BT_WAITS_KEY, #{Secret => {'login:', [pw]}, Plain => {'look:', [1]}}},
    Arrived = {?BT_LATER_TAG, Secret, 'login:'},
    Event = crash_event({?MODULE, init, ['Argument__1']}, [Arrived], [Waits]),
    Info = crash_info(beamtalk_actor_redaction:crash_report_filter(Event, [])),
    ?assertEqual(
        [{?BT_WAITS_KEY, #{Secret => {'login:', ?R}, Plain => {'look:', [1]}}}],
        proplists:get_value(dictionary, Info)
    ),
    ?assertEqual([Arrived], proplists:get_value(messages, Info)).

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
    ok = start_runtime(),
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
    ok = start_runtime(),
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

%% The runtime with the classes of the actors that the tests start. An earlier suite may
%% have started the runtime again, or loaded their modules before it: they have no row then.
start_runtime() ->
    lists:foreach(fun beamtalk_test_class:fixture/1, [
        'bt@secret_vault_actor',
        'bt@secret_inbox_server',
        'bt@secret_worker',
        'bt@secret_native_actor',
        'bt@arithmetic_actor'
    ]).

%% A SecretInboxServer with `sys:log` on that holds a planted value in its
%% secret slot, and logged one as a secret argument and in plain messages.
start_planted_inbox() ->
    ok = start_runtime(),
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

%%% ----------------------------------------------------------------------
%%% Answers of pending calls (ADR 0168)
%%% ----------------------------------------------------------------------

%% Hidden with no secrets declared, with some, and with `#handleInfo:` listed.
pending_answer_hidden_in_every_status_test_() ->
    Tag = [alias | make_ref()],
    Answer = {Tag, {ok, <<"hunter2">>}},
    Down = {'DOWN', make_ref(), process, self(), noproc},
    [
        {lists:flatten(io_lib:format("~p", [Secrets])), fun() ->
            Status = #{
                state => #{count => 1}, message => Answer, log => [{in, Answer}, {in, Down}]
            },
            with_secrets_override(Secrets, fun() ->
                ?assertMatch(
                    #{
                        state := #{count := 1},
                        message := {Tag, ?R},
                        log := [{in, {Tag, ?R}}, {in, _}]
                    },
                    beamtalk_actor_redaction:format_status(?MODULE, Status)
                )
            end)
        end}
     || Secrets <- [{[], []}, {[token], ['login:']}, {[], ['handleInfo:']}]
    ].

%% Without secrets nothing else changes.
only_the_answer_is_hidden_without_secrets_test() ->
    Down = {'DOWN', make_ref(), process, self(), noproc},
    Send = {'$gen_call', {self(), make_ref()}, {'login:', [<<"pw">>], #{}}},
    Reply = {out, {ok, 1}, {self(), make_ref()}, #{count => 1}},
    Status = #{
        state => #{token => <<"t">>}, message => Send, log => [{in, Down}, {in, Send}, Reply]
    },
    with_secrets_override({[], []}, fun() ->
        ?assertEqual(Status, beamtalk_actor_redaction:format_status(?MODULE, Status)),
        Event = crash_event({?MODULE, init, ['Argument__1']}, [Down, Send], [{key, value}]),
        ?assertEqual(ignore, beamtalk_actor_redaction:crash_report_filter(Event, []))
    end).

%% A compiled actor that declares nothing: the answer is in its log, and still in
%% its mailbox when it crashes.
pending_answer_hidden_in_a_compiled_actors_reports_test() ->
    ok = start_runtime(),
    Capture = beamtalk_test_log:start_capture(error),
    Pid = element(4, 'bt@arithmetic_actor':spawn()),
    MRef = monitor(process, Pid),
    try
        Answer = {[alias | make_ref()], {ok, {beamtalk_string, <<?PLANTED_PLAIN>>}}},
        ok = sys:log(Pid, true),
        Pid ! Answer,
        {status, Pid, _, [_PDict, _SysState, _Parent, _Debug, Misc]} = sys:get_status(Pid),
        assert_nothing_planted([Misc]),
        true = erlang:suspend_process(Pid),
        gen_server:cast(Pid, {cast, 'divide:', [0], #{}}),
        Pid ! Answer,
        true = erlang:resume_process(Pid),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        #{log := Log} = Terminate = await_terminate_report(Pid),
        ?assertMatch([{in, {[alias | _], ?R}} | _], Log),
        ProcLib = await_proc_lib_report(Pid),
        ?assertMatch([{[alias | _], ?R}], proplists:get_value(messages, ProcLib)),
        assert_nothing_planted([Terminate, ProcLib, beamtalk_test_log:drain()])
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

%% An actor that declares no secrets shows its log and its slots as they are.
actor_without_secrets_shows_everything_test() ->
    ok = start_runtime(),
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

%%% ----------------------------------------------------------------------
%%% Supervisor and progress reports (BT-6768)
%%% ----------------------------------------------------------------------

-define(START_ARG_STR, "zqxv-start-arg-marker").
-define(START_ARG, {beamtalk_string, <<?START_ARG_STR>>}).

%% Every shape of child start MFA `beamtalk_supervisor` builds, as
%% `{Name, Strategy, Start, ExtraArgs, MaxChildren}`. `Args` fills the secret.
child_starts(Module, Args) ->
    Sup = beamtalk_supervisor,
    Dynamic = {Sup, start_dynamic_child, [Module, #{}]},
    [
        {"static", one_for_one, {Sup, start_actor_child, [Module, Args]}, none, infinity},
        {"static, named", one_for_one,
            {Sup, start_actor_child, [Module, Args, {local, bt6768_child}]}, none, infinity},
        {"static, global", one_for_one,
            {Sup, start_global_child, [Module, Args, bt6768_global, child]}, none, infinity},
        {"dynamic, template args", simple_one_for_one, {Sup, start_dynamic_child, [Module, Args]},
            [], infinity},
        {"dynamic, startChild:", simple_one_for_one, Dynamic, [Args], infinity},
        {"dynamic, startChild:name:", simple_one_for_one, Dynamic, [Args, bt6768_child], infinity},
        {"dynamic, capped", simple_one_for_one, Dynamic, [Args], 5},
        {"dynamic, capped, template args", simple_one_for_one,
            {Sup, start_dynamic_child, [Module, Args]}, [], 5},
        {"plain OTP spec", one_for_one, {beamtalk_actor, safe_spawn_linked, [Module, Args]}, none,
            infinity}
    ].

secret_children() ->
    [
        {"compiled", 'bt@secret_worker', #{verifier => ?START_ARG}},
        {"native", 'bt@secret_native_actor', #{token => ?START_ARG, count => 1}}
    ].

start_reported_sup({_Name, Strategy, Start, Extra, Max}) ->
    process_flag(trap_exit, true),
    case supervisor:start_link(?MODULE, {supervise, Strategy, Start, Max}) of
        {ok, Sup} when is_list(Extra) -> {Sup, supervisor:start_child(Sup, Extra)};
        {ok, Sup} -> {Sup, {ok, only_child(Sup)}};
        {error, Reason} -> {none, {error, Reason}}
    end.

only_child(Sup) ->
    [{_, Pid, _, _}] = supervisor:which_children(Sup),
    Pid.

stop_reported_sup(none) ->
    ok;
stop_reported_sup(Sup) ->
    MRef = monitor(process, Sup),
    exit(Sup, shutdown),
    ?awaitMessage({'DOWN', MRef, process, Sup, _}).

%% Runs `Fun` with every log event captured at debug level; answers the events.
%% In a process of its own: `Fun` traps exits, and EUnit runs later tests in
%% the process that runs this one.
logged(Fun) ->
    ok = start_runtime(),
    {Pid, MRef} = spawn_monitor(fun() ->
        Result =
            try
                {ok,
                    beamtalk_test_log:with_capture(debug, fun() ->
                        Fun(),
                        beamtalk_test_log:collect(50)
                    end)}
            catch
                Class:Reason:Stack -> {raised, Class, Reason, Stack}
            end,
        exit({logged, Result})
    end),
    receive
        {'DOWN', MRef, process, Pid, {logged, {ok, Events}}} ->
            Events;
        {'DOWN', MRef, process, Pid, {logged, {raised, Class, Reason, Stack}}} ->
            erlang:raise(Class, Reason, Stack);
        {'DOWN', MRef, process, Pid, Other} ->
            error({logged_helper_died, Other})
    end.

supervisor_reports(Events) ->
    [R || #{msg := {report, #{label := {supervisor, _}} = R}} <- Events].

report_labels(Events) ->
    lists:usort([Kind || #{label := {supervisor, Kind}} <- supervisor_reports(Events)]).

assert_no_start_arg(Term) ->
    ?assertEqual(
        nomatch, string:find(lists:flatten(io_lib:format("~p", [Term])), ?START_ARG_STR)
    ).

%% Starts a child, crashes it so the supervisor restarts it, then stops.
start_crash_restart(ChildStart) ->
    {Sup, {ok, Child}} = start_reported_sup(ChildStart),
    try
        exit(Child, {deliberate, crash}),
        beamtalk_test_wait:until(fun() ->
            case supervisor:which_children(Sup) of
                [{_, New, _, _}] when is_pid(New) -> New =/= Child;
                _ -> false
            end
        end)
    after
        stop_reported_sup(Sup)
    end.

supervisor_reports_hide_start_args_test_() ->
    [
        {Kind ++ ", " ++ element(1, ChildStart), fun() ->
            Events = logged(fun() -> start_crash_restart(ChildStart) end),
            %% OTP writes no progress report for a dynamic child.
            Expected =
                case element(2, ChildStart) of
                    one_for_one -> [child_terminated, progress];
                    simple_one_for_one -> [child_terminated]
                end,
            ?assertEqual(Expected, report_labels(Events)),
            assert_no_start_arg(Events),
            %% only the value is replaced: the report still names the class
            ?assertNotEqual(
                nomatch,
                string:find(io_lib:format("~p", [supervisor_reports(Events)]), atom_to_list(Module))
            )
        end}
     || {Kind, Module, Args} <- secret_children(),
        ChildStart <- child_starts(Module, Args)
    ].

failed_start_hides_start_args_test_() ->
    [
        {Kind ++ ", " ++ element(1, ChildStart), fun() ->
            Events = logged(fun() ->
                {Sup, {error, Reason}} = start_reported_sup(ChildStart),
                Error = beamtalk_supervisor_errors:start_failed_error(
                    child_start_failed, 'Sup', startChild, Reason
                ),
                assert_no_start_arg(Error),
                stop_reported_sup(Sup)
            end),
            ?assertNotEqual([], Events),
            assert_no_start_arg(Events)
        end}
     || {Kind, Module, Args} <- secret_children(),
        ChildStart <- child_starts(Module, Args#{mode => fail})
    ].

%% These tests must not change the process that EUnit runs later tests in.
supervisor_tests_leave_nothing_behind_test() ->
    Before = process_info(self(), [trap_exit, messages]),
    [ChildStart | _] = child_starts('bt@secret_worker', #{verifier => ?START_ARG}),
    _ = logged(fun() -> start_crash_restart(ChildStart) end),
    ?assertEqual(Before, process_info(self(), [trap_exit, messages])).

%% A report about a class without secrets is not touched at all.
supervisor_reports_without_secrets_unchanged_test_() ->
    [
        {element(1, ChildStart), fun() ->
            Events = logged(fun() -> start_crash_restart(ChildStart) end),
            Reports = supervisor_reports(Events),
            ?assertNotEqual([], Reports),
            Text = lists:flatten(io_lib:format("~p", [Reports])),
            ?assertNotEqual(nomatch, string:find(Text, ?START_ARG_STR)),
            ?assertEqual(nomatch, string:find(Text, "[redacted]"))
        end}
     || ChildStart <- child_starts('bt@arithmetic_actor', #{value => ?START_ARG})
    ].

%% A supervisor that crashes reports its own state, which holds the child
%% specs, and the Inspector shows that state too.
supervisor_state_hides_start_args_test_() ->
    [
        {Kind ++ ", " ++ element(1, ChildStart), fun() ->
            Events = logged(fun() ->
                {Sup, {ok, _}} = start_reported_sup(ChildStart),
                Cursor = beamtalk_inspector:on(Sup),
                assert_no_start_arg(beamtalk_inspector:fieldsOf(Cursor)),
                MRef = monitor(process, Sup),
                exit(Sup, abnormal_parent_exit),
                ?awaitMessage({'DOWN', MRef, process, Sup, _})
            end),
            ?assertMatch(
                [_ | _], [
                    R
                 || #{msg := {report, #{label := {gen_server, terminate}} = R}} <- Events
                ]
            ),
            assert_no_start_arg(Events)
        end}
     || {Kind, Module, Args} <- secret_children(),
        ChildStart <- child_starts(Module, Args)
    ].

sup_event(Kind, Items) ->
    #{
        level => error,
        msg => {report, #{label => {supervisor, Kind}, report => Items}},
        meta => #{}
    }.

filtered_items(Kind, Items) ->
    #{msg := {report, #{report := Out}}} =
        beamtalk_actor_redaction:crash_report_filter(sup_event(Kind, Items), []),
    Out.

%% A nested supervisor that fails to start: the outer report's child is the
%% supervisor, and the arguments are in the reason's stack frame.
nested_start_failure_redacts_reason_test() ->
    Frames = [{?MODULE, init, [#{token => ?START_ARG, count => 1}], []} | improper],
    Reason = {shutdown, {failed_to_start_child, inner, {function_clause, Frames}}},
    Child = [{pid, undefined}, {id, sup}, {mfargs, {bt6768_no_such_sup, start_link, []}}],
    [_, {reason, Redacted}, {offender, Offender}] =
        filtered_items(start_error, [
            {errorContext, start_error}, {reason, Reason}, {offender, Child}
        ]),
    ?assertEqual(
        {shutdown,
            {failed_to_start_child, inner,
                {function_clause, [
                    {?MODULE, init, [#{token => ?R, count => 1}], []} | improper
                ]}}},
        Redacted
    ),
    ?assertEqual(Child, Offender).

supervisor_filter_ignores_other_shapes_test_() ->
    [
        ?_assertEqual(
            ignore, beamtalk_actor_redaction:crash_report_filter(sup_event(Kind, Items), [])
        )
     || {Kind, Items} <- [
            {progress, []},
            {progress, [{supervisor, s}, {started, []}]},
            {progress, [{started, [{mfargs, {lists, seq, [1, 2]}}]}]},
            %% a temporary child's arguments are not kept
            {child_terminated, [{offender, [{mfargs, {beamtalk_supervisor, f, undefined}}]}]},
            {child_terminated, [{offender, [{mfargs, {beamtalk_supervisor, f, [a | b]}}]}]},
            {something_new, [not_a_pair, {reason, <<"text">>}]}
        ]
    ].

supervisor_filter_fails_closed_test() ->
    with_secrets_override({raise, boom}, fun() ->
        Child = [{id, c}, {mfargs, {beamtalk_supervisor, f, [?MODULE, #{token => ?START_ARG}]}}],
        ?assertEqual(
            [{supervisor, s}, {reason, ?R}, {offender, [{id, c}, {mfargs, ?R}]}],
            filtered_items(child_terminated, [
                {supervisor, s}, {reason, #{token => ?START_ARG}}, {offender, Child}
            ])
        ),
        State = {state, s, [{beamtalk_supervisor, f, [?MODULE, #{token => ?START_ARG}]}]},
        ?assertEqual(?R, beamtalk_actor_redaction:redact_supervisor_state(State))
    end).

redact_supervisor_state_leaves_others_unchanged_test_() ->
    [
        ?_assertEqual(State, beamtalk_actor_redaction:redact_supervisor_state(State))
     || State <- [#{token => 1}, {}, [state], {other, {?MODULE, init, [#{token => 1}]}}]
    ].

%% The reason a failed `native:` start answers its caller is printed too.
native_start_failure_hides_start_args_test() ->
    ok = start_runtime(),
    Args = #{token => ?START_ARG, count => 1, mode => fail},
    {error, Reason} = beamtalk_test_log:quietly(fun() ->
        beamtalk_actor:safe_spawn('bt@secret_native_actor', Args)
    end),
    ?assertMatch({function_clause, [{?MODULE, _, [#{token := ?R, count := 1}], _} | _]}, Reason).

%% A secret slot named like a key of the report does not replace that key, which
%% would leave the report unprintable.
supervisor_crash_report_keeps_its_own_keys_test() ->
    with_secrets_override({[label, state, reason, token], []}, fun() ->
        Args = #{label => ?START_ARG, state => ?START_ARG, token => ?START_ARG, count => 1},
        State = {state, s, [{beamtalk_supervisor, start_actor_child, [?MODULE, Args]}]},
        Report = #{
            label => {gen_server, terminate},
            name => s,
            last_message => {'EXIT', self(), Args},
            state => State,
            log => [],
            reason => {crash, Args},
            client_info => undefined,
            process_label => undefined
        },
        Event = #{level => error, msg => {report, Report}, meta => #{}},
        #{msg := {report, Out}} = beamtalk_actor_redaction:crash_report_filter(Event, []),
        ?assertMatch(
            #{label := {gen_server, terminate}, state := {state, s, [_]}, reason := {crash, _}},
            Out
        ),
        assert_no_start_arg(Out),
        {Format, FormatArgs} = gen_server:format_log(Out),
        ?assertNotEqual(nomatch, string:find(io_lib:format(Format, FormatArgs), "terminating"))
    end).

a_start_argument_in_a_large_set_is_redacted_test() ->
    with_secrets_override({[token], []}, fun() ->
        Held = beamtalk_set:from_list([#{token => ?START_ARG} | lists:seq(1, 40)]),
        Child = {beamtalk_supervisor, start_actor_child, [?MODULE, #{held => Held}]},
        Out = beamtalk_actor_redaction:redact_supervisor_state({state, s, [Child]}),
        assert_no_start_arg(Out),
        ?assertMatch({state, s, [{_, _, [_, #{held := #{?BT_CLASS_TAG_KEY := 'Set'}}]}]}, Out)
    end).

supervisor_crash_report_fails_closed_test() ->
    with_secrets_override({raise, boom}, fun() ->
        Args = #{token => ?START_ARG},
        Report = #{
            label => {gen_server, terminate},
            name => s,
            last_message => Args,
            state => {state, s, [{beamtalk_supervisor, start_actor_child, [?MODULE, Args]}]},
            log => [Args],
            reason => {crash, Args}
        },
        Event = #{level => error, msg => {report, Report}, meta => #{}},
        #{msg := {report, Out}} = beamtalk_actor_redaction:crash_report_filter(Event, []),
        ?assertEqual(
            Report#{last_message := ?R, state := ?R, log := [], reason := ?R}, Out
        )
    end).

%% A child still being started is named only by the request, not by the state.
supervisor_crash_report_redacts_a_child_named_only_in_the_request_test() ->
    Start = {beamtalk_supervisor, start_actor_child, [?MODULE, #{token => ?START_ARG}]},
    Request = {'$gen_call', {self(), make_ref()}, {start_child, #{id => c, start => Start}}},
    Report = #{
        label => {gen_server, terminate},
        name => s,
        last_message => Request,
        state => {state, s, []},
        log => [],
        reason => {crash, Start}
    },
    Event = #{level => error, msg => {report, Report}, meta => #{}},
    #{msg := {report, Out}} = beamtalk_actor_redaction:crash_report_filter(Event, []),
    assert_no_start_arg(Out),
    ?assertMatch({'$gen_call', _, {start_child, #{id := c}}}, maps:get(last_message, Out)).

supervisor_proc_lib_event(Start) ->
    Info = [
        {initial_call, {supervisor, some_sup, ['Argument__1']}},
        {error_info, {exit, {crash, Start}, []}},
        {messages, [{'$gen_call', from, {start_child, #{id => c, start => Start}}}]},
        {dictionary, []}
    ],
    Report = #{label => {proc_lib, crash}, report => [Info, []]},
    #{level => error, msg => {report, Report}, meta => #{}}.

supervisor_proc_lib_report_redacts_start_args_test() ->
    Start = {beamtalk_supervisor, start_actor_child, [?MODULE, #{token => ?START_ARG}]},
    Out = crash_info(
        beamtalk_actor_redaction:crash_report_filter(supervisor_proc_lib_event(Start), [])
    ),
    assert_no_start_arg(Out),
    ?assertMatch({exit, {crash, {_, _, [?MODULE, _]}}, []}, proplists:get_value(error_info, Out)),
    ?assertMatch([{'$gen_call', from, _}], proplists:get_value(messages, Out)).

supervisor_proc_lib_report_without_secrets_ignored_test() ->
    Event = supervisor_proc_lib_event({lists, seq, [1, 2]}),
    ?assertEqual(ignore, beamtalk_actor_redaction:crash_report_filter(Event, [])).

supervisor_proc_lib_report_fails_closed_test() ->
    with_secrets_override({raise, boom}, fun() ->
        Start = {beamtalk_supervisor, start_actor_child, [?MODULE, #{token => ?START_ARG}]},
        Event = supervisor_proc_lib_event(Start),
        Info = crash_info(beamtalk_actor_redaction:crash_report_filter(Event, [])),
        ?assertEqual(?R, proplists:get_value(messages, Info)),
        ?assertEqual({exit, ?R, []}, proplists:get_value(error_info, Info))
    end).

%% The class is named only by the queued request, the arguments also by the reason.
supervisor_proc_lib_report_uses_one_slot_set_test() ->
    Args = #{token => ?START_ARG},
    Start = {beamtalk_supervisor, start_actor_child, [?MODULE, Args]},
    #{msg := {report, #{report := [Info, Linked]} = Report}} =
        Event = supervisor_proc_lib_event(Start),
    Info1 = lists:keyreplace(error_info, 1, Info, {error_info, {exit, {crash, Args}, []}}),
    Out = crash_info(
        beamtalk_actor_redaction:crash_report_filter(
            Event#{msg := {report, Report#{report := [Info1, Linked]}}}, []
        )
    ),
    ?assertEqual({exit, {crash, #{token => ?R}}, []}, proplists:get_value(error_info, Out)).

%%% ----------------------------------------------------------------------
%%% BT-6798: a native actor's state, a crashed pool's queued starts
%%% ----------------------------------------------------------------------

%% The Inspector's view of a `native:` actor, whose state names no class.
native_actor_state_is_redacted_test() ->
    State = #{token => ?START_ARG, count => 7},
    {ok, Pid} = gen_server:start(?MODULE, {marked, State}, []),
    try
        Cursor = beamtalk_inspector:on(Pid),
        ?assertEqual(#{token => ?R, count => 7}, beamtalk_inspector:subjectOf(Cursor)),
        assert_no_start_arg(beamtalk_inspector:refresh(Cursor)),
        assert_no_start_arg(beamtalk_inspector:printString(Cursor, 3))
    after
        gen_server:stop(Pid)
    end.

%% A backing module that does not mark its process gets the view of a foreign one.
unmarked_native_actor_state_is_redacted_test() ->
    ok = start_runtime(),
    Args = #{token => ?START_ARG, count => 7},
    {ok, Pid} = beamtalk_actor:safe_spawn('bt@secret_native_actor', Args),
    try
        Fields = beamtalk_inspector:fieldsOf(beamtalk_inspector:on(Pid)),
        ?assertEqual([#{token => ?R, count => 7}], [V || #{name := state, value := V} <- Fields])
    after
        gen_server:stop(Pid)
    end.

redact_process_state_test_() ->
    Secret = #{token => ?START_ARG, count => 1},
    Hidden = #{token => ?R, count => 1},
    {setup, fun start/0, fun gen_server:stop/1, fun(Pid) ->
        [
            {"gen_statem state",
                ?_assertEqual(
                    {open, Hidden},
                    beamtalk_actor_redaction:redact_process_state(Pid, {open, Secret})
                )},
            {"no secrets exported",
                ?_assertEqual(
                    Secret,
                    beamtalk_actor_redaction:redact_process_state(whereis(kernel_sup), Secret)
                )}
        ]
    end}.

%% A process that ended after its state was read names no module any more.
redact_process_state_of_an_ended_process_fails_closed_test() ->
    Pid = start(),
    ok = gen_server:stop(Pid),
    ?assertEqual(
        ?R, beamtalk_actor_redaction:redact_process_state(Pid, #{token => ?START_ARG})
    ).

%% A pool that crashes with `startChild:` requests still in its mailbox.
crash_pool_with_queued_start(ChildModule, Args) ->
    logged(fun() ->
        process_flag(trap_exit, true),
        Start = {beamtalk_supervisor, start_dynamic_child, [ChildModule, #{}]},
        {ok, Sup} = supervisor:start_link(?MODULE, {pool, 'Child', ChildModule, Start}),
        true = erlang:suspend_process(Sup),
        exit(Sup, abnormal_parent_exit),
        _ = gen_server:send_request(Sup, {start_child, [Args]}),
        _ = gen_server:send_request(Sup, {start_child, [Args, bt6798_child]}),
        MRef = monitor(process, Sup),
        true = erlang:resume_process(Sup),
        ?awaitMessage({'DOWN', MRef, process, Sup, _})
    end).

queued_messages(Events) ->
    [Queued] = [
        proplists:get_value(messages, Info)
     || #{msg := {report, #{label := {proc_lib, crash}, report := [Info | _]}}} <- Events
    ],
    Queued.

crashed_pool_hides_queued_start_args_test_() ->
    [
        {Kind, fun() ->
            Events = crash_pool_with_queued_start(Module, Args),
            [Slot] = [S || {S, ?START_ARG} <- maps:to_list(Args)],
            ?assertMatch(
                [
                    {'$gen_call', _, {start_child, [#{Slot := ?R}]}},
                    {'$gen_call', _, {start_child, [#{Slot := ?R}, bt6798_child]}}
                ],
                queued_messages(Events)
            ),
            assert_no_start_arg(Events)
        end}
     || {Kind, Module, Args} <- secret_children()
    ].

%% The child class, and a native one's backing module, are loaded to read the
%% secrets; if one can't be, everything is hidden.
crashed_pool_of_an_unloaded_child_class_hides_queued_start_args_test_() ->
    Vault = 'bt@secret_vault_actor',
    [
        {Title, fun() ->
            [Slot | _] = beamtalk_actor_redaction:secret_slots(Vault),
            ok = load_native_class(bt6798_native, Backing),
            _ = code:purge(Vault),
            true = code:delete(Vault),
            try
                Events = crash_pool_with_queued_start(Module, #{Slot => ?START_ARG}),
                assert_no_start_arg(Events),
                case Hidden of
                    slot ->
                        ?assertMatch(
                            [{'$gen_call', _, {start_child, [#{Slot := ?R}]}} | _],
                            queued_messages(Events)
                        );
                    all ->
                        ?assertEqual(?R, queued_messages(Events))
                end
            after
                _ = code:purge(bt6798_native),
                true = code:delete(bt6798_native)
            end
        end}
     || {Title, Module, Backing, Hidden} <- [
            {"class", Vault, none, slot},
            {"missing class", bt_no_such_module, none, all},
            {"backing module", bt6798_native, Vault, slot},
            {"missing backing module", bt6798_native, bt_no_such_module, all}
        ]
    ].

%% Loads a class module whose metadata names `Backing`, without loading that.
load_native_class(Module, Backing) ->
    Forms = [
        {attribute, 1, module, Module},
        {attribute, 1, export, [{'__beamtalk_meta', 0}]},
        {function, 1, '__beamtalk_meta', 0, [
            {clause, 1, [], [], [erl_parse:abstract(#{backing_module => Backing})]}
        ]}
    ],
    {ok, Module, Binary} = compile:forms(Forms),
    {module, Module} = code:load_binary(Module, atom_to_list(Module), Binary),
    ok.

crashed_pool_without_secrets_shows_queued_start_args_test() ->
    Args = #{value => ?START_ARG},
    ?assertMatch(
        [
            {'$gen_call', _, {start_child, [Args]}},
            {'$gen_call', _, {start_child, [Args, bt6798_child]}}
        ],
        queued_messages(crash_pool_with_queued_start('bt@arithmetic_actor', Args))
    ).

%% A slot declared secret hides the value it holds; in another slot, the value's
%% own secret fields are hidden. Here all of them: its class is not known, so its
%% declaration cannot be read (BT-6812).
crash_log_hides_a_value_in_a_secret_slot_and_its_secret_fields_test() ->
    Value = fun(Text) -> #{?BT_CLASS_TAG_KEY => 'BtTok', secret => Text} end,
    Events = logged(fun() ->
        {ok, Pid} = gen_server:start(
            ?MODULE, #{token => Value(<<"in-secret-slot">>), count => Value(<<"in-open-slot">>)}, []
        ),
        MRef = monitor(process, Pid),
        gen_server:cast(Pid, {cast, 'login:', [Value(<<"in-secret-send">>)], #{}}),
        ?awaitMessage({'DOWN', MRef, process, Pid, _})
    end),
    [Report] = [R || #{msg := {report, #{label := {gen_server, terminate}} = R}} <- Events],
    ?assertEqual(
        #{token => ?R, count => Value(?R)}, maps:get(state, Report)
    ),
    Text = lists:flatten(io_lib:format("~p", [Events])),
    ?assertEqual(nomatch, string:find(Text, "in-secret-slot")),
    ?assertEqual(nomatch, string:find(Text, "in-open-slot")),
    ?assertEqual(nomatch, string:find(Text, "in-secret-send")).

%% BT-7436: a class outlives its superclass when only the superclass's file is removed. Its
%% declaration then can't be read, so it counts as one that has secrets, and
%% `forget_secrets/0` removes it instead of raising.
class_whose_superclass_module_is_gone_test_() ->
    {setup, fun() -> beamtalk_test_boot:start_app(beamtalk_runtime) end, fun(_) -> ok end, fun() ->
        Class = 'Bt7436Orphan',
        Module = 'bt@bt7436_orphan',
        ok = load_orphan(Module, 'bt@bt7436_gone'),
        Class = beamtalk_test_class:start(Class, #{module => Module, superclass => 'Object'}),
        try
            ?assertError(undef, Module:'__beamtalk_secrets'()),
            ?assert(beamtalk_actor_redaction:module_has_secrets(Module)),
            ?assert(beamtalk_actor_redaction:class_has_secrets(Class)),
            ?assert(beamtalk_actor_redaction:project_may_have_secrets()),
            ok = beamtalk_test_class:forget_secrets(),
            ?assertNot(beamtalk_class_registry:class_exists(Class)),
            ?assertEqual(false, code:is_loaded(Module))
        after
            ok = beamtalk_test_class:stop(Class),
            _ = code:purge(Module),
            _ = code:delete(Module)
        end
    end}.

%% Loads a class module that asks `Gone`, its superclass's module, for the secrets it inherits.
load_orphan(Module, Gone) ->
    Forms = [
        {attribute, 1, module, Module},
        {attribute, 1, export, [{'__beamtalk_secrets', 0}]},
        {function, 1, '__beamtalk_secrets', 0, [
            {clause, 1, [], [], [
                {call, 1, {remote, 1, {atom, 1, Gone}, {atom, 1, '__beamtalk_secrets'}}, []}
            ]}
        ]}
    ],
    {ok, Module, Binary} = compile:forms(Forms),
    {module, Module} = code:load_binary(Module, atom_to_list(Module), Binary),
    ok.
