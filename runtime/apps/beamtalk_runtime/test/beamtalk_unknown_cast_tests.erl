%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_unknown_cast_tests).

-moduledoc """
EUnit tests for beamtalk_unknown_cast (ADR 0172 §5 and §6). What a compiled actor
does is tested in `stdlib/test/unknown_cast_test.bt`.
""".
-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

%% logger handler callback
-export([log/2]).
%% called by name, as `report_to/1` keeps it
-export([reported/1]).
%% stands in for a compiled actor
-export([handle_cast/2]).

-define(TO_KEY, {?MODULE, to}).

a_lookup_that_found_nothing_is_logged_test() ->
    watched(fun a_lookup_that_found_nothing_is_logged/0).

a_lookup_that_found_nothing_is_logged() ->
    ?assert(beamtalk_unknown_cast:handled('lok:', unknown('lok:'), state())),
    {Text, Meta} = logged(),
    ?assertEqual("Worker does not understand 'lok:', sent with !. It had no effect", Text),
    ?assertMatch(
        #{class := 'Worker', selector := 'lok:', source := cast, domain := [beamtalk, runtime]},
        Meta
    ),
    ?assertEqual(#{class => 'Worker', selector => 'lok:'}, report()).

every_other_error_is_not_handled_test() ->
    watched(fun every_other_error_is_not_handled/0).

every_other_error_is_not_handled() ->
    Other = beamtalk_error:new(type_error, 'Worker', lok),
    Raised = {error, #{error => unknown(lok)}, []},
    Errors = [
        %% another selector: the class's own doesNotUnderstand:args: sent it
        unknown(other),
        Other,
        Raised,
        {'$bt_nlr', make_ref(), nil, #{}},
        badarg
    ],
    [?assertNot(beamtalk_unknown_cast:handled(lok, Error, state())) || Error <- Errors],
    ?assertEqual(none, logged()),
    ?assertEqual(none, report()).

one_that_a_timer_sent_says_so_test() ->
    watched(fun one_that_a_timer_sent_says_so/0).

one_that_a_timer_sent_says_so() ->
    {Ref, _} = beamtalk_actor_waits:later(60000, lok, []),
    {noreply, _} = beamtalk_actor_waits:arrived(Ref, (state())#{?BT_CLASS_MOD_KEY => ?MODULE}),
    {Text, #{source := later}} = logged(),
    ?assertEqual(
        "Worker does not understand 'lok', which a timer sent (after:). It had no effect", Text
    ).

one_about_the_end_of_an_actor_says_so_test() ->
    watched(fun one_about_the_end_of_an_actor_says_so/0).

one_about_the_end_of_an_actor_says_so() ->
    State = (state())#{?BT_CLASS_MOD_KEY => ?MODULE},
    Job = #beamtalk_object{
        class = 'Job', class_mod = ?MODULE, pid = {registered, beamtalk_test_unique:atom("nobody")}
    },
    Me = #beamtalk_object{class = 'Worker', class_mod = ?MODULE, pid = self()},
    %% White-box: a method of the actor runs while its state is installed.
    Saved = beamtalk_actor_state:install(State),
    Ref = beamtalk_actor_waits:watch(Me, Job, 'lok:reason:'),
    _ = beamtalk_actor_state:uninstall(Saved),
    {noreply, _} = beamtalk_actor_waits:ended(Ref, noproc, State),
    {Text, #{source := {ended, 'Job'}}} = logged(),
    ?assertEqual(
        "Worker does not understand 'lok:reason:', "
        "sent because a watched Job ended (watch:then:). It had no effect",
        Text
    ),
    %% The notice itself is still in this process's mailbox.
    receive
        {{?BT_ENDED_TAG, _}, Ref, process, _, noproc} -> ok
    after 0 -> error(no_message)
    end.

a_cast_to_a_pid_is_logged_test() ->
    watched(fun a_cast_to_a_pid_is_logged/0).

a_cast_to_a_pid_is_logged() ->
    ok = beamtalk_message_dispatch:cast(self(), 'news:', [1]),
    {Text, #{receiver := Pid}} = logged(),
    ?assertEqual(self(), Pid),
    ?assertNotEqual(nomatch, string:find(Text, "news:! was sent to a Pid")),
    ?assertEqual(#{class => 'Pid', selector => 'news:'}, report()),
    %% `aPid perform: #news: withArguments: #(1)!` is the same cast.
    ok = beamtalk_message_dispatch:cast(self(), 'perform:withArguments:', ['news:', [1]]),
    ?assertEqual(#{class => 'Pid', selector => 'news:'}, report()),
    %% Nothing arrived.
    receive
        {'$gen_cast', _} -> ?assert(false)
    after 0 -> ok
    end.

nothing_is_reported_once_it_ended_test() ->
    watched(fun nothing_is_reported_once_it_ended/0).

nothing_is_reported_once_it_ended() ->
    ok = beamtalk_unknown_cast:report_to(none),
    ?assert(beamtalk_unknown_cast:handled(lok, unknown(lok), state())),
    ?assertMatch({_, _}, logged()),
    ?assertEqual(none, report()).

%%====================================================================
%% Helpers
%%====================================================================

%% Stands in for a compiled actor that has no such method.
handle_cast({cast, Selector, _Args, _Ctx}, State) ->
    true = beamtalk_unknown_cast:handled(Selector, unknown(Selector), State),
    {noreply, State}.

%% Run Fun with the log and the reports sent to this process.
watched(Fun) ->
    Setup = setup(),
    try
        Fun()
    after
        cleanup(Setup)
    end.

setup() ->
    persistent_term:put(?TO_KEY, self()),
    ok = beamtalk_unknown_cast:report_to(fun ?MODULE:reported/1),
    HandlerId = beamtalk_test_unique:atom("unknown_cast"),
    ok = logger:add_handler(HandlerId, ?MODULE, #{config => #{to => self()}, level => error}),
    #{level := Level} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, error),
    {HandlerId, Level}.

cleanup({HandlerId, Level}) ->
    ok = logger:set_primary_config(level, Level),
    ok = logger:remove_handler(HandlerId),
    ok = beamtalk_unknown_cast:report_to(none),
    _ = persistent_term:erase(?TO_KEY),
    _ = flush(),
    ok.

reported(Report) ->
    persistent_term:get(?TO_KEY) ! {reported, Report}.

log(#{msg := {Format, Args}, meta := Meta}, #{config := #{to := To}}) when is_list(Args) ->
    To ! {logged, lists:flatten(io_lib:format(Format, Args)), Meta},
    ok;
log(_Event, _Config) ->
    ok.

%% Both are sent by the process that logs, which is this one.
logged() ->
    receive
        {logged, Text, Meta} -> {Text, Meta}
    after 0 -> none
    end.

report() ->
    receive
        {reported, Report} -> Report
    after 0 -> none
    end.

flush() ->
    receive
        _ -> flush()
    after 0 -> ok
    end.

state() -> #{?BT_CLASS_TAG_KEY => 'Worker'}.

unknown(Selector) -> beamtalk_error:does_not_understand('Worker', Selector).
