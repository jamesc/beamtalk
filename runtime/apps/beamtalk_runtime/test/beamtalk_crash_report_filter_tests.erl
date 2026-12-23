%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_crash_report_filter_tests).
-moduledoc """
BT-4820: `beamtalk_crash_report_filter` against real OTP crash reports.

A throwaway module named like a compiled class module
(`bt@bt4820pkg@bt4820_crasher`, registered as class `Bt4820Crasher`) crashes in
a `handleInfo:` handler under `gen_server`, under `proc_lib`, and under a
supervisor. The reports are captured with a logger handler, run through the
filter installed as in the runtime, and formatted with `logger_formatter`.
Reports are built by the OTP version running the tests, so CI covers every
OTP in the supported window.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([log/2]).

-define(MOD, 'bt@bt4820pkg@bt4820_crasher').
-define(HANDLER, bt4820_capture).
-define(RAW, <<"bt@bt4820pkg@bt4820_crasher:">>).

crash_report_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [
            %% BT-5051: each case gets its own timeout. A timeout around the {setup, ...}
            %% would not reach the cases, which keep EUnit's 5 s default; that kills a case
            %% before await/1's 5 s wait can raise its `no_report` diagnostic. 15 s bounds one
            %% case: await/1's 5 s wait plus the translation work and slack.
            {Title, {timeout, 15, Fun}}
         || {Title, Fun} <- [
                {"gen_server terminate names Class>>selector", fun gen_server_terminate/0},
                {"proc_lib keyword-selector frame (quoted atom) is renamed",
                    fun proc_lib_keyword_selector/0},
                {"proc_lib crash renders initial_call and stacktrace", fun proc_lib_crash/0},
                {"supervisor child report renders mfargs", fun supervisor_child/0},
                {"raw MFA stays in the report term", fun raw_stays_in_report/0},
                {"REPL eval frames are translated like the renderer treats them",
                    fun repl_eval_frame/0},
                {"unrecognised reports pass through", fun passthrough/0},
                {"malformed report: warn, untranslated, hook still installed",
                    fun malformed_report/0}
            ]
        ]
    end}.

%%% Setup

setup() ->
    beamtalk_test_boot:registry(),
    load_crasher(),
    _ = beamtalk_test_class:start('Bt4820Crasher', #{
        superclass => none, methods => #{}, class_methods => #{}, module => ?MOD
    }),
    ok = logger:add_handler(?HANDLER, ?MODULE, #{level => all}),
    %% Only remove the filter in cleanup if this setup is the one that added it.
    #{filters := Before} = logger:get_primary_config(),
    Installed = not lists:keymember(beamtalk_crash_report_filter, 1, Before),
    ok = beamtalk_crash_report_filter:install(),
    process_flag(trap_exit, true),
    Installed.

cleanup(Installed) ->
    _ =
        case Installed of
            true -> logger:remove_primary_filter(beamtalk_crash_report_filter);
            false -> ok
        end,
    _ = logger:remove_handler(?HANDLER),
    beamtalk_test_class:stop_graceful('Bt4820Crasher'),
    beamtalk_test_module:unload(?MOD),
    %% Later suites run in this process too.
    process_flag(trap_exit, false).

%% Own handler kept (not beamtalk_test_log): it is installed alongside a primary
%% filter under test, and events are routed by registered name across processes.
%% EUnit runs `setup` in another process than the tests: each test claims
%% the capture by registering itself (see drain/0).
log(Event, _Config) ->
    case whereis(bt4820_test) of
        undefined -> ok;
        Pid -> Pid ! {captured, Event}
    end,
    ok.

%% gen_server / supervisor / proc_lib callbacks of the "actor".
load_crasher() ->
    Src =
        "-module('bt@bt4820pkg@bt4820_crasher').\n"
        "-export([init/1, handle_call/3, handle_cast/2, handle_info/2, 'handleInfo:'/2,\n"
        " start_link/0, crash/0, 'at:put:'/0]).\n"
        "init(S) -> {ok, S}.\n"
        "handle_call(_, _, S) -> {reply, ok, S}.\n"
        "handle_cast(_, S) -> {noreply, S}.\n"
        "handle_info(M, S) -> 'handleInfo:'(M, S).\n"
        "'handleInfo:'(_M, _S) -> erlang:error(boom).\n"
        "start_link() -> gen_server:start_link('bt@bt4820pkg@bt4820_crasher', #{}, []).\n"
        "crash() -> erlang:error(boom).\n"
        "'at:put:'() -> erlang:error(boom).\n",
    beamtalk_test_module:load(?MOD, Src).

%%% Cases

gen_server_terminate() ->
    drain(),
    {ok, Pid} = gen_server:start(?MOD, #{}, []),
    Pid ! trigger,
    Event = await(Pid, fun
        ({gen_server, terminate}) -> true;
        (_) -> false
    end),
    Text = format(Event),
    ?assertNotEqual(nomatch, binary:match(Text, <<"Bt4820Crasher>>handleInfo:">>)),
    ?assertEqual(nomatch, binary:match(Text, ?RAW)).

proc_lib_keyword_selector() ->
    drain(),
    Pid = proc_lib:spawn(?MOD, 'at:put:', []),
    Event = await(Pid, fun
        ({proc_lib, crash}) -> true;
        (_) -> false
    end),
    Text = format(Event),
    ?assertNotEqual(nomatch, binary:match(Text, <<"Bt4820Crasher>>at:put:">>)),
    ?assertEqual(nomatch, binary:match(Text, ?RAW)).

proc_lib_crash() ->
    drain(),
    Pid = proc_lib:spawn(?MOD, crash, []),
    Event = await(Pid, fun
        ({proc_lib, crash}) -> true;
        (_) -> false
    end),
    Text = format(Event),
    ?assertNotEqual(nomatch, binary:match(Text, <<"Bt4820Crasher>>crash">>)),
    ?assertEqual(nomatch, binary:match(Text, ?RAW)).

supervisor_child() ->
    drain(),
    {ok, Sup} = supervisor:start_link(
        {local, bt4820_sup},
        bt4820_sup_cb,
        []
    ),
    unlink(Sup),
    [{_, Child, _, _}] = supervisor:which_children(Sup),
    Child ! trigger,
    Event = await(Sup, fun
        ({supervisor, child_terminated}) -> true;
        (_) -> false
    end),
    Text = format(Event),
    ?assertNotEqual(
        nomatch, binary:match(Text, <<"{mfargs,{<<\"Bt4820Crasher>>start_link\">>,[]}}">>)
    ),
    ?assertEqual(nomatch, binary:match(Text, ?RAW)),
    exit(Sup, shutdown).

raw_stays_in_report() ->
    drain(),
    {ok, Pid} = gen_server:start(?MOD, #{}, []),
    Pid ! trigger,
    #{msg := {report, Report}} = await(Pid, fun
        ({gen_server, terminate}) -> true;
        (_) -> false
    end),
    Raw = iolist_to_binary(io_lib:format("~tp", [maps:get(reason, Report)])),
    ?assertNotEqual(nomatch, binary:match(Raw, <<"bt@bt4820pkg@bt4820_crasher">>)).

passthrough() ->
    Cb = fun(R) -> {"~tp", [R]} end,
    Meta = #{report_cb => Cb},
    Unknown = #{msg => {report, #{label => {other, thing}}}, meta => Meta},
    ?assertEqual(ignore, beamtalk_crash_report_filter:filter(Unknown, [])),
    NoBt = #{
        msg =>
            {report, #{label => {gen_server, terminate}, reason => {oops, [{lists, foo, 1, []}]}}},
        meta => Meta
    },
    ?assertEqual(ignore, beamtalk_crash_report_filter:filter(NoBt, [])),
    ?assertEqual(
        ignore, beamtalk_crash_report_filter:filter(#{msg => {string, "x"}, meta => #{}}, [])
    ),
    ?assertEqual(ignore, beamtalk_crash_report_filter:filter(garbage, [])).

repl_eval_frame() ->
    Cb = fun(R) -> {"~tp", [R]} end,
    Mfa = {beamtalk_repl_eval_4820, 'doit', 0},
    Report = #{
        label => {gen_server, terminate}, reason => {boom, [erlang:append_element(Mfa, [])]}
    },
    Event = #{msg => {report, Report}, meta => #{report_cb => Cb}},
    #{meta := #{report_cb := NewCb}} = beamtalk_crash_report_filter:filter(Event, []),
    {"~ts", [Text]} = NewCb(Report),
    Printed = unicode:characters_to_binary(Text),
    ?assertNotEqual(
        nomatch, binary:match(Printed, beamtalk_stack_frame:render_mfa(Mfa))
    ),
    ?assertEqual(nomatch, binary:match(Printed, <<"beamtalk_repl_eval_4820:doit/0">>)).

malformed_report() ->
    drain(),
    Bad = #{
        msg =>
            {report, #{label => {supervisor, child_terminated}, report => [{offender, [a | b]}]}},
        meta => #{report_cb => fun(R) -> {"~tp", [R]} end}
    },
    ?assertEqual(ignore, beamtalk_crash_report_filter:filter(Bad, [])),
    ?awaitMessage(
        {captured, #{msg := {report, #{label := {beamtalk, crash_report_translation_failed}}}}},
        2000
    ),
    #{filters := Filters} = logger:get_primary_config(),
    ?assert(lists:keymember(beamtalk_crash_report_filter, 1, Filters)).

%%% Helpers

format(Event) ->
    unicode:characters_to_binary(logger_formatter:format(Event, #{single_line => false})).

%% The report that `Pid` itself logged: a server of an earlier test logs its
%% `proc_lib` crash after the `terminate` report that ended that test.
await(Pid, Match) ->
    receive
        {captured, #{msg := {report, #{label := L}}, meta := #{pid := Pid}} = E} ->
            case Match(L) of
                true -> E;
                false -> await(Pid, Match)
            end;
        {captured, _} ->
            await(Pid, Match)
    after 5000 ->
        %% BT-5051: name what the wait saw, not just that it expired. A primary
        %% level left at `none` by an earlier cancelled test looks the same as
        %% a slow logger from here.
        error(
            {no_report, [
                {primary_level, maps:get(level, logger:get_primary_config())},
                {handler_installed, lists:member(?HANDLER, logger:get_handler_ids())},
                {mailbox, element(2, process_info(self(), messages))}
            ]}
        )
    end.

drain() ->
    try
        unregister(bt4820_test)
    catch
        error:badarg -> ok
    end,
    true = register(bt4820_test, self()),
    process_flag(trap_exit, true),
    drain_mailbox().

drain_mailbox() ->
    receive
        {captured, _} -> drain_mailbox()
    after 0 -> ok
    end.
