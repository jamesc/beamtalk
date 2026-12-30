%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_crash_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
EUnit tests for `beamtalk_actor_crash` (BT-7386): what is shown of the crash of an actor.

Each test crashes a compiled actor. This module is the logger handler: it describes the
crash in the process that ends, as the workspace's handler does, and sends the answer to
the test.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([log/2]).
%% A supervisor of one actor.
-export([init/1]).

-define(HANDLER, bt7386_crash_test).

log(Event, #{config := #{owner := Owner}}) ->
    case beamtalk_actor_crash:crashed(Event) of
        {ok, Class} -> Owner ! {crash, self(), beamtalk_actor_crash:describe(Event, Class)};
        ignore -> Owner ! {no_crash, self()}
    end,
    ok.

init({Name, Fun}) ->
    Child = #{id => fuse, start => {erlang, apply, [Fun, [Name]]}, restart => temporary},
    {ok, {#{}, [Child]}}.

crash_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        fun a_strange_stack_does_not_hide_the_crash/0,
        fun a_reason_of_an_unknown_actor_is_shown/0,
        fun arguments_in_a_nested_stack_are_not_shown/0,
        fun a_redefined_class_with_secrets_still_counts/0,
        fun a_big_reason_is_not_looked_through/0,
        fun the_request_of_a_failed_call_is_not_shown/0,
        fun an_error_of_an_unknown_class_shows_no_reason/0,
        fun an_error_has_its_text_and_method/0,
        fun an_error_in_the_standard_library_is_shown_in_the_projects_method/0,
        fun a_reason_without_an_error_has_no_place/0,
        fun a_normal_end_is_no_crash/0,
        fun a_kill_is_no_crash/0,
        fun another_process_is_no_actor/0,
        fun what_it_held_is_short_text/0,
        fun a_long_reason_is_cut/0,
        fun a_native_module_that_is_loaded_later_hides_nothing/0,
        fun a_project_with_secrets_shows_no_reason/0,
        fun an_actor_with_secrets_shows_no_reason/0,
        fun an_error_of_another_actor_with_secrets_shows_no_reason/0,
        fun a_value_with_a_secret_field_is_not_shown/0,
        fun a_later_declaration_hides_earlier_values/0,
        fun the_kind_of_error_is_a_class_that_is_known/0,
        fun its_supervisor_and_name_are_known/0
    ]}.

setup() ->
    _ = beamtalk_test_class:fixture('bt@fuse_actor'),
    _ = beamtalk_test_class:fixture('bt@secret_key_holder'),
    %% No reason is shown while one is there; a test that needs one loads it.
    beamtalk_test_class:forget_secrets().

cleanup(_) ->
    ok.

%%% The error

an_error_has_its_text_and_method() ->
    Pid = fuse(),
    Crash = crash_of(Pid, blow, []),
    ?assertMatch(
        #{
            class := <<"FuseActor">>,
            name := nil,
            supervisor := nil,
            error := <<"Error">>,
            reason := <<"blown">>,
            place := #{class := <<"FuseActor">>, class_side := false, selector := <<"blow">>}
        },
        Crash
    ),
    ?assertEqual(list_to_binary(pid_to_list(Pid)), maps:get(pid, Crash)).

an_error_in_the_standard_library_is_shown_in_the_projects_method() ->
    #{reason := Reason, place := Place} = crash_of(fuse(), divide, []),
    ?assert(is_binary(Reason)),
    ?assertMatch(
        #{class := <<"FuseActor">>, selector := <<"divide">>, line := Line} when is_integer(Line),
        Place
    ).

a_reason_without_an_error_has_no_place() ->
    #{reason := Reason, place := Place} = crash_of(fuse(), quit, []),
    ?assertNotEqual(nomatch, binary:match(Reason, <<"broken">>)),
    ?assertEqual(nil, Place).

a_long_reason_is_cut() ->
    Long = {beamtalk_string, binary:copy(<<"wö\nrd"/utf8>>, 1000)},
    #{reason := Reason} = crash_of(fuse(), 'blowWith:', [Long]),
    ?assertEqual(301, string:length(Reason)),
    ?assertEqual(nomatch, binary:match(Reason, <<"\n">>)).

%%% What is no crash

a_normal_end_is_no_crash() ->
    lists:foreach(
        fun(End) -> ?assertEqual(none, reported(fuse(), End)) end,
        [
            fun(Pid) -> gen_server:stop(Pid) end,
            fun(Pid) -> gen_server:stop(Pid, shutdown, 1000) end,
            fun(Pid) -> gen_server:cast(Pid, {cast, leave, [], #{}}) end
        ]
    ).

a_kill_is_no_crash() ->
    ?assertEqual(none, reported(fuse(), fun(Pid) -> exit(Pid, kill) end)).

another_process_is_no_actor() ->
    {ok, Pid} = gen_server:start(beamtalk_actor_redaction_tests, #{count => none}, []),
    ?assertEqual(
        no_crash, reported(Pid, fun(P) -> gen_server:cast(P, {cast, bump, [], #{}}) end)
    ),
    %% Nor is the report of another process one of this.
    Event = #{
        level => error,
        msg => {report, #{label => {gen_server, terminate}, reason => boom, state => #{}}},
        meta => #{pid => Pid, time => 0, gl => group_leader()}
    },
    ?assertEqual(ignore, beamtalk_actor_crash:crashed(Event)).

%%% What it held

what_it_held_is_short_text() ->
    #{held := Held} = crash_of(fuse(), blow, []),
    ?assertEqual(
        [
            {<<"amps">>, <<"3">>},
            {<<"held">>, <<"nil">>},
            {<<"label">>, <<"\"kitchen\"">>},
            {<<"wires">>, <<"a List">>}
        ],
        Held
    ).

%%% Secrets

with_vault(Fun) ->
    _ = beamtalk_test_class:fixture('bt@secret_vault_actor'),
    try
        Fun()
    after
        beamtalk_test_class:forget_secrets()
    end.

with_key(Fun) ->
    ok = beamtalk_test_class:ensure_fixture_loaded('SecretApiKey', 'bt@secret_api_key'),
    try
        Fun()
    after
        beamtalk_test_class:forget_secrets()
    end.

an_actor_with_secrets_shows_no_reason() ->
    with_vault(fun vault_crash/0).

vault_crash() ->
    Pid = element(4, 'bt@secret_vault_actor':spawn()),
    Crash = crash_of(Pid, 'explode:', [{beamtalk_string, <<"hunter2">>}]),
    ?assertMatch(
        #{
            error := <<"Error">>,
            reason := hidden,
            place := #{class := <<"SecretVaultActor">>, selector := <<"explode:">>},
            held := [{<<"count">>, <<"7">>}, {<<"verifier">>, <<"[redacted]">>}]
        },
        Crash
    ),
    assert_nowhere("hunter2", Crash),
    assert_nowhere("vault-s3cret", Crash).

an_error_of_another_actor_with_secrets_shows_no_reason() ->
    with_vault(fun crash_by_vault/0).

crash_by_vault() ->
    Vault = 'bt@secret_vault_actor':spawn(),
    try
        Crash = crash_of(fuse(), 'ask:', [Vault]),
        ?assertMatch(#{class := <<"FuseActor">>, reason := hidden}, Crash),
        assert_nowhere("deliberate", Crash),
        assert_nowhere("hunter2", Crash)
    after
        beamtalk_test_proc:stop(element(4, Vault))
    end.

a_value_with_a_secret_field_is_not_shown() ->
    with_key(fun crash_with_key/0).

crash_with_key() ->
    Key = 'bt@secret_api_key':'new'(#{
        owner => {beamtalk_string, <<"ann">>}, key => {beamtalk_string, <<"zqxv-key-marker">>}
    }),
    Pid = fuse(),
    _ = gen_server:call(Pid, {'hold:', [Key], #{}}),
    #{held := Held} = Crash = crash_of(Pid, 'blowWith:', [Key]),
    ?assertEqual({<<"held">>, <<"a SecretApiKey">>}, lists:keyfind(<<"held">>, 1, Held)),
    assert_nowhere("zqxv-key-marker", Crash),
    Holder = element(4, 'bt@secret_key_holder':spawn()),
    assert_nowhere("zqxv-key-marker", crash_of(Holder, 'explode:', [Key])).

%% The native module of that fixture declares secrets. `another_process_is_no_actor/0` loads it, and in
%% a random order nothing had before (BT-7468).
a_native_module_that_is_loaded_later_hides_nothing() ->
    Native = beamtalk_actor_redaction_tests,
    _ = beamtalk_test_class:fixture('bt@secret_native_actor'),
    ok = beamtalk_test_module:unload(Native),
    ok = beamtalk_test_class:forget_secrets(),
    {module, Native} = code:ensure_loaded(Native),
    ?assertMatch(#{reason := <<"blown">>}, crash_of(fuse(), blow, [])).

%% Any class can be handed a secret, and no stack shows by whom.
a_project_with_secrets_shows_no_reason() ->
    with_vault(fun() ->
        ?assertMatch(
            #{error := <<"Error">>, reason := hidden, place := #{selector := <<"blow">>}},
            crash_of(fuse(), blow, [])
        )
    end),
    with_key(fun() ->
        ?assertMatch(#{reason := hidden}, crash_of(fuse(), blow, [])),
        ?assertMatch(
            #{error := <<"TypeError">>, reason := hidden}, ended_with({{badmap, 1}, []})
        )
    end),
    ?assertMatch(#{reason := <<"blown">>}, crash_of(fuse(), blow, [])).

%% An entry can be from a time when its class declared less, also one whose text was hidden
%% for another reason.
a_later_declaration_hides_earlier_values() ->
    Shown = fun(Class, Reason, Slots) ->
        Crash = #{class => Class, reason => Reason, held => [{Slot, <<"3">>} || Slot <- Slots]},
        [#{reason := Now, held := Held}] = beamtalk_actor_crash:hide_declared([Crash]),
        {Now, [Value || {_Slot, Value} <- Held]}
    end,
    Hidden = <<"[redacted]">>,
    Fuse = [<<"amps">>, <<"label">>],
    ?assertEqual({<<"blown">>, [<<"3">>, <<"3">>]}, Shown(<<"FuseActor">>, <<"blown">>, Fuse)),
    with_vault(fun() ->
        [
            ?assertEqual(
                {hidden, [<<"3">>, Hidden]},
                Shown(<<"SecretVaultActor">>, Reason, [<<"count">>, <<"verifier">>])
            )
         || Reason <- [<<"blown">>, hidden]
        ],
        %% Another class declared it.
        ?assertEqual({hidden, [<<"3">>, <<"3">>]}, Shown(<<"FuseActor">>, hidden, Fuse))
    end),
    %% Nobody can say what a slot was that has another name now, or a class that isn't there.
    ?assertEqual(
        {hidden, [<<"3">>, Hidden]}, Shown(<<"FuseActor">>, hidden, [<<"amps">>, <<"oldName">>])
    ),
    ?assertEqual(
        {hidden, [Hidden, Hidden]}, Shown(<<"Bt7386NoSuchClass">>, hidden, Fuse)
    ).

%%% Reasons that no Beamtalk code makes

%% The kind is shown when the text is hidden, so it can't be any name in a term.
the_kind_of_error_is_a_class_that_is_known() ->
    Made = fun(Name) ->
        maps:put(
            ?BT_CLASS_TAG_KEY,
            Name,
            beamtalk_exception_handler:wrap(beamtalk_error:new(boom, 'Fuse'))
        )
    end,
    Reasons = [Made('zqxv-kind-marker'), {Made('zqxv-kind-marker'), []}],
    [assert_nowhere("zqxv-kind-marker", ended_with(Reason)) || Reason <- Reasons],
    ?assertMatch(#{error := <<"TypeError">>}, ended_with(Made('TypeError'))).

a_strange_stack_does_not_hide_the_crash() ->
    Frame = {'bt@fuse_actor', '__method_blow', 4, []},
    lists:foreach(
        fun(Stack) ->
            ?assertMatch(#{reason := <<_/binary>>, place := _}, ended_with({boom, Stack}))
        end,
        [[Frame | improper], [Frame, not_a_frame], [{'bt@fuse_actor', '__method_blow', 4, [a | b]}]]
    ).

%% The runtime has no class for a process that is gone.
a_reason_of_an_unknown_actor_is_shown() ->
    Exception = beamtalk_exception_handler:wrap(beamtalk_error:actor_dead(unknown, foo)),
    Stack = [{beamtalk_actor_send, send, 3, []}],
    ?assertMatch(#{reason := <<"This actor has ended", _/binary>>}, ended_with({Exception, Stack})).

arguments_in_a_nested_stack_are_not_shown() ->
    Frame = {m, f, [<<"arg-marker">>], []},
    Bif = {erlang, atom_to_list, [<<"arg-marker">>], [{error_info, #{}}]},
    lists:foreach(
        fun(Nested) ->
            Crash = ended_with({failed, why, {function_clause, [Nested]}}),
            ?assertMatch(#{reason := hidden}, Crash),
            assert_nowhere("arg-marker", Crash)
        end,
        [Frame, Bif]
    ),
    %% Those of its own stack are taken away before.
    ?assertMatch(#{reason := <<_/binary>>}, ended_with({function_clause, [Frame]})).

%% An actor of before still runs the module that the class had.
a_redefined_class_with_secrets_still_counts() ->
    with_vault(fun() ->
        ok = beamtalk_test_class_row:delete('SecretVaultActor'),
        ?assertMatch(#{reason := hidden}, crash_of(fuse(), blow, []))
    end).

a_big_reason_is_not_looked_through() ->
    Bits = <<0:7, (binary:copy(<<"x">>, 1_000_000))/binary>>,
    %% Not with an actor: the log would print them in full.
    lists:foreach(
        fun(Big) ->
            ?assert(beamtalk_actor_redaction:may_name_secrets('FuseActor', {weird, Big}))
        end,
        [Bits, 1 bsl 4_000_000, -(1 bsl 1000)]
    ),
    ?assertNot(beamtalk_actor_redaction:may_name_secrets('FuseActor', {weird, 1 bsl 200})),
    ?assertMatch(#{reason := hidden}, ended_with({weird, binary:copy(<<"x">>, 1_000_000)})),
    ?assertMatch(#{reason := hidden}, ended_with({weird, lists:seq(1, 50_000)})).

the_request_of_a_failed_call_is_not_shown() ->
    Call = {timeout, {gen_server, call, [self(), {'login:', [<<"pw-marker">>], #{}}, 5000]}},
    assert_nowhere("pw-marker", ended_with(Call)),
    Crash = ended_with({some, Call}),
    ?assertMatch(#{reason := hidden}, Crash),
    assert_nowhere("pw-marker", Crash).

an_error_of_an_unknown_class_shows_no_reason() ->
    Error = #beamtalk_error{
        kind = user_error,
        class = 'Bt7386Remote',
        message = {beamtalk_string, <<"bad marker">>},
        details = #{}
    },
    Exception = #{?BT_CLASS_TAG_KEY => 'Error', error => Error},
    ?assertMatch(#{reason := hidden}, ended_with({Exception, []})),
    ?assertMatch(#{reason := hidden}, ended_with({boom, [{'bt@bt7386_remote', f, 1, []}]})).

%% The process that ends has no supervisor's or sender's part in it.
ended_with(Reason) ->
    reported(fuse(), fun(Pid) -> gen_server:stop(Pid, Reason, 5000) end).

%%% Its supervisor

its_supervisor_and_name_are_known() ->
    Start = fun(Name) ->
        {ok, Pid} = gen_server:start_link({local, Name}, 'bt@fuse_actor', #{}, []),
        {ok, Pid}
    end,
    {ok, Sup} = supervisor:start_link(?MODULE, {bt7386_fuse, Start}),
    try
        ?assertMatch(
            #{supervisor := ?MODULE, name := <<"bt7386_fuse">>},
            crash_of(whereis(bt7386_fuse), blow, [])
        )
    after
        beamtalk_test_proc:stop(Sup)
    end.

%%% Helpers

fuse() ->
    element(4, 'bt@fuse_actor':spawn()).

%% What is shown after the message `Selector` was sent to `Pid`, which ends.
crash_of(Pid, Selector, Arguments) ->
    reported(Pid, fun(P) -> gen_server:cast(P, {cast, Selector, Arguments, #{}}) end).

%% `none` if the end of `Pid` made no report. The process writes it before it ends.
reported(Pid, End) ->
    ok = logger:add_handler(?HANDLER, ?MODULE, #{level => error, config => #{owner => self()}}),
    MRef = monitor(process, Pid),
    try
        End(Pid),
        beamtalk_test_proc:await_down(MRef, Pid),
        receive
            {crash, Pid, Crash} -> Crash;
            {no_crash, Pid} -> no_crash
        after 0 -> none
        end
    after
        logger:remove_handler(?HANDLER)
    end.

assert_nowhere(Secret, Crash) ->
    Text = unicode:characters_to_list(io_lib:format("~tp", [Crash])),
    ?assertEqual(nomatch, string:find(Text, Secret)).
