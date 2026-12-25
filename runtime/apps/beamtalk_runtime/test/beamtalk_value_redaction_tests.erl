%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_value_redaction_tests).
-moduledoc """
BT-6812: the secret fields of a `Value` (`class secretFields`) never show in a
log, a view or an error text.

Each test plants `?SECRET` in the secret field of a compiled class
(`SecretApiKey`) and searches the whole output for it.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% The callbacks of a supervisor whose child fails to start.
-export([init/1, start_child/1]).

-define(R, <<"[redacted]">>).
%% Long and not a number: the output also holds pids and refs.
-define(SECRET_STR, "zqxv-value-secret-marker").
-define(SECRET, {beamtalk_string, <<?SECRET_STR>>}).

%%% ----------------------------------------------------------------------
%%% Fixtures
%%% ----------------------------------------------------------------------

key() ->
    ok = beamtalk_test_class:ensure_fixture_loaded('SecretApiKey', 'bt@secret_api_key'),
    'bt@secret_api_key':'new'(#{owner => {beamtalk_string, <<"ann-owner-marker">>}, key => ?SECRET}).

hidden_key() ->
    (key())#{key := ?R}.

unknown(Text) ->
    #{?BT_CLASS_TAG_KEY => 'Bt6812NoSuchClass', key => Text}.

text(Term) ->
    lists:flatten(io_lib:format("~tp ~p", [Term, Term])).

%% `~p` of an unprintable charlist or binary shows bytes, so also search the term.
assert_hidden(Term) ->
    ?assertEqual(nomatch, string:find(text(Term), ?SECRET_STR)),
    ?assertEqual(nomatch, binary:match(term_to_binary(Term), <<?SECRET_STR>>)).

assert_text_hidden(Text) ->
    Bin = unicode:characters_to_binary(Text),
    ?assertEqual({nomatch, Bin}, {binary:match(Bin, <<?SECRET_STR>>), Bin}).

assert_shows(Text, Part) ->
    ?assertNotEqual(nomatch, string:find(Text, Part)).

%% Runs `Fun` in a process of its own, with all log events captured.
logged(Fun) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_log:with_capture(debug, fun() ->
        {Pid, MRef} = spawn_monitor(Fun),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        beamtalk_test_log:collect(50)
    end).

%%% ----------------------------------------------------------------------
%%% redact/1
%%% ----------------------------------------------------------------------

a_value_is_redacted_anywhere_in_a_term_test_() ->
    [
        {Name, fun() ->
            K = key(),
            H = hidden_key(),
            ?assertEqual(Shape(H), beamtalk_value_redaction:redact(Shape(K)))
        end}
     || {Name, Shape} <- [
            {"itself", fun(V) -> V end},
            {"list", fun(V) -> [1, V, 2] end},
            {"improper list", fun(V) -> [1 | V] end},
            {"tuple", fun(V) -> {ok, V} end},
            {"map value", fun(V) -> #{a => V} end},
            {"map key", fun(V) -> #{V => a} end},
            {"in a value", fun(V) -> (key())#{owner := V, key := ?R} end},
            {"in a collection", fun(V) ->
                beamtalk_set:from_list([V])
            end},
            %% Numbers sort before maps, so the order stays the same.
            {"in a large Set", fun(V) -> beamtalk_set:from_list([V | lists:seq(1, 40)]) end},
            {"in an exception", fun(V) ->
                #{
                    ?BT_CLASS_TAG_KEY => 'RuntimeError',
                    error => beamtalk_error:with_details(
                        beamtalk_error:new(runtime_error, 'X'), #{value => V}
                    )
                }
            end},
            {"in an actor's state", fun(V) -> #{?BT_CLASS_MOD_KEY => m, slot => V} end},
            {"deep", fun(V) -> lists:foldl(fun(_, Acc) -> [Acc] end, V, lists:seq(1, 500)) end}
        ]
    ].

a_term_without_secrets_is_not_copied_test() ->
    Term = #{a => [1, {b, <<"c">>}], ?BT_CLASS_TAG_KEY => 'Dictionary'},
    ?assert(erts_debug:same(Term, beamtalk_value_redaction:redact(Term))).

beyond_the_bound_everything_is_hidden_test_() ->
    [
        ?_test(begin
            Shown = beamtalk_value_redaction:redact(Term(key()), 10),
            assert_hidden(Shown),
            ?assertNotEqual(nomatch, string:find(text(Shown), "[redacted]"))
        end)
     || Term <- [
            fun(K) -> lists:seq(1, 50) ++ [K] end,
            fun(K) -> lists:foldl(fun(_, Acc) -> {Acc} end, K, lists:seq(1, 50)) end,
            fun(K) -> list_to_tuple(lists:seq(1, 50) ++ [[K]]) end
        ]
    ].

shared_parts_do_not_run_away_test() ->
    %% 2^60 terms when written out, 60 cells in memory.
    Term = lists:foldl(fun(_, Acc) -> [Acc | Acc] end, [key()], lists:seq(1, 60)),
    _ = beamtalk_value_redaction:redact(Term, 10_000).

%%% ----------------------------------------------------------------------
%%% Which fields
%%% ----------------------------------------------------------------------

a_class_that_is_not_registered_hides_all_fields_test() ->
    ?assertEqual(unknown(?R), beamtalk_value_redaction:redact(unknown(?SECRET))).

a_class_whose_code_is_not_loaded_hides_all_fields_test() ->
    K = key(),
    _ = code:purge('bt@secret_api_key'),
    true = code:delete('bt@secret_api_key'),
    try
        Shown = beamtalk_value_redaction:redact(K),
        ?assertEqual(K#{owner := ?R, key := ?R}, Shown),
        %% It is not loaded to find out.
        ?assertEqual(false, code:is_loaded('bt@secret_api_key'))
    after
        {module, _} = code:ensure_loaded('bt@secret_api_key')
    end.

a_field_the_class_does_not_declare_is_hidden_test() ->
    Old = (key())#{oldKey => ?SECRET},
    ?assertEqual((hidden_key())#{oldKey => ?R}, beamtalk_value_redaction:redact(Old)).

an_unset_secret_is_hidden_too_test() ->
    ?assertEqual(hidden_key(), beamtalk_value_redaction:redact((key())#{key := nil})).

an_untagged_map_is_left_alone_test() ->
    ?assertEqual([], beamtalk_value_redaction:hidden_fields(#{key => 1})).

%%% ----------------------------------------------------------------------
%%% What does not change
%%% ----------------------------------------------------------------------

the_value_itself_is_not_changed_test() ->
    K = key(),
    ?assertEqual(?SECRET, beamtalk_message_dispatch:send(K, key, [])),
    ?assertEqual(
        {beamtalk_string, <<"other">>},
        maps:get(
            key, beamtalk_message_dispatch:send(K, 'withKey:', [{beamtalk_string, <<"other">>}])
        )
    ),
    ?assertNotEqual(
        beamtalk_message_dispatch:send(K, hash, []),
        beamtalk_message_dispatch:send(K#{key := nil}, hash, [])
    ).

%%% ----------------------------------------------------------------------
%%% Printed text and errors
%%% ----------------------------------------------------------------------

printed_text_hides_the_secret_test_() ->
    [
        {Name, fun() ->
            Text = beamtalk_primitive:print_string(Shape(key())),
            assert_text_hidden(Text),
            assert_shows(Text, "[redacted]"),
            assert_shows(Text, "ann-owner-marker")
        end}
     || {Name, Shape} <- [
            {"itself", fun(K) -> K end},
            {"list", fun(K) -> [K] end},
            {"tuple", fun(K) -> {K} end},
            {"map key and value", fun(K) -> #{K => K} end},
            {"in another value", fun(K) -> (key())#{owner := K} end}
        ]
    ].

%% Another process has the lock whose key shows as `Key`.
time_out_on_lock(Key) ->
    Test = self(),
    {Holder, Ref} = spawn_monitor(fun() ->
        beamtalk_fifo_lock:with_lock(?MODULE, infinity, fun() ->
            Test ! {held, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {held, Holder} -> ok
    end,
    try
        beamtalk_fifo_lock:with_lock_or_raise(?MODULE, Key, 10, {'X', 'm:'}, fun() -> taken end)
    after
        Holder ! release,
        receive
            {'DOWN', Ref, process, Holder, _} -> ok
        end
    end.

%% Every way an error text can quote a value.
error_texts_hide_the_secret_test_() ->
    Raised = fun(Fun) ->
        try Fun() of
            Result -> error({not_raised, Result})
        catch
            Class:Reason:Stack ->
                Wrapped = beamtalk_exception_handler:ensure_wrapped(Class, Reason, Stack),
                #{error := Error} = Wrapped,
                [beamtalk_error:format(Error), beamtalk_primitive:print_string(Wrapped)]
        end
    end,
    [
        {Name, fun() -> assert_text_hidden(Text(key())) end}
     || {Name, Text} <- [
            {"does_not_understand", fun(K) ->
                Raised(fun() -> beamtalk_message_dispatch:send(K, noSuchMessage, []) end)
            end},
            {"badarith", fun(K) -> Raised(fun() -> id(K) + 1 end) end},
            {"badkey", fun(K) -> Raised(fun() -> maps:get(K, #{}) end) end},
            {"badmap", fun(K) -> Raised(fun() -> maps:get(a, id([K])) end) end},
            {"badmatch", fun(K) -> Raised(fun() -> {ok, _} = id(K) end) end},
            {"badfun", fun(K) -> Raised(fun() -> (id(K))() end) end},
            {"case_clause", fun(K) -> Raised(fun() -> only_atoms(K) end) end},
            {"binary construction", fun(K) -> Raised(fun() -> <<(id(K))/binary>> end) end},
            {"binary construction in a list", fun(K) ->
                Raised(fun() -> <<(id([K]))/binary>> end)
            end},
            {"throw", fun(K) -> Raised(fun() -> throw({odd, K}) end) end},
            {"exit", fun(K) -> Raised(fun() -> exit({odd, #{K => [K]}}) end) end},
            {"error", fun(K) -> Raised(fun() -> error({odd, K}) end) end},
            {"format_safe", fun(K) -> beamtalk_error:format_safe({odd, K}) end},
            {"format_reason", fun(K) -> beamtalk_error:format_reason(error, {odd, [K]}) end},
            {"term_text", fun(K) -> beamtalk_error:term_text({K}) end},
            {"text of a name", fun(K) -> beamtalk_text:to_binary(K) end},
            {"lock timeout", fun(K) -> Raised(fun() -> time_out_on_lock(K) end) end},
            {"new_fmt", fun(K) ->
                beamtalk_error:format(
                    beamtalk_error:new_fmt(type_error, 'X', 'm:', "expected a String, got ~tp", [K])
                )
            end},
            {"with_message", fun(K) ->
                beamtalk_error:format(
                    beamtalk_error:with_message(beamtalk_error:new(type_error, 'X'), {K})
                )
            end}
        ]
    ].

%% Alike once redacted, but still separate entries.
keys_that_differ_in_the_secret_only_stay_separate_test() ->
    K = fun(Secret) -> (key())#{key := Secret} end,
    H = hidden_key(),
    ?assertEqual(
        #{H => a, {H, 2} => b, {H, 3} => c, other => d},
        beamtalk_value_redaction:redact(#{K(1) => a, K(2) => b, K(3) => c, other => d})
    ).

%% With a short other field, so that the cut of a long value does not hide it.
failed_binary_construction_quotes_the_value_without_its_secret_test_() ->
    [
        ?_test(
            try <<(id(Shape((key())#{owner := 1})))/binary>> of
                _ -> error(not_raised)
            catch
                Class:Reason:Stack ->
                    #{error := Error} = beamtalk_exception_handler:ensure_wrapped(
                        Class, Reason, Stack
                    ),
                    Text = beamtalk_error:format(Error),
                    assert_text_hidden(Text),
                    assert_shows(Text, "key => <<\"[redacted]\">>")
            end
        )
     || Shape <- [fun(K) -> K end, fun(K) -> [K] end]
    ].

id(Term) -> binary_to_term(term_to_binary(Term)).

only_atoms(Term) ->
    case id(Term) of
        a -> b
    end.

%%% ----------------------------------------------------------------------
%%% Inspector
%%% ----------------------------------------------------------------------

inspector_hides_the_secret_test_() ->
    [
        ?_test(begin
            Cursor = beamtalk_inspector:on(Subject(key())),
            Fields = beamtalk_inspector:fieldsOf(Cursor),
            Text = [
                beamtalk_inspector:printString(Cursor, 3),
                [
                    beamtalk_primitive:print_string(F)
                 || F <- Fields
                ]
            ],
            assert_text_hidden(flat(Text))
        end)
     || Subject <- [fun(K) -> K end, fun(K) -> [K] end, fun(K) -> #{K => K} end]
    ].

flat({beamtalk_string, Bin}) -> Bin;
flat(List) when is_list(List) -> iolist_to_binary([flat(E) || E <- List]);
flat(Bin) when is_binary(Bin) -> Bin;
flat(Char) when is_integer(Char) -> <<Char/utf8>>.

an_inspected_secret_field_reads_as_redacted_test() ->
    [Field] = [
        F
     || #{name := key} = F <- beamtalk_inspector:fieldsOf(beamtalk_inspector:on(key()))
    ],
    ?assertEqual(?R, maps:get(value, Field)).

%%% ----------------------------------------------------------------------
%%% Processes: status and logs
%%% ----------------------------------------------------------------------

holder() ->
    ok = beamtalk_test_class:ensure_fixture_loaded('SecretKeyHolder', 'bt@secret_key_holder'),
    element(4, (beamtalk_test_class:fixture('bt@secret_key_holder')):spawn()).

status_of_an_actor_without_secrets_hides_the_value_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Pid = holder(),
    try
        ok = sys:log(Pid, true),
        _ = gen_server:call(Pid, {'hold:', [key()], #{}}),
        _ = gen_server:call(Pid, {held, [], #{}}),
        %% The last element is what `format_status/1` answered; OTP puts the raw
        %% sys debug term beside it.
        {status, Pid, _, Parts} = sys:get_status(Pid),
        Shown = lists:last(Parts),
        assert_hidden(Shown),
        assert_shows(text(Shown), "ann-owner-marker"),
        assert_shows(text(Shown), "count => 7")
    after
        gen_server:stop(Pid)
    end.

crash_of_an_actor_hides_the_value_in_state_and_message_test() ->
    K = key(),
    Events = logged(fun() ->
        Pid = holder(),
        MRef = monitor(process, Pid),
        _ = gen_server:call(Pid, {'hold:', [[K]], #{}}),
        gen_server:cast(Pid, {cast, 'explode:', [#{K => K}], #{}}),
        ?awaitMessage({'DOWN', MRef, process, Pid, _})
    end),
    Labels = [L || #{msg := {report, #{label := L}}} <- Events],
    ?assert(lists:member({gen_server, terminate}, Labels)),
    ?assert(lists:member({proc_lib, crash}, Labels)),
    assert_hidden(Events),
    assert_shows(text(Events), "ann-owner-marker").

crash_of_any_process_hides_the_value_test_() ->
    [
        {Name, fun() ->
            K = key(),
            Events = logged(fun() -> Crash(K) end),
            ?assertNotEqual([], Events),
            assert_hidden(Events)
        end}
     || {Name, Crash} <- [
            {"plain process", fun(K) ->
                put(held, K),
                error({odd, K})
            end},
            {"function_clause arguments", fun(K) -> lists:nth(K, [K]) end},
            {"proc_lib process", fun(K) ->
                {P, M} = proc_lib:spawn_opt(
                    fun() ->
                        put(held, K),
                        self() ! K,
                        exit({odd, K})
                    end,
                    [monitor]
                ),
                receive
                    {'DOWN', M, process, P, _} -> ok
                end
            end},
            {"supervisor child", fun(K) ->
                process_flag(trap_exit, true),
                _ = supervisor:start_link(?MODULE, K),
                ok
            end}
        ]
    ].

%% The supervisor above: a child that fails to start with the value as argument.
init(K) ->
    {ok, {#{}, [#{id => {child, K}, start => {?MODULE, start_child, [K]}}]}}.
start_child(K) -> {error, {refused, K}}.

a_logged_event_hides_the_value_test_() ->
    [
        ?_test(begin
            K = key(),
            Events = logged(fun() -> Log(K) end),
            ?assertNotEqual([], Events),
            assert_hidden(Events),
            assert_shows(text(Events), "ann-owner-marker")
        end)
     || Log <- [
            fun(K) -> logger:error("got ~p", [K]) end,
            fun(K) -> logger:error(#{got => [K]}) end,
            fun(K) -> logger:error([{got, K}]) end,
            fun(K) -> logger:error("text", #{context => K}) end
        ]
    ].

an_event_without_secrets_passes_unchanged_test() ->
    Event = #{level => info, msg => {"~p", [#{a => 1}]}, meta => #{pid => self(), time => 1}},
    ?assertEqual(ignore, beamtalk_actor_redaction:crash_report_filter(Event, [])).

%% BT-6835: the original error of a failed start is for `Exception>>reason` only. No
%% printed form repeats it, so its size does not double with each nested start.
start_cause_is_not_printed_test() ->
    Error = beamtalk_error:new(instantiation_error, 'Counter', spawn, <<"spawn failed">>),
    WithCause = beamtalk_error:with_start_cause(Error, {error, {bad_key, key()}, []}),
    ?assertEqual(Error, beamtalk_value_redaction:redact(WithCause)),
    ?assertEqual(beamtalk_error:term_text([Error]), beamtalk_error:term_text([WithCause])).
