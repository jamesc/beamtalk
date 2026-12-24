%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_subprocess_port_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
EUnit tests for the pure utility functions in beamtalk_subprocess_port.

Covers the five side-effect-free helpers shared by beamtalk_subprocess
and beamtalk_reactive_subprocess:

  * split_lines/1       — binary line-splitter
  * flush_and_collect/2 — buffered-fragment combiner + splitter
  * bt_array_to_list/4  — Beamtalk Array / list coercion
  * normalize_args/4 — argument-list text validator
  * normalize_env/5  — env-map text validator

Port-delegation functions (open/0, spawn_child/*, kill_child/2,
write_stdin/3, close/1) require a running OS port and are not covered here.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% split_lines/1
%%% ============================================================================

split_lines_no_newline_test() ->
    %% Data with no newline — entire input is a partial line, no complete lines
    ?assertEqual({[], <<"hello">>}, beamtalk_subprocess_port:split_lines(<<"hello">>)).

split_lines_empty_binary_test() ->
    %% Empty binary — no lines, empty remainder
    ?assertEqual({[], <<>>}, beamtalk_subprocess_port:split_lines(<<>>)).

split_lines_single_newline_test() ->
    %% One complete line followed by an empty remainder
    ?assertEqual({[<<"hello">>], <<>>}, beamtalk_subprocess_port:split_lines(<<"hello\n">>)).

split_lines_multiple_newlines_test() ->
    %% Multiple complete lines
    ?assertEqual(
        {[<<"a">>, <<"b">>, <<"c">>], <<>>},
        beamtalk_subprocess_port:split_lines(<<"a\nb\nc\n">>)
    ).

split_lines_trailing_partial_test() ->
    %% Last segment without newline becomes the remainder
    ?assertEqual(
        {[<<"a">>, <<"b">>], <<"partial">>},
        beamtalk_subprocess_port:split_lines(<<"a\nb\npartial">>)
    ).

split_lines_only_newline_test() ->
    %% A bare newline — one empty line, empty remainder
    ?assertEqual({[<<>>], <<>>}, beamtalk_subprocess_port:split_lines(<<"\n">>)).

split_lines_crlf_normalised_test() ->
    %% Windows-style CR+LF: \r should be stripped from each complete line
    ?assertEqual(
        {[<<"hello">>, <<"world">>], <<>>},
        beamtalk_subprocess_port:split_lines(<<"hello\r\nworld\r\n">>)
    ).

split_lines_crlf_partial_test() ->
    %% CR in remainder is NOT stripped (it is part of the incomplete fragment)
    {Lines, Remainder} = beamtalk_subprocess_port:split_lines(<<"done\r\nstill">>),
    ?assertEqual([<<"done">>], Lines),
    ?assertEqual(<<"still">>, Remainder).

split_lines_bare_cr_not_stripped_test() ->
    %% A lone \r (no \n) is kept as-is — only trailing \r before line boundary is stripped
    ?assertEqual({[], <<"line\r">>}, beamtalk_subprocess_port:split_lines(<<"line\r">>)).

%%% ============================================================================
%%% flush_and_collect/2
%%% ============================================================================

flush_and_collect_empty_pending_test() ->
    %% No pending fragment — behaves identically to split_lines
    ?assertEqual(
        {[<<"line">>], <<>>},
        beamtalk_subprocess_port:flush_and_collect(<<>>, <<"line\n">>)
    ).

flush_and_collect_non_empty_pending_test() ->
    %% Pending fragment is prepended before splitting
    ?assertEqual(
        {[<<"hello world">>], <<>>},
        beamtalk_subprocess_port:flush_and_collect(<<"hello ">>, <<"world\n">>)
    ).

flush_and_collect_pending_completes_line_test() ->
    %% Pending + new data together form one complete line
    ?assertEqual(
        {[<<"abc">>], <<>>},
        beamtalk_subprocess_port:flush_and_collect(<<"ab">>, <<"c\n">>)
    ).

flush_and_collect_multiple_lines_test() ->
    %% Pending merges into first line; subsequent lines are independent
    ?assertEqual(
        {[<<"start middle">>, <<"end">>], <<>>},
        beamtalk_subprocess_port:flush_and_collect(<<"start ">>, <<"middle\nend\n">>)
    ).

flush_and_collect_new_remainder_test() ->
    %% Leftover after last newline becomes the new remainder
    ?assertEqual(
        {[<<"a">>], <<"b">>},
        beamtalk_subprocess_port:flush_and_collect(<<>>, <<"a\nb">>)
    ).

flush_and_collect_both_empty_test() ->
    %% Entirely empty inputs
    ?assertEqual({[], <<>>}, beamtalk_subprocess_port:flush_and_collect(<<>>, <<>>)).

%%% ============================================================================
%%% bt_array_to_list/4
%%% ============================================================================

bt_array_to_list_plain_list_test() ->
    %% Plain Erlang lists pass through unchanged
    ?assertEqual(
        [1, 2, 3], beamtalk_subprocess_port:bt_array_to_list('C', [1, 2, 3], 'sel:', undefined)
    ).

bt_array_to_list_empty_list_test() ->
    ?assertEqual([], beamtalk_subprocess_port:bt_array_to_list('C', [], 'sel:', undefined)).

bt_array_to_list_tagged_array_test() ->
    %% Beamtalk Array (canonical map-backed tagged map) is converted to a list
    Tagged = beamtalk_array:from_list([a, b, c]),
    ?assertEqual(
        [a, b, c], beamtalk_subprocess_port:bt_array_to_list('C', Tagged, 'sel:', undefined)
    ).

bt_array_to_list_empty_array_test() ->
    Tagged = beamtalk_array:from_list([]),
    ?assertEqual([], beamtalk_subprocess_port:bt_array_to_list('C', Tagged, 'sel:', undefined)).

bt_array_to_list_invalid_data_field_test() ->
    %% Tagged map with non-array 'data' field raises type_error
    Tagged = #{'$beamtalk_class' => 'Array', 'data' => not_an_array},
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:bt_array_to_list('Subprocess', Tagged, 'run:', undefined)
    ).

bt_array_to_list_non_list_non_array_test() ->
    %% Any other type raises type_error
    ?assertBtError(
        type_error, beamtalk_subprocess_port:bt_array_to_list('Subprocess', 42, 'run:', undefined)
    ).

bt_array_to_list_atom_raises_test() ->
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:bt_array_to_list('Subprocess', not_a_list, 'run:', undefined)
    ).

%%% ============================================================================
%%% normalize_args/4
%%% ============================================================================

normalize_args_all_binaries_test() ->
    %% All-binary list is returned unchanged
    ?assertEqual(
        [<<"a">>, <<"b">>],
        beamtalk_subprocess_port:normalize_args('Subprocess', [<<"a">>, <<"b">>], 'run:', undefined)
    ).

normalize_args_empty_list_test() ->
    %% Empty list is valid
    ?assertEqual([], beamtalk_subprocess_port:normalize_args('Subprocess', [], 'run:', undefined)).

normalize_args_non_binary_element_test() ->
    %% A non-binary element raises type_error
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:normalize_args('Subprocess', [<<"ok">>, 42], 'run:', undefined)
    ).

normalize_args_atom_element_test() ->
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:normalize_args('Subprocess', [not_a_binary], 'run:', undefined)
    ).

normalize_args_mixed_first_non_binary_test() ->
    %% First element is non-binary — must also raise
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:normalize_args('Subprocess', [123, <<"ok">>], 'run:', undefined)
    ).

%%% ============================================================================
%%% normalize_env/5
%%% ============================================================================

normalize_env_empty_map_test() ->
    %% Empty env map is always valid
    ?assertEqual(
        #{}, beamtalk_subprocess_port:normalize_env('Subprocess', env, #{}, 'run:', undefined)
    ).

normalize_env_all_binary_pairs_test() ->
    %% All keys and values are binaries
    Env = #{<<"PATH">> => <<"usr/bin">>, <<"HOME">> => <<"/home/user">>},
    ?assertEqual(
        Env, beamtalk_subprocess_port:normalize_env('Subprocess', env, Env, 'run:', undefined)
    ).

normalize_env_non_binary_key_test() ->
    %% Atom key raises type_error
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:normalize_env(
            'Subprocess', env, #{path => <<"/usr/bin">>}, 'run:', undefined
        )
    ).

normalize_env_non_binary_value_test() ->
    %% Integer value raises type_error
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:normalize_env(
            'Subprocess', env, #{<<"KEY">> => 42}, 'run:', undefined
        )
    ).

normalize_env_mixed_valid_invalid_test() ->
    %% One valid pair, one invalid pair — must still raise
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:normalize_env(
            'Subprocess',
            env,
            #{<<"GOOD">> => <<"val">>, <<"BAD">> => not_binary},
            'run:',
            undefined
        )
    ).

%% nil removes a variable from the inherited environment (BT-6831); a clean
%% environment inherits nothing, so it has none to remove.
normalize_env_nil_value_in_env_test() ->
    Env = #{<<"KEY">> => nil},
    ?assertEqual(
        Env, beamtalk_subprocess_port:normalize_env('Subprocess', env, Env, 'run:', undefined)
    ).

normalize_env_nil_value_in_clean_env_test() ->
    ?assertBtError(
        type_error,
        beamtalk_subprocess_port:normalize_env(
            'Subprocess', cleanEnv, #{<<"KEY">> => nil}, 'run:', undefined
        )
    ).

%%% ============================================================================
%%% Parked writeLine: callers (BT-5248)
%%% ============================================================================

%% Callers parked by await_write/2 are answered in order; fail_pending_writes/2
%% answers the rest, so none is left waiting once the port is gone.
parked_writes_are_answered_in_order_and_failed_on_close_test() ->
    %% gen_server From tuples whose replies come back to this process.
    S0 = #{},
    F1 = {self(), make_ref()},
    F2 = {self(), make_ref()},
    F3 = {self(), make_ref()},
    S1 = beamtalk_subprocess_port:await_write(
        F3, beamtalk_subprocess_port:await_write(F2, beamtalk_subprocess_port:await_write(F1, S0))
    ),
    %% Queued, then written (BT-5269): only then does the caller get nil.
    S2 = beamtalk_subprocess_port:write_written(
        beamtalk_subprocess_port:write_queued('Subprocess', S1)
    ),
    {_, R1} = F1,
    ?assertEqual(
        ok,
        receive
            {R1, nil} -> ok
        after 1000 -> timeout
        end
    ),
    S3 = beamtalk_subprocess_port:write_dropped('Subprocess', <<"full">>, S2),
    {_, R2} = F2,
    receive
        {R2, {error, #beamtalk_error{kind = runtime_error}}} -> ok
    after 1000 -> error(no_drop_reply)
    end,
    ?assertEqual(<<"full">>, maps:get(stdin_dropped, S3)),
    S4 = beamtalk_subprocess_port:fail_pending_writes('Subprocess', S3),
    {_, R3} = F3,
    receive
        {R3, {error, #beamtalk_error{kind = port_closed}}} -> ok
    after 1000 -> error(no_close_reply)
    end,
    ?assertEqual(0, queue:len(maps:get(stdin_waiters, S4))).

%%% ============================================================================
%%% Queued writeLine: callers wait for the writer thread's report (BT-5269)
%%% ============================================================================

%% A queued caller is not answered until its line is written; when the writer
%% thread fails, it and every caller queued behind it raise, a caller whose
%% write is acknowledged as queued after that raises at once, and the loss is
%% sticky for later writes.
queued_writes_wait_for_the_writer_and_all_fail_with_it_test() ->
    [{_, R1} = F1, {_, R2} = F2, F3] = Froms = [{self(), make_ref()} || _ <- [1, 2, 3]],
    {_, R3} = F3,
    S1 = lists:foldl(fun beamtalk_subprocess_port:await_write/2, #{}, Froms),
    S2 = beamtalk_subprocess_port:write_queued(
        'Subprocess', beamtalk_subprocess_port:write_queued('Subprocess', S1)
    ),
    %% Queued is not written: nobody has been answered yet.
    ?assertEqual(
        none,
        receive
            {Ref, _} when Ref =:= R1; Ref =:= R2; Ref =:= R3 -> got_reply
        after 100 -> none
        end
    ),
    S3 = beamtalk_subprocess_port:write_failed('Subprocess', <<"child gone">>, S2),
    lists:foreach(
        fun({_, Ref}) ->
            receive
                {Ref, {error, #beamtalk_error{kind = runtime_error} = Err}} ->
                    ?assertEqual(
                        {beamtalk_string, <<"writeLine: failed: the line was not written">>},
                        Err#beamtalk_error.message
                    )
            after 1000 -> error(no_failed_reply)
            end
        end,
        [F1, F2]
    ),
    ?assertEqual(<<"child gone">>, maps:get(stdin_dropped, S3)),
    %% F3's write is acknowledged as queued after the writer failed: it can
    %% never be written, so it raises now.
    S4 = beamtalk_subprocess_port:write_queued('Subprocess', S3),
    receive
        {R3, {error, #beamtalk_error{kind = runtime_error}}} -> ok
    after 1000 -> error(no_late_queued_reply)
    end,
    ?assertEqual(0, queue:len(maps:get(stdin_waiters, S4))),
    ?assertEqual(0, queue:len(maps:get(stdin_unwritten, S4))).

%% Callers whose lines are queued but not yet written are failed when the port
%% goes away, like callers still awaiting the queued answer.
fail_pending_writes_answers_queued_unwritten_callers_test() ->
    F1 = {self(), make_ref()},
    S1 = beamtalk_subprocess_port:write_queued(
        'Subprocess', beamtalk_subprocess_port:await_write(F1, #{})
    ),
    S2 = beamtalk_subprocess_port:fail_pending_writes('Subprocess', S1),
    {_, R1} = F1,
    receive
        {R1, {error, #beamtalk_error{kind = port_closed}}} -> ok
    after 1000 -> error(no_close_reply)
    end,
    ?assertEqual(0, queue:len(maps:get(stdin_unwritten, S2))).

%%% ============================================================================
%%% Hint pass-through (the raising normalisers serve both subprocess classes)
%%% ============================================================================

normalize_args_carries_hint_test() ->
    ?assertBtErrorHint(
        type_error,
        'Subprocess',
        'spawnWith:',
        {beamtalk_string, <<"Config key args must be a List of Strings">>},
        beamtalk_subprocess_port:normalize_args(
            'Subprocess', [42], 'spawnWith:', <<"Config key args must be a List of Strings">>
        )
    ).
