%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_log_files_tests).

-moduledoc """
EUnit tests for `beamtalk_log_files` (BT-7481): which lines go to an added log file
and which to the node's log, and what happens when a file can't be written. The
node's log is a real file here, with the handler id of `workspace.log`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(NODE_LOG, beamtalk_file_log).

log_files_test_() ->
    {setup, fun() -> {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime) end,
        {foreach, fun setup/0, fun cleanup/1, [
            {with, [fun({Dir, _}) -> Test(Dir) end]}
         || Test <- [
                fun a_named_line_is_in_its_file_only/1,
                fun a_line_without_a_file_stays/1,
                fun a_file_of_all_lines_leaves_out_the_others/1,
                fun a_line_below_the_files_level_stays/1,
                fun a_file_has_a_level_of_its_own/1,
                fun nothing_is_logged_at_none/1,
                fun a_file_of_all_lines_below_the_nodes_level/1,
                fun lines_keep_class_selector_and_level/1,
                fun a_line_break_starts_no_line_in_text/1,
                fun parent_directories_are_created/1,
                fun lines_come_back_after_remove/1,
                fun a_second_add_replaces_the_first/1,
                fun the_same_file_again_stays_open/1,
                fun files_outlive_their_owner/1,
                fun an_unwritable_file_is_an_error/1,
                fun an_open_file_survives_a_failed_add/1,
                fun two_names_one_path/1,
                fun not_the_nodes_own_log/1,
                fun a_directory_is_no_file/1,
                fun a_name_that_is_too_long/1,
                fun a_dead_handler_gives_its_lines_back/1,
                fun a_dead_handler_below_the_nodes_level/1,
                fun a_late_sender_leaves_the_new_handler/1,
                fun rotation_keeps_the_older_files/1,
                fun many_lines_at_once_are_all_there/1,
                fun many_senders_at_once_lose_nothing/1,
                fun an_older_file_of_another_log/1,
                fun a_program_cannot_hide_a_line/1,
                fun other_handlers_get_no_more_than_before/1,
                fun secrets_under_a_key_of_loggers_own/1,
                fun metadata_cannot_forge_a_line/1,
                fun metadata_cannot_fill_an_empty_field/1,
                fun control_characters_are_escaped/1,
                fun crash_reports_are_as_in_the_nodes_log/1,
                fun transcript_output_is_no_line/1,
                fun filters_are_external_funs/1,
                fun handlers_are_flushed_at_a_halt/1,
                fun debug_targets_and_files/1,
                fun a_release_in_the_foreground/1
            ]
        ]}}.

setup() ->
    Dir = beamtalk_test_fs:tmp_dir("log_files"),
    #{level := Primary} = logger:get_primary_config(),
    _ = logger:remove_handler(?NODE_LOG),
    ok = logger:add_handler(?NODE_LOG, logger_std_h, #{
        level => info,
        formatter =>
            {logger_formatter, #{template => [level, " ", msg, "\n"], single_line => true}},
        config => #{file => node_log(Dir)}
    }),
    ok = logger:add_handler_filter(
        ?NODE_LOG, crash, {fun beamtalk_log_filter:filter_proc_lib_crash/2, []}
    ),
    ok = logger:set_primary_config(level, info),
    {Dir, Primary}.

cleanup({Dir, Primary}) ->
    [ok = beamtalk_log_files:remove(Name) || {Name, _} <- beamtalk_log_files:files()],
    ok = logger:remove_handler(?NODE_LOG),
    ok = logger:set_primary_config(level, Primary),
    ok = file:del_dir_r(Dir).

%%====================================================================
%% Which lines go where
%%====================================================================

a_named_line_is_in_its_file_only(Dir) ->
    Requests = add(Dir, requests, #{}),
    send(info, <<"one">>, #{log => requests}),
    send(info, <<"two">>, #{}),
    ?assertEqual([<<"one">>], messages(Requests)),
    ?assertEqual([<<"info two">>], lines(node_log(Dir))).

a_line_without_a_file_stays(Dir) ->
    Requests = add(Dir, requests, #{}),
    send(info, <<"misspelt">>, #{log => request}),
    send(info, <<"a String">>, #{log => {beamtalk_string, <<"requests">>}}),
    ?assertEqual([], messages(Requests)),
    ?assertEqual([<<"info misspelt">>, <<"info a String">>], lines(node_log(Dir))).

a_file_of_all_lines_leaves_out_the_others(Dir) ->
    Service = add(Dir, service, #{lines => all}),
    Requests = add(Dir, requests, #{}),
    send(info, <<"request">>, #{log => requests}),
    send(warning, <<"plain">>, #{}),
    send(info, <<"to service">>, #{log => service}),
    logger:error("from Erlang"),
    ?assertEqual([<<"request">>], messages(Requests)),
    ?assertEqual([<<"plain">>, <<"to service">>, <<"from Erlang">>], messages(Service)),
    ?assertEqual(
        [<<"warning plain">>, <<"info to service">>, <<"error from Erlang">>],
        lines(node_log(Dir))
    ).

a_line_below_the_files_level_stays(Dir) ->
    Requests = add(Dir, requests, #{level => warning}),
    send(info, <<"low">>, #{log => requests}),
    send(warning, <<"high">>, #{log => requests}),
    ?assertEqual([<<"high">>], messages(Requests)),
    ?assertEqual([<<"info low">>], lines(node_log(Dir))).

%% As in a program or a release, whose level is `notice`.
a_file_has_a_level_of_its_own(Dir) ->
    ok = logger:set_primary_config(level, notice),
    Requests = add(Dir, requests, #{}),
    send(info, <<"request">>, #{log => requests}),
    send(info, <<"other">>, #{}),
    send(debug, <<"detail">>, #{log => requests}),
    ?assertEqual([<<"request">>], messages(Requests)),
    ?assertEqual([], lines(node_log(Dir))).

nothing_is_logged_at_none(Dir) ->
    Requests = add(Dir, requests, #{}),
    nil = beamtalk_logging_config:logLevel(none),
    send(error, <<"request">>, #{log => requests}),
    nil = beamtalk_logging_config:logLevel(info),
    ?assertEqual([], messages(Requests)).

a_file_of_all_lines_below_the_nodes_level(Dir) ->
    ok = logger:set_primary_config(level, notice),
    Service = add(Dir, service, #{lines => all}),
    send(info, <<"started">>, #{}),
    send(debug, <<"detail">>, #{}),
    send(warning, <<"slow">>, #{}),
    ?assertEqual([<<"started">>, <<"slow">>], messages(Service)),
    ?assertEqual([<<"warning slow">>], lines(node_log(Dir))),
    [First | _] = lines(Service),
    ?assertNot(is_map_key(<<"beamtalk_log_files_only">>, json:decode(First))).

lines_keep_class_selector_and_level(Dir) ->
    Requests = add(Dir, requests, #{}),
    Text = add(Dir, text, #{format => text}),
    send(warning, <<"slow">>, #{log => requests, path => <<"/orders">>}),
    send(warning, <<"slow">>, #{log => text}),
    ?assertMatch(
        #{
            <<"level">> := <<"warning">>,
            <<"class">> := <<"Shop">>,
            <<"selector">> := <<"order:">>,
            <<"path">> := <<"/orders">>
        },
        json:decode(hd(lines(Requests)))
    ),
    [Line] = lines(Text),
    ?assertMatch({match, _}, re:run(Line, "^\\S+ \\[warning\\] Shop>>order: slow$")).

a_line_break_starts_no_line_in_text(Dir) ->
    Text = add(Dir, text, #{format => text}),
    send(info, <<"GET /\n2026 [error] forged">>, #{log => text}),
    ?assertMatch([_], lines(Text)).

%%====================================================================
%% Adding, removing, replacing
%%====================================================================

parent_directories_are_created(Dir) ->
    Path = filename:join([Dir, "a", "b", "requests.log"]),
    ok = beamtalk_log_files:add(requests, Path, options(#{})),
    ?assertEqual([{requests, Path}], beamtalk_log_files:files()),
    send(info, <<"one">>, #{log => requests}),
    ?assertEqual([<<"one">>], messages(Path)).

lines_come_back_after_remove(Dir) ->
    Requests = add(Dir, requests, #{}),
    send(info, <<"one">>, #{log => requests}),
    ok = beamtalk_log_files:remove(requests),
    ok = beamtalk_log_files:remove(requests),
    send(info, <<"two">>, #{log => requests}),
    ?assertEqual([], beamtalk_log_files:files()),
    ?assertEqual([<<"one">>], messages(Requests)),
    ?assertEqual([<<"info two">>], lines(node_log(Dir))),
    %% Nothing is left on the node's log.
    {ok, #{filters := Filters}} = logger:get_handler_config(?NODE_LOG),
    ?assertMatch([{crash, _}], Filters).

a_second_add_replaces_the_first(Dir) ->
    First = add(Dir, requests, #{}),
    Handlers = length(logger:get_handler_ids()),
    send(info, <<"one">>, #{log => requests}),
    First = add(Dir, requests, #{}),
    send(info, <<"two">>, #{log => requests}),
    ?assertEqual([<<"one">>, <<"two">>], messages(First)),
    Second = filename:join(Dir, "second.log"),
    ok = beamtalk_log_files:add(requests, Second, options(#{})),
    send(info, <<"three">>, #{log => requests}),
    ?assertEqual(Handlers, length(logger:get_handler_ids())),
    ?assertEqual([<<"one">>, <<"two">>], messages(First)),
    ?assertEqual([<<"three">>], messages(Second)),
    ?assertEqual([], lines(node_log(Dir))).

%% So a restarted actor makes no gap in which a line is in no file.
the_same_file_again_stays_open(Dir) ->
    Requests = add(Dir, requests, #{}),
    Process = requests_process(),
    Requests = add(Dir, requests, #{}),
    ?assertEqual(Process, requests_process()),
    Requests = add(Dir, requests, #{level => debug}),
    ?assertNotEqual(Process, requests_process()),
    ok = beamtalk_test_proc:kill_and_wait(requests_process()),
    Requests = add(Dir, requests, #{level => debug}),
    send(info, <<"one">>, #{log => requests}),
    ?assertEqual([<<"one">>], messages(Requests)).

files_outlive_their_owner(Dir) ->
    Requests = path(Dir, requests),
    Test = self(),
    Owner = spawn(fun() ->
        ok = beamtalk_log_files:add(requests, Requests, options(#{})),
        Test ! added,
        receive
            stop -> ok
        end
    end),
    receive
        added -> ok
    end,
    ok = beamtalk_test_proc:kill_and_wait(Owner),
    send(info, <<"one">>, #{log => requests}),
    Requests = add(Dir, requests, #{}),
    send(info, <<"two">>, #{log => requests}),
    ?assertEqual([<<"one">>, <<"two">>], messages(Requests)),
    ?assertEqual([], lines(node_log(Dir))).

an_unwritable_file_is_an_error(Dir) ->
    %% A parent that is a file: no permission is needed for that, so it fails for root too.
    Path = filename:join([node_log(Dir), "requests.log"]),
    ?assertMatch({error, _}, beamtalk_log_files:add(requests, Path, options(#{}))),
    ?assertEqual([], beamtalk_log_files:files()),
    send(info, <<"one">>, #{log => requests}),
    ?assertMatch(
        [<<"warning Can't write the log file requests", _/binary>>, <<"info one">>],
        lines(node_log(Dir))
    ).

an_open_file_survives_a_failed_add(Dir) ->
    Requests = add(Dir, requests, #{}),
    Bad = filename:join([node_log(Dir), "requests.log"]),
    ?assertMatch({error, _}, beamtalk_log_files:add(requests, Bad, options(#{}))),
    send(info, <<"one">>, #{log => requests}),
    ?assertEqual([{requests, Requests}], beamtalk_log_files:files()),
    ?assertEqual([<<"one">>], messages(Requests)).

two_names_one_path(Dir) ->
    Requests = add(Dir, requests, #{}),
    Same = filename:join([Dir, "..", filename:basename(Dir), filename:basename(Requests)]),
    ?assertEqual(
        {error, {same_file, requests}}, beamtalk_log_files:add(other, Requests, options(#{}))
    ),
    case os:type() of
        %% No inodes there: only the same path is seen.
        {win32, _} ->
            ok;
        _ ->
            ?assertEqual(
                {error, {same_file, requests}}, beamtalk_log_files:add(other, Same, options(#{}))
            )
    end.

not_the_nodes_own_log(Dir) ->
    ?assertEqual(
        {error, {same_file, node_log}},
        beamtalk_log_files:add(requests, node_log(Dir), options(#{}))
    ).

a_directory_is_no_file(Dir) ->
    ?assertEqual({error, not_a_file}, beamtalk_log_files:add(requests, Dir, options(#{}))).

a_name_that_is_too_long(Dir) ->
    Name = list_to_atom(lists:duplicate(250, $a)),
    ?assertEqual(
        {error, invalid_name}, beamtalk_log_files:add(Name, path(Dir, long), options(#{}))
    ),
    ?assertEqual(ok, beamtalk_log_files:remove(Name)).

a_dead_handler_gives_its_lines_back(Dir) ->
    Service = add(Dir, service, #{lines => all}),
    _ = add(Dir, requests, #{}),
    Process = whereis(logger_std_h_beamtalk_log_files_requests),
    ?assert(is_pid(Process)),
    ok = beamtalk_test_proc:kill_and_wait(Process),
    send(info, <<"one">>, #{log => requests}),
    ok = beamtalk_test_wait:until(fun() ->
        [N || {N, _} <- beamtalk_log_files:files()] =:= [service]
    end),
    send(info, <<"two">>, #{log => requests}),
    Lost = fun(Line) -> binary:match(Line, <<"can't be written any more">>) =/= nomatch end,
    ok = beamtalk_test_wait:until(fun() -> lists:any(Lost, lines(node_log(Dir))) end),
    %% OTP reports the end of the handler's process, too.
    ?assertEqual(
        [<<"info one">>, <<"info two">>],
        [L || <<"info ", _/binary>> = L <- lines(node_log(Dir))]
    ),
    ?assertEqual(
        [<<"one">>, <<"two">>], [
            M
         || M <- messages(Service), M =:= <<"one">> orelse M =:= <<"two">>
        ]
    ).

%% As in a release: no other event reaches the handler, so this one must.
a_dead_handler_below_the_nodes_level(Dir) ->
    ok = logger:set_primary_config(level, notice),
    _ = add(Dir, requests, #{}),
    ok = beamtalk_test_proc:kill_and_wait(whereis(logger_std_h_beamtalk_log_files_requests)),
    send(info, <<"one">>, #{log => requests}),
    ok = beamtalk_test_wait:until(fun() -> beamtalk_log_files:files() =:= [] end),
    Lost = fun(Line) -> binary:match(Line, <<"can't be written any more">>) =/= nomatch end,
    ok = beamtalk_test_wait:until(fun() -> lists:any(Lost, lines(node_log(Dir))) end).

%% `logger` reads a handler's configuration and then calls it. Here the file is added
%% again in between.
a_late_sender_leaves_the_new_handler(Dir) ->
    _ = add(Dir, requests, #{}),
    Old = requests_process(),
    Requests = add(Dir, requests, #{level => debug}),
    New = requests_process(),
    ?assertNotEqual(Old, New),
    Event = #{level => info, msg => {string, "late"}, meta => #{time => 0, log => requests}},
    Config = #{
        id => beamtalk_log_files_requests,
        module => beamtalk_log_files,
        formatter => {beamtalk_json_formatter, #{}},
        config => #{olp => {logger_std_h_beamtalk_log_files_requests, Old, make_ref()}}
    },
    ok = beamtalk_log_files:log(Event, Config),
    %% This change waits for the one that the late sender started, if it was first.
    ok = beamtalk_test_wait:until(fun() -> whereis(beamtalk_log_change) =:= undefined end),
    send(info, <<"one">>, #{log => requests}),
    ?assertEqual(New, requests_process()),
    ?assertEqual([<<"one">>], messages(Requests)).

rotation_keeps_the_older_files(Dir) ->
    Requests = add(Dir, requests, #{max_bytes => 300, older_files => 2}),
    [send(info, integer_to_binary(N), #{log => requests}) || N <- lists:seq(1, 40)],
    ok = beamtalk_log_files:filesync(beamtalk_log_files_requests),
    Files = lists:sort(filelib:wildcard(Requests ++ "*")),
    ?assertEqual([Requests, Requests ++ ".0", Requests ++ ".1"], Files).

%% OTP's default drops what comes after 500 lines in a second. Not many more than that:
%% each line costs a few file calls, and 2,000 lines took over 5 s on a busy macOS runner.
%% A machine that needs over a second for 600 would not notice OTP's limit; others do.
many_lines_at_once_are_all_there(Dir) ->
    Requests = add(Dir, requests, #{}),
    Lines = [integer_to_binary(N) || N <- lists:seq(1, 600)],
    [send(info, Line, #{log => requests}) || Line <- Lines],
    ?assertEqual(Lines, messages(Requests)).

%% OTP's default drops a line that is sent while 200 wait. The handler stands still until
%% 300 do, so that this needs no more lines than that on any machine.
%% The second lines are the ones that would be dropped, if the handler has taken a first
%% one before they are sent. Nothing here makes it: a wrong limit is found nearly always.
many_senders_at_once_lose_nothing(Dir) ->
    Requests = add(Dir, requests, #{}),
    Handler = requests_process(),
    true = erlang:suspend_process(Handler),
    Senders = [
        spawn_monitor(fun() ->
            send(info, integer_to_binary(S), #{log => requests}),
            receive
                go -> send(info, integer_to_binary(1000 + S), #{log => requests})
            end
        end)
     || S <- lists:seq(1, 300)
    ],
    ok = beamtalk_test_wait:until(fun() ->
        {message_queue_len, Waiting} = process_info(Handler, message_queue_len),
        Waiting >= 300
    end),
    true = erlang:resume_process(Handler),
    [Pid ! go || {Pid, _} <- Senders],
    [
        receive
            {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
        end
     || {Pid, Ref} <- Senders
    ],
    Expected = [integer_to_binary(Base + S) || Base <- [0, 1000], S <- lists:seq(1, 300)],
    ?assertEqual(lists:sort(Expected), lists:sort(messages(Requests))).

%% `Log.0` would be overwritten when `Log` is full.
an_older_file_of_another_log(Dir) ->
    Requests = add(Dir, requests, #{}),
    Add = fun(Path) -> beamtalk_log_files:add(other, Path, options(#{})) end,
    ?assertEqual({error, {same_file, requests}}, Add(Requests ++ ".0")),
    ?assertEqual({error, {same_file, node_log}}, Add(node_log(Dir) ++ ".12")),
    ?assertNot(filelib:is_file(Requests ++ ".0")),
    ok = beamtalk_log_files:remove(requests),
    ok = Add(Requests ++ ".0"),
    ?assertEqual(
        {error, {same_file, other}}, beamtalk_log_files:add(requests, Requests, options(#{}))
    ),
    %% No name of an older file.
    ok = Add(Requests ++ ".old").

a_program_cannot_hide_a_line(Dir) ->
    _ = add(Dir, requests, #{}),
    send(warning, <<"seen">>, #{beamtalk_log_files_only => true}),
    ?assertEqual([<<"warning seen">>], lines(node_log(Dir))).

%% A handler that is no log of the node, such as an exporter in `sys.config`.
other_handlers_get_no_more_than_before(Dir) ->
    ok = logger:set_primary_config(level, notice),
    Exported = filename:join(Dir, "exported"),
    ok = logger:add_handler(bt7481_exporter, logger_std_h, #{
        level => all,
        formatter => {logger_formatter, #{template => [level, " ", msg, "\n"]}},
        config => #{file => Exported}
    }),
    try
        Service = add(Dir, service, #{lines => all}),
        _ = add(Dir, requests, #{}),
        send(info, <<"low">>, #{}),
        send(warning, <<"high">>, #{}),
        send(warning, <<"request">>, #{log => requests}),
        ?assertEqual([<<"low">>, <<"high">>], messages(Service)),
        ?assertEqual([<<"warning high">>, <<"warning request">>], lines(Exported))
    after
        ok = logger:remove_handler(bt7481_exporter)
    end.

%% `Logger` lets a program use any key, and text shows `mfa`.
secrets_under_a_key_of_loggers_own(Dir) ->
    Text = add(Dir, text, #{format => text}),
    %% No class of that name: every field is hidden.
    Value = #{'$beamtalk_class' => 'Bt7481NoClass', password => <<"S3CRET">>},
    send(warning, <<"login">>, #{log => text, mfa => Value}),
    [Line] = lines(Text),
    ?assertEqual(nomatch, binary:match(Line, <<"S3CRET">>)),
    ?assertMatch({match, _}, re:run(Line, "login$")).

%% BT-7500: `logger` has keys of these names itself. A `gl` that is no process made the
%% send raise, and a `time` that is no number broke the formatter.
metadata_cannot_forge_a_line(Dir) ->
    Requests = add(Dir, requests, #{}),
    Year = {beamtalk_string, <<"1999">>},
    send(warning, <<"real">>, #{
        log => requests,
        %% The program has a key of that name, too.
        {beamtalk_string, <<"meta_time">>} => 7,
        time => Year,
        gl => 1,
        pid => 2,
        line => 3,
        level => debug,
        msg => Year
    }),
    [Line] = lines(Requests),
    Decoded = json:decode(Line),
    ?assertMatch(
        #{
            <<"level">> := <<"warning">>,
            <<"msg">> := <<"real">>,
            <<"meta_time">> := <<"7">>,
            <<"meta_meta_time">> := <<"1999">>,
            <<"meta_msg">> := <<"1999">>,
            <<"meta_gl">> := <<"1">>,
            <<"meta_pid">> := <<"2">>,
            <<"meta_line">> := <<"3">>
        },
        Decoded
    ),
    ?assertEqual(list_to_binary(pid_to_list(self())), maps:get(<<"pid">>, Decoded)),
    ?assertNotMatch(<<"1999", _/binary>>, maps:get(<<"time">>, Decoded)).

%% BT-7529: a send in the REPL has no class and no selector of its own.
metadata_cannot_fill_an_empty_field(Dir) ->
    Requests = add(Dir, requests, #{}),
    nil = beamtalk_logging_config:log(warning, {beamtalk_string, <<"real">>}, #{
        domain => [beamtalk, user],
        log => requests,
        class => 'Bank',
        selector => 'transfer:',
        {beamtalk_string, <<"mfa">>} => 4
    }),
    [Line] = lines(Requests),
    Decoded = json:decode(Line),
    ?assertMatch(
        #{
            <<"meta_class">> := <<"Bank">>,
            <<"meta_selector">> := <<"transfer:">>,
            <<"meta_mfa">> := <<"4">>
        },
        Decoded
    ),
    ?assertEqual([], [K || K <- [<<"class">>, <<"selector">>, <<"mfa">>], is_map_key(K, Decoded)]).

control_characters_are_escaped(Dir) ->
    Text = add(Dir, text, #{format => text}),
    send(info, <<"GET /\r\e[2Kforged">>, #{log => text}),
    [Line] = lines(Text),
    ?assertMatch({_, _}, binary:match(Line, <<"GET /\\r\\e[2Kforged">>)).

%%====================================================================
%% Crash reports, output, debug targets
%%====================================================================

crash_reports_are_as_in_the_nodes_log(Dir) ->
    Service = add(Dir, service, #{lines => all}),
    Requests = add(Dir, requests, #{}),
    Crash = #{label => {proc_lib, crash}, report => [[{messages, []}], []]},
    logger:error(Crash),
    %% From a process whose own metadata names a file.
    logger:error(Crash, #{log => requests}),
    logger:error("after"),
    ?assertEqual([<<"after">>], messages(Service)),
    ?assertEqual([], messages(Requests)),
    ?assertEqual([<<"error after">>], lines(node_log(Dir))).

transcript_output_is_no_line(Dir) ->
    Service = add(Dir, service, #{lines => all}),
    logger:notice("output", #{domain => beamtalk_logging_config:transcript_domain()}),
    ?assertEqual([], messages(Service)).

filters_are_external_funs(Dir) ->
    _ = add(Dir, requests, #{}),
    Funs = [
        Fun
     || #{filters := Filters} <- logger:get_handler_config(),
        {beamtalk_log_files, {Fun, _}} <- Filters
    ],
    ?assert(length(Funs) >= 2),
    [?assertEqual({type, external}, erlang:fun_info(Fun, type)) || Fun <- Funs].

handlers_are_flushed_at_a_halt(Dir) ->
    Requests = add(Dir, requests, #{}),
    send(info, <<"one">>, #{log => requests}),
    ok = beamtalk_script_harness:flush_loggers(),
    {ok, Bytes} = file:read_file(Requests),
    ?assertNotEqual(nomatch, binary:match(Bytes, <<"one">>)).

%% A debug target's lines are in the node's log as before, not in a file at `info`.
debug_targets_and_files(Dir) ->
    Service = add(Dir, service, #{lines => all}),
    nil = beamtalk_logging_config:enableDebug(user),
    try
        send(debug, <<"detail">>, #{}),
        ?assertEqual([<<"debug detail">>], lines(node_log(Dir))),
        ?assertEqual([], messages(Service))
    after
        beamtalk_logging_config:disableDebug(user)
    end.

%% Its log is OTP's `default` handler, at `notice`.
a_release_in_the_foreground(Dir) ->
    {ok, Saved} = logger:get_handler_config(default),
    ok = logger:set_primary_config(level, notice),
    ok = logger:remove_handler(default),
    Stdout = filename:join(Dir, "stdout"),
    ok = logger:add_handler(default, logger_std_h, #{
        formatter => {logger_formatter, #{template => [level, " ", msg, "\n"]}},
        config => #{file => Stdout}
    }),
    %% As the runtime does when it starts.
    ok = beamtalk_logging_config:admit_beamtalk_events(),
    try
        Service = add(Dir, service, #{lines => all}),
        Requests = add(Dir, requests, #{}),
        send(info, <<"request">>, #{log => requests}),
        send(error, <<"bad request">>, #{log => requests}),
        send(info, <<"started">>, #{}),
        send(warning, <<"slow">>, #{}),
        ?assertEqual([<<"request">>, <<"bad request">>], messages(Requests)),
        ?assertEqual([<<"started">>, <<"slow">>], messages(Service)),
        ?assertEqual([<<"warning slow">>], lines(Stdout)),
        ok = beamtalk_log_files:remove(requests),
        send(error, <<"bad request">>, #{log => requests}),
        ?assertEqual([<<"warning slow">>, <<"error bad request">>], lines(Stdout))
    after
        ok = logger:remove_handler(default),
        ok = logger:add_handler(default, logger_std_h, Saved)
    end.

%%====================================================================
%% Helpers
%%====================================================================

%% `Logger info: … metadata: …` in `Shop>>order:`, as the compiler writes it.
send(Level, Text, Meta) ->
    nil = beamtalk_logging_config:log(Level, {beamtalk_string, Text}, Meta#{
        domain => [beamtalk, user], beamtalk_class => 'Shop', beamtalk_selector => 'order:'
    }).

add(Dir, Name, Options) ->
    Path = path(Dir, Name),
    ok = beamtalk_log_files:add(Name, Path, options(Options)),
    Path.

requests_process() ->
    Process = whereis(logger_std_h_beamtalk_log_files_requests),
    ?assert(is_pid(Process)),
    Process.

options(Options) ->
    maps:merge(
        #{
            max_bytes => 10485760,
            older_files => 5,
            level => info,
            format => json,
            lines => named
        },
        Options
    ).

path(Dir, Name) ->
    filename:join(Dir, atom_to_list(Name) ++ ".log").

node_log(Dir) ->
    filename:join(Dir, "node.log").

%% The lines of a log, with what its handler still had to write.
lines(Path) ->
    ok = beamtalk_script_harness:flush_loggers(),
    {ok, Bytes} = file:read_file(Path),
    binary:split(Bytes, <<"\n">>, [global, trim_all]).

%% The messages of a log in JSON.
messages(Path) ->
    [maps:get(<<"msg">>, json:decode(Line)) || Line <- lines(Path)].
