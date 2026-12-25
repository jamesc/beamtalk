%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_op_term_contract_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Pins the documented term contract of the operation layer (BT-5201,
`docs/repl-protocol.md` § "Operation-layer term contract") for a
distribution-attached caller such as the LiveView front.

Every assertion goes through `beamtalk_repl_ops:request/3`, the entry point
that client uses, and pins:

* `eval` → `{ok, Value, Output, Warnings}`, a runtime failure →
  `{error, #beamtalk_error{}, Output, Warnings}`;
* `inspect` → `{inspect, FieldMap}` with live atom keys (no JSON step);
* the `#beamtalk_error{}` fields a client may match on (`kind`, `class`,
  `selector`, `message`, `hint`, `details`);
* `request/3` is `dispatch/4` over a request with no envelope;
* `render/2`, the one rendering function;
* the inner shapes (`SessionMeta`, `ActorMeta`, `LoadedClass`, `TestResult`,
  `TestEntry`): the table between the `term-shapes` markers in
  `docs/repl-protocol.md` is read and live replies are checked against it, so
  the documented keys, types and presence cannot drift (BT-5728).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

setup(SessionId) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:compiler(),
    ok = beamtalk_test_wait:class('Object'),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(SessionId),
    SessionPid.

teardown(SessionPid) ->
    try
        beamtalk_repl_shell:stop(SessionPid)
    catch
        _:_ -> ok
    end,
    _ = application:stop(beamtalk_compiler),
    ok.

%%====================================================================
%% eval
%%====================================================================

eval_success_shape_test_() ->
    {setup, fun() -> setup(<<"term-contract-eval">>) end, fun teardown/1, fun(Session) ->
        [
            ?_test(begin
                Result = beamtalk_repl_ops:request(
                    <<"eval">>, #{<<"code">> => <<"1 + 2">>}, Session
                ),
                %% {ok, Value, Output, Warnings}: Value is the live term (an
                %% integer here, not a printed string), Output the captured
                %% stdout, Warnings a list.
                ?assertMatch(
                    {ok, 3, Output, Warnings} when
                        is_binary(Output) andalso is_list(Warnings),
                    Result
                )
            end)
        ]
    end}.

eval_runtime_error_shape_test_() ->
    {setup, fun() -> setup(<<"term-contract-eval-err">>) end, fun teardown/1, fun(Session) ->
        [
            ?_test(begin
                Result = beamtalk_repl_ops:request(
                    <<"eval">>, #{<<"code">> => <<"1 unknownMsg">>}, Session
                ),
                ?assertMatch(
                    {error, #beamtalk_error{kind = does_not_understand}, Output, Warnings} when
                        is_binary(Output) andalso is_list(Warnings),
                    Result
                )
            end)
        ]
    end}.

%%====================================================================
%% inspect
%%====================================================================

inspect_live_actor_shape_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {ok, ActorPid} = beamtalk_actor:safe_spawn_linked(test_counter, 0),
    PidBin = list_to_binary(pid_to_list(ActorPid)),
    try
        Result = beamtalk_repl_ops:request(<<"inspect">>, #{<<"actor">> => PidBin}, self()),
        %% {inspect, FieldMap}: a map with the actor's own fields under atom
        %% keys, internal bookkeeping keys filtered out.
        ?assertMatch({inspect, Fields} when is_map(Fields), Result),
        {inspect, Fields} = Result,
        ?assert(maps:is_key(value, Fields)),
        ?assertNot(maps:is_key('$beamtalk_class', Fields))
    after
        unlink(ActorPid),
        exit(ActorPid, kill)
    end.

%%====================================================================
%% #beamtalk_error{}
%%====================================================================

error_record_fields_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% An invalid actor pid is refused with a structured error term, never an
    %% exception and never JSON. The fields below are the ones a client may
    %% match on; `kind` is the stable discriminator.
    Result = beamtalk_repl_ops:request(<<"inspect">>, #{<<"actor">> => <<"not-a-pid">>}, self()),
    ?assertMatch({error, #beamtalk_error{}}, Result),
    {error, Err} = Result,
    ?assert(is_atom(Err#beamtalk_error.kind)),
    ?assert(is_atom(Err#beamtalk_error.class)),
    ?assert(is_atom(Err#beamtalk_error.selector)),
    ?assertMatch({beamtalk_string, M} when is_binary(M), Err#beamtalk_error.message),
    ?assert(
        Err#beamtalk_error.hint =:= undefined orelse
            element(1, Err#beamtalk_error.hint) =:= beamtalk_string
    ),
    ?assert(is_map(Err#beamtalk_error.details)),
    %% The record is a plain tuple tagged `beamtalk_error` (7-tuple: tag + 6 fields), so a
    %% client without the .hrl matches `{:beamtalk_error, kind, ...}`.
    ?assertEqual(7, tuple_size(Err)),
    ?assertEqual(beamtalk_error, element(1, Err)).

%% BT-6243: a request without a required param is `missing_parameter`, naming
%% the op and the param as `details` fields a client matches on.
missing_parameter_error_kind_test() ->
    {error, #beamtalk_error{kind = missing_parameter, details = Details}} =
        beamtalk_repl_ops:request(<<"inspect">>, #{}, self()),
    ?assertMatch(#{op := <<"inspect">>, parameter := <<"actor">>}, Details),
    %% The workspace-formatted text names both, for a client that only renders.
    #{formatted := Text} = Details,
    ?assertNotEqual(nomatch, binary:match(Text, <<"inspect">>)),
    ?assertNotEqual(nomatch, binary:match(Text, <<"actor">>)).

unknown_op_error_kind_test() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = unknown_op}},
        beamtalk_repl_ops:request(<<"no-such-op">>, #{}, self())
    ).

%%====================================================================
%% request/3 is dispatch/4 with no envelope
%%====================================================================

request_equals_dispatch_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode_map(#{<<"op">> => <<"complete">>, <<"code">> => <<>>}),
    ?assertEqual(
        beamtalk_repl_ops:dispatch(<<"complete">>, #{<<"code">> => <<>>}, Msg, self()),
        beamtalk_repl_ops:request(<<"complete">>, #{<<"code">> => <<>>}, self())
    ),
    ?assertEqual(
        {completions, []}, beamtalk_repl_ops:request(<<"complete">>, #{<<"code">> => <<>>}, self())
    ).

with_formatted_text_edge_cases_test() ->
    %% A record built without `details` still gets its text, never a crash.
    NoDetails = #beamtalk_error{
        kind = foo, class = 'X', selector = undefined, message = <<"Boom">>, hint = undefined
    },
    ?assertMatch(
        {error, #beamtalk_error{details = #{formatted := <<"Boom">>}}},
        beamtalk_repl_ops:with_formatted_text({error, NoDetails})
    ),
    %% Non-error replies pass through.
    ?assertEqual({status, ok}, beamtalk_repl_ops:with_formatted_text({status, ok})).

%% The one difference: an error from `request/3` also carries its formatted
%% text (BT-5801).
request_error_is_dispatch_error_plus_formatted_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode_map(#{<<"op">> => <<"no-such-op">>}),
    {error, #beamtalk_error{details = Details} = Err} =
        beamtalk_repl_ops:dispatch(<<"no-such-op">>, #{}, Msg, self()),
    ?assertEqual(
        {error, Err#beamtalk_error{details = Details#{formatted => beamtalk_error:format(Err)}}},
        beamtalk_repl_ops:request(<<"no-such-op">>, #{}, self())
    ).

request_drops_envelope_keys_test() ->
    %% `op`, `id` and `session` are the frame's envelope, not params.
    Params = #{
        <<"code">> => <<>>, <<"op">> => <<"ignored">>, <<"id">> => <<"x">>, <<"session">> => <<"y">>
    },
    ?assertEqual({completions, []}, beamtalk_repl_ops:request(<<"complete">>, Params, self())).

%%====================================================================
%% render/2 — the one rendering function
%%====================================================================

render_value_matches_term_to_json_test() ->
    ?assertEqual(beamtalk_repl_json:term_to_json(42), beamtalk_repl_ops:render(value, 42)),
    ?assertEqual(42, beamtalk_repl_ops:render(value, 42)).

render_values_preserves_order_test() ->
    Terms = [1, true, undefined],
    ?assertEqual(
        [beamtalk_repl_json:term_to_json(T) || T <- Terms],
        beamtalk_repl_ops:render(values, Terms)
    ),
    ?assertEqual([], beamtalk_repl_ops:render(values, [])).

render_classes_names_the_class_of_each_term_test() ->
    ?assertEqual(
        [<<"Integer">>, <<"String">>, <<"Set">>],
        beamtalk_repl_ops:render(classes, [
            1, beamtalk_primitive:string_from_binary(<<"a">>), #{'$beamtalk_class' => 'Set'}
        ])
    ).

render_error_structures_and_formats_test() ->
    %% A raw reason is wrapped into a #beamtalk_error{} and rendered to text.
    {Structured, Message} = beamtalk_repl_ops:render(error, empty_expression),
    ?assertMatch(#beamtalk_error{}, Structured),
    ?assert(is_binary(Message)),
    ?assertEqual(beamtalk_repl_json:format_error_message(empty_expression), Message),
    %% A structured reason passes through unchanged.
    {Same, _} = beamtalk_repl_ops:render(error, Structured),
    ?assertEqual(Structured, Same).

%%====================================================================
%% Inner shapes — the `term-shapes` table in docs/repl-protocol.md (BT-5728)
%%====================================================================
%%
%% The doc's table is the one statement of the maps a client matches inside
%% the op terms. This fixture produces live replies of every shape it names
%% through `request/3` and checks them against the table: no undocumented key,
%% every "always" key present, every documented key seen at least once, every
%% value of the documented type, and no shape documented without a sample.

-define(SHAPES_BEGIN, <<"<!-- term-shapes:begin -->">>).
-define(SHAPES_END, <<"<!-- term-shapes:end -->">>).
%% Stands in for an escaped `\|` (a pipe inside a cell) while a row is split.
-define(CELL_PIPE, <<0>>).

inner_shapes_match_doc_test_() ->
    {setup, fun shapes_setup/0, fun shapes_teardown/1, fun(Ctx) ->
        [
            {timeout, 120,
                ?_test(begin
                    Doc = documented_shapes(),
                    Samples = shape_samples(Ctx),
                    ?assertEqual(lists:sort(maps:keys(Doc)), lists:sort(maps:keys(Samples))),
                    ?assertEqual(
                        [],
                        lists:append([
                            shape_violations(Shape, maps:get(Shape, Doc), Maps)
                         || Shape := Maps <- Samples
                        ])
                    )
                end)}
        ]
    end}.

shapes_setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('TestCase'),
    ok = beamtalk_test_boot:compiler(),
    ok = beamtalk_session_table:new(),
    {ok, SupPid} = beamtalk_session_sup:start_link(),
    unlink(SupPid),
    %% A failure past this point skips teardown, so stop the registered
    %% supervisor here or every later fixture's `start_link/0` finds it.
    try
        SessionId = list_to_binary("term-shapes-" ++ beamtalk_test_unique:id()),
        {ok, Session} = beamtalk_repl_ops:start_session(SessionId, #{kind => <<"repl">>}),
        %% Registered as the WebSocket handler does, so `sessions` (which lists
        %% only registered sessions, BT-5807) has a sample to check.
        true = beamtalk_session_table:insert(SessionId, Session),
        {ok, ActorPid} = beamtalk_actor:safe_spawn_linked(test_counter, 0),
        unlink(ActorPid),
        Suffix = beamtalk_test_unique:id(),
        #{
            sup => SupPid,
            session => Session,
            actor => ActorPid,
            plain_class => list_to_binary("TermShapes" ++ Suffix),
            test_class => list_to_binary("TermShapes" ++ Suffix ++ "Test")
        }
    catch
        Class:Reason:Stack ->
            exit(SupPid, shutdown),
            beamtalk_test_wait:dead(SupPid),
            erlang:raise(Class, Reason, Stack)
    end.

shapes_teardown(#{sup := SupPid, session := Session, actor := ActorPid} = Ctx) ->
    %% Unload the loaded classes, so a later `test-all` in this VM does not run
    %% the deliberately failing test.
    _ = [
        beamtalk_repl_ops:request(<<"unload">>, #{<<"module">> => maps:get(K, Ctx)}, Session)
     || K <- [test_class, plain_class]
    ],
    exit(ActorPid, kill),
    exit(SupPid, shutdown),
    beamtalk_test_wait:dead(SupPid),
    ets:delete_all_objects(beamtalk_sessions),
    _ = application:stop(beamtalk_compiler),
    ok.

%% Live maps of every documented shape, each taken from a `request/3` reply.
shape_samples(#{session := Session, actor := ActorPid} = Ctx) ->
    {sessions, Sessions} = beamtalk_repl_ops:request(<<"sessions">>, #{}, Session),
    %% Every listed actor is checked; the fixture's own one guarantees a sample.
    {actors, Actors} = beamtalk_repl_ops:request(<<"actors">>, #{}, Session),
    ?assert(lists:member(ActorPid, [P || #{pid := P} <- Actors])),
    PlainClass = maps:get(plain_class, Ctx),
    TestClass = maps:get(test_class, Ctx),
    {loaded, Loaded, _} = beamtalk_repl_ops:request(
        <<"load-source">>,
        #{<<"source">> => <<"Object subclass: ", PlainClass/binary, "\n  value => 1\n">>},
        Session
    ),
    {loaded, _, _} = beamtalk_repl_ops:request(
        <<"load-source">>,
        #{
            <<"source">> => <<
                "TestCase subclass: ",
                TestClass/binary,
                "\n"
                "  testPasses =>\n"
                "    self assert: 1 equals: 1\n"
                "\n"
                "  testFails =>\n"
                "    self assert: 1 equals: 2\n"
                "\n"
                "  testSkips =>\n"
                "    self skip: \"later\"\n"
            >>
        },
        Session
    ),
    {test_results, TestResult} = beamtalk_repl_ops:request(
        <<"test">>, #{<<"class">> => TestClass}, Session
    ),
    ?assertMatch(#{total := 3, passed := 1, failed := 1, skipped := 1}, TestResult),
    %% BT-5806: a `skip:` (and a `fail:`) sent from Beamtalk records the
    %% String's text, a plain binary with no quotes, in the term and on the wire.
    [SkipEntry] = [E || #{status := skip} = E <- maps:get(tests, TestResult)],
    ?assertEqual(<<"later">>, maps:get(reason, SkipEntry)),
    %% `assert:equals:` fails through `self fail:`, so its message is the
    %% String's text, not its printString.
    [FailEntry] = [E || #{status := fail} = E <- maps:get(tests, TestResult)],
    ?assertMatch(<<"Expected 2, got 1", _/binary>>, maps:get(error, FailEntry)),
    Wire = json:decode(
        beamtalk_repl_protocol:encode_test_results(
            TestResult, beamtalk_test_repl:make_msg(<<"test">>, <<"t-skip">>, undefined)
        )
    ),
    [WireSkip] = [
        E
     || E <- maps:get(<<"tests">>, maps:get(<<"results">>, Wire)),
        maps:get(<<"status">>, E) =:= <<"skip">>
    ],
    ?assertEqual(<<"later">>, maps:get(<<"reason">>, WireSkip)),
    #{
        <<"SessionMeta">> => Sessions,
        <<"ActorMeta">> => Actors,
        <<"LoadedClass">> => Loaded,
        <<"TestResult">> => [TestResult],
        <<"TestEntry">> => maps:get(tests, TestResult)
    }.

%% `#{Shape => #{Key => {Types, Always}}}` from the doc's table.
documented_shapes() ->
    Path = filename:join([beamtalk_test_corpus:project_root(), "docs", "repl-protocol.md"]),
    {ok, Doc} = file:read_file(Path),
    [_, AfterBegin] = binary:split(Doc, ?SHAPES_BEGIN),
    [Table, _] = binary:split(AfterBegin, ?SHAPES_END),
    Rows = [
        parse_shape_row(string:trim(Line))
     || Line <- binary:split(Table, <<"\n">>, [global]),
        is_shape_row(Line)
    ],
    ?assertNotEqual([], Rows),
    lists:foldl(
        fun({Shape, Key, Types, Always}, Acc) ->
            Keys = maps:get(Shape, Acc, #{}),
            ?assertNot(maps:is_key(Key, Keys)),
            Acc#{Shape => Keys#{Key => {Types, Always}}}
        end,
        #{},
        Rows
    ).

%% A data row starts with a backticked shape name; the header and the
%% separator row do not.
is_shape_row(<<"| `", _/binary>>) -> true;
is_shape_row(_) -> false.

parse_shape_row(Line) ->
    Escaped = binary:replace(Line, <<"\\|">>, ?CELL_PIPE, [global]),
    [<<>>, Shape, Key, Type, Present | _] = [
        string:trim(C)
     || C <- binary:split(Escaped, <<"|">>, [global])
    ],
    {
        unquote(Shape),
        binary_to_atom(unquote(unquote(Key))),
        [string:trim(T) || T <- binary:split(unquote(Type), ?CELL_PIPE, [global])],
        binary:longest_common_prefix([Present, <<"always">>]) =:= 6
    }.

%% Strip blanks and one layer of surrounding backticks or single quotes.
unquote(Bin) ->
    case string:trim(Bin) of
        <<"`", Rest/binary>> -> string:trim(binary:part(Rest, 0, byte_size(Rest) - 1));
        <<"'", Rest/binary>> -> binary:part(Rest, 0, byte_size(Rest) - 1);
        Trimmed -> Trimmed
    end.

shape_violations(Shape, Documented, Maps) ->
    Seen = lists:usort(lists:append([maps:keys(M) || M <- Maps, is_map(M)])),
    [{Shape, no_sample} || Maps =:= []] ++
        lists:append([map_violations(Shape, Documented, M) || M <- Maps]) ++
        [
            {Shape, documented_key_never_produced, K}
         || K <- maps:keys(Documented), not lists:member(K, Seen)
        ].

map_violations(Shape, Documented, M) when is_map(M) ->
    [{Shape, undocumented_key, K} || K <- maps:keys(M), not maps:is_key(K, Documented)] ++
        [{Shape, missing_always_key, K} || K := {_, true} <- Documented, not maps:is_key(K, M)] ++
        [
            {Shape, wrong_type, K, V, Types}
         || K := V <- M,
            {Types, _} <- [maps:get(K, Documented, {[], false})],
            maps:is_key(K, Documented),
            not lists:any(fun(T) -> has_type(T, V) end, Types)
        ];
map_violations(Shape, _Documented, Other) ->
    [{Shape, not_a_map, Other}].

%% The type vocabulary the table may use. An unknown spelling fails the test,
%% so a new one is added here rather than silently accepted.
has_type(<<"binary()">>, V) ->
    is_binary(V);
has_type(<<"atom()">>, V) ->
    is_atom(V);
has_type(<<"pid()">>, V) ->
    is_pid(V);
has_type(<<"integer()">>, V) ->
    is_integer(V);
has_type(<<"non_neg_integer()">>, V) ->
    is_integer(V) andalso V >= 0;
has_type(<<"float()">>, V) ->
    is_float(V);
has_type(<<"boolean()">>, V) ->
    is_boolean(V);
has_type(<<"string()">>, V) ->
    is_list(V) andalso lists:all(fun is_integer/1, V);
has_type(<<"[map()]">>, V) ->
    is_list(V) andalso lists:all(fun is_map/1, V);
%% A list of another documented shape: its maps are sampled and checked as
%% that shape.
has_type(<<"[TestEntry]">>, V) ->
    is_list(V) andalso lists:all(fun is_map/1, V);
%% A literal atom: `pass`, `null`, `'TestResult'`.
has_type(<<C, _/binary>> = Literal, V) when (C >= $a andalso C =< $z) orelse C =:= $' ->
    %% A type call such as `map()` or a misspelt `bianry()` is not a literal.
    case binary:match(Literal, [<<"(">>, <<"[">>, <<"{">>]) of
        nomatch -> V =:= binary_to_atom(unquote(Literal));
        _ -> erlang:error({unknown_doc_type, Literal})
    end;
has_type(Unknown, _V) ->
    erlang:error({unknown_doc_type, Unknown}).
