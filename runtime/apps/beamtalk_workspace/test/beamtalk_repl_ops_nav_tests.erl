%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_nav_tests).

%%% **DDD Context:** REPL Session Context (Navigation bridge)

-moduledoc """
EUnit tests for beamtalk_repl_ops_nav.

Covers: describe_ops/0 map shape, all validate_params/1 error branches,
success paths via handle/4 for senders, implementors, and references
queries against a live beamtalk_xref server seeded with a minimal fixture,
line-field population from xref data, reference-row shape/ownership, and
atom-safety sentinel invariants under selector/class floods.
""".

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% Helpers
%%====================================================================

%%====================================================================
%% describe_ops/0
%%====================================================================

describe_ops_returns_map_with_nav_query_key_test() ->
    Ops = beamtalk_repl_ops_nav:describe_ops(),
    ?assertMatch(#{<<"nav-query">> := _}, Ops).

describe_ops_nav_query_requires_kind_param_test() ->
    #{<<"nav-query">> := Info} = beamtalk_repl_ops_nav:describe_ops(),
    ?assertEqual([<<"kind">>], maps:get(<<"params">>, Info)).

describe_ops_nav_query_optional_includes_selector_and_class_test() ->
    #{<<"nav-query">> := Info} = beamtalk_repl_ops_nav:describe_ops(),
    Optional = maps:get(<<"optional">>, Info),
    ?assert(lists:member(<<"selector">>, Optional)),
    ?assert(lists:member(<<"class">>, Optional)),
    %% callers_of_native_module takes a `module` param.
    ?assert(lists:member(<<"module">>, Optional)).

%%====================================================================
%% handle_term/4 — keyword_selector (BT-4455)
%%====================================================================

kw_selector(Params) ->
    beamtalk_repl_ops_nav:handle_term(
        <<"nav-query">>,
        Params#{<<"kind">> => <<"keyword_selector">>},
        beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
        self()
    ).

keyword_selector_first_keyword_resolves_full_selector_test() ->
    ?assertEqual(
        {value, #{<<"selector">> => <<"fetch:options:">>}},
        kw_selector(#{<<"code">> => <<"Fetcher fetch:">>, <<"suffix">> => <<" u options: o">>})
    ).

keyword_selector_send_split_across_lines_test() ->
    ?assertEqual(
        {value, #{<<"selector">> => <<"fetch:options:">>}},
        kw_selector(#{
            <<"before">> => <<"Fetcher fetch: u\n">>,
            <<"code">> => <<"  options:">>,
            <<"suffix">> => <<" o">>
        })
    ).

keyword_selector_skips_string_and_nested_keywords_test() ->
    ?assertEqual(
        {value, #{<<"selector">> => <<"at:put:">>}},
        kw_selector(#{
            <<"code">> => <<"d at:">>,
            <<"suffix">> => <<" (e at: 1) put: \"x: y:\"">>
        })
    ).

keyword_selector_unresolved_is_null_test() ->
    %% Inside a string, and a non-keyword token: no send resolves.
    ?assertEqual(
        {value, #{<<"selector">> => null}},
        kw_selector(#{<<"code">> => <<"x := \"a at:">>, <<"suffix">> => <<" b\"">>})
    ),
    ?assertEqual(
        {value, #{<<"selector">> => null}}, kw_selector(#{<<"code">> => <<"Integer max">>})
    ).

keyword_selector_requires_code_test() ->
    ?assertMatch({error, _}, kw_selector(#{})),
    ?assertMatch({error, _}, kw_selector(#{<<"code">> => <<"a b:">>, <<"suffix">> => 42})).

%%====================================================================
%% handle/4 — callers_of_native_module validation
%%====================================================================

handle_callers_missing_module_returns_error_mentioning_module_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => <<"callers_of_native_module">>}, Msg, self()
    ),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"module">>)).

handle_callers_empty_module_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"callers_of_native_module">>, <<"module">> => <<>>},
        Msg,
        self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

%%====================================================================
%% handle/4 — validation error paths (no xref dependency)
%%====================================================================

handle_missing_kind_returns_error_mentioning_kind_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(<<"nav-query">>, #{}, Msg, self()),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"kind">>)).

handle_unknown_kind_returns_error_mentioning_the_value_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => <<"bogus">>}, Msg, self()
    ),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"bogus">>)).

handle_kind_not_a_string_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => 42}, Msg, self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

handle_kind_as_map_returns_error_test() ->
    %% Non-binary kind variants other than numbers — JSON-shaped objects also
    %% hit the catch-all clause in validate_params/1.
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => #{<<"nested">> => <<"value">>}}, Msg, self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

handle_kind_as_list_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => [<<"senders">>]}, Msg, self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

handle_senders_missing_selector_returns_error_mentioning_selector_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => <<"senders">>}, Msg, self()
    ),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"selector">>)).

handle_senders_empty_selector_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"senders">>, <<"selector">> => <<>>},
        Msg,
        self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

handle_implementors_missing_selector_returns_error_mentioning_selector_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => <<"implementors">>}, Msg, self()
    ),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"selector">>)).

handle_implementors_empty_selector_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"implementors">>, <<"selector">> => <<>>},
        Msg,
        self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

handle_references_missing_class_returns_error_mentioning_class_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => <<"references">>}, Msg, self()
    ),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"class">>)).

handle_references_empty_class_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"references">>, <<"class">> => <<>>},
        Msg,
        self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

%%====================================================================
%% handle/4 — protocol kinds validation
%%====================================================================

handle_required_methods_missing_class_returns_error_mentioning_class_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => <<"required_methods">>}, Msg, self()
    ),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"class">>)).

handle_conforming_classes_missing_class_returns_error_mentioning_class_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>, #{<<"kind">> => <<"conforming_classes">>}, Msg, self()
    ),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ErrBin = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrBin, <<"class">>)).

handle_required_methods_empty_class_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"required_methods">>, <<"class">> => <<>>},
        Msg,
        self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

handle_conforming_classes_empty_class_returns_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"conforming_classes">>, <<"class">> => <<>>},
        Msg,
        self()
    ),
    beamtalk_test_repl:assert_error_response(Response).

%% An unknown protocol name resolves to an empty site list (not a validation
%% error), mirroring senders/implementors degradation for unknown selectors.
handle_required_methods_unknown_protocol_returns_empty_sites_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"required_methods">>, <<"class">> => <<"__no_such_protocol_nav__">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Response),
    ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
    ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, Decoded).

handle_conforming_classes_unknown_protocol_returns_empty_sites_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
    Response = beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        #{<<"kind">> => <<"conforming_classes">>, <<"class">> => <<"__no_such_protocol_nav__">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Response),
    ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
    ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, Decoded).

%%====================================================================
%% handle/4 — success paths (require a live beamtalk_xref)
%%====================================================================

xref_setup() ->
    %% Start each test from a clean slate to avoid bleed from other suites.
    ok = beamtalk_test_repl:ensure_xref(),
    whereis(beamtalk_xref).

xref_cleanup(_Pid) ->
    beamtalk_test_repl:clear_xref(),
    ok = beamtalk_test_repl:release_xref().

nav_query_test_() ->
    {setup, fun xref_setup/0, fun xref_cleanup/1, fun nav_tests/1}.

nav_tests(_Pid) ->
    [
        {"senders of non-existent atom returns empty sites list", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            %% Atom does not exist in VM → binary_to_existing_atom catches badarg
            %% → uses the shared unknown-name sentinel → senders returns []
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"senders">>, <<"selector">> => <<"__does_not_exist_nav__">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
            ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, Decoded)
        end},
        {"senders of known selector returns non-empty sites list", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            %% 'increment' sends '+', so senders_of('+') should return a site
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"senders">>, <<"selector">> => <<"+">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
            #{<<"value">> := #{<<"sites">> := Sites}} = Decoded,
            ?assertNotEqual([], Sites)
        end},
        {"site row has all required fields", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"senders">>, <<"selector">> => <<"+">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assert(maps:is_key(<<"class">>, Row)),
            ?assert(maps:is_key(<<"class_side">>, Row)),
            ?assert(maps:is_key(<<"method">>, Row)),
            ?assert(maps:is_key(<<"line">>, Row)),
            ?assert(maps:is_key(<<"source_file">>, Row))
        end},
        {"site row class field matches registered class name", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"senders">>, <<"selector">> => <<"+">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assertEqual(<<"NavTestClass">>, maps:get(<<"class">>, Row))
        end},
        {"implementors of known selector returns non-empty list", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"implementors">>, <<"selector">> => <<"increment">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
            #{<<"value">> := #{<<"sites">> := Sites}} = Decoded,
            ?assertNotEqual([], Sites)
        end},
        {"implementors of unknown selector returns empty list", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"implementors">>, <<"selector">> => <<"__no_such_method__">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, Decoded)
        end},
        {"implementor row has all required fields", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"implementors">>, <<"selector">> => <<"increment">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assert(maps:is_key(<<"class">>, Row)),
            ?assert(maps:is_key(<<"class_side">>, Row)),
            ?assert(maps:is_key(<<"method">>, Row)),
            ?assert(maps:is_key(<<"line">>, Row)),
            ?assert(maps:is_key(<<"source_file">>, Row))
        end},
        {"implementor row method field matches queried selector", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"implementors">>, <<"selector">> => <<"increment">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assertEqual(<<"increment">>, maps:get(<<"method">>, Row))
        end},
        {"references to known class returns non-empty sites list", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            %% nav_test_xref references 'Integer' in increment method
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"references">>, <<"class">> => <<"Integer">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
            #{<<"value">> := #{<<"sites">> := Sites}} = Decoded,
            ?assertNotEqual([], Sites)
        end},
        {"references to non-existent class returns empty sites list", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"references">>, <<"class">> => <<"__no_such_class__">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, Decoded)
        end},
        {"source_file field is null when class has no backing process", fun() ->
            %% NavTestClass is registered in xref only, not in the class registry,
            %% so source_file_of/1 returns null for it.
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"senders">>, <<"selector">> => <<"+">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assertEqual(null, maps:get(<<"source_file">>, Row))
        end},
        {"senders row line field is populated from xref `sends` line", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"senders">>, <<"selector">> => <<"+">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            %% nav_test_xref records the '+' send on line 8.
            ?assertEqual(8, maps:get(<<"line">>, Row))
        end},
        {"implementor row line field is populated from xref method_info", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"implementors">>, <<"selector">> => <<"increment">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            %% nav_test_xref records the 'increment' method header on line 7.
            ?assertEqual(7, maps:get(<<"line">>, Row))
        end},
        {"references row has all required fields", fun() ->
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"references">>, <<"class">> => <<"Integer">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assert(maps:is_key(<<"class">>, Row)),
            ?assert(maps:is_key(<<"class_side">>, Row)),
            ?assert(maps:is_key(<<"method">>, Row)),
            ?assert(maps:is_key(<<"line">>, Row)),
            ?assert(maps:is_key(<<"source_file">>, Row))
        end},
        {"references row class field is the owner of the reference site", fun() ->
            %% references_to/1 returns sites whose `owner` is the referencing
            %% class — here NavTestClass references Integer, so the row's
            %% `class` should be NavTestClass (not Integer).
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"references">>, <<"class">> => <<"Integer">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assertEqual(<<"NavTestClass">>, maps:get(<<"class">>, Row))
        end},
        {"atom table stable under flood of unknown selectors", fun() ->
            %% Atom-safety sentinel: a flood of unique,
            %% never-seen-before selectors must not grow the VM atom table,
            %% because the handler uses binary_to_existing_atom/2 and falls
            %% back to a single shared sentinel atom on badarg.
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            %% Warm up: ensure all involved modules and code paths are loaded
            %% before measuring, so lazy-loading atoms don't skew the baseline.
            _ = code:ensure_loaded(beamtalk_repl_ops_nav),
            _ = code:ensure_loaded(json),
            _ =
                json:decode(
                    beamtalk_repl_ops_nav:handle(
                        <<"nav-query">>,
                        #{<<"kind">> => <<"senders">>, <<"selector">> => <<"warmup">>},
                        Msg,
                        self()
                    )
                ),
            assert_no_atom_growth(
                <<"__nav_query_flood_">>,
                fun(Bin) ->
                    Response = beamtalk_repl_ops_nav:handle(
                        <<"nav-query">>,
                        #{<<"kind">> => <<"senders">>, <<"selector">> => Bin},
                        Msg,
                        self()
                    ),
                    ?assertMatch(
                        #{<<"value">> := #{<<"sites">> := []}}, json:decode(Response)
                    )
                end
            )
        end},
        {"callers_of_native_module returns the calling sites", fun() ->
            ok = beamtalk_xref:register_class('NavFfiCaller', nav_ffi_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"callers_of_native_module">>, <<"module">> => <<"lists">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
            #{<<"value">> := #{<<"sites">> := [Row | _] = Sites}} = Decoded,
            ?assertNotEqual([], Sites),
            ?assertEqual(<<"NavFfiCaller">>, maps:get(<<"class">>, Row)),
            ?assertEqual(<<"reverseList:">>, maps:get(<<"method">>, Row)),
            ?assert(maps:is_key(<<"class_side">>, Row)),
            ?assert(maps:is_key(<<"line">>, Row)),
            ?assert(maps:is_key(<<"source_file">>, Row))
        end},
        {"callers_of_native_module is empty for a module with no callers", fun() ->
            ok = beamtalk_xref:register_class('NavFfiCaller', nav_ffi_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"callers_of_native_module">>, <<"module">> => <<"maps">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, Decoded)
        end},
        {"callers_of_native_module unknown module returns empty sites list", fun() ->
            ok = beamtalk_xref:register_class('NavFfiCaller', nav_ffi_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            %% A never-loaded module name has no existing atom → sentinel → [].
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{
                    <<"kind">> => <<"callers_of_native_module">>,
                    <<"module">> => <<"__no_such_native_mod_nav__">>
                },
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, Decoded)
        end},
        {"atom table stable under flood of unknown native modules", fun() ->
            ok = beamtalk_xref:register_class('NavFfiCaller', nav_ffi_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            _ = code:ensure_loaded(beamtalk_repl_ops_nav),
            _ = code:ensure_loaded(json),
            _ =
                json:decode(
                    beamtalk_repl_ops_nav:handle(
                        <<"nav-query">>,
                        #{
                            <<"kind">> => <<"callers_of_native_module">>,
                            <<"module">> => <<"warmup_native_mod">>
                        },
                        Msg,
                        self()
                    )
                ),
            assert_no_atom_growth(
                <<"__nav_query_flood_mod_">>,
                fun(Bin) ->
                    Response = beamtalk_repl_ops_nav:handle(
                        <<"nav-query">>,
                        #{<<"kind">> => <<"callers_of_native_module">>, <<"module">> => Bin},
                        Msg,
                        self()
                    ),
                    ?assertMatch(
                        #{<<"value">> := #{<<"sites">> := []}}, json:decode(Response)
                    )
                end
            )
        end},
        {"atom table stable under flood of unknown classes", fun() ->
            %% Same invariant for the `references` kind, which routes through
            %% with_class/1 → binary_to_existing_atom/2.
            ok = beamtalk_xref:register_class('NavTestClass', nav_test_xref()),
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            %% Warm up: ensure all involved modules and code paths are loaded
            %% before measuring, so lazy-loading atoms don't skew the baseline.
            _ = code:ensure_loaded(beamtalk_repl_ops_nav),
            _ = code:ensure_loaded(json),
            _ =
                json:decode(
                    beamtalk_repl_ops_nav:handle(
                        <<"nav-query">>,
                        #{<<"kind">> => <<"references">>, <<"class">> => <<"WarmupClass">>},
                        Msg,
                        self()
                    )
                ),
            assert_no_atom_growth(
                <<"__NavQueryFloodClass_">>,
                fun(Bin) ->
                    Response = beamtalk_repl_ops_nav:handle(
                        <<"nav-query">>,
                        #{<<"kind">> => <<"references">>, <<"class">> => Bin},
                        Msg,
                        self()
                    ),
                    ?assertMatch(
                        #{<<"value">> := #{<<"sites">> := []}}, json:decode(Response)
                    )
                end
            )
        end}
    ].

%% Atom-safety check for a `nav-query` argument the handler must not intern.
%% Sends 100 unique, never-seen names through `Query/1` and fails on a leak, not
%% on global atom noise (BT-6510): `erlang:system_info(atom_count)` is node-wide,
%% so another process (a lazy module load, the logger) can add an atom between two
%% reads. So the check is on the names themselves: none may exist as an atom
%% afterwards (`binary_to_existing_atom/2` must raise `badarg`), which a
%% `binary_to_atom/2` leak breaks for every query. The count is checked with a
%% margin as well: a leak adds at least one atom per query, noise adds a few.
assert_no_atom_growth(Prefix, Query) ->
    Names = [
        iolist_to_binary([
            Prefix, integer_to_binary(N), <<"_">>, list_to_binary(beamtalk_test_unique:id())
        ])
     || N <- lists:seq(1, 100)
    ],
    [?assertError(badarg, binary_to_existing_atom(Name, utf8)) || Name <- Names],
    Before = erlang:system_info(atom_count),
    lists:foreach(Query, Names),
    After = erlang:system_info(atom_count),
    Leaked = [
        Name
     || Name <- Names,
        try binary_to_existing_atom(Name, utf8) of
            _ -> true
        catch
            error:badarg -> false
        end
    ],
    ?assertEqual([], Leaked),
    ?assert(After - Before < length(Names) div 2).

%%====================================================================
%% handle/4 — protocol kinds success paths
%%====================================================================

protocol_setup() ->
    ok = beamtalk_protocol_registry:init(),
    %% A protocol with one instance-side and one class-side requirement so the
    %% class-side `class ` prefix split is exercised.
    ok = beamtalk_protocol_registry:register_protocol(#{
        name => 'NavTestProtocol',
        module => nav_test_protocol_mod,
        required_methods => [#{selector => 'printOn:', arity => 1}],
        required_class_methods => [#{selector => 'fromString:', arity => 1}],
        type_params => []
    }),
    ok.

protocol_cleanup(_) ->
    try
        ok = beamtalk_protocol_registry:unregister_protocol(nav_test_protocol_mod)
    catch
        _:_ -> ok
    end,
    ok.

protocol_query_test_() ->
    {setup, fun protocol_setup/0, fun protocol_cleanup/1, fun protocol_tests/1}.

protocol_tests(_) ->
    [
        {"required_methods returns the protocol's required selectors", fun() ->
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"required_methods">>, <<"class">> => <<"NavTestProtocol">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := Sites}} = Decoded,
            Methods = [maps:get(<<"method">>, R) || R <- Sites],
            ?assert(lists:member(<<"printOn:">>, Methods)),
            %% The class-side requirement is stripped of its `class ` prefix.
            ?assert(lists:member(<<"fromString:">>, Methods))
        end},
        {"required_methods class-side requirement carries class_side=true", fun() ->
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"required_methods">>, <<"class">> => <<"NavTestProtocol">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := Sites}} = Decoded,
            [ClassRow] = [R || R <- Sites, maps:get(<<"method">>, R) =:= <<"fromString:">>],
            ?assertEqual(true, maps:get(<<"class_side">>, ClassRow)),
            %% Instance-side requirement is not class-side.
            [InstRow] = [R || R <- Sites, maps:get(<<"method">>, R) =:= <<"printOn:">>],
            ?assertEqual(false, maps:get(<<"class_side">>, InstRow))
        end},
        {"required_methods row carries the owning protocol as `class`", fun() ->
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"required_methods">>, <<"class">> => <<"NavTestProtocol">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            #{<<"value">> := #{<<"sites">> := [Row | _]}} = Decoded,
            ?assertEqual(<<"NavTestProtocol">>, maps:get(<<"class">>, Row)),
            ?assert(maps:is_key(<<"source_file">>, Row)),
            ?assert(maps:is_key(<<"line">>, Row))
        end},
        {"conforming_classes returns an (possibly empty) sites list", fun() ->
            %% No live classes are registered in this unit suite, so the result is
            %% an empty list — the key invariant is the wire shape, not membership.
            Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            Response = beamtalk_repl_ops_nav:handle(
                <<"nav-query">>,
                #{<<"kind">> => <<"conforming_classes">>, <<"class">> => <<"NavTestProtocol">>},
                Msg,
                self()
            ),
            Decoded = json:decode(Response),
            ?assertMatch(#{<<"status">> := [<<"done">>]}, Decoded),
            #{<<"value">> := #{<<"sites">> := Sites}} = Decoded,
            ?assert(is_list(Sites))
        end}
    ].

%%====================================================================
%% handle/4 — callers_of_native_module merges self delegate callers
%%====================================================================

native_delegate_callers_test_() ->
    {setup, fun delegate_callers_setup/0, fun delegate_callers_cleanup/1,
        fun delegate_callers_tests/1}.

%% A live class backed by `beamtalk_test_native_facade` (backing module
%% `bt_test_native_backing`), carrying two `self delegate` instance methods plus
%% one explicit `(Erlang bt_test_native_backing) …` FFI caller — so the merged nav
%% op must surface all three: the delegate rows alongside the FFI row
%% (no regression). Unique class name + isolated cleanup.
delegate_callers_setup() ->
    {_, XrefPid} = beamtalk_test_boot:ensure_server(beamtalk_xref),
    beamtalk_test_repl:clear_xref(),
    %% Load the facade so its `__beamtalk_meta/0` + `dispatch_<selector>` exports
    %% are visible to the reflection reads (and the backing-module atom interned
    %% for the op's `binary_to_existing_atom`).
    {module, beamtalk_test_native_facade} = code:ensure_loaded(beamtalk_test_native_facade),
    Uniq = beamtalk_test_unique:id(),
    ClassName = list_to_atom("NavDelegateCounter_" ++ Uniq),
    {ClassPid, Owned} =
        case
            beamtalk_object_class:start(ClassName, #{
                name => ClassName,
                module => beamtalk_test_native_facade,
                superclass => none,
                fields => [],
                instance_methods => #{
                    'increment' => #{block => fun(_, _) -> ok end, arity => 0},
                    'incrementBy:' => #{block => fun(_, _, _) -> ok end, arity => 1}
                }
            })
        of
            {ok, SP} -> {SP, true};
            {error, {already_started, SP}} -> {SP, false}
        end,
    ok = beamtalk_xref:register_class(ClassName, [
        %% `self delegate` methods → delegate caller rows anchored at their header.
        delegate_method_row('increment', 61, []),
        delegate_method_row('incrementBy:', 71, []),
        %% An explicit FFI caller into the SAME backing module → row.
        delegate_method_row('rawPoke', 90, [
            #{
                selector => 'poke',
                line => 92,
                recv_kind => erlang_ffi,
                target_module => bt_test_native_backing
            }
        ])
    ]),
    #{xref => XrefPid, class => {ClassName, ClassPid, Owned}}.

delegate_callers_cleanup(#{class := {ClassName, ClassPid, Owned}}) ->
    try
        beamtalk_xref:purge_class(ClassName)
    catch
        _:_ -> ok
    end,
    case Owned of
        true ->
            try
                gen_server:stop(ClassPid)
            catch
                _:_ -> ok
            end;
        false ->
            ok
    end,
    beamtalk_test_repl:clear_xref(),
    ok = beamtalk_test_repl:release_xref().

delegate_method_row(Selector, Line, Sends) ->
    #{
        class_side => false,
        selector => Selector,
        line => Line,
        sends => Sends,
        references => [],
        source_status => indexed,
        provenance => class_body
    }.

delegate_callers_tests(#{class := {ClassName, _Pid, _Owned}}) ->
    ClassBin = atom_to_binary(ClassName, utf8),
    %% Rows attributed to our fixture class (the image may hold other native
    %% classes; a unique name keeps the assertions deterministic).
    MyRows = fun() ->
        Response = beamtalk_repl_ops_nav:handle(
            <<"nav-query">>,
            #{
                <<"kind">> => <<"callers_of_native_module">>,
                <<"module">> => <<"bt_test_native_backing">>
            },
            beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
            self()
        ),
        #{<<"value">> := #{<<"sites">> := Sites}} = json:decode(Response),
        [R || R <- Sites, maps:get(<<"class">>, R) =:= ClassBin]
    end,
    [
        {"the delegating class's self delegate methods appear as callers", fun() ->
            Methods = [maps:get(<<"method">>, R) || R <- MyRows()],
            ?assert(lists:member(<<"increment">>, Methods)),
            ?assert(lists:member(<<"incrementBy:">>, Methods))
        end},
        {"explicit FFI callers still appear alongside (BT-2669 no regression)", fun() ->
            Methods = [maps:get(<<"method">>, R) || R <- MyRows()],
            ?assert(lists:member(<<"rawPoke">>, Methods))
        end},
        {"a delegate row is instance-side and anchored at the method header line", fun() ->
            [IncRow] = [R || R <- MyRows(), maps:get(<<"method">>, R) =:= <<"increment">>],
            ?assertEqual(61, maps:get(<<"line">>, IncRow)),
            ?assertEqual(false, maps:get(<<"class_side">>, IncRow))
        end}
    ].

%%====================================================================
%% handle/4 — type_users
%%====================================================================

type_users_missing_class_is_an_error_test() ->
    Response = type_users(#{}),
    Decoded = beamtalk_test_repl:assert_error_response(Response),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(json:encode(Decoded)), <<"alias">>)).

type_users_of_an_unknown_name_is_empty_test() ->
    Response = type_users(#{<<"class">> => <<"__no_such_type_nav__">>}),
    ?assertMatch(#{<<"value">> := #{<<"sites">> := []}}, json:decode(Response)).

type_users_test_() ->
    {setup, fun type_users_setup/0, fun delegate_callers_cleanup/1, fun(_) ->
        ?_test(begin
            Response = type_users(#{<<"class">> => <<"NavTestMode">>}),
            #{<<"value">> := #{<<"sites">> := Sites}} = json:decode(Response),
            Shown = [
                {maps:get(Key, Row), Side, Line}
             || #{<<"class_side">> := Side, <<"line">> := Line} = Row <- Sites,
                Key <- [<<"field">>, <<"method">>],
                maps:get(Key, Row) =/= null
            ],
            %% The accessor `mode` is the compiler's, and `#NavTestMode` is a symbol.
            ?assertEqual(
                [
                    {<<"mode">>, false, 3},
                    {<<"modes">>, false, 9},
                    {<<"run:">>, false, 12},
                    {<<"default">>, true, 15}
                ],
                Shown
            )
        end)
    end}.

type_users(Params) ->
    beamtalk_repl_ops_nav:handle(
        <<"nav-query">>,
        Params#{<<"kind">> => <<"type_users">>},
        beamtalk_test_repl:make_msg(<<"nav-query">>, <<"t1">>, <<"s1">>),
        self()
    ).

type_users_setup() ->
    {_, _} = beamtalk_test_boot:ensure_server(beamtalk_xref),
    beamtalk_test_repl:clear_xref(),
    {module, beamtalk_test_type_user} = code:ensure_loaded(beamtalk_test_type_user),
    ClassName = list_to_atom("NavTypeUser_" ++ beamtalk_test_unique:id()),
    Method = fun(Params, Return) ->
        #{arity => length(Params), param_types => Params, return_type => Return}
    end,
    {ok, ClassPid} = beamtalk_object_class:start(ClassName, #{
        name => ClassName,
        module => beamtalk_test_type_user,
        superclass => none,
        fields => [mode, count, tag],
        instance_methods => #{
            mode => Method([], 'NavTestMode'),
            modes => Method([], {generic, 'List', ['NavTestMode']}),
            'run:' => Method(['NavTestMode'], none),
            count => Method([], 'Integer')
        },
        class_methods => #{default => Method([], 'NavTestMode')}
    }),
    Row = fun(ClassSide, Selector, Line, Status) ->
        #{
            class_side => ClassSide,
            selector => Selector,
            line => Line,
            sends => [],
            references => [],
            source_status => Status,
            provenance => class_body
        }
    end,
    ok = beamtalk_xref:register_class(ClassName, [
        Row(false, mode, 3, synthetic),
        Row(false, modes, 9, indexed),
        Row(false, 'run:', 12, indexed),
        Row(false, count, 4, synthetic),
        Row(true, default, 15, indexed)
    ]),
    ok = beamtalk_xref:register_state_vars(ClassName, [#{name => mode, line => 3}]),
    #{class => {ClassName, ClassPid, true}}.

%%====================================================================
%% Fixtures
%%====================================================================

%% Minimal xref payload: one instance-side method 'increment' that sends '+'
%% and references 'Integer'. Mirrors the shape codegen will emit.
nav_test_xref() ->
    [
        #{
            class_side => false,
            selector => 'increment',
            line => 7,
            sends => [
                #{selector => '+', line => 8, recv_kind => self_recv}
            ],
            references => [
                #{class => 'Integer', line => 7}
            ],
            source_status => indexed,
            provenance => class_body
        }
    ].

%% Minimal xref payload with an Erlang-FFI send into the `lists` module
%% Mirrors what codegen emits for `(Erlang lists) reverse: xs`.
nav_ffi_xref() ->
    [
        #{
            class_side => false,
            selector => 'reverseList:',
            line => 12,
            sends => [
                #{
                    selector => 'reverse:',
                    line => 13,
                    recv_kind => erlang_ffi,
                    target_module => 'lists'
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ].
