%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_web_tests).

%%% **DDD Context:** Workspace Context

-moduledoc "The links that `beamtalk_git_web` makes of a remote's address (BT-7484).".

-include_lib("eunit/include/eunit.hrl").

%% The paths are parts of web addresses; no file is touched.
-beamtalk_path_sensitive(false).

-define(GITHUB, <<"https://github.com/ada/bank/compare/main...fix/withdraw?expand=1">>).

page(Address) ->
    beamtalk_git_web:new_pull_request(Address, <<"fix/withdraw">>, <<"main">>).

github_in_every_form_test_() ->
    [
        {Address, ?_assertEqual(?GITHUB, page(Address))}
     || Address <- [
            <<"git@github.com:ada/bank.git">>,
            <<"github.com:ada/bank">>,
            <<"git@github.com:/ada/bank.git">>,
            <<"ssh://git@github.com/ada/bank.git">>,
            <<"ssh://git@github.com:22/ada/bank.git">>,
            <<"ssh://git@ssh.github.com:443/ada/bank.git">>,
            <<"git@github.com-work:ada/bank.git">>,
            <<"https://github.com/ada/bank.git">>,
            <<"https://github.com/ada/bank/">>,
            <<"https://GitHub.com/ada/bank">>,
            <<"https://ada:s3cret@github.com/ada/bank.git">>
        ]
    ].

github_of_a_company_test() ->
    ?assertEqual(
        <<"https://github.example.com:8443/ada/bank/compare/main...fix/withdraw?expand=1">>,
        page(<<"https://github.example.com:8443/ada/bank.git">>)
    ).

gitlab_test() ->
    New = <<"/-/merge_requests/new?merge_request%5Bsource_branch%5D=fix/withdraw">>,
    ?assertEqual(
        <<"https://gitlab.com/group/sub/bank", New/binary>>,
        page(<<"git@gitlab.com:group/sub/bank.git">>)
    ),
    ?assertEqual(
        page(<<"git@gitlab.com:group/bank.git">>), page(<<"git@gitlab.com-my-work:group/bank.git">>)
    ),
    ?assertEqual(
        <<"http://gitlab.example.com:8080/group/bank", New/binary>>,
        page(<<"http://oauth2:s3cret@gitlab.example.com:8080/group/bank.git">>)
    ).

filled_in_test() ->
    Filled = fun(Address, Title, Text) ->
        beamtalk_git_web:new_pull_request(Address, <<"fix/withdraw">>, <<"main">>, Title, Text)
    end,
    Hub = <<"git@github.com:ada/bank.git">>,
    ?assertEqual(
        #{
            page => <<(?GITHUB)/binary, "&title=A%20%26%20b%3D%23&body=1%0A%C3%BC">>,
            text_left_out => false
        },
        Filled(Hub, <<"A & b=#">>, <<"1\n\303\274">>)
    ),
    ?assertEqual(#{page => ?GITHUB, text_left_out => false}, Filled(Hub, nil, nil)),
    ?assertEqual(
        #{page => <<(?GITHUB)/binary, "&title=T">>, text_left_out => true},
        Filled(Hub, <<"T">>, binary:copy(<<" ">>, 2000))
    ),
    #{page := Lab} = Filled(<<"https://a:s3cret@gitlab.com/g/bank.git">>, <<"T">>, <<"B">>),
    ?assertEqual(
        <<
            "https://gitlab.com/g/bank/-/merge_requests/new?merge_request%5Bsource_branch%5D="
            "fix/withdraw&merge_request%5Btitle%5D=T&merge_request%5Bdescription%5D=B"
        >>,
        Lab
    ),
    ?assertEqual(nil, Filled(<<"/srv/git/bank.git">>, <<"T">>, <<"B">>)).

open_request_test_() ->
    [
        ?_assertEqual(Open, beamtalk_git_web:is_open_request(Link))
     || {Open, Link} <- [
            {true, <<"https://gitlab.com/g/bank/-/merge_requests/12">>},
            {true, <<"https://git.example.com/ada/bank/pulls/3">>},
            {false, <<"https://github.com/ada/bank/pull/new/fix">>},
            {false, <<"https://github.com/ada/bank/pull/new/pull/7">>},
            {false, <<"https://gitlab.com/g/bank/-/merge_requests/new?x=/pull/1">>}
        ]
    ].

no_page_test_() ->
    [
        {Address, ?_assertEqual(nil, page(Address))}
     || Address <- [
            <<"/srv/git/bank.git">>,
            <<"../bank.git">>,
            <<"file:///srv/git/bank.git">>,
            <<"C:/git/bank.git">>,
            <<"git@work:ada/bank.git">>,
            <<"https://git.example.com/ada/bank.git">>,
            <<"https://github.com/ada">>,
            <<"https://github.com/ada/bank/more">>,
            <<"https://github.com/%ff/bank">>,
            <<"javascript://github.com/ada/bank">>,
            <<"ext::sh -c touch% x">>,
            <<"">>
        ]
    ].

the_main_branch_has_none_test() ->
    Address = <<"git@github.com:ada/bank.git">>,
    ?assertEqual(nil, beamtalk_git_web:new_pull_request(Address, <<"main">>, <<"main">>)),
    ?assertEqual(nil, beamtalk_git_web:new_pull_request(Address, <<"fix">>, nil)).

names_are_written_as_data_test() ->
    ?assertEqual(
        <<"https://github.com/ada/bank/compare/main...a%23b%26c%22d%3Ce%25/%C3%A9?expand=1">>,
        beamtalk_git_web:new_pull_request(
            <<"git@github.com:ada/bank.git">>, <<"a#b&c\"d<e%/é"/utf8>>, <<"main">>
        )
    ),
    %% The name of a branch is bytes and need not be UTF-8.
    ?assertEqual(
        <<"https://github.com/ada/bank/compare/main...%FF?expand=1">>,
        beamtalk_git_web:new_pull_request(
            <<"git@github.com:ada/bank.git">>, <<16#ff>>, <<"main">>
        )
    ).

printed(Line) ->
    beamtalk_git_web:printed_link(<<"https://ada:s3cret@git.example.com/ada/bank.git">>, Line).

printed_link_test() ->
    Link = <<"https://git.example.com/ada/bank/-/merge_requests/7">>,
    ?assertEqual(
        Link,
        printed(<<
            "remote: \nremote: View merge request for fix/withdraw:        \n"
            "remote:   ",
            Link/binary,
            "        \nTo https://git.example.com/ada/bank.git\n"
        >>)
    ).

only_links_of_the_remote_itself_test_() ->
    [
        {Line, ?_assertEqual(nil, printed(Line))}
     || Line <- [
            <<"remote: https://evil.example/ada/bank/pull/7">>,
            <<"remote: https://git.example.com.evil.example/ada/bank/pull/7">>,
            <<"remote: https://git.example.com@evil.example/ada/bank/pull/7">>,
            <<"remote: https://x@git.example.com/ada/bank/pull/7">>,
            <<"remote: https://git.example.com:81/ada/bank/pull/7">>,
            <<"remote: http://git.example.com/ada/bank/pull/7">>,
            <<"remote: javascript:alert(1)">>,
            <<"remote: javascript://git.example.com/ada/bank/pull/7">>,
            <<"remote: https://git.example.com/eve/bank/pull/7">>,
            <<"remote: https://git.example.com/ada/bank/settings/">>,
            <<"remote: https://git.example.com/ada/bank/pull/../../../eve/bank/pull/1">>,
            <<"remote: https://git.example.com/ada/bank/pull/%2E./.%2e/eve/bank/pull/1">>,
            %% Not the server's line: a hook here printed it.
            <<"https://git.example.com/ada/bank/pull/7">>,
            <<"remote: ", 16#ff, "https://git.example.com/ada/bank/pull/7">>
        ]
    ].

without_sign_in_test() ->
    ?assertEqual(
        <<"fatal: unable to access 'https://host/a/b.git/': no ssh://host2/x git@c:d">>,
        beamtalk_git_web:without_sign_in(
            <<
                "fatal: unable to access 'https://ada:p@ss@host/a/b.git/': no ssh://git@host2/x git@c:d"
            >>,
            []
        )
    ),
    %% What only the project's own addresses tell.
    Address = <<"https://ada:s3c'r/\"et@host/a/b?private_token=t0ken">>,
    [
        ?assertEqual(
            nomatch,
            binary:match(
                beamtalk_git_web:without_sign_in(<<"the hook got ", Text/binary>>, [Address]),
                [<<"s3c">>, <<"et@">>, <<"t0ken">>]
            )
        )
     || Text <- [Address, <<"s3c'r/\"et">>, <<"ada:s3c'r/\"et">>, <<"private_token=t0ken">>]
    ],
    ?assertEqual(
        <<"git ssh://host/x">>,
        beamtalk_git_web:without_sign_in(<<"git ssh://git@host/x">>, [<<"ssh://git@host/x">>])
    ).

%% A token as the name, a password as it reads decoded, and one that is too short to find.
hidden_sign_in_test() ->
    Hides = fun(Text, Address) -> beamtalk_git_web:without_sign_in(Text, [Address]) end,
    [
        ?assertEqual(<<"user *** fails">>, Hides(<<"user ghp_T0ken fails">>, Address))
     || Address <- [
            <<"https://ghp_T0ken@h/a">>,
            <<"https://ghp_T0ken:@h/a">>,
            <<"https://ghp_T0ken:x@h/a">>,
            <<"https://ghp_T0ken:x-oauth-basic@h/a">>
        ]
    ],
    Long = binary:copy(<<"t0ken">>, 4),
    ?assertEqual(<<"***">>, Hides(Long, <<"https://", Long/binary, ":other@h/a">>)),
    ?assertEqual(
        <<"*** ***">>, Hides(<<"S/EC@RET S%2FEC%40RET">>, <<"https://u:S%2FEC%40RET@h/a">>)
    ),
    ?assertEqual(
        <<"fatal: Authentication failed, https://h/a">>,
        Hides(<<"fatal: Authentication failed, https://u:a@h/a">>, <<"https://u:a@h/a">>)
    ).

%% Whatever an address holds, there is a link or none, and no crash after a push.
any_address_test() ->
    Parts = [
        <<"https://">>,
        <<"ssh://">>,
        <<"git@">>,
        <<"github.com">>,
        <<"gitlab.x">>,
        <<":">>,
        <<"/">>,
        <<"a">>,
        <<"%ff">>,
        <<"%">>,
        <<16#e9>>,
        <<"é"/utf8>>,
        <<"?">>,
        <<"#">>,
        <<" ">>,
        <<0>>,
        <<"[::1]">>,
        <<"@">>,
        <<"..">>,
        <<".git">>
    ],
    _ = rand:seed(exsss, {7, 4, 84}),
    [
        begin
            Address = iolist_to_binary([
                lists:nth(rand:uniform(length(Parts)), Parts)
             || _ <- lists:seq(1, rand:uniform(8))
            ]),
            Page = beamtalk_git_web:new_pull_request(Address, <<"fix">>, <<"main">>),
            Link = beamtalk_git_web:printed_link(Address, <<"remote: ", Address/binary>>),
            ?assert(is_binary(beamtalk_git_web:without_sign_in(Address, [Address]))),
            [?assertMatch(<<"http", _/binary>>, L) || L <- [Page, Link], L =/= nil]
        end
     || _ <- lists:seq(1, 5000)
    ].
