%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_web_tests).

%%% **DDD Context:** Workspace Context

-moduledoc "The links that `beamtalk_git_web` makes of a remote's address (BT-7484).".

-include_lib("eunit/include/eunit.hrl").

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
        <<"http://gitlab.example.com:8080/group/bank", New/binary>>,
        page(<<"http://oauth2:s3cret@gitlab.example.com:8080/group/bank.git">>)
    ).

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
            %% Not the server's line: a hook here printed it.
            <<"https://git.example.com/ada/bank/pull/7">>,
            <<"remote: ", 16#ff, "https://git.example.com/ada/bank/pull/7">>
        ]
    ].

without_sign_in_test() ->
    ?assertEqual(
        <<"fatal: unable to access 'https://host/a/b.git/': no ssh://host2/x git@c:d">>,
        beamtalk_git_web:without_sign_in(<<
            "fatal: unable to access 'https://ada:p@ss@host/a/b.git/': no ssh://git@host2/x git@c:d"
        >>)
    ).
