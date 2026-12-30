%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_text_file_tests).

-include_lib("eunit/include/eunit.hrl").

-define(LIMIT, 262_144).

read_start_test_() ->
    {setup,
        fun() ->
            beamtalk_test_fs:tmp_dir("text_file")
        end,
        fun beamtalk_test_fs:rm_rf/1, fun(Dir) ->
            Path = filename:join(Dir, "text.md"),
            Read = fun(Bytes) ->
                ok = file:write_file(Path, Bytes),
                beamtalk_text_file:read_start(Path)
            end,
            [
                ?_assertEqual({error, enoent}, beamtalk_text_file:read_start(Path)),
                ?_assertEqual({ok, <<>>, false}, Read(<<>>)),
                ?_assertEqual({ok, <<255, "a">>, false}, Read(<<255, "a">>)),
                %% A character that the file itself does not finish is as it is there.
                ?_assertEqual({ok, <<"a", 16#C3>>, false}, Read(<<"a", 16#C3>>)),
                ?_assertEqual({ok, xs(?LIMIT), false}, Read(xs(?LIMIT))),
                ?_assertEqual({ok, xs(?LIMIT), true}, Read(xs(?LIMIT + 1)))
                | [
                    ?_assertEqual(
                        {ok, whole(Before, Character), true},
                        Read([xs(?LIMIT - Before), Character, "rest"])
                    )
                 || Character <- [<<"ä"/utf8>>, <<"€"/utf8>>, <<"😀"/utf8>>],
                    Before <- lists:seq(1, byte_size(Character))
                ]
            ]
        end}.

xs(Count) -> binary:copy(<<"x">>, Count).

%% `Before` bytes of the character are within the limit.
whole(Before, Character) when Before =:= byte_size(Character) ->
    <<(xs(?LIMIT - Before))/binary, Character/binary>>;
whole(Before, _Character) ->
    xs(?LIMIT - Before).
