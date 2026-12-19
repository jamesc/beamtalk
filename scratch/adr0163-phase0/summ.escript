#!/usr/bin/env escript
main([F]) ->
    {ok, B} = file:read_file(F),
    Rs = parse(binary_to_list(B)),
    [begin
        N = maps:get(name, R),
        case maps:get(result, R) of
            passed -> io:format("~s spans=~p base=~p PASSED ~p cases in ~.3f s (discarded ~p)~n",
                                [N, maps:get(spans,R), maps:get(base,R), maps:get(cases,R), maps:get(total_us,R)/1.0e6, maps:get(discarded,R)]);
            failed -> io:format("~s spans=~p base=~p FAILED at case ~p sig=~p~n  shrunk ~s~n  choices ~w (orig len ~p)~n  evals ~p steps ~p stop ~p shrink ~.3f s total ~.3f s~n  text ~s~n",
                                [N, maps:get(spans,R), maps:get(base,R), maps:get(failing_case,R), maps:get(signature,R),
                                 maps:get(shrunk_value,R), maps:get(shrunk_choices,R), maps:get(original_len,R),
                                 maps:get(shrink_evals,R), maps:get(shrink_steps,R), maps:get(shrink_stop,R),
                                 maps:get(shrink_us,R)/1.0e6, maps:get(total_us,R)/1.0e6, binary:part(maps:get(shrunk_text,R), 0, min(200, byte_size(maps:get(shrunk_text,R))))])
        end
     end || R <- Rs],
    ok.

parse(S) ->
    case erl_scan:tokens([], S, 1) of
        {done, {ok, Toks, _}, Rest} -> {ok, T} = erl_parse:parse_term(Toks), [T | parse(Rest)];
        _ -> []
    end.
