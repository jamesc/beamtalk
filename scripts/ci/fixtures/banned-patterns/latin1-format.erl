one(X) -> io:format("bad: ~s~n", [X]).
padded(X) -> io_lib:format("bad: ~-20s", [X]).
split(X) ->
    ?LOG_ERROR(
        "bad ~p: ~s",
        [a, X]
    ).
%% a comment may say ~s
fine(X) -> io:format("fine: ~ts ~-20ts~n", [X, X]).
