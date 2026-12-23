one(X) -> iolist_to_binary(io_lib:format("bad: ~ts", [X])).
split(X) ->
    list_to_binary(
        io_lib:format("~b bad: ~tp", [
            1, X
        ])
    ).
fine(N) -> iolist_to_binary(io_lib:format("fine: ~b", [N])).
