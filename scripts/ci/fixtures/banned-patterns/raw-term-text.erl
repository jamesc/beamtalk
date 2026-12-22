one_line(X) -> beamtalk_error:chars_to_binary(io_lib:format("bad: ~tp", [X])).
split(X) ->
    beamtalk_error:chars_to_binary(
        io_lib:format("~ts bad: ~0tp", [
            a, X
        ])
    ).
fine(X) -> beamtalk_error:chars_to_binary(io_lib:format("bad: ~ts", [X])).
