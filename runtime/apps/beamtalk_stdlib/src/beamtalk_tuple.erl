%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_tuple).

%%% **DDD Context:** Object System Context

-moduledoc """
Tuple runtime helper functions.

This module provides runtime support for Tuple methods that require
complex pattern matching or error handling logic. The Tuple class
is now compiled from lib/tuple.bt, but delegates complex
methods to this runtime operations module.

## Supported Functions

| Function | Args | Description |
|----------|------|-------------|
| `at/2` | Tuple, Index | Element at index (1-based) with bounds checking |
| `as_string/1` | Tuple | Convert to string |

See: ADR 0007
""".
-export([at/2, as_string/1, do/2]).

%%% ============================================================================
%%% Public API
%%% ============================================================================

%% BT-4400: the compiled `Tuple>>at:` (`generate_tuple_bif` in
%% crates/beamtalk-codegen/src/core_erlang/primitives/value_types.rs) inlines
%% this first clause and calls at/2 only for other indexes.
%% `TupleTest>>testAtMatchesRuntimeHelper` checks the two agree.
-doc "Element at index (1-based) with bounds checking.".
-spec at(tuple(), integer()) -> term().
at(Tuple, Idx) when is_integer(Idx), Idx >= 1, Idx =< tuple_size(Tuple) ->
    element(Idx, Tuple);
at(Tuple, Idx) ->
    Hint = beamtalk_error:chars_to_binary(
        io_lib:format(
            "Index ~tp is out of bounds for tuple of size ~tp (1-based indexing)",
            [beamtalk_value_redaction:redact(Idx), tuple_size(Tuple)]
        )
    ),
    beamtalk_error:raise(beamtalk_error:new(index_out_of_bounds, 'Tuple', 'at:', Hint)).

-doc "Convert tuple to string representation.".
-spec as_string(tuple()) -> binary().
as_string({beamtalk_future, _} = Future) ->
    %% BT-5973: an FFI future handle prints as a Future, not a raw tuple.
    beamtalk_primitive:print_string(Future);
as_string(X) ->
    beamtalk_value_print:with_scope(fun() ->
        Parts = [beamtalk_primitive:print_string(E) || E <- tuple_to_list(X)],
        iolist_to_binary([<<"{">>, lists:join(<<", ">>, Parts), <<"}">>])
    end).

-doc "Iterate over each element of the tuple.".
-spec do(tuple(), fun((term()) -> term())) -> 'nil'.
do(Tuple, Block) when is_function(Block, 1) ->
    lists:foreach(Block, tuple_to_list(Tuple)),
    nil.
