%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_random).

%%% **DDD Context:** Object System Context

-moduledoc """
Random class implementation — random number generation via Erlang `rand`.

Random provides both class-side convenience methods (using the process
dictionary seed) and instance-side methods (using explicit state for
reproducibility and isolation).

Wraps Erlang's `rand` module. Default algorithm is `exsss` (Xorshift116**).

**NOT cryptographically secure**, except `secureBytes:`, which uses `crypto`.

## Class Methods

| Selector        | Description                              |
|-----------------|------------------------------------------|
| `next`          | Random float 0.0..1.0 (process dict)     |
| `nextInteger:`  | Random integer 1..N (process dict)       |
| `new`           | New auto-seeded instance                 |
| `seed:`         | New instance with deterministic seed     |
| `secureBytes:`  | Bytes for secrets, from `crypto`         |

## Instance Methods

| Selector             | Description                         |
|----------------------|-------------------------------------|
| `next`               | Random float, pure on instance state|
| `nextInteger:`        | Random integer, pure on instance state|
| `nextAdvancing`      | `{Float, NextRandom}` — advancing stream |
| `nextIntegerAdvancing:` | `{Integer, NextRandom}` — advancing stream |

## FFI Shims

The FFI / `native:` dispatch derives the Erlang function name from the first
keyword of the Beamtalk selector (stripping the trailing colon). The class-side
shims (`nextInteger/1`, `seed/1`) bridge the gap so that
`Random nextInteger: max` dispatches to the canonical `nextInteger/1`
implementation. The instance-side `next`/`nextInteger:` selectors delegate
directly to `next/1` / `nextInteger/2` (ADR 0101), and the advancing forms to
`nextAdvancing/1` / `nextIntegerAdvancing/2`.
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-export(['next'/0, nextInteger/1, 'new'/0, seed/1, secureBytes/1]).
%% Instance-side `native:` delegation targets (ADR 0101): the first
%% keyword + self-threading rule maps `rng next` → `next/1` and
%% `rng nextInteger: n` → `nextInteger/2`. They coexist with the arity-0/1
%% class-side `next/0` / `nextInteger/1` (arity disambiguates).
-export([next/1, nextInteger/2]).
-export([nextAdvancing/1, nextIntegerAdvancing/2]).
-export(['atRandom'/1]).

-type t() :: #{?BT_CLASS_TAG_KEY := 'Random', atom() => term()}.
-export_type([t/0]).

%%% ============================================================================
%%% Class-side Methods (process dictionary seed)
%%% ============================================================================

-doc "Return a random float between 0.0 (inclusive) and 1.0 (exclusive).".
-spec 'next'() -> float().
'next'() ->
    rand:uniform().

-doc "Return a random integer between 1 and Max (inclusive).".
-spec nextInteger(integer()) -> integer().
nextInteger(Max) when is_integer(Max), Max > 0 ->
    rand:uniform(Max);
nextInteger(Max) when is_integer(Max) ->
    beamtalk_error:raise_type_error(
        'Random', 'nextInteger:', <<"Argument must be a positive Integer">>, #{got => Max}
    );
nextInteger(Other) ->
    beamtalk_error:raise_type_error('Random', 'nextInteger:', <<"Argument must be an Integer">>, #{
        got => Other
    }).

%% The most that one call of OpenSSL's `RAND_bytes` takes (a C `int`).
-define(MAX_SECURE_BYTES, 16#7fffffff).

-doc """
`Count` bytes from the cryptographically secure generator of `crypto`, as a
Binary. 0 answers the empty Binary.
""".
-spec secureBytes(integer()) -> binary().
secureBytes(Count) when is_integer(Count), Count >= 0, Count =< ?MAX_SECURE_BYTES ->
    crypto:strong_rand_bytes(Count);
secureBytes(Count) when is_integer(Count), Count > 0 ->
    beamtalk_error:raise_type_error(
        'Random', 'secureBytes:', <<"Argument must be at most 2147483647">>, #{got => Count}
    );
secureBytes(Count) when is_integer(Count) ->
    beamtalk_error:raise_type_error(
        'Random', 'secureBytes:', <<"Argument must not be negative">>, #{got => Count}
    );
secureBytes(Other) ->
    beamtalk_error:raise_type_error('Random', 'secureBytes:', <<"Argument must be an Integer">>, #{
        got => Other
    }).

%%% ============================================================================
%%% Class-side Constructors
%%% ============================================================================

-doc "Create a new Random instance with an auto-generated seed.".
-spec 'new'() -> t().
'new'() ->
    State = rand:seed_s(exsss),
    #{
        ?BT_CLASS_TAG_KEY => 'Random',
        state => State
    }.

-doc "Create a new Random instance with a specific seed.".
-spec seed(integer()) -> t().
seed(Seed) when is_integer(Seed) ->
    State = rand:seed_s(exsss, {Seed, Seed, Seed}),
    #{
        ?BT_CLASS_TAG_KEY => 'Random',
        state => State
    };
seed(Other) ->
    beamtalk_error:raise_type_error('Random', 'seed:', <<"Seed must be an Integer">>, #{
        got => Other
    }).

%%% ============================================================================
%%% Instance Methods (explicit state)
%%% ============================================================================

-doc """
Return a random float from instance state.
Random instances are immutable value types — calling next on the same
instance always returns the same value.
""".
-spec next(t()) -> float().
next(#{state := State0}) ->
    {Value, _State1} = rand:uniform_s(State0),
    Value.

-doc """
Return a random integer between 1 and Max from instance state.
Random instances are immutable value types — calling nextInteger: on
the same instance always returns the same value.
""".
-spec nextInteger(t(), integer()) -> integer().
nextInteger(#{state := State0}, Max) when is_integer(Max), Max > 0 ->
    {Value, _State1} = rand:uniform_s(Max, State0),
    Value;
nextInteger(#{state := _}, Max) when is_integer(Max) ->
    beamtalk_error:raise_type_error(
        'Random', 'nextInteger:', <<"Argument must be a positive Integer">>, #{got => Max}
    );
nextInteger(#{state := _}, Other) ->
    beamtalk_error:raise_type_error('Random', 'nextInteger:', <<"Argument must be an Integer">>, #{
        got => Other
    }).

-doc """
Return `{Float, NextRandom}` — the float for this instance state together
with a new Random holding the advanced generator state. Same convention as
`Queue dequeue` (`{Value, NewQueue}`); the receiver is unchanged.
""".
-spec nextAdvancing(t()) -> {float(), t()}.
nextAdvancing(#{state := State0} = Rng) ->
    {Value, State1} = rand:uniform_s(State0),
    {Value, Rng#{state := State1}}.

-doc """
Return `{Integer, NextRandom}` — an integer between 1 and Max for this
instance state together with a new Random holding the advanced state.
""".
-spec nextIntegerAdvancing(t(), integer()) -> {integer(), t()}.
nextIntegerAdvancing(#{state := State0} = Rng, Max) when is_integer(Max), Max > 0 ->
    {Value, State1} = rand:uniform_s(Max, State0),
    {Value, Rng#{state := State1}};
nextIntegerAdvancing(#{state := _}, Max) when is_integer(Max) ->
    beamtalk_error:raise_type_error(
        'Random', 'nextIntegerAdvancing:', <<"Argument must be a positive Integer">>, #{got => Max}
    );
nextIntegerAdvancing(#{state := _}, Other) ->
    beamtalk_error:raise_type_error(
        'Random', 'nextIntegerAdvancing:', <<"Argument must be an Integer">>, #{got => Other}
    ).

%%% ============================================================================
%%% Collection Integration
%%% ============================================================================

-doc """
Return a random element from a list or tuple.
Used by List atRandom and Tuple atRandom.
""".
-spec 'atRandom'(list() | tuple()) -> term().
'atRandom'([]) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            empty_collection,
            'List',
            'atRandom',
            <<"Cannot select random element from empty collection">>
        )
    );
'atRandom'(List) when is_list(List) ->
    Len = length(List),
    Index = rand:uniform(Len),
    lists:nth(Index, List);
'atRandom'(Tuple) when is_tuple(Tuple), tuple_size(Tuple) > 0 ->
    Index = rand:uniform(tuple_size(Tuple)),
    element(Index, Tuple);
'atRandom'(Tuple) when is_tuple(Tuple) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            empty_collection,
            'Tuple',
            'atRandom',
            <<"Cannot select random element from empty collection">>
        )
    ).

%%% ============================================================================
%%% FFI Shims
%%%
%%% The (Erlang beamtalk_random) FFI and `self delegate` resolve through
%%% beamtalk_erlang_proxy:native_call, which names the function with
%%% selector_to_function/1 (first keyword, trailing colon stripped). These
%%% colon-free functions are the implementations, not forwarders:
%%%
%%%   (Erlang beamtalk_random) nextInteger: max  → nextInteger/1
%%%   (Erlang beamtalk_random) seed: seed        → seed/1
%%%   (Erlang beamtalk_random) secureBytes: n    → secureBytes/1
%%%
%%% The class-side `next`/`new` and the instance-side `next`/`nextInteger:`
%%% delegations need no shim: their first keyword already names an exported
%%% function (`next/0`, `new/0`, `next/1`, `nextInteger/2` — see the `native:`
%%% `self delegate` methods on the Random class, ADR 0101).
%%% ============================================================================
