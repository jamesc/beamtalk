%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_transform).

%%% **DDD Context:** Object System Context

-moduledoc """
The parse transform that compiles the second version of `beamtalk_class_guard` into
`beamtalk_class_guard_swap`, as the binary that `second_version/0` answers (BT-7120).

It runs when the runtime is built, because a release has no compiler. The second version is the
module with one function, `changed/0`, that answers `true`.
""".

-export([parse_transform/2]).

-define(GUARD, beamtalk_class_guard).

-spec parse_transform([erl_parse:abstract_form()], [compile:option()]) ->
    [erl_parse:abstract_form()].
parse_transform(Forms, _Options) ->
    [replace(Form) || Form <- Forms].

-spec replace(erl_parse:abstract_form()) -> erl_parse:abstract_form().
replace({function, Anno, second_version, 0, _Clauses}) ->
    Beam = erl_parse:abstract(second_version(), [{location, erl_anno:location(Anno)}]),
    {function, Anno, second_version, 0, [{clause, Anno, [], [], [Beam]}]};
replace(Form) ->
    Form.

-spec second_version() -> binary().
second_version() ->
    A = erl_anno:new(1),
    {ok, ?GUARD, Beam} = compile:forms(
        [
            {attribute, A, module, ?GUARD},
            {attribute, A, export, [{changed, 0}]},
            {function, A, changed, 0, [{clause, A, [], [], [{atom, A, true}]}]}
        ],
        [deterministic]
    ),
    Beam.
