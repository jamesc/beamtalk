%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_transform).

%%% **DDD Context:** Object System Context

-moduledoc """
The parse transform that compiles the two versions of a guard module into `beamtalk_class_guard`, as
what its `template/1` answers (BT-7120).

It runs when the runtime is built, because a release has no compiler. A template is the chunks of a
module with one function, `changed/0`, without the one that has its atoms, and those atoms after the
first, which is the module's name.
""".

-export([parse_transform/2]).

-spec parse_transform([erl_parse:abstract_form()], [compile:option()]) ->
    [erl_parse:abstract_form()].
parse_transform(Forms, _Options) ->
    [replace(Form) || Form <- Forms].

-spec replace(erl_parse:abstract_form()) -> erl_parse:abstract_form().
replace({function, Anno, template, 1, _Clauses}) ->
    Term = fun(Value) -> erl_parse:abstract(Value, [{location, erl_anno:location(Anno)}]) end,
    {function, Anno, template, 1, [
        {clause, Anno, [Term(Changed)], [], [Term(template(Changed))]}
     || Changed <- [false, true]
    ]};
replace(Form) ->
    Form.

-spec template(boolean()) -> {[{string(), binary()}], [atom()]}.
template(Changed) ->
    A = erl_anno:new(1),
    {ok, Name, Beam} = compile:forms(
        [
            {attribute, A, module, ?MODULE},
            {attribute, A, export, [{changed, 0}]},
            {function, A, changed, 0, [{clause, A, [], [], [{atom, A, Changed}]}]}
        ],
        [deterministic]
    ),
    {ok, Name, Chunks} = beam_lib:all_chunks(Beam),
    {ok, {Name, [{atoms, Atoms}]}} = beam_lib:chunks(Beam, [atoms]),
    [{1, Name} | Others] = lists:sort(Atoms),
    Needed = ["Code", "StrT", "ImpT", "ExpT"],
    {[Chunk || {Id, _} = Chunk <- Chunks, lists:member(Id, Needed)], [Atom || {_, Atom} <- Others]}.
