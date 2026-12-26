%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_spec_reader).

%%% **DDD Context:** Compilation (Anti-Corruption Layer)

-moduledoc """
Reads `-spec` attributes and parameter names from `.beam` abstract code.

ADR 0075: Erlang FFI Type Definitions (Phase 1).
ADR 0076: ok/error → Result type mapping (Phase 2).
ADR 0121: lone (non-union) `ok`/`error` return specs also map to Result.

Extracts spec forms and spec variable names from the `abstract_code` chunk
of a `.beam` file in a single pass, mapping Erlang types to Beamtalk types.

Supports batch processing of multiple modules via `read_specs_batch/1' and
integration with the `beamtalk_build_worker' protocol.

Multi-clause specs produce a union of return types. Parameter names come
from the first clause (Erlang convention); parameter types are the union
across all clauses (BT-4457).
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-export([
    read_specs/1,
    read_specs_batch/1,
    add_export_only_entries/2,
    add_process_calls/2,
    read_raw_specs/1,
    read_types/1,
    format_erlang_spec/1,
    format_erlang_type/1,
    map_type/1
]).

-ifdef(TEST).
-export([
    extract_param_names/1,
    extract_specs_from_forms/1,
    merge_return_types/1,
    map_return_type/1,
    parallel_map/3,
    process_calls_of_forms/1,
    given_up_by/0
]).
-endif.

-doc """
Read specs from a `.beam` file.

Returns `{ok, Specs}' where `Specs' is a list of spec entries, or
`{error, Reason}' if the file cannot be read or has no abstract code.

Each spec entry is a map:
```
#{name => atom(),
  arity => non_neg_integer(),
  params => [#{name => binary(), type => binary()}],
  return_type => binary()}
```
""".
-spec read_specs(file:filename_all()) ->
    {ok, [map()]} | {error, no_debug_info | {beam_lib, term()}}.
read_specs(BeamFile) ->
    case beam_lib:chunks(BeamFile, [abstract_code]) of
        {ok, {_Module, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
            TypeRegistry = build_type_registry(Forms),
            OpaqueSet = build_opaque_set(Forms),
            set_type_context(TypeRegistry, OpaqueSet),
            put(beamtalk_spec_module, forms_module(Forms)),
            try
                Specs = extract_specs_from_forms(Forms),
                {ok, Specs}
            after
                clear_type_context()
            end;
        {ok, {_Module, [{abstract_code, no_abstract_code}]}} ->
            {error, no_debug_info};
        {error, beam_lib, Reason} ->
            {error, {beam_lib, Reason}}
    end.

-doc """
Batch-read specs from multiple `.beam` files.

Returns a list of `{Module, Specs}' tuples, one per input file, in the same
order as the input. Each result is:
  `{Module, {ok, Specs}}' on success
  `{Module, {error, Reason}}' on failure

The module name is extracted from the `.beam` file's module attribute.

Files are processed across `erlang:system_info(schedulers_online)' worker
processes: reading `abstract_code' is I/O- and decompression-bound,
so it parallelises well. A shared, batch-scoped ETS table memoises the parsed
artifacts of each remote module referenced by a `-spec' (e.g. `sets:set()',
`queue:queue()'), so a remote module's `.beam' is read and folded at most once
per batch instead of once per referencing type.
""".
-spec read_specs_batch([file:filename_all()]) ->
    [{binary(), {ok, [map()]} | {error, term()}}].
read_specs_batch(BeamFiles) ->
    %% Unnamed (tid) so concurrent batches — should they ever occur — never
    %% clash on a registered name. `public' so worker processes can read/write.
    RemoteCache = ets:new(beamtalk_remote_type_cache, [
        set, public, {read_concurrency, true}, {write_concurrency, true}
    ]),
    try
        Schedulers = erlang:system_info(schedulers_online),
        parallel_map(
            fun(BeamFile) -> read_one_spec(BeamFile, RemoteCache) end,
            BeamFiles,
            Schedulers
        )
    after
        ets:delete(RemoteCache)
    end.

%% Read specs for a single `.beam' file, tagging the result with its module
%% name. Runs inside a `parallel_map/3' worker process; installs the shared
%% remote-type memo table into this process's dictionary so `resolve_remote_type'
%% can reuse parsed remote modules across the whole batch.
-spec read_one_spec(file:filename_all(), ets:tid()) ->
    {binary(), {ok, [map()]} | {error, term()}}.
read_one_spec(BeamFile, RemoteCache) ->
    put(beamtalk_remote_cache, RemoteCache),
    ModName = beam_file_to_module_name(BeamFile),
    case read_specs(BeamFile) of
        {ok, Specs} ->
            {ModName, {ok, Specs}};
        {error, Reason} ->
            {ModName, {error, Reason}}
    end.

-doc """
Append an export-only entry for every function `BeamFile` exports that has
no entry in `Specs` (BT-4574).

`Specs` holds only functions with a `-spec`, so it is not the module's export
list: a module with no specs at all (e.g. `jose_jwk`) yields `[]`. Consumers
that need "is `F/A` exported?" — the stub drift check in `beamtalk build` —
read these entries instead. The export list comes from the `.beam`'s
`exports` chunk, so it also covers `-compile(export_all)` and
`module_info/0,1`. Each entry is
`#{name => binary(), arity => non_neg_integer(), export_only => true}`; it has
no `params` or `return_type`, so it carries no type information.

If the `exports` chunk cannot be read, `Specs` is returned unchanged.
""".
-spec add_export_only_entries(file:filename_all(), [map()]) -> [map()].
add_export_only_entries(BeamFile, Specs) ->
    case beam_lib:chunks(BeamFile, [exports]) of
        {ok, {_Module, [{exports, Exports}]}} ->
            Specced = sets:from_list(
                [{Name, Arity} || #{name := Name, arity := Arity} <- Specs]
            ),
            ExportOnly = [
                #{name => NameBin, arity => Arity, export_only => true}
             || {Name, Arity} <- lists:usort(Exports),
                NameBin <- [atom_to_binary(Name, utf8)],
                not sets:is_element({NameBin, Arity}, Specced)
            ],
            Specs ++ ExportOnly;
        {error, beam_lib, _Reason} ->
            Specs
    end.

-doc """
Add `process_calls => [<<"ets:new/2">>, ...]` to the entry of every function of `BeamFile`
that makes such a call itself or through functions of the same module (BT-7199).

The calls are those of `given_up_by/0`: they create something tied to the process that runs
them, or give it up again. A function that does both adds neither, also not to the functions that
call it (BT-7211). This only reports the calls; the compiler's `class-method-process-resource`
lint judges them (`crates/beamtalk-core/src/semantic_analysis/validators/`). A call inside a
`fun` is left out, because another process may run it.

OTP's own modules are skipped: which of their calls outlive the function depends on more than
one module. `Specs` is returned unchanged when the file has no abstract code.
""".
-spec add_process_calls(file:filename_all(), [map()]) -> [map()].
add_process_calls(BeamFile, Specs) ->
    case (not is_otp_beam(BeamFile)) andalso imports_traced_call(BeamFile) of
        true ->
            case beam_lib:chunks(BeamFile, [abstract_code]) of
                {ok, {_Module, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
                    ByFunction = process_calls_of_forms(Forms),
                    [with_process_calls(Entry, ByFunction) || Entry <- Specs];
                _ ->
                    Specs
            end;
        false ->
            Specs
    end.

-spec is_otp_beam(file:filename_all()) -> boolean().
is_otp_beam(BeamFile) ->
    Otp = filename:split(code:lib_dir()),
    lists:prefix(Otp, filename:split(unicode:characters_to_list(filename:absname(BeamFile)))).

%% The `imports` chunk is small, so a module that creates and ends nothing is not decoded.
-spec imports_traced_call(file:filename_all()) -> boolean().
imports_traced_call(BeamFile) ->
    case beam_lib:chunks(BeamFile, [imports]) of
        {ok, {_Module, [{imports, Imports}]}} -> lists:any(fun is_traced/1, Imports);
        {error, beam_lib, _Reason} -> false
    end.

-spec with_process_calls(map(), #{{binary(), arity()} => [binary()]}) -> map().
with_process_calls(#{name := Name, arity := Arity} = Entry, ByFunction) ->
    case ByFunction of
        #{{Name, Arity} := Calls} -> Entry#{process_calls => Calls};
        #{} -> Entry
    end.

%% Each function that creates something tied to its process, with the calls that give it up: of one
%% arity, or of `any`. The compiler's table (`given_up_by` in `class_process_ffi_validators.rs`) and
%% this one are held together by `test/fixtures/process_calls_conformance.json`.
-spec given_up_by() -> #{{module(), atom()} => [{module(), atom(), arity() | any}]}.
given_up_by() ->
    #{
        {erlang, link} => [{erlang, unlink, any}],
        {erlang, monitor} => [{erlang, demonitor, any}],
        {erlang, open_port} => [{erlang, port_close, any}],
        {erlang, register} => [{erlang, unregister, any}],
        {erlang, send_after} => [{erlang, cancel_timer, any}],
        {erlang, spawn_link} => [{erlang, unlink, any}],
        {erlang, start_timer} => [{erlang, cancel_timer, any}],
        {ets, new} => [{ets, delete, 1}, {ets, give_away, any}],
        {timer, apply_interval} => [{timer, cancel, any}],
        {timer, apply_repeatedly} => [{timer, cancel, any}],
        {timer, send_after} => [{timer, cancel, any}],
        {timer, send_interval} => [{timer, cancel, any}]
    }.

-spec is_traced(mfa()) -> boolean().
is_traced({Module, Name, _Arity} = Call) ->
    Table = given_up_by(),
    is_map_key({Module, Name}, Table) orelse
        lists:any(fun(Enders) -> ends_any(Call, Enders) end, maps:values(Table)).

%% Whether the first call gives up what the second one creates.
-spec gives_up(mfa(), mfa()) -> boolean().
gives_up(Call, {Module, Name, _Arity}) ->
    ends_any(Call, maps:get({Module, Name}, given_up_by(), [])).

ends_any({Module, Name, Arity}, Enders) ->
    lists:member({Module, Name, Arity}, Enders) orelse lists:member({Module, Name, any}, Enders).

%% Every function that keeps something it creates or gives up something of another, with those
%% calls, sorted.
-spec process_calls_of_forms([term()]) -> #{{binary(), arity()} => [binary()]}.
process_calls_of_forms(Forms) ->
    Own = [Module || {attribute, _, module, Module} <- Forms],
    Calls =
        #{
            {Name, Arity} => [own_call(Call, Own) || Call <- calls_in(Clauses, [])]
         || {function, _, Name, Arity, Clauses} <- Forms
        },
    Relevant = maps:map(
        fun(_Function, Made) ->
            lists:usort(lists:flatmap(fun(C) -> relevant(C, Calls) end, Made))
        end,
        Calls
    ),
    #{
        {atom_to_binary(Name, utf8), Arity} => [call_text(Call) || Call <- Kept]
     || {Name, Arity} := [_ | _] = Kept <- settle(Relevant)
    }.

%% `?MODULE:open()` runs the module's own `open/0`.
own_call({Module, Name, Arity}, [Module]) -> {Name, Arity};
own_call(Call, _Own) -> Call.

%% A call within the module stays, and so does a traced one. A bare call of a function that the
%% module does not define is an auto-imported BIF.
relevant({Name, Arity} = Call, Calls) when not is_map_key(Call, Calls) ->
    relevant({erlang, Name, Arity}, Calls);
relevant({_Name, _Arity} = Call, _Calls) ->
    [Call];
relevant(Call, _Calls) ->
    [Call || is_traced(Call)].

%% What each function does, with what the functions of the module that it calls do, each judged on
%% its own first. Functions that call each other are judged as one: which of them runs last is not
%% known.
settle(Calls) ->
    Graph = digraph:new(),
    try
        [digraph:add_vertex(Graph, Function) || Function := _ <- Calls],
        [
            digraph:add_edge(Graph, Function, Called)
         || Function := Made <- Calls, {_, _} = Called <- Made
        ],
        Units = digraph_utils:condensation(Graph),
        try
            %% A postorder has the functions that a unit calls before the unit.
            lists:foldl(
                fun(Unit, Settled) -> settle_unit(Unit, Calls, Settled) end,
                #{},
                digraph_utils:postorder(Units)
            )
        after
            digraph:delete(Units)
        end
    after
        digraph:delete(Graph)
    end.

%% A call of a function of the unit itself is not settled yet and adds nothing.
settle_unit(Unit, Calls, Settled) ->
    Made = net([
        Call
     || Function <- Unit,
        Direct <- maps:get(Function, Calls),
        Call <- settled_calls(Direct, Settled)
    ]),
    maps:merge(Settled, #{Function => Made || Function <- Unit}).

settled_calls({_Name, _Arity} = Function, Settled) -> maps:get(Function, Settled, []);
settled_calls(Call, _Settled) -> [Call].

%% The calls without those that are given up again and those that give them up.
net(Calls) ->
    lists:usort([
        Call
     || Call <- Calls,
        not lists:any(fun(Other) -> gives_up(Other, Call) orelse gives_up(Call, Other) end, Calls)
    ]).

call_text({Module, Name, Arity}) ->
    iolist_to_binary([
        atom_to_binary(Module, utf8), $:, atom_to_binary(Name, utf8), $/, integer_to_binary(Arity)
    ]).

%% The calls in a piece of abstract code: `{Name, Arity}` or `{Module, Name, Arity}`.
calls_in({'fun', _, _}, Acc) ->
    Acc;
calls_in({named_fun, _, _, _}, Acc) ->
    Acc;
calls_in({call, _, {remote, _, {atom, _, Module}, {atom, _, Name}}, Args}, Acc) ->
    calls_in(Args, [{Module, Name, length(Args)} | Acc]);
calls_in({call, _, {atom, _, Name}, Args}, Acc) ->
    calls_in(Args, [{Name, length(Args)} | Acc]);
calls_in([Head | Tail], Acc) ->
    calls_in(Tail, calls_in(Head, Acc));
calls_in(Node, Acc) when is_tuple(Node) ->
    calls_in(tuple_to_list(Node), Acc);
calls_in(_Leaf, Acc) ->
    Acc.

%% Order-preserving, bounded-concurrency parallel map. Splits `List' into at
%% most `N' contiguous chunks, processes each chunk sequentially in its own
%% process, and concatenates the per-chunk results back in input order.
%% Bounding to the scheduler count caps peak memory (each worker may
%% transitively read further `.beam' files) and the transient duplicate work
%% before the shared remote-type memo warms.
%%
%% A non-list `List' raises in the calling process (via `chunk/2''s `length/1'
%% or `lists:map/2'), which `beamtalk_build_worker:handle_read_specs/1' relies
%% on to turn bad input into a result-error line.
-spec parallel_map(fun((A) -> B), [A], pos_integer()) -> [B].
parallel_map(_Fun, [], _N) ->
    [];
parallel_map(Fun, List, N) when N =< 1 ->
    lists:map(Fun, List);
parallel_map(Fun, List, N) ->
    case chunk(List, N) of
        [Single] ->
            %% A single chunk gains nothing from spawning.
            lists:map(Fun, Single);
        Chunks ->
            Parent = self(),
            Workers = lists:map(
                fun(Chunk) ->
                    Ref = make_ref(),
                    {_Pid, MonRef} = spawn_monitor(fun() ->
                        Parent ! {Ref, lists:map(Fun, Chunk)}
                    end),
                    {Ref, MonRef, Chunk}
                end,
                Chunks
            ),
            lists:append([collect_chunk(W, Fun) || W <- Workers])
    end.

%% Await one chunk worker's results, preserving order. If the worker died
%% before delivering (it should not — `read_specs/1' wraps its own errors),
%% re-run that chunk synchronously so no module is silently dropped.
-spec collect_chunk({reference(), reference(), [A]}, fun((A) -> B)) -> [B].
collect_chunk({Ref, MonRef, Chunk}, Fun) ->
    receive
        {Ref, Results} ->
            erlang:demonitor(MonRef, [flush]),
            Results;
        {'DOWN', MonRef, process, _Pid, normal} ->
            %% Worker exited normally; its result is already in the mailbox.
            receive
                {Ref, Results} -> Results
            after 0 ->
                lists:map(Fun, Chunk)
            end;
        {'DOWN', MonRef, process, _Pid, _Reason} ->
            lists:map(Fun, Chunk)
    end.

%% Split `List' into at most `N' contiguous, order-preserving chunks.
-spec chunk([A], pos_integer()) -> [[A]].
chunk(List, N) ->
    Len = length(List),
    Size = (Len + N - 1) div N,
    chunk_by(List, max(Size, 1)).

-spec chunk_by([A], pos_integer()) -> [[A]].
chunk_by([], _Size) ->
    [];
chunk_by(List, Size) ->
    case length(List) =< Size of
        true ->
            [List];
        false ->
            {Head, Tail} = lists:split(Size, List),
            [Head | chunk_by(Tail, Size)]
    end.

-doc """
Read raw spec abstract forms from a `.beam` file.

Returns `{ok, RawSpecs}' where `RawSpecs' is a list of
`{Name, Arity, SpecForm}' tuples containing the original abstract form
suitable for pretty-printing with `erl_pp:attribute/1'.
Only specs for exported functions are returned.
""".
-spec read_raw_specs(file:filename_all()) ->
    {ok, [{atom(), non_neg_integer(), tuple()}]} | {error, no_debug_info | {beam_lib, term()}}.
read_raw_specs(BeamFile) ->
    case beam_lib:chunks(BeamFile, [abstract_code]) of
        {ok, {_Module, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
            Exports = extract_exports(Forms),
            RawSpecs = lists:filtermap(
                fun
                    ({attribute, _, spec, {{Name, Arity}, _Clauses}} = Form) ->
                        case sets:is_element({Name, Arity}, Exports) of
                            true -> {true, {Name, Arity, Form}};
                            false -> false
                        end;
                    ({attribute, _, spec, {{_Mod, Name, Arity}, _Clauses}} = Form) ->
                        case sets:is_element({Name, Arity}, Exports) of
                            true -> {true, {Name, Arity, Form}};
                            false -> false
                        end;
                    (_) ->
                        false
                end,
                Forms
            ),
            {ok, RawSpecs};
        {ok, {_Module, [{abstract_code, no_abstract_code}]}} ->
            {error, no_debug_info};
        {error, beam_lib, Reason} ->
            {error, {beam_lib, Reason}}
    end.

-doc """
Read type definitions from a `.beam` file.

Returns `{ok, Types}' where `Types' is a list of
`{Name, Arity, TypeForm}' tuples containing the original abstract form
suitable for pretty-printing with `erl_pp:attribute/1'.
""".
-spec read_types(file:filename_all()) ->
    {ok, [{atom(), non_neg_integer(), tuple()}]} | {error, no_debug_info | {beam_lib, term()}}.
read_types(BeamFile) ->
    case beam_lib:chunks(BeamFile, [abstract_code]) of
        {ok, {_Module, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
            Types = lists:filtermap(
                fun
                    ({attribute, _, type, {Name, _Def, Args}} = Form) when is_atom(Name) ->
                        {true, {Name, length(Args), Form}};
                    (_) ->
                        false
                end,
                Forms
            ),
            {ok, Types};
        {ok, {_Module, [{abstract_code, no_abstract_code}]}} ->
            {error, no_debug_info};
        {error, beam_lib, Reason} ->
            {error, {beam_lib, Reason}}
    end.

-doc """
Pretty-print a raw spec abstract form as an Erlang `-spec' string.

Takes the raw spec form from `read_raw_specs/1' and returns a formatted
binary like `<<"-spec next_file(Log) -> ok | {error, Reason}.">>'.
""".
-spec format_erlang_spec(tuple()) -> binary().
format_erlang_spec(SpecForm) ->
    Formatted = erl_pp:attribute(SpecForm),
    Bin = iolist_to_binary(Formatted),
    string:trim(Bin).

-doc """
Pretty-print a raw type abstract form as an Erlang `-type' string.

Takes the raw type form from `read_types/1' and returns a formatted
binary like `<<"-type my_type() :: a | b.">>'.
""".
-spec format_erlang_type(tuple()) -> binary().
format_erlang_type(TypeForm) ->
    Formatted = erl_pp:attribute(TypeForm),
    Bin = iolist_to_binary(Formatted),
    string:trim(Bin).

%% Extract module name from a .beam file path as a binary.
-spec beam_file_to_module_name(file:filename_all()) -> binary().
beam_file_to_module_name(BeamFile) ->
    BaseName = filename:basename(BeamFile, ".beam"),
    iolist_to_binary(BaseName).

-doc """
Extract spec entries from abstract forms.

Collects `{attribute, _, spec, ...}' forms and the export list from the
given forms. Only specs for exported functions are returned, sorted by name and
arity: the build's cache key is made from this list, and must not change when a
function moves inside its file.
""".
-spec extract_specs_from_forms([erl_parse:abstract_form()]) -> [map()].
extract_specs_from_forms(Forms) ->
    Exports = extract_exports(Forms),
    LineMap = extract_function_lines(Forms),
    Specs = lists:filtermap(
        fun
            ({attribute, _, spec, {{Name, Arity}, Clauses}}) ->
                case sets:is_element({Name, Arity}, Exports) of
                    true ->
                        Entry = process_spec(Name, Arity, Clauses, LineMap),
                        {true, Entry};
                    false ->
                        false
                end;
            ({attribute, _, spec, {{_Mod, Name, Arity}, Clauses}}) ->
                %% Remote spec form (module:function/arity)
                case sets:is_element({Name, Arity}, Exports) of
                    true ->
                        Entry = process_spec(Name, Arity, Clauses, LineMap),
                        {true, Entry};
                    false ->
                        false
                end;
            (_) ->
                false
        end,
        Forms
    ),
    lists:sort(fun(A, B) -> spec_key(A) =< spec_key(B) end, Specs).

spec_key(#{name := Name, arity := Arity}) -> {Name, Arity}.

%% Build a map of {Name, Arity} -> Line from function definition forms.
%%
%% Function forms have the shape `{function, Anno, Name, Arity, Clauses}'.
%% We extract the line via `erl_anno:line/1' for goto-definition.
-spec extract_function_lines([erl_parse:abstract_form()]) ->
    #{{atom(), non_neg_integer()} => pos_integer()}.
extract_function_lines(Forms) ->
    lists:foldl(
        fun
            ({function, Anno, Name, Arity, _Clauses}, Acc) ->
                case erl_anno:line(Anno) of
                    Line when is_integer(Line), Line > 0 ->
                        Acc#{{Name, Arity} => Line};
                    _ ->
                        Acc
                end;
            (_, Acc) ->
                Acc
        end,
        #{},
        Forms
    ).

%% Extract the set of exported {Name, Arity} pairs from abstract forms.
-spec extract_exports([erl_parse:abstract_form()]) -> sets:set({atom(), non_neg_integer()}).
extract_exports(Forms) ->
    lists:foldl(
        fun
            ({attribute, _, export, FnList}, Acc) ->
                lists:foldl(fun sets:add_element/2, Acc, FnList);
            (_, Acc) ->
                Acc
        end,
        sets:new(),
        Forms
    ).

%% Process a single spec into our result format.
%%
%% Multi-clause specs: parameter names come from the first clause (Erlang
%% convention — all clauses share the same arity); parameter types and the
%% return type are the union (deduped) across all clauses.
%%
%% `LineMap' maps `{Name, Arity}' to the source line of the function definition.
-spec process_spec(atom(), non_neg_integer(), [tuple()], map()) -> map().
process_spec(Name, Arity, Clauses, LineMap) ->
    %% Param names from the first clause, param and return types unioned
    %% across all clauses
    {Params, ReturnTypes} = extract_from_clauses(Clauses, Arity),
    ReturnType = merge_return_types(ReturnTypes),
    Base = #{
        name => atom_to_binary(Name, utf8),
        arity => Arity,
        params => Params,
        return_type => ReturnType
    },
    % elp:fixme W0032 maps:find with complex branch logic
    case maps:find({Name, Arity}, LineMap) of
        {ok, Line} -> Base#{line => Line};
        error -> Base
    end.

%% Extract params (names from the first clause, types unioned across all
%% clauses) and return types (from all clauses).
-spec extract_from_clauses([tuple()], non_neg_integer()) ->
    {[map()], [binary()]}.
extract_from_clauses(Clauses, Arity) ->
    extract_from_clauses(Clauses, Arity, [], []).

extract_from_clauses([], Arity, [], _RetAcc) ->
    %% No clauses at all — generate fallback
    Positional = [
        #{name => positional_name(I), type => <<"Dynamic">>}
     || I <- lists:seq(1, Arity)
    ],
    {Positional, [<<"Dynamic">>]};
extract_from_clauses([], _Arity, ParamLists, RetAcc) ->
    {merge_clause_params(lists:reverse(ParamLists)), lists:reverse(RetAcc)};
extract_from_clauses([Clause | Rest], Arity, ParamLists, RetAcc) ->
    case extract_clause(Clause) of
        {ok, ClauseParams, ClauseRet} ->
            extract_from_clauses(Rest, Arity, [ClauseParams | ParamLists], [ClauseRet | RetAcc]);
        fallback ->
            %% Unrecognized clause form — skip it
            extract_from_clauses(Rest, Arity, ParamLists, RetAcc)
    end.

%% Merge per-clause parameter lists (BT-4457). Names come from the first
%% clause; each position's type is the union of that position's type across
%% all clauses, so an overloaded spec such as
%% `compress(iodata(), compress_parameters()) | (iodata(), context())`
%% accepts either. If any clause leaves a position `Dynamic` (e.g. an opaque
%% type), the whole position is `Dynamic`: a union with an unknown member
%% cannot be checked.
-spec merge_clause_params([[map()]]) -> [map()].
merge_clause_params([First]) ->
    First;
merge_clause_params([First | _] = ParamLists) ->
    Columns = transpose(ParamLists),
    [
        Param#{type => merge_param_types([maps:get(type, P) || P <- Column])}
     || {Param, Column} <- lists:zip(First, Columns)
    ].

-spec merge_param_types([binary()]) -> binary().
merge_param_types(Types) ->
    Members = lists:flatmap(fun split_top_level_union/1, Types),
    case lists:member(<<"Dynamic">>, Members) of
        true -> <<"Dynamic">>;
        false -> join_types(Types)
    end.

-spec transpose([[map()]]) -> [[map()]].
transpose([[] | _]) -> [];
transpose(Lists) -> [[H || [H | _] <- Lists] | transpose([T || [_ | T] <- Lists])].

%% Extract params and return type from a single clause.
-spec extract_clause(tuple()) ->
    {ok, [map()], binary()} | fallback.
extract_clause({type, _, 'fun', [{type, _, product, ArgTypes}, RetType]}) ->
    ParamList = extract_param_names(ArgTypes),
    {ok, ParamList, map_return_type(RetType)};
extract_clause(
    {type, _, bounded_fun, [
        {type, _, 'fun', [{type, _, product, ArgTypes}, RetType]},
        Constraints
    ]}
) ->
    ConstraintMap = build_constraint_map(Constraints),
    ParamList = extract_param_names_with_constraints(ArgTypes, ConstraintMap),
    ResolvedRet = resolve_return_type_with_constraints(RetType, ConstraintMap),
    {ok, ParamList, ResolvedRet};
extract_clause(_) ->
    fallback.

%% Merge a list of return type binaries into a single type.
%%
%% - Single type: returns it directly
%% - Multiple distinct types: joins with ` | ` (union syntax)
%% - Duplicate types are removed
%% - Empty list: returns `<<"Dynamic">>'
-spec merge_return_types([binary()]) -> binary().
merge_return_types(Types) ->
    join_types(Types).

%% Remove duplicate types while preserving order.
-spec dedup_types([binary()]) -> [binary()].
dedup_types(Types) ->
    dedup_types(Types, [], #{}).

dedup_types([], Acc, _Seen) ->
    lists:reverse(Acc);
dedup_types([T | Rest], Acc, Seen) ->
    case maps:is_key(T, Seen) of
        true -> dedup_types(Rest, Acc, Seen);
        false -> dedup_types(Rest, [T | Acc], Seen#{T => true})
    end.

%% Join a list of mapped type strings into a single type string,
%% flattening and deduping at the individual-member level rather than the
%% branch-string level. A branch may itself already map to a top-level union
%% (e.g. `string()` -> `"String | List"`, `binary()` -> `"String | Binary"`),
%% so a union like `atom() | string() | binary()` (e.g. `io:format/0`) would
%% otherwise dedup only whole branch strings and emit a duplicated member:
%% `"Symbol | String | List | String | Binary"`. Flattening each branch's top-
%% level members before deduping collapses the shared `String` member,
%% producing `"Symbol | String | List | Binary"` instead.
-spec join_types([binary()]) -> binary().
join_types(Types) ->
    case flatten_union_members(Types) of
        [] -> <<"Dynamic">>;
        [Single] -> Single;
        Multiple -> iolist_to_binary(lists:join(<<" | ">>, Multiple))
    end.

%% Split each mapped type string into its top-level union members (paren- and
%% brace-depth aware, so a compound type parameterized by a union — e.g.
%% `List(String | Binary)` — or a map shape whose field value is a union is
%% kept intact as a single member, not split),
%% then dedup the flattened members while preserving first-seen order.
-spec flatten_union_members([binary()]) -> [binary()].
flatten_union_members(Types) ->
    dedup_types(lists:flatmap(fun split_top_level_union/1, Types)).

%% Split a single type string on top-level ` | ` separators (depth 0 only).
-spec split_top_level_union(binary()) -> [binary()].
split_top_level_union(Type) ->
    Parts = split_top_level_union(binary_to_list(Type), 0, [], []),
    [iolist_to_binary(lists:reverse(P)) || P <- lists:reverse(Parts)].

split_top_level_union([], _Depth, Current, Acc) ->
    [Current | Acc];
split_top_level_union([C | Rest], Depth, Current, Acc) when C =:= $(; C =:= ${ ->
    split_top_level_union(Rest, Depth + 1, [C | Current], Acc);
split_top_level_union([C | Rest], Depth, Current, Acc) when C =:= $); C =:= $} ->
    split_top_level_union(Rest, Depth - 1, [C | Current], Acc);
split_top_level_union([$\s, $|, $\s | Rest], 0, Current, Acc) ->
    split_top_level_union(Rest, 0, [], [Current | Acc]);
split_top_level_union([C | Rest], Depth, Current, Acc) ->
    split_top_level_union(Rest, Depth, [C | Current], Acc).

%% Extract parameter names from spec type arguments.
%% Spec variable names (e.g., `From :: integer()`) provide meaningful names.
-spec extract_param_names([tuple()]) -> [map()].
extract_param_names(ArgTypes) ->
    lists:map(
        fun
            ({ann_type, _, [{var, _, VarName}, Type]}) ->
                %% Annotated type: `VarName :: Type`
                #{
                    name => normalize_param_name(VarName),
                    type => map_type(Type)
                };
            ({var, _, VarName}) ->
                %% Bare type variable — unconstrained, maps to Dynamic
                #{
                    name => normalize_param_name(VarName),
                    type => <<"Dynamic">>
                };
            (Type) ->
                %% No variable name — use positional
                #{
                    name => <<"arg">>,
                    type => map_type(Type)
                }
        end,
        ArgTypes
    ).

%% Extract param names, resolving constrained type variables via the constraint map.
-spec extract_param_names_with_constraints([tuple()], map()) -> [map()].
extract_param_names_with_constraints(ArgTypes, ConstraintMap) ->
    lists:map(
        fun
            ({ann_type, _, [{var, _, VarName}, Type]}) ->
                #{
                    name => normalize_param_name(VarName),
                    type => resolve_type_with_constraints(Type, ConstraintMap)
                };
            ({var, _, VarName}) ->
                ResolvedType =
                    % elp:fixme W0032 maps:find with complex branch logic
                    case maps:find(VarName, ConstraintMap) of
                        {ok, T} -> map_type(T);
                        error -> <<"Dynamic">>
                    end,
                #{
                    name => normalize_param_name(VarName),
                    type => ResolvedType
                };
            (Type) ->
                #{
                    name => <<"arg">>,
                    type => resolve_type_with_constraints(Type, ConstraintMap)
                }
        end,
        ArgTypes
    ).

%% Build a map from type variable names to their constraint types.
%% Constraints come from `when Var :: Type` clauses in bounded_fun specs.
-spec build_constraint_map([tuple()]) -> map().
build_constraint_map(Constraints) ->
    lists:foldl(
        fun
            (
                {type, _, constraint, [
                    {atom, _, is_subtype},
                    [{var, _, VarName}, Type]
                ]},
                Acc
            ) ->
                Acc#{VarName => Type};
            (_, Acc) ->
                Acc
        end,
        #{},
        Constraints
    ).

%% Resolve a type, substituting constrained type variables.
%%
%% For union types, each branch is resolved individually so that type
%% variables inside union branches get their constraint types applied
%% before ok/error Result recognition runs.
-spec resolve_type_with_constraints(tuple(), map()) -> binary().
resolve_type_with_constraints({var, _, VarName}, ConstraintMap) ->
    % elp:fixme W0032 maps:find with complex branch logic
    case maps:find(VarName, ConstraintMap) of
        {ok, Type} -> map_type(Type);
        error -> <<"Dynamic">>
    end;
resolve_type_with_constraints({type, Line, union, Branches}, ConstraintMap) ->
    resolve_union_with_constraints(Branches, Line, ConstraintMap, param);
resolve_type_with_constraints(Type, _ConstraintMap) ->
    map_type(Type).

%% Resolve a `bounded_fun` clause's return type, substituting constrained type
%% variables — the return-type counterpart of `resolve_type_with_constraints/2`
%% (ADR 0121, BT-3498).
%%
%% `resolve_type_with_constraints/2` is also used to resolve *parameter* types
%% (`extract_param_names_with_constraints/2`), where ADR-0076 Result
%% recognition must never fire for a lone atom — only a function's top-level
%% return-type position gets that treatment. So this is a standalone
%% return-position variant, not a thin wrapper around
%% `resolve_type_with_constraints/2`: its `{var, ...}` clause resolves the
%% constraint and then routes the resolved type through `map_return_type/1`
%% (not `map_type/1`), so a return type that is itself a constrained type
%% variable resolving to a lone `ok`/`error` atom — e.g.
%% `-spec f(X) -> T when T :: ok, X :: binary().` — gets ADR-0121 treatment
%% too, not just a directly-literal `-> ok.` return. The union clause calls
%% the same `resolve_union_with_constraints/4` helper `resolve_type_with_
%% constraints/2` uses, so the two call sites can't drift apart: a union's
%% ok/error branches get Result recognition in param position too, and only the
%% text types in its branches depend on the position it is given.
-spec resolve_return_type_with_constraints(tuple(), map()) -> binary().
resolve_return_type_with_constraints({var, _, VarName}, ConstraintMap) ->
    % elp:fixme W0032 maps:find with complex branch logic
    case maps:find(VarName, ConstraintMap) of
        {ok, Type} -> map_return_type(Type);
        error -> <<"Dynamic">>
    end;
resolve_return_type_with_constraints({type, Line, union, Branches}, ConstraintMap) ->
    resolve_union_with_constraints(Branches, Line, ConstraintMap, result);
resolve_return_type_with_constraints(RetType, _ConstraintMap) ->
    map_return_type(RetType).

%% Resolve a union type's branches, substituting constrained type variables
%% inside each before ok/error Result recognition runs. Shared by
%% `resolve_type_with_constraints/2` (params) and
%% `resolve_return_type_with_constraints/2` (ADR 0121 return resolution).
%% ok/error recognition is the same in both; `Position` only selects how the
%% text types in the branches map (see `map_type/2`).
-spec resolve_union_with_constraints([tuple()], term(), map(), position()) -> binary().
resolve_union_with_constraints(Branches, Line, ConstraintMap, Position) ->
    ResolvedBranches = [
        resolve_branch_with_constraints(B, ConstraintMap)
     || B <- Branches
    ],
    map_union(ResolvedBranches, Line, Position).

%% Resolve a single union branch, substituting constrained type variables
%% inside tuple elements. This preserves the abstract form structure so
%% that map_union/3 can pattern-match on ok/error tuples.
-spec resolve_branch_with_constraints(tuple(), map()) -> tuple().
resolve_branch_with_constraints({var, Line, VarName}, ConstraintMap) ->
    % elp:fixme W0032 maps:find with complex branch logic
    case maps:find(VarName, ConstraintMap) of
        {ok, Type} -> Type;
        error -> {var, Line, VarName}
    end;
resolve_branch_with_constraints({type, Line, tuple, Elements}, ConstraintMap) when
    is_list(Elements)
->
    ResolvedElements = [
        resolve_branch_with_constraints(E, ConstraintMap)
     || E <- Elements
    ],
    {type, Line, tuple, ResolvedElements};
resolve_branch_with_constraints(Other, _ConstraintMap) ->
    Other.

%% ---------------------------------------------------------------
%% Type registry: extract -type/-opaque definitions from abstract forms
%% ---------------------------------------------------------------

%% Build a map from {TypeName, Arity} to the type body abstract form.
%% Only includes -type definitions (not -opaque).
-spec build_type_registry([erl_parse:abstract_form()]) -> map().
build_type_registry(Forms) ->
    lists:foldl(
        fun
            ({attribute, _, type, {Name, TypeBody, TypeParams}}, Acc) when
                is_atom(Name)
            ->
                Acc#{{Name, length(TypeParams)} => TypeBody};
            (_, Acc) ->
                Acc
        end,
        #{},
        Forms
    ).

%% Build a set of opaque type names (with arity) to avoid resolving them.
-spec build_opaque_set([erl_parse:abstract_form()]) -> sets:set({atom(), non_neg_integer()}).
build_opaque_set(Forms) ->
    lists:foldl(
        fun
            ({attribute, _, opaque, {Name, _TypeBody, TypeParams}}, Acc) when
                is_atom(Name)
            ->
                sets:add_element({Name, length(TypeParams)}, Acc);
            (_, Acc) ->
                Acc
        end,
        sets:new(),
        Forms
    ).

%% Store the type registry and opaque set in process dictionary.
-spec set_type_context(map(), sets:set()) -> ok.
set_type_context(TypeRegistry, OpaqueSet) ->
    put(beamtalk_type_registry, TypeRegistry),
    put(beamtalk_opaque_set, OpaqueSet),
    put(beamtalk_type_depth, 0),
    ok.

%% Clear type context from process dictionary.
-spec clear_type_context() -> ok.
clear_type_context() ->
    erase(beamtalk_type_registry),
    erase(beamtalk_opaque_set),
    erase(beamtalk_type_depth),
    erase(beamtalk_spec_module),
    ok.

%% The module a set of abstract forms belongs to (`undefined' if absent).
-spec forms_module([erl_parse:abstract_form()]) -> atom().
forms_module(Forms) ->
    case [M || {attribute, _, module, M} <- Forms, is_atom(M)] of
        [M | _] -> M;
        [] -> undefined
    end.

%% BT-4717: well-known OTP handle types that callers may only pass back to the
%% module that issued them. Each maps to a named, uninspectable stdlib class
%% (the "Object" kind of ADR 0067's three-kind model, see
%% `stdlib/src/{zlib_stream,io_device,ets_tid}.bt') instead of `Dynamic', so
%% a zstream cannot be confused with an ets tid yet nothing is known about what
%% is inside. `zlib:zstream()' and `file:io_device()' are plain `-type's in OTP
%% (an alias of `reference()' and a pid/fd union); `ets:tid()' is `-opaque'. All
%% three are opaque to callers, so they are keyed by `{Module, Type, Arity}' here
%% rather than by an `-opaque' attribute. Any other `-opaque' type stays
%% `Dynamic' (see `resolve_user_type/2').
%% The result is a Beamtalk type expression, usually one class name but possibly
%% a union (`io_device()' is `IoDevice | Pid').
-spec well_known_opaque_class(atom(), atom(), non_neg_integer()) -> {ok, binary()} | error.
well_known_opaque_class(zlib, zstream, 0) -> {ok, <<"ZlibStream">>};
%% `io_device()' is `io_server() | fd()' and an `io_server()' is a plain pid, so a
%% `Pid' is a valid io_device: keep it in the union (a union param is not
%% argument-checked) rather than reject it with a false positive.
well_known_opaque_class(file, io_device, 0) -> {ok, <<"IoDevice | Pid">>};
well_known_opaque_class(ets, tid, 0) -> {ok, <<"EtsTid">>};
well_known_opaque_class(_Mod, _Type, _Arity) -> error.

%% Maximum recursion depth for type resolution.
-define(MAX_TYPE_DEPTH, 5).

%% Try to resolve a user_type via the local type registry.
%% Returns the mapped Beamtalk type or <<"Dynamic">> if not resolvable.
-spec resolve_user_type(atom(), [tuple()], position()) -> binary().
resolve_user_type(beamtalk_object, [], _Position) ->
    %% beamtalk_object() is the runtime representation of any Beamtalk object.
    %% It's defined as tuple() in beamtalk.hrl, but in the BT type system it
    %% corresponds to Object (the root class), not the generic Tuple type.
    <<"Object">>;
resolve_user_type(Name, Args, Position) ->
    Arity = length(Args),
    OpaqueSet = get(beamtalk_opaque_set),
    case well_known_opaque_class(get(beamtalk_spec_module), Name, Arity) of
        {ok, Class} ->
            Class;
        error ->
            resolve_user_type_unknown(Name, Arity, OpaqueSet, Position)
    end.

-spec resolve_user_type_unknown(atom(), non_neg_integer(), sets:set() | undefined, position()) ->
    binary().
resolve_user_type_unknown(Name, Arity, OpaqueSet, Position) ->
    case OpaqueSet =/= undefined andalso sets:is_element({Name, Arity}, OpaqueSet) of
        true ->
            <<"Dynamic">>;
        false ->
            Registry = get(beamtalk_type_registry),
            Depth =
                case get(beamtalk_type_depth) of
                    undefined -> 0;
                    D -> D
                end,
            case Registry =/= undefined andalso Depth < ?MAX_TYPE_DEPTH of
                true ->
                    case maps:find({Name, Arity}, Registry) of
                        {ok, TypeBody} ->
                            put(beamtalk_type_depth, Depth + 1),
                            try
                                map_type(TypeBody, Position)
                            after
                                put(beamtalk_type_depth, Depth)
                            end;
                        error ->
                            <<"Dynamic">>
                    end;
                false ->
                    <<"Dynamic">>
            end
    end.

%% Try to resolve a remote_type by loading the remote module's beam file.
%% Returns the mapped Beamtalk type or <<"Dynamic">> if not resolvable.
-spec resolve_remote_type(atom(), atom(), [tuple()], position()) -> binary().
resolve_remote_type(beamtalk_class_object, TypeName, [], _Position) when
    TypeName =:= class_object; TypeName =:= metaclass_object; TypeName =:= t
->
    %% BT-5939: a class or metaclass object is a Beamtalk object (the root
    %% class), not a generic `Tuple', exactly as `beamtalk_object()' is.
    <<"Object">>;
resolve_remote_type(Mod, TypeName, Args, Position) ->
    Arity = length(Args),
    case well_known_opaque_class(Mod, TypeName, Arity) of
        {ok, Class} -> Class;
        error -> resolve_remote_type_from_registry(Mod, TypeName, Args, Position)
    end.

-spec resolve_remote_type_from_registry(atom(), atom(), [tuple()], position()) -> binary().
resolve_remote_type_from_registry(Mod, TypeName, Args, Position) ->
    Arity = length(Args),
    Depth =
        case get(beamtalk_type_depth) of
            undefined -> 0;
            D -> D
        end,
    case Depth < ?MAX_TYPE_DEPTH of
        true ->
            case code:which(Mod) of
                non_existing ->
                    <<"Dynamic">>;
                preloaded ->
                    %% Preloaded modules (erlang, init, erts_internal, ...) are
                    %% loaded into the VM at boot. The .beam files ship on disk
                    %% under <lib_dir>/erts-<vsn>/ebin/ and typically include
                    %% abstract code; stripped distributions may omit it, in
                    %% which case resolve_remote_type_from_beam falls back to
                    %% Dynamic. `code:get_object_code/1` returns the binary
                    %% directly; `beam_lib:chunks/2` accepts a binary or path.
                    case code:get_object_code(Mod) of
                        {_, Bin, _} ->
                            resolve_remote_type_from_beam(
                                Bin, Mod, TypeName, Arity, Depth, Position
                            );
                        error ->
                            <<"Dynamic">>
                    end;
                cover_compiled ->
                    <<"Dynamic">>;
                BeamFile ->
                    resolve_remote_type_from_beam(BeamFile, Mod, TypeName, Arity, Depth, Position)
            end;
        false ->
            <<"Dynamic">>
    end.

-spec resolve_remote_type_from_beam(
    file:filename_all() | binary(), atom(), atom(), non_neg_integer(), non_neg_integer(), position()
) -> binary().
resolve_remote_type_from_beam(BeamRef, Mod, TypeName, Arity, Depth, Position) ->
    case remote_module_artifacts(Mod, BeamRef) of
        {ok, RemoteOpaqueSet, RemoteRegistry} ->
            case sets:is_element({TypeName, Arity}, RemoteOpaqueSet) of
                true ->
                    <<"Dynamic">>;
                false ->
                    case maps:find({TypeName, Arity}, RemoteRegistry) of
                        {ok, TypeBody} ->
                            %% Temporarily install remote registry for nested resolution
                            OldRegistry = get(beamtalk_type_registry),
                            OldOpaqueSet = get(beamtalk_opaque_set),
                            OldModule = get(beamtalk_spec_module),
                            put(beamtalk_type_registry, RemoteRegistry),
                            put(beamtalk_opaque_set, RemoteOpaqueSet),
                            put(beamtalk_spec_module, Mod),
                            put(beamtalk_type_depth, Depth + 1),
                            try
                                map_type(TypeBody, Position)
                            after
                                put(beamtalk_type_registry, OldRegistry),
                                put(beamtalk_opaque_set, OldOpaqueSet),
                                put(beamtalk_spec_module, OldModule),
                                put(beamtalk_type_depth, Depth)
                            end;
                        error ->
                            <<"Dynamic">>
                    end
            end;
        error ->
            <<"Dynamic">>
    end.

%% Return the parsed artifacts `{ok, OpaqueSet, TypeRegistry}' of a remote module
%% (or `error' if it has no abstract code), memoised per batch.
%%
%% Reading and folding `abstract_code' depends only on the module's `.beam', so
%% the result is cached in the batch-scoped ETS table installed by
%% `read_one_spec/2'. Without it the same remote module (`sets', `queue',
%% `gb_trees', …) was re-read and re-folded once per referencing `-spec'. The
%% cache is keyed by module atom — stable across `BeamRef' being a path or a
%% preloaded binary.
%%
%% When no cache is installed (the single-file `read_specs/1' API) the artifacts
%% are computed directly. A stale table handle left in the process dictionary by
%% an earlier, already-finished batch is tolerated: the `badarg' from the deleted
%% table falls back to a direct computation and forgets the dead handle.
-spec remote_module_artifacts(atom(), file:filename_all() | binary()) ->
    {ok, sets:set({atom(), non_neg_integer()}), map()} | error.
remote_module_artifacts(Mod, BeamRef) ->
    case get(beamtalk_remote_cache) of
        undefined ->
            compute_remote_artifacts(BeamRef);
        Tid ->
            try ets:lookup(Tid, Mod) of
                [{Mod, Artifacts}] ->
                    Artifacts;
                [] ->
                    Artifacts = compute_remote_artifacts(BeamRef),
                    ets:insert(Tid, {Mod, Artifacts}),
                    Artifacts
            catch
                error:badarg ->
                    erase(beamtalk_remote_cache),
                    compute_remote_artifacts(BeamRef)
            end
    end.

-spec compute_remote_artifacts(file:filename_all() | binary()) ->
    {ok, sets:set({atom(), non_neg_integer()}), map()} | error.
compute_remote_artifacts(BeamRef) ->
    case beam_lib:chunks(BeamRef, [abstract_code]) of
        {ok, {_, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
            {ok, build_opaque_set(Forms), build_type_registry(Forms)};
        _ ->
            error
    end.

%% Where a type sits relative to the FFI boundary, see `map_type/2`.
-type position() :: param | result | nested_result.

-doc """
Map an Erlang abstract type to a Beamtalk type name.

Implements the reverse mapping from ADR 0075 Table 1.
When a type registry is available (set via process dictionary during
read_specs/1), user_type and remote_type references are resolved
instead of falling back to Dynamic.
""".
-spec map_type(tuple()) -> binary().
map_type(Type) ->
    map_type(Type, param).

%% `Position` says which side of the FFI boundary the type is on, because the
%% boundary (`beamtalk_erlang_proxy`) treats text differently on each:
%%
%%   - `param`: a top-level String argument is unwrapped to its bytes, so
%%     `binary()` and `string()` both accept a String.
%%   - `result`: a returned binary stays a raw `Binary`; a returned charlist
%%     is converted to a `String`. Holds for the whole result and for the
%%     payload of a `Result`.
%%   - `nested_result`: a value inside a returned list, tuple or map. The
%%     conversion is shallow, so a charlist there stays a `List`.
-spec map_type(tuple(), position()) -> binary().
%% Basic types
map_type({type, _, integer, []}, _Position) ->
    <<"Integer">>;
map_type({type, _, non_neg_integer, []}, _Position) ->
    <<"Integer">>;
map_type({type, _, pos_integer, []}, _Position) ->
    <<"Integer">>;
map_type({type, _, neg_integer, []}, _Position) ->
    <<"Integer">>;
map_type({type, _, float, []}, _Position) ->
    <<"Float">>;
map_type({type, _, number, []}, _Position) ->
    <<"Number">>;
map_type({type, _, binary, _}, param) ->
    <<"String | Binary">>;
map_type({type, _, binary, _}, _Position) ->
    <<"Binary">>;
map_type({type, _, boolean, []}, _Position) ->
    <<"Boolean">>;
map_type({type, _, atom, []}, _Position) ->
    <<"Symbol">>;
map_type({type, _, pid, []}, _Position) ->
    <<"Pid">>;
map_type({type, _, reference, []}, _Position) ->
    <<"Reference">>;
map_type({type, _, 'fun', _}, _Position) ->
    <<"Block">>;
%% List types
map_type({type, _, list, []}, _Position) ->
    <<"List">>;
%% `[char()]` / `nonempty_list(char())` are the expanded forms of
%% `string()` / `nonempty_string()` (a charlist is a list of char codes) —
%% some specs use the expanded list-of-char() shape directly instead of the
%% `string()` alias. Map them identically to `string()` (`String | List`)
%% rather than falling through to the generic element-carrying clause below,
%% which would otherwise produce the misleading `List(Integer)`.
map_type({type, _, list, [{type, _, char, []}]}, Position) ->
    charlist_type(Position);
map_type({type, _, nonempty_list, [{type, _, char, []}]}, Position) ->
    charlist_type(Position);
%% A parameter list whose elements may be `char()` among others, such as
%% `io_lib:chars()` (`[char() | chars()]`, what `os:cmd/1` takes): a flat
%% charlist is one, and the boundary makes one of a String argument, so a
%% String is accepted next to the list.
map_type({type, _, List, [{type, _, union, Branches} = ElemType]}, param) when
    List =:= list; List =:= nonempty_list
->
    ListType = wrap_collection_type(<<"List">>, [map_type(ElemType, param)]),
    case lists:any(fun is_char_type/1, Branches) of
        true -> <<"String | ", ListType/binary>>;
        false -> ListType
    end;
map_type({type, _, list, [ElemType]}, Position) ->
    %% ADR 0075 amendment: carry the element type so iterating an
    %% FFI-typed list binds block params to the element type instead of Dynamic.
    %% A Dynamic element collapses back to bare `List` to avoid `List(Dynamic)`.
    wrap_collection_type(<<"List">>, [map_type(ElemType, nested(Position))]);
map_type({type, _, nonempty_list, [ElemType]}, Position) ->
    wrap_collection_type(<<"List">>, [map_type(ElemType, nested(Position))]);
map_type({type, _, nonempty_list, _}, _Position) ->
    <<"List">>;
%% Tuple types
%% Untyped `tuple()` (unknown arity) — abstract form is `{type, _, tuple, any}`.
map_type({type, _, tuple, any}, _Position) ->
    <<"Tuple">>;
%% `{beamtalk_string, binary()}` (`beamtalk_string:t()`) is how a String is
%% represented (the routing fixture's reserved `beamtalk_string` 2-tuple tag,
%% BT-4173): a String, not a Tuple, as a tagged map is its class rather than
%% a Dictionary (BT-4510).
map_type({type, _, tuple, [{atom, _, beamtalk_string}, {type, _, binary, _}]}, _Position) ->
    <<"String">>;
%% Typed tuple `{T1, ..., Tn}` — carry positional element types so
%% `aTuple at: <literal int>` can infer the element type at that index
%% (ADR 0075 amendment). All-Dynamic elements collapse to bare `Tuple`.
map_type({type, _, tuple, Elements}, Position) when is_list(Elements) ->
    wrap_collection_type(<<"Tuple">>, [map_type(E, nested(Position)) || E <- Elements]);
map_type({type, _, tuple, _}, _Position) ->
    <<"Tuple">>;
%% Map types — check for Beamtalk tagged maps first, then map `:=` / `=>`
%% fields with atom keys to a map shape (ADR 0147). A typed map with
%% '$beamtalk_class' := ClassName is a Beamtalk object, not a Dictionary.
%% E.g., beamtalk_result:t() defines #{'$beamtalk_class' := 'Result', ...}.
map_type({type, _, map, Fields}, Position) when is_list(Fields) ->
    case extract_beamtalk_class(Fields) of
        {ok, ClassName} -> atom_to_binary(ClassName, utf8);
        error -> map_shape(Fields, nested(Position))
    end;
map_type({type, _, map, _}, _Position) ->
    <<"Dictionary">>;
%% Literal atoms
map_type({atom, _, true}, _Position) ->
    <<"True">>;
map_type({atom, _, false}, _Position) ->
    <<"False">>;
map_type({atom, _, nil}, _Position) ->
    <<"Nil">>;
%% `undefined` is deliberately NOT mapped to `Nil`. Beamtalk's canonical
%% Nil is the `nil` atom (class `UndefinedObject`); `undefined` is a distinct
%% atom. The FFI boundary does not coerce `undefined` -> `nil`
%% (`beamtalk_erlang_proxy:coerce_result/1` passes it through unchanged), so an
%% FFI call returning `undefined` yields the Beamtalk Symbol `#undefined`, which
%% `ifNil:` does not match. A lone `undefined` therefore maps to `Symbol` here,
%% and inside a small pure-atom union it narrows to the singleton `#undefined`
%% (see `singleton_binary/1`) — the honest type for the runtime value. Mapping it
%% to `Nil` would be unsound.
map_type({atom, _, _}, _Position) ->
    <<"Symbol">>;
%% Catch-all types that map to Dynamic
map_type({type, _, term, []}, _Position) ->
    <<"Dynamic">>;
map_type({type, _, any, []}, _Position) ->
    <<"Dynamic">>;
map_type({type, _, no_return, []}, _Position) ->
    <<"Dynamic">>;
map_type({type, _, iodata, []}, _Position) ->
    <<"Dynamic">>;
map_type({type, _, iolist, []}, _Position) ->
    <<"Dynamic">>;
map_type({type, _, node, []}, _Position) ->
    <<"Symbol">>;
map_type({type, _, module, []}, _Position) ->
    <<"Symbol">>;
map_type({type, _, char, []}, _Position) ->
    <<"Integer">>;
map_type({type, _, byte, []}, _Position) ->
    <<"Integer">>;
%% Classic Erlang `string()` / `nonempty_string()` (charlist) specs
%% are common on stdlib functions (e.g. `os:putenv/2`, whose `env_var_name()`
%% type resolves to `nonempty_string()`) that accept binaries/iodata fine at
%% runtime on modern OTP. Map to `String | List` (mirroring the `binary()` ->
%% `String | Binary` treatment above) instead of `List` only, so a
%% Beamtalk binary-backed String argument type-checks against these params.
%% In a result the same union covers the boundary's charlist conversion
%% (see `charlist_type/1`).
map_type({type, _, string, []}, Position) ->
    charlist_type(Position);
map_type({type, _, nonempty_string, []}, Position) ->
    charlist_type(Position);
%% Union types — recognize ok/error patterns as Result(T, E)
map_type({type, Line, union, Branches}, Position) ->
    map_union(Branches, Line, Position);
%% Range type (e.g., 1..10)
map_type({type, _, range, _}, _Position) ->
    <<"Integer">>;
%% Remote types (e.g., sets:set()) — resolve via beam file when possible
map_type({remote_type, _, [{atom, _, Mod}, {atom, _, TypeName}, Args]}, Position) ->
    resolve_remote_type(Mod, TypeName, Args, Position);
map_type({remote_type, _, _}, _Position) ->
    <<"Dynamic">>;
%% User-defined types — resolve via local type registry when possible
map_type({user_type, _, Name, Args}, Position) ->
    resolve_user_type(Name, Args, Position);
%% Annotated types — unwrap the annotation
map_type({ann_type, _, [_Var, Type]}, Position) ->
    map_type(Type, Position);
%% Type variables — unconstrained maps to Dynamic
map_type({var, _, _}, _Position) ->
    <<"Dynamic">>;
%% Integer literals/singletons
map_type({integer, _, _}, _Position) ->
    <<"Integer">>;
%% Anything else
map_type(_, _Position) ->
    <<"Dynamic">>.

-spec is_char_type(tuple()) -> boolean().
is_char_type({type, _, char, []}) -> true;
is_char_type(_Type) -> false.

%% The position of a value inside a collection at `Position`.
-spec nested(position()) -> position().
nested(param) -> param;
nested(_Result) -> nested_result.

%% A charlist (`string()` and its expanded forms). The boundary converts a
%% returned one to a String unless it is empty or not printable, but only at
%% the top level of the result.
-spec charlist_type(position()) -> binary().
charlist_type(nested_result) -> <<"List">>;
charlist_type(_Position) -> <<"String | List">>.

%% Return-type entry point (ADR 0121, BT-3498) — the only call sites that may
%% trigger ADR-0076 ok/error-atom Result recognition for a *lone* (non-union)
%% atom return. Nested type positions (tuple elements, list elements, param
%% types, resolved user-type bodies) keep calling `map_type/1` directly and
%% keep mapping a lone `ok`/`error` atom to `Symbol`, unchanged — only a
%% function clause's top-level return type routes through here.
-spec map_return_type(tuple()) -> binary().
map_return_type({atom, _, ok} = RetType) ->
    map_union_result([RetType], result);
map_return_type({atom, _, error} = RetType) ->
    map_union_result([RetType], result);
map_return_type({ann_type, _, [_Var, {atom, _, ok} = RetType]}) ->
    %% An annotated bare atom in return position (e.g. `-spec f() -> Result ::
    %% ok.`) — map_type/1's own {ann_type, ...} clause unwraps the annotation
    %% and recurses into map_type/1, not map_return_type/1, so without this
    %% clause the annotation would bypass ADR-0121 Result recognition entirely
    %% and fall through to the catch-all below, mapping to Symbol instead.
    map_union_result([RetType], result);
map_return_type({ann_type, _, [_Var, {atom, _, error} = RetType]}) ->
    map_union_result([RetType], result);
map_return_type(RetType) ->
    %% Covers the union case too: map_type/1's own union clause already
    %% dispatches to map_union/3, so a separate union clause here would only
    %% duplicate that routing.
    map_type(RetType, result).

-doc """
Map the field list of an untagged Erlang map type to a Beamtalk map shape
(ADR 0147 § FFI mapping, BT-4734).

  * `k := T` with an atom key becomes `#k => T`; `k => T` becomes `?#k => T`.
  * Any other field (`atom() => term()`, or a key `true`/`false`/`nil`, which
    are not symbols in Beamtalk, or an atom key with no representable symbol
    spelling) makes the shape open: a trailing `...`.
  * With no representable atom key at all the result is plain `Dictionary`.

The shape string is parsed on the Rust side by `DeclaredType::parse`; the
shared fixture `test/fixtures/ffi_map_shape_conformance.json` pins both halves.
""".
-spec map_shape([tuple()], position()) -> binary().
map_shape(Fields, Position) ->
    {Entries, Open} = lists:foldl(
        fun(Field, Acc) -> shape_field(Field, Position, Acc) end, {[], false}, Fields
    ),
    case lists:reverse(Entries) of
        [] ->
            <<"Dictionary">>;
        Ordered ->
            Parts =
                [Text || {_Key, Text} <- Ordered] ++
                    case Open of
                        true -> [<<"...">>];
                        false -> []
                    end,
            iolist_to_binary([<<"#{">>, lists:join(<<", ">>, Parts), <<"}">>])
    end.

-spec shape_field(tuple(), position(), {[{binary(), binary()}], boolean()}) ->
    {[{binary(), binary()}], boolean()}.
shape_field({type, _, Kind, [{atom, _, Atom}, ValType]}, Position, {Entries, Open}) when
    Kind =:= map_field_exact; Kind =:= map_field_assoc
->
    case shape_key(Atom) of
        {ok, Key} ->
            case lists:keymember(Key, 1, Entries) of
                true ->
                    {Entries, Open};
                false ->
                    Optional =
                        case Kind of
                            map_field_assoc -> <<"?">>;
                            map_field_exact -> <<>>
                        end,
                    Text = iolist_to_binary([Optional, Key, <<" => ">>, map_type(ValType, Position)]),
                    {[{Key, Text} | Entries], Open}
            end;
        error ->
            {Entries, true}
    end;
shape_field(_Other, _Position, {Entries, _Open}) ->
    {Entries, true}.

%% The symbol spelling of an atom key as the Rust shape parser reads it:
%% `#name` for identifiers, `#'quoted name'` for other plain-ASCII names.
%% `error` for keys with no representable spelling (true/false/nil, which are
%% not symbols, empty or non-ASCII atoms, and names holding a type-string
%% delimiter such as `'`, `,`, `|`, `=`, `(` or `{`).
-spec shape_key(atom()) -> {ok, binary()} | error.
shape_key(Atom) when Atom =:= true; Atom =:= false; Atom =:= nil ->
    error;
shape_key(Atom) ->
    Name = atom_to_binary(Atom, utf8),
    Chars = binary_to_list(Name),
    case Chars of
        [] ->
            error;
        [First | Rest] ->
            case is_ident_start(First) andalso lists:all(fun is_ident_char/1, Rest) of
                true ->
                    {ok, <<"#", Name/binary>>};
                false ->
                    case lists:all(fun is_quotable_key_char/1, Chars) of
                        true -> {ok, <<"#'", Name/binary, "'">>};
                        false -> error
                    end
            end
    end.

is_ident_start(C) -> (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse C =:= $_.
is_ident_char(C) -> is_ident_start(C) orelse (C >= $0 andalso C =< $9).
is_quotable_key_char(C) ->
    is_ident_char(C) orelse lists:member(C, " .-@:/+*!?").

-doc """
Extract the Beamtalk class name from a typed map's field list.

Looks for a `'$beamtalk_class' := ClassName` exact field. Returns
`{ok, ClassName}` if found, `error` otherwise.
""".
-spec extract_beamtalk_class([tuple()]) -> {ok, atom()} | error.
extract_beamtalk_class([]) ->
    error;
extract_beamtalk_class([
    {type, _, map_field_exact, [{atom, _, ?BT_CLASS_TAG_KEY}, {atom, _, ClassName}]}
    | _
]) ->
    {ok, ClassName};
extract_beamtalk_class([_ | Rest]) ->
    extract_beamtalk_class(Rest).

-doc """
Map a union type to a Beamtalk type string.

Dispatch order:
  1. Narrow pure-atom enum first — a union of only plain literal atoms with at
     least one atom beyond `ok`/`error` becomes a singleton union (`#a | #b`),
     even if it contains a bare `ok`/`error` (e.g. `emergency | error | info`).
  2. Otherwise `map_union_result/1` applies ADR-0076 ok/error Result recognition,
     falling back to standard branch-by-branch mapping:
       - {ok, T} | {error, E}  → Result(T, Exception)
       - ok | {error, E}       → Result(Nil, Exception)    (bare ok atom)
       - {ok, T} alone         → Result(T, Exception) (no error branch)
       - {error, E} alone      → Result(Dynamic, Exception) (no ok branch)
       - 3+ branch union with ok/error → Result(T, Exception) | Other
       - bare `ok | error` (subset of {ok, error}) → Result(Nil, Exception)
       - non-ok/error unions → each branch mapped via map_type
     The error side is always an Exception class (`Error` for a
     `#beamtalk_error{}` reason), whatever `E` is: see
     `format_result_type/2` (BT-4023).
""".
-spec map_union([tuple()], term(), position()) -> binary().
map_union(Branches, _Line, Position) ->
    %% A pure-atom enumeration that contains atoms beyond `ok`/`error`
    %% (e.g. the log levels `emergency | … | error | … | none`) is a genuine
    %% enum, not a Result — even though it contains the bare atom `error`. Let the
    %% singleton-union path win over ADR-0076 bare ok/error Result recognition in
    %% that case, so the enum narrows to `#emergency | … | #none`. A union whose
    %% atoms are *only* `ok`/`error` (subset of `{ok, error}`) stays a Result to
    %% preserve ADR-0076 semantics. Tuple-form Result recognition is unaffected:
    %% any tuple branch makes `singleton_union_members/1` return
    %% `not_singleton_union`, so this guard never fires.
    case singleton_union_members(Branches) of
        {ok, Members} ->
            case has_non_result_atom(Branches) of
                true -> iolist_to_binary(lists:join(<<" | ">>, Members));
                false -> map_union_result(Branches, Position)
            end;
        not_singleton_union ->
            map_union_result(Branches, Position)
    end.

%% Whether a union of plain literal atoms contains an atom other than `ok`/`error`.
%% Only called when `singleton_union_members/1` has already confirmed every branch
%% is a plain literal atom, so the match on `{atom, _, A}` is total.
-spec has_non_result_atom([{atom, term(), atom()}]) -> boolean().
has_non_result_atom(Branches) ->
    lists:any(
        fun({atom, _, A}) -> A =/= ok andalso A =/= error end,
        Branches
    ).

%% Map a union via ADR-0076 ok/error Result recognition, falling back to a
%% branch-by-branch standard mapping (including the singleton-union enumeration
%% for pure ok/error-free atom unions).
-spec map_union_result([tuple()], position()) -> binary().
map_union_result(Branches, Position) ->
    {OkTypes, ErrTypes, OtherBranches} = classify_union_branches(Branches),
    case {OkTypes, ErrTypes} of
        {[], []} ->
            %% No ok/error branches — standard union. `map_union/3` already tried
            %% the narrow pure-atom singleton enumeration first
            %% and only delegates here when the union is *not* such an enum, so a
            %% re-check would always be `not_singleton_union`. Map each branch via
            %% map_type: a lone atom keeps its `Symbol` mapping; mixed unions map
            %% each member.
            join_types([map_type(B, Position) || B <- Branches]);
        _ ->
            %% At least one ok or error branch — emit Result(T, <Exception class>).
            %% The error branches' reason types never become the error type:
            %% see format_result_type/2.
            ResultType = format_result_type(resolve_ok_type(OkTypes, Position), ErrTypes),
            case OtherBranches of
                [] ->
                    ResultType;
                _ ->
                    join_types([ResultType | [map_type(B, Position) || B <- OtherBranches]])
            end
    end.

%% Largest atom union still treated as a narrow singleton enumeration.
%%
%% A handful of atoms (`text | json`, the eight log levels plus `all`/`none`,
%% i.e. ten members) is a meaningful enumeration the programmer pattern-matches
%% on. A large union like `file:posix()` (47 error codes) is effectively "any
%% error code" — semantically `Symbol`. The cap keeps the singleton mapping to
%% genuinely narrow enumerations and prevents noisy 30+-member unions leaking
%% into BT return types (e.g. the `{error, posix()}` branch of a Result).
-define(MAX_SINGLETON_UNION_MEMBERS, 16).

%% Classify a union as a narrow singleton enumeration.
%%
%% Returns `{ok, Members}` (a deduped, order-preserving list of `#atom`
%% singleton binaries) when *every* branch is a plain literal atom that is not
%% a Boolean/Nil literal (`true`/`false`/`nil` keep their `True`/`False`/`Nil`
%% mappings), there are at least two distinct members, and no more than
%% `?MAX_SINGLETON_UNION_MEMBERS`. Otherwise returns `not_singleton_union`,
%% leaving the caller's standard branch-by-branch mapping in place. A
%% single-member result (e.g. a degenerate `text | text`) is rejected so a lone
%% atom stays `Symbol`.
-spec singleton_union_members([tuple()]) -> {ok, [binary()]} | not_singleton_union.
singleton_union_members(Branches) ->
    case collect_singleton_atoms(Branches, []) of
        {ok, Atoms} ->
            Members = dedup_types([singleton_binary(A) || A <- Atoms]),
            case Members of
                [_, _ | _] when length(Members) =< ?MAX_SINGLETON_UNION_MEMBERS ->
                    {ok, Members};
                _ ->
                    not_singleton_union
            end;
        not_singleton_union ->
            not_singleton_union
    end.

%% Collect the atom names of a union if (and only if) every branch is a plain
%% literal atom that is not a Boolean/Nil literal. Any other branch shape
%% aborts with `not_singleton_union`.
-spec collect_singleton_atoms([tuple()], [atom()]) -> {ok, [atom()]} | not_singleton_union.
collect_singleton_atoms([], Acc) ->
    {ok, lists:reverse(Acc)};
collect_singleton_atoms([{atom, _, A} | Rest], Acc) when
    A =/= true, A =/= false, A =/= nil
->
    collect_singleton_atoms(Rest, [A | Acc]);
collect_singleton_atoms(_, _Acc) ->
    not_singleton_union.

%% Render an atom as a Beamtalk singleton type binary, e.g. `text` -> `#text`.
-spec singleton_binary(atom()) -> binary().
singleton_binary(A) ->
    <<"#", (atom_to_binary(A, utf8))/binary>>.

%% Classify union branches into ok tuples, error tuples, and other branches.
-spec classify_union_branches([tuple()]) ->
    {OkTypes :: [tuple() | nil], ErrTypes :: [tuple() | nil], Others :: [tuple()]}.
classify_union_branches(Branches) ->
    classify_union_branches(Branches, [], [], []).

classify_union_branches([], OkAcc, ErrAcc, OtherAcc) ->
    {lists:reverse(OkAcc), lists:reverse(ErrAcc), lists:reverse(OtherAcc)};
classify_union_branches([Branch | Rest], OkAcc, ErrAcc, OtherAcc) ->
    case Branch of
        {type, _, tuple, [{atom, _, ok}, OkInner]} ->
            classify_union_branches(Rest, [OkInner | OkAcc], ErrAcc, OtherAcc);
        {type, _, tuple, [{atom, _, ok}]} ->
            %% {ok} — single-element ok tuple, treat as ok with Nil value
            classify_union_branches(Rest, [nil | OkAcc], ErrAcc, OtherAcc);
        {atom, _, ok} ->
            %% Bare ok atom — maps to ok value of Nil
            classify_union_branches(Rest, [nil | OkAcc], ErrAcc, OtherAcc);
        {type, _, tuple, [{atom, _, error}, ErrInner]} ->
            classify_union_branches(Rest, OkAcc, [ErrInner | ErrAcc], OtherAcc);
        {type, _, tuple, [{atom, _, error}]} ->
            %% {error} — single-element error tuple, treat as error with Nil reason
            classify_union_branches(Rest, OkAcc, [nil | ErrAcc], OtherAcc);
        {atom, _, error} ->
            %% Bare error atom — maps to error reason of Nil
            classify_union_branches(Rest, OkAcc, [nil | ErrAcc], OtherAcc);
        _ ->
            classify_union_branches(Rest, OkAcc, ErrAcc, [Branch | OtherAcc])
    end.

%% Determine the ok type from classified ok branches.
-spec resolve_ok_type([tuple() | nil], position()) -> binary().
resolve_ok_type([], _Position) ->
    <<"Dynamic">>;
resolve_ok_type([nil], _Position) ->
    <<"Nil">>;
resolve_ok_type([Type], Position) ->
    map_type(Type, Position);
resolve_ok_type(Types, Position) ->
    %% Multiple ok branches — union their inner types
    join_types([
        case T of
            nil -> <<"Nil">>;
            _ -> map_type(T, Position)
        end
     || T <- Types
    ]).

%% Format the Result type string for an FFI-returned ok/error value.
%%
%% This is the one place the Erlang→Beamtalk spec mapping decides a Result's
%% error type (BT-4023). The error side is always an Exception class, never
%% the spec's raw reason type: at runtime the FFI boundary turns
%% `{error, Reason}` (and a bare `error`) into a `Result error:` whose error is
%% `beamtalk_exception_handler:ensure_wrapped(Reason)` — an Exception object
%% (`beamtalk_result:from_tagged_tuple/1`, ADR 0101). The raw reason is
%% reachable as `r error reason` (`Exception>>reason`), so typing the error side
%% as e.g. `Symbol` would wrongly reject `r error reason` and accept the
%% always-false `r error =:= #enoent`. A parameterised `Exception(R)` carrying
%% the reason type was considered and deferred (it would make the whole
%% Exception hierarchy generic).
%%
%% `ErrTypes` (the error branches' reason types) only refines *which*
%% Exception class: see ffi_result_error_type/1.
-spec format_result_type(binary(), [tuple() | nil]) -> binary().
format_result_type(OkType, ErrTypes) ->
    iolist_to_binary([
        <<"Result(">>, OkType, <<", ">>, ffi_result_error_type(ErrTypes), <<")">>
    ]).

%% The Exception class an FFI Result's error is wrapped as.
%%
%% `Exception` in general. When every error branch's reason is a
%% `#beamtalk_error{}` record (the runtime shims' `{error, #beamtalk_error{}}`
%% specs), it is `Error`: `beamtalk_exception_handler:wrap/1` turns that record
%% into its `kind_to_class/1` class, all of which are `Error` subclasses (or
%% into the record's own `class` when that names an exception class, which for
%% the runtime shims is an `Error` subclass too). This keeps the stdlib's
%% `-> Result(Self, Error)` wrappers over those shims exact.
-spec ffi_result_error_type([tuple() | nil]) -> binary().
ffi_result_error_type([_ | _] = ErrTypes) ->
    case lists:all(fun is_beamtalk_error_record_type/1, ErrTypes) of
        true -> <<"Error">>;
        false -> <<"Exception">>
    end;
ffi_result_error_type([]) ->
    <<"Exception">>.

-spec is_beamtalk_error_record_type(tuple() | nil) -> boolean().
is_beamtalk_error_record_type({type, _, record, [{atom, _, beamtalk_error} | _]}) ->
    true;
is_beamtalk_error_record_type(_) ->
    false.

%% Format a parametric collection type like `List(T)` or `Tuple(T1, ..., Tn)`.
%%
%% ADR 0075 amendment. When *every* element type is uninformative the
%% bare base type is emitted instead (`List` rather than `List(Dynamic)` /
%% `List(Object)` / `List(Tuple)`). "Uninformative" means an element type that
%% adds no actionable precision over the bare collection and would otherwise
%% trigger spurious return-type mismatches against typed stdlib wrappers that
%% deliberately assert a narrower element type than the Erlang spec exposes:
%%
%%   - `Dynamic` — `term()`/`any()`/unconstrained type variables
%%   - `Object`  — `beamtalk_object()`; the root class, so narrower wrapper
%%                 annotations like `List(Behaviour)` are strictly more precise
%%   - `Tuple`   — bare `tuple()` with unknown arity; no positional element info
%%
%% This keeps the change additive: precision is carried only when the element
%% type is genuinely informative (e.g. `List(Symbol)`,
%% `List(Tuple(Symbol, Integer))`), matching the pre-amendment behaviour for the
%% uninformative cases.
-spec wrap_collection_type(binary(), [binary()]) -> binary().
wrap_collection_type(Base, []) ->
    Base;
wrap_collection_type(Base, ElementTypes) ->
    case lists:all(fun is_uninformative_element/1, ElementTypes) of
        true ->
            Base;
        false ->
            iolist_to_binary([Base, <<"(">>, lists:join(<<", ">>, ElementTypes), <<")">>])
    end.

%% An element type carries no actionable precision over the bare collection.
-spec is_uninformative_element(binary()) -> boolean().
is_uninformative_element(<<"Dynamic">>) -> true;
is_uninformative_element(<<"Object">>) -> true;
is_uninformative_element(<<"Tuple">>) -> true;
is_uninformative_element(_) -> false.

%% Normalize a spec variable name to a lowercase binary suitable for Beamtalk keywords.
-spec normalize_param_name(atom()) -> binary().
normalize_param_name(Name) ->
    Bin = atom_to_binary(Name, utf8),
    string:lowercase(Bin).

%% Generate a positional parameter name like "arg1", "arg2", etc.
-spec positional_name(pos_integer()) -> binary().
positional_name(N) ->
    iolist_to_binary([<<"arg">>, integer_to_binary(N)]).
