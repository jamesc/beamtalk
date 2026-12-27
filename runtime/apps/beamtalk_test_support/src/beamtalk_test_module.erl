%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_module).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit fixture (BT-4899): assemble, load and unload throwaway Erlang
modules. Replaces the per-file `erl_scan` -> `parse_form` -> `compile:forms`
-> `code:load_binary` pipelines, the hand-built
`{attribute, _, module, _}` form lists, and the
`code:purge` / `code:delete` / `code:purge` teardown triplets.

`SourceOrForms` is either Erlang source text (a string, binary or iolist of
complete top-level forms; no preprocessor, so no macros or records), a list
of abstract forms, or a parsed Core Erlang module (compile it with
`compile/2` and the `from_core` option).
""".

-export_type([forms/0]).

-type forms() :: [tuple()].

-export([
    compile/1,
    compile/2,
    load/1,
    load/2,
    load_binary/2,
    write_beam/2,
    load_from_dir/2,
    unload/1,
    with_module/3,
    hold_load/0,
    finish_load/1,
    without_generation/1,
    meta_forms/2,
    meta_module/2,
    load_value_class/2
]).

-doc """
Compile source text or abstract forms to `{Module, Binary}`. Compile errors
raise (a `badmatch` carrying the `compile:forms/2` error list).
""".
-spec compile(iodata() | forms() | tuple()) -> {module(), binary()}.
compile(SourceOrForms) ->
    compile(SourceOrForms, []).

-spec compile(iodata() | forms() | tuple(), [compile:option()]) ->
    {module(), binary()}.
compile(SourceOrForms, Opts) ->
    {ok, Module, Bin} = compile:forms(forms(SourceOrForms), [binary, return_errors | Opts]),
    {Module, Bin}.

-doc """
Compile and load `SourceOrForms`; returns the module name the forms declare.
Pair with `unload/1`.
""".
-spec load(iodata() | forms()) -> module().
load(SourceOrForms) ->
    {Module, Bin} = compile(SourceOrForms),
    ok = load_binary(Module, Bin),
    Module.

-doc """
Compile and load `SourceOrForms` as `Name`. The module declared by the source
must be `Name`. Returns `ok`; pair with `unload/1` (or use `with_module/3`).
""".
-spec load(module(), iodata() | forms()) -> ok.
load(Name, SourceOrForms) ->
    {Name, Bin} = compile(SourceOrForms),
    load_binary(Name, Bin).

-doc "Load an already-compiled `Binary` as `Name`, with a synthetic file name.".
-spec load_binary(module(), binary()) -> ok.
load_binary(Name, Bin) ->
    {module, Name} = code:load_binary(Name, atom_to_list(Name) ++ ".erl", Bin),
    ok.

-doc """
Compile `SourceOrForms` and write it to `Dir/<Module>.beam` without loading
it (for code that reads beams from a directory). Returns the module name.
""".
-spec write_beam(file:filename_all(), iodata() | forms()) -> module().
write_beam(Dir, SourceOrForms) ->
    {Module, Bin} = compile(SourceOrForms),
    ok = file:write_file(filename:join(Dir, atom_to_list(Module) ++ ".beam"), Bin),
    Module.

-doc """
Compile `SourceOrForms`, write it to `Dir/<Module>.beam` and load it from
there, so `code:which/1` answers that file. Returns the module name; pair
with `unload/1`.
""".
-spec load_from_dir(file:filename_all(), iodata() | forms()) -> module().
load_from_dir(Dir, SourceOrForms) ->
    Module = write_beam(Dir, SourceOrForms),
    {module, Module} = code:load_abs(filename:join(Dir, atom_to_list(Module))),
    Module.

-doc "Purge and delete `Name` (idempotent; fine if it was never loaded).".
-spec unload(module()) -> ok.
unload(Name) ->
    _ = code:purge(Name),
    _ = code:delete(Name),
    _ = code:purge(Name),
    ok.

-doc """
Load `Name`, run `Fun/0`, and always unload `Name` afterwards (also when
`Fun` raises). Returns what `Fun` returns.
""".
-spec with_module(module(), iodata() | forms(), fun(() -> Result)) -> Result.
with_module(Name, SourceOrForms, Fun) ->
    ok = load(Name, SourceOrForms),
    try
        Fun()
    after
        unload(Name)
    end.

-doc """
Begin to load a module that pauses the runtime's caches in its `-on_load`, as a class module
does (`beamtalk_code_switch`), and return while it is still there. The caches stay paused until
`finish_load/1`.
""".
-spec hold_load() -> {module(), pid(), pid()}.
hold_load() ->
    Name = beamtalk_test_unique:atom("held_load"),
    {Name, Bin} = compile(
        io_lib:format(
            "-module(~tp).\n"
            "-on_load(on_load/0).\n"
            "-export([on_load/0]).\n"
            "on_load() ->\n"
            "    ok = beamtalk_class_derived_cache:pause(),\n"
            "    persistent_term:get(~tp) ! {~tp, self()},\n"
            "    receive go -> ok end.\n",
            [Name, {?MODULE, Name}, Name]
        )
    ),
    persistent_term:put({?MODULE, Name}, self()),
    {Loader, Ref} = spawn_monitor(fun() -> {module, Name} = code:load_binary(Name, "", Bin) end),
    receive
        {Name, OnLoad} ->
            erlang:demonitor(Ref, [flush]),
            persistent_term:erase({?MODULE, Name}),
            {Name, OnLoad, Loader};
        {'DOWN', Ref, process, Loader, Reason} ->
            error({not_held, Reason})
    end.

-doc "Let the load of `hold_load/0` end, wait until the caches work again, and unload the module.".
-spec finish_load({module(), pid(), pid()}) -> ok.
finish_load({Name, OnLoad, Loader}) ->
    OnLoad ! go,
    ok = beamtalk_test_wait:dead(Loader),
    ok = beamtalk_test_wait:caching(),
    unload(Name).

-doc """
Run `Fun` in the state after a hot upgrade from a version of `beamtalk_class_derived_cache`
without a memo generation: there is none, and no class load has been counted. (With one counted,
the first reader would have a generation made, at some time while `Fun` runs.)
""".
-spec without_generation(fun(() -> Result)) -> Result.
without_generation(Fun) ->
    ok = beamtalk_test_wait:caching(),
    Keys = [{beamtalk_class_derived_cache, Name} || Name <- [memo_generation, loads]],
    Held = [{Key, Value} || Key <- Keys, Value <- [persistent_term:get(Key, none)], Value =/= none],
    lists:foreach(fun persistent_term:erase/1, Keys),
    try
        Fun()
    after
        lists:foreach(fun({Key, Value}) -> persistent_term:put(Key, Value) end, Held),
        %% To a generation that nothing has been tagged with.
        ok = beamtalk_class_derived_cache:invalidate()
    end.

-doc """
Abstract forms for a module `Name` whose `'__beamtalk_meta'/0` returns the
term `Meta`. Use `meta_forms/2` when the body must be an expression other than
a literal (build the `function` form yourself and compile with `load/2`).
""".
-spec meta_forms(module(), term()) -> forms().
meta_forms(Name, Meta) ->
    [
        {attribute, 1, module, Name},
        {attribute, 2, export, [{'__beamtalk_meta', 0}]},
        {function, 3, '__beamtalk_meta', 0, [
            {clause, 3, [], [], [erl_parse:abstract(Meta, [{line, 3}])]}
        ]}
    ].

-doc "Compile and load a module `Name` whose `'__beamtalk_meta'/0` returns `Meta`.".
-spec meta_module(module(), term()) -> module().
meta_module(Name, Meta) ->
    ok = load(Name, meta_forms(Name, Meta)),
    Name.

-doc """
Compile and load a module `Name` with the shape of a compiled Value class whose
instance methods read a field: `Accessors` is `[{Selector, Field}]`. Each is a
`__method_<selector>/1`, reached through `dispatch/3`, as the compiler emits
them (BT-7074). A selector that is not there is not understood.
""".
-spec load_value_class(module(), [{atom(), atom()}]) -> ok.
load_value_class(Name, Accessors) ->
    Function = fun(Selector) -> "'__method_" ++ atom_to_list(Selector) ++ "'" end,
    load(Name, [
        io_lib:format("-module(~tp).\n", [Name]),
        "-export([dispatch/3, has_method/1]).\n",
        [["-export([", Function(S), "/1]).\n"] || {S, _} <- Accessors],
        [
            [Function(S), io_lib:format("(Self) -> maps:get(~tp, Self).\n", [F])]
         || {S, F} <- Accessors
        ],
        [
            [io_lib:format("dispatch(~tp, [], Self) -> ", [S]), Function(S), "(Self);\n"]
         || {S, _} <- Accessors
        ],
        "dispatch(Selector, Args, Self) ->\n"
        "    beamtalk_dispatch:value_not_understood(Selector, Args, Self).\n",
        io_lib:format("has_method(Selector) -> lists:member(Selector, ~tp).\n", [
            [S || {S, _} <- Accessors]
        ])
    ]).

%% Source text -> abstract forms; a list of tuples is already forms, and a
%% bare tuple is a parsed Core Erlang module (`from_core`).
forms(Core) when is_tuple(Core) ->
    Core;
forms([]) ->
    [];
forms(Forms = [First | _]) when is_tuple(First) ->
    Forms;
forms(Source) ->
    {ok, Tokens, _} = erl_scan:string(unicode:characters_to_list(Source)),
    beamtalk_test_erl_forms:split_forms(Tokens).
