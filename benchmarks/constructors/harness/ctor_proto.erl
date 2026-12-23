%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Prototypes of the runtime functions ADR 0170 proposes. Bench code only.
-module(ctor_proto).

-export([
    basicNew/1, basicNew/2,
    new_with/4,
    spawn_instance/2, spawn_instance/3,
    undefined_constructor/4
]).

%% `basicNew` sent to a class: the allocator of the class's current module.
%% Today's generated `new/0` stands in for the allocator, which has the same body.
basicNew(Self) ->
    {ok, Module} = beamtalk_class_metadata:lookup_module(class_name(Self)),
    allocate(Module).

basicNew(Self, Args) ->
    Class = class_name(Self),
    {ok, Module} = beamtalk_class_metadata:lookup_module(Class),
    new_with(Class, 'new:', allocate(Module), Args).

%% The body of the generated `new/1`, once, for every class.
new_with(Class, Selector, Defaults, Args) ->
    Checked = beamtalk_class_instantiation:check_init_args(Class, Selector, Defaults, Args, []),
    maps:merge(Defaults, Checked).

allocate(Module) -> Module:new().

%% One spawn function for every actor class. `spawn_instance/2` takes the class and
%% finds its module when it is called, so it follows a reload or a move to another
%% module; `/3` is handed the module, as a compiled `spawn/0` has it.
spawn_instance(Class, Args) ->
    {ok, false} = beamtalk_class_metadata:lookup_is_abstract(Class),
    {ok, Module} = beamtalk_class_metadata:lookup_module(Class),
    spawn_instance(Class, Module, Args).

spawn_instance(Class, Module, Args) when is_map(Args) ->
    case beamtalk_actor:safe_spawn(Module, Args) of
        {ok, Pid} -> {beamtalk_object, Class, Module, Pid};
        {error, Reason} -> erlang:error({instantiation_error, Class, Reason})
    end.

%% What the runtime behind `'$handle_undefined_function'/2` would do for a constructor
%% function a module does not have: the ordinary send, or the allocator. A module from
%% before the change has the hook too, so a new subclass can ask an old parent for its
%% allocator.
undefined_constructor(Module, _Class, '__allocate', []) -> Module:new();
undefined_constructor(Module, _Class, '__new_unchecked', [A]) -> maps:merge(Module:'__allocate'(), A);
undefined_constructor(_Module, Class, new, []) -> send(Class, new, []);
undefined_constructor(_Module, Class, new, [A]) -> send(Class, 'new:', [A]);
undefined_constructor(Module, Class, spawn, []) -> spawn_instance(Class, Module, #{});
undefined_constructor(Module, Class, spawn, [A]) -> spawn_instance(Class, Module, A);
undefined_constructor(Module, _Class, Fun, Args) -> error_handler:raise_undef_exception(Module, Fun, Args).

%% The real runtime finds `new` by the ordinary look-up; here only `Value`'s exists.
send(Class, new, []) ->
    {ok, Module} = beamtalk_class_metadata:lookup_module(Class),
    Module:'__allocate'();
send(Class, 'new:', [A]) ->
    new_with(Class, 'new:', send(Class, new, []), A).

class_name({'$beamtalk_class', Name}) -> Name;
class_name(Self) -> beamtalk_class_object:class_name(Self).
