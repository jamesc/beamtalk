%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_facts).

%%% **DDD Context:** Object System Context

-moduledoc """
What a definition says about a class, as plain data (ADR 0167 §1).

`new/2` runs in the process that defines the class (a module's `-on_load`, a
`ClassBuilder`, a restart). It is the only step that reads the class's module
(`__beamtalk_meta/0`), so `beamtalk_class_registrar`, which gets the result in a
message, never calls into a module that is being loaded.

The registrar turns the facts into the view it publishes: `view/1` for a class that has
no row, `view/2` over the row of a class that is being redefined. `current_view/1` reads
that row back; the row and the method records are the only copy of a class's state.
""".

-export([new/2, view/1, view/2, current_view/1]).

-export_type([facts/0]).

-type class_name() :: atom().
-type view() :: beamtalk_class_publish:reflection_view().

-type facts() :: #{
    name := class_name(),
    module := module() | undefined,
    %% The compiled module's meta map, `#{}` for a class without one.
    meta := map(),
    %% The view fields the definition gives; a redefinition keeps the others.
    given := #{atom() => term()},
    %% The superclass a redefinition takes: the compiled module's, when it has one, else the one
    %% in `given`, else the one the class has.
    reload_superclass => class_name() | none,
    %% Return types from the meta, over the ones `given` holds.
    meta_return_types := #{instance := map(), class := map()},
    is_constructible := boolean() | undefined,
    xref_inputs := beamtalk_class_publish:xref_inputs(),
    uses := [atom()]
}.

-doc """
The facts of the definition `ClassInfo` of `ClassName`. Reads the module's meta when
`ClassInfo` carries none, so it must not run in the registrar.

Each field is the compiled meta's value, else `ClassInfo`'s. The meta comes from
`ClassInfo` when it is there: during `-on_load`, `erlang:function_exported/3` answers
false, so the module's own `__beamtalk_meta/0` cannot be asked (ADR 0050 Phase 5).
""".
-spec new(class_name(), map()) -> facts().
new(ClassName, ClassInfo) ->
    Module = backing_module(ClassName, ClassInfo),
    Meta = class_meta(Module, ClassInfo),
    {InstanceMethods, ReturnTypes} = methods(method_info, instance_methods, Meta, ClassInfo),
    {ClassMethods, ClassReturnTypes} = methods(class_method_info, class_methods, Meta, ClassInfo),
    FromMeta = maps:with(
        [is_sealed, is_typed, is_abstract, fields, is_internal, shape_version], Meta
    ),
    FromInfo = maps:with(
        [
            module,
            superclass,
            is_sealed,
            is_typed,
            is_abstract,
            fields,
            is_internal,
            shape_version,
            doc,
            method_source,
            class_method_source,
            method_signatures,
            class_method_signatures,
            method_docs,
            class_method_docs,
            method_return_types,
            class_method_return_types
        ],
        ClassInfo
    ),
    Given0 = maps:merge(FromInfo, FromMeta),
    Given1 = maps:merge(Given0, InstanceMethods),
    Given2 = maps:merge(Given1, ClassMethods),
    %% ADR 0071 Phase 5: the codegen emits `visibility => public | internal`.
    Given3 =
        case maps:get(visibility, Meta, maps:get(visibility, ClassInfo, public)) of
            internal -> Given2#{is_internal => true};
            _ -> Given2
        end,
    Facts = #{
        name => ClassName,
        module => Module,
        meta => Meta,
        %% Disk wins (ADR 0082): a compiled reload gives no field defaults (they are
        %% baked into the module's `new/0`), so they clear.
        given => Given3#{field_defaults => maps:get(field_defaults, ClassInfo, #{})},
        meta_return_types => #{instance => ReturnTypes, class => ClassReturnTypes},
        is_constructible => maps:get(is_constructible, ClassInfo, undefined),
        xref_inputs => beamtalk_class_publish:xref_inputs(ClassInfo),
        uses => maps:get(uses, Meta, maps:get(uses, ClassInfo, []))
    },
    case Meta of
        %% The codegen emits `nil` for a root class.
        #{superclass := nil} -> Facts#{reload_superclass => none};
        #{superclass := Superclass} -> Facts#{reload_superclass => Superclass};
        _ -> Facts
    end.

%% A definition that names no module keeps the one the class has.
-spec backing_module(class_name(), map()) -> module() | undefined.
backing_module(_ClassName, #{module := Module}) ->
    Module;
backing_module(ClassName, _ClassInfo) ->
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} -> Module;
        not_found -> ClassName
    end.

-spec class_meta(module(), map()) -> map().
class_meta(_Module, #{meta := Meta}) when is_map(Meta) ->
    Meta;
class_meta(Module, _ClassInfo) ->
    case beamtalk_class_metadata:read_meta(Module) of
        {ok, Meta} -> Meta;
        not_available -> #{}
    end.

%% One side's methods: the meta's method info whole (runtime tooling reads its
%% `is_sealed`, `param_types`, ...) with the return types it declares, else
%% `ClassInfo`'s methods, whose return types come separately.
-spec methods(atom(), atom(), map(), map()) -> {#{atom() => map()}, map()}.
methods(MetaKey, Key, Meta, ClassInfo) ->
    case Meta of
        #{MetaKey := Methods} when is_map(Methods) ->
            {
                #{Key => Methods},
                #{
                    Selector => Type
                 || Selector := #{return_type := Type} <- Methods, Type =/= none
                }
            };
        _ ->
            {maps:with([Key], ClassInfo), #{}}
    end.

-doc "The view of a class that is defined for the first time, or restarted.".
-spec view(facts()) -> view().
view(#{name := Name, module := Module} = Facts) ->
    build(Facts, (blank_view(Name))#{module := Module}, #{}).

-doc """
The view of a class that is redefined over `Current`. What the definition does not give is
kept. The superclass is the compiled module's, else the one the definition gives, else the
current one: a bootstrap stub names a placeholder superclass, which its compiled module
corrects (ADR 0057).
""".
-spec view(facts(), view()) -> view().
view(#{given := Given} = Facts, #{superclass := CurrentSuperclass} = Current) ->
    GivenSuperclass = maps:get(superclass, Given, CurrentSuperclass),
    build(Facts, Current, #{
        superclass => maps:get(reload_superclass, Facts, GivenSuperclass)
    }).

-spec build(facts(), view(), map()) -> view().
build(#{given := Given, meta_return_types := MetaTypes}, Base, Overrides) ->
    #{method_return_types := Types, class_method_return_types := ClassTypes} =
        View = maps:merge(maps:merge(Base, Given), Overrides),
    View#{
        method_return_types := maps:merge(Types, maps:get(instance, MetaTypes)),
        class_method_return_types := maps:merge(ClassTypes, maps:get(class, MetaTypes))
    }.

-spec blank_view(class_name()) -> view().
blank_view(Name) ->
    #{
        name => Name,
        module => undefined,
        superclass => none,
        is_sealed => false,
        is_abstract => false,
        is_typed => false,
        is_internal => false,
        shape_version => 1,
        doc => none,
        fields => [],
        field_defaults => #{},
        instance_methods => #{},
        class_methods => #{},
        method_return_types => #{},
        class_method_return_types => #{},
        method_source => #{},
        method_signatures => #{},
        method_docs => #{},
        class_method_source => #{},
        class_method_signatures => #{},
        class_method_docs => #{}
    }.

-doc "The view of `ClassName` as it is published now, or `not_found` when it has no row.".
-spec current_view(class_name()) -> {ok, view()} | not_found.
current_view(ClassName) ->
    case beamtalk_class_metadata:snapshot(ClassName) of
        not_found ->
            not_found;
        {ok, Row} ->
            Instance = beamtalk_class_metadata:lookup_method_records(ClassName, instance),
            Class = beamtalk_class_metadata:lookup_method_records(ClassName, class),
            Blank = blank_view(ClassName),
            %% `undefined` is a field that was never written.
            Written = maps:filter(
                fun(_Key, Value) -> Value =/= undefined end,
                maps:with(maps:keys(Blank), Row)
            ),
            {ok, (maps:merge(Blank, Written))#{
                fields := defined(maps:get(instance_variables, Row), []),
                instance_methods := column(info, Instance),
                method_source := column(source, Instance),
                method_signatures := column(signature, Instance),
                method_docs := column(doc, Instance),
                class_methods := column(info, Class),
                class_method_source := column(source, Class),
                class_method_signatures := column(signature, Class),
                class_method_docs := column(doc, Class)
            }}
    end.

-spec defined(term(), term()) -> term().
defined(undefined, Default) -> Default;
defined(Value, _Default) -> Value.

%% One column of the method records. `<<>>` and `nil` are what a record holds for a method
%% without a source, signature or doc (`beamtalk_class_publish:method_record/4`).
-spec column(info | source | signature | doc, #{
    atom() => beamtalk_class_metadata:method_record()
}) -> #{atom() => term()}.
column(Key, Records) ->
    #{
        Selector => Value
     || Selector := #{Key := Value} <- Records, Value =/= <<>>, Value =/= nil
    }.
