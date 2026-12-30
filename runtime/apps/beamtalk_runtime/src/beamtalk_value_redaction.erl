%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_value_redaction).
-moduledoc """
Redaction of the secret fields of a `Value` wherever the value is shown
(BT-6812). The counterpart of `beamtalk_actor_redaction`, which does the same
for an actor's slots and messages.

A `Value` class names its secret fields in `class secretFields`, a literal list
that the compiler checks and puts in the module's `__beamtalk_meta/0` as
`secret_fields` (the class's own names only; absent when there are none).

| Function | For |
|---|---|
| `hidden_fields/1`, `redact_fields/1` | a renderer that shows the fields of one value and renders each of them by itself |
| `redact/1` | a term that is about to be written as an Erlang term (`~p`) |
| `redact_event/1` | a logger event: OTP's crash reports, and whatever else is logged |

Nothing here runs when a value is built, read or sent; only when it is shown.

## Which fields are hidden

The class is looked up when the value is shown, in the class table and the code
that is loaded then, so a hot reload that changes the list shows at once, also
for values built before it. Each class of the chain adds its own names.

**What cannot be known is hidden.** All fields are hidden when the class, or one
of its superclasses, is not registered (removed, or known only on another node)
or its code is not loaded. A field that the class does not declare, left from
before a hot reload, is hidden too: it may be a secret field under its old name.
A module that is loaded but has no `secret_fields` (compiled before the
declaration existed, or hand-written) declares none.

The lookup reads ETS and code that is already loaded. It never loads a module,
sends no message and runs no user code, so a process that is crashing can do it.

## The original error of a failed start

The error of a failed start holds the original error for `Exception>>reason`
(`?BT_START_CAUSE_KEY`). It is left out wherever the error is written: its text is
already in the hint, and written twice it would double with each start that fails
because of another one.

## Bound

`redact/1` visits at most `?MAX_NODES` terms, which bounds depth and size alike.
A list, tuple or map past that is replaced as a whole. The limit is far above
what is useful in a log; it is there so that a term with shared parts, which is
small in memory and huge when written, cannot hold up the process.

A term in which nothing is hidden is answered as it is, not copied.
""".

-include("beamtalk.hrl").

-export([declares_secrets/1, hidden_fields/1, redact_fields/1, redact/1, redact/2, redact_event/1]).

-define(REDACTED, ?BT_REDACTED).

-define(MAX_NODES, 1_000_000).

-define(IS_COMPOUND(Term), (is_tuple(Term) orelse is_map(Term) orelse is_list(Term))).

%% Set by `logger` itself; never holds a user's term.
-define(LOGGER_META_KEYS, [
    pid, gl, time, mfa, file, line, domain, report_cb, error_logger, logger_formatter
]).

%% What to hide in the instances of one class.
-type policy() ::
    %% The class or a part of its chain cannot be read.
    all
    %% The names the chain lists, and the fields it declares (`any`: not known,
    %% or not a user's `Value` class, so that an undeclared key is not hidden).
    | {Secret :: [atom()], Declared :: [atom()] | any}.

%% Terms that may still be visited, and the policies already looked up.
-type walk() :: {integer(), #{atom() => policy()}}.

%%====================================================================
%% One value
%%====================================================================

-doc """
The keys of `Map` whose values must not be shown. `[]` for an untagged map, a
collection, an actor's state (`beamtalk_actor_redaction` covers that) and a value
without secret fields.
""".
-spec hidden_fields(map()) -> [term()].
hidden_fields(Map) ->
    {Hidden, _Policies} = hidden_fields(Map, #{}),
    Hidden.

-doc "`Map` with the value under each of its `hidden_fields/1` replaced. Not deep.".
-spec redact_fields(map()) -> map().
redact_fields(Map) ->
    hide(Map, hidden_fields(Map)).

-doc """
Whether instances of `Class` can have a secret field: it or a class above it lists one, or
that can't be read. An object that isn't a value has none.
""".
-spec declares_secrets(atom()) -> boolean().
declares_secrets(Class) ->
    case policy(Class) of
        {[], _Declared} -> false;
        _ -> true
    end.

-spec hide(map(), [term()]) -> map().
hide(Map, Hidden) ->
    lists:foldl(fun(Key, Acc) -> Acc#{Key := ?REDACTED} end, Map, Hidden).

-spec hidden_fields(map(), #{atom() => policy()}) -> {[term()], #{atom() => policy()}}.
hidden_fields(#{?BT_CLASS_MOD_KEY := _}, Policies) ->
    {[], Policies};
hidden_fields(#{?BT_CLASS_TAG_KEY := Class} = Map, Policies) when is_atom(Class) ->
    case Policies of
        #{Class := Policy} ->
            {hidden_by(Policy, Map), Policies};
        _ ->
            Policy = policy(Class),
            {hidden_by(Policy, Map), Policies#{Class => Policy}}
    end;
hidden_fields(_Untagged, Policies) ->
    {[], Policies}.

-spec hidden_by(policy(), map()) -> [term()].
hidden_by({[], any}, _Map) ->
    [];
hidden_by(all, #{error := #beamtalk_error{}}) ->
    %% An exception. Only the runtime builds this shape, from a record that
    %% Beamtalk code cannot make, and one can be logged before its class is
    %% registered at boot. Values in it are still found by the walk.
    [];
hidden_by(all, Map) ->
    case beamtalk_tagged_map:is_builtin_collection(Map) of
        true -> [];
        false -> beamtalk_tagged_map:user_field_keys(Map)
    end;
hidden_by({Secret, any}, Map) ->
    [Key || Key <- Secret, is_map_key(Key, Map)];
hidden_by({Secret, Declared}, Map) ->
    [
        Key
     || Key <- beamtalk_tagged_map:user_field_keys(Map),
        lists:member(Key, Secret) orelse not lists:member(Key, Declared)
    ].

%%====================================================================
%% The class
%%====================================================================

-spec policy(atom()) -> policy().
policy(Class) ->
    try
        Step = fun({Name, Secret, Declared}, _Depth) -> level(Name, Secret, Declared) end,
        case beamtalk_hierarchy:walk_ancestors({Class, [], []}, Step, ?MAX_HIERARCHY_DEPTH) of
            {found, Policy} -> Policy;
            _ -> all
        end
    catch
        _:_ -> all
    end.

-spec level(atom(), [atom()], [atom()] | any) -> beamtalk_hierarchy:step_result(policy()).
level('Value', Secret, Declared) ->
    {found, {Secret, Declared}};
level(Name, Secret, Declared) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(Name),
        {ok, OwnSecret, OwnDeclared} ?= own_fields(Name, Module),
        {ok, Super} ?= beamtalk_class_metadata:lookup_superclass(Name),
        Secret1 = OwnSecret ++ Secret,
        case Super of
            %% Not a `Value` class: it cannot declare a secret field, and its
            %% instances may hold keys of the runtime's own.
            none -> {found, {Secret1, any}};
            _ -> {next, {Super, Secret1, add_declared(OwnDeclared, Declared)}}
        end
    else
        _ -> {found, all}
    end.

-spec add_declared([atom()] | any, [atom()] | any) -> [atom()] | any.
add_declared(Own, Declared) when is_list(Own), is_list(Declared) -> Own ++ Declared;
add_declared(_Own, _Declared) -> any.

%% What the class `Name` itself lists as secret, and declares.
-spec own_fields(atom(), module()) -> {ok, [atom()], [atom()] | any} | unknown.
own_fields(Name, Module) ->
    case beamtalk_class_metadata:lookup_class_method_fun(Name, secretFields) of
        {ok, _} ->
            %% A `ClassBuilder` method: a block, which the compiler never read
            %% and which must not run here.
            unknown;
        error ->
            case beamtalk_class_metadata:is_code_loaded(Name, Module) of
                true -> loaded_fields(Name, Module);
                false -> unknown
            end
    end.

-spec loaded_fields(atom(), module()) -> {ok, [atom()], [atom()] | any} | unknown.
loaded_fields(Name, Module) ->
    case beamtalk_class_metadata:read_meta_detailed(Module) of
        {ok, Meta} ->
            Declared =
                case beamtalk_module_name:is_stdlib_module(Module) of
                    %% The runtime builds some of these maps itself, with keys
                    %% that the class does not declare.
                    true -> any;
                    false -> maps:get(fields, Meta, [])
                end,
            {ok, maps:get(secret_fields, Meta, []), Declared};
        none ->
            Declared =
                case beamtalk_class_metadata:lookup_instance_variables(Name) of
                    {ok, Fields} -> Fields;
                    not_found -> any
                end,
            {ok, [], Declared};
        {invalid, _} ->
            unknown
    end.

%%====================================================================
%% A whole term
%%====================================================================

-doc """
`Term` with the secret fields of every value in it replaced, at any depth, in map
keys too. Never raises: if it fails, the whole term is replaced. Map keys that
differ in a secret field only stay separate entries: `Key`, `{Key, 2}`, ...,
numbered arbitrarily.
""".
-spec redact(term()) -> term().
redact(Term) ->
    redact(Term, ?MAX_NODES).

-doc "`redact/1` with its own bound on the number of terms visited.".
-spec redact(term(), pos_integer()) -> term().
redact(Term, MaxNodes) ->
    try
        case is_clean(Term, MaxNodes) of
            true ->
                Term;
            false ->
                {Redacted, _} = walk(Term, {MaxNodes, #{}}),
                Redacted
        end
    catch
        _:_ -> ?REDACTED
    end.

-spec is_clean(term(), pos_integer()) -> boolean().
is_clean(Term, MaxNodes) ->
    try scan(Term, {MaxNodes, #{}}) of
        _ -> true
    catch
        throw:not_clean -> false
    end.

%% Throws `not_clean` at the first thing that `walk/2` would replace.
-spec scan(term(), walk()) -> walk().
scan([], Walk) ->
    Walk;
scan(Term, {Left, _}) when Left =< 0, ?IS_COMPOUND(Term) ->
    throw(not_clean);
scan({beamtalk_string, Bin}, {Left, Policies}) when is_binary(Bin) ->
    {Left - 1, Policies};
scan([Head | Tail], {Left, Policies}) ->
    scan(Tail, scan(Head, {Left - 1, Policies}));
scan(Map, {Left, Policies}) when is_map(Map) ->
    case hidden_fields(Map, Policies) of
        {[], Policies1} ->
            maps:fold(
                fun(Key, Value, Walk) -> scan(Value, scan(Key, Walk)) end,
                {Left - 1, Policies1},
                Map
            );
        _ ->
            throw(not_clean)
    end;
scan(#beamtalk_error{details = #{?BT_START_CAUSE_KEY := _}}, _Walk) ->
    throw(not_clean);
scan(Tuple, {Left, Policies}) when is_tuple(Tuple) ->
    scan_elements(Tuple, 1, {Left - 1, Policies});
scan(_Leaf, {Left, Policies}) ->
    {Left - 1, Policies}.

-spec scan_elements(tuple(), pos_integer(), walk()) -> walk().
scan_elements(Tuple, I, Walk) when I > tuple_size(Tuple) ->
    Walk;
scan_elements(Tuple, I, Walk) ->
    scan_elements(Tuple, I + 1, scan(element(I, Tuple), Walk)).

-spec walk(term(), walk()) -> {term(), walk()}.
walk([], Walk) ->
    {[], Walk};
walk([_ | _], {Left, _} = Walk) when Left =< 0 ->
    %% Also the rest of a list, which stays a proper one.
    {[?REDACTED], Walk};
walk(Term, {Left, _} = Walk) when Left =< 0, ?IS_COMPOUND(Term) ->
    {?REDACTED, Walk};
walk({beamtalk_string, Bin} = String, {Left, Policies}) when is_binary(Bin) ->
    {String, {Left - 1, Policies}};
walk([Head | Tail], {Left, Policies}) ->
    {Head1, Walk1} = walk(Head, {Left - 1, Policies}),
    {Tail1, Walk2} = walk(Tail, Walk1),
    {[Head1 | Tail1], Walk2};
walk(Map, {Left, Policies}) when is_map(Map) ->
    {Hidden, Policies1} = hidden_fields(Map, Policies),
    {Pairs, Walk1} = lists:mapfoldl(
        fun({Key, Value}, Walk) ->
            {Key1, WalkK} = walk(Key, Walk),
            {Value1, WalkV} = walk(Value, WalkK),
            {{Key1, Value1}, WalkV}
        end,
        {Left - 1, Policies1},
        maps:to_list(hide(Map, Hidden))
    ),
    {lists:foldl(fun put_pair/2, #{}, Pairs), Walk1};
walk(#beamtalk_error{details = #{?BT_START_CAUSE_KEY := _} = Details} = Error, Walk) ->
    walk(Error#beamtalk_error{details = maps:remove(?BT_START_CAUSE_KEY, Details)}, Walk);
walk(Tuple, {Left, Policies}) when is_tuple(Tuple) ->
    {Elements, Walk1} = lists:mapfoldl(fun walk/2, {Left - 1, Policies}, tuple_to_list(Tuple)),
    {list_to_tuple(Elements), Walk1};
walk(Leaf, {Left, Policies}) ->
    {Leaf, {Left - 1, Policies}}.

%% Two keys that differ in a secret field only are alike once it is replaced. The
%% second is put in as `{Key, 2}`, and so on, so that no entry goes missing. The
%% numbers are for display only: which key gets which one is arbitrary.
-spec put_pair({term(), term()}, map()) -> map().
put_pair({Key, Value}, Map) when not is_map_key(Key, Map) ->
    Map#{Key => Value};
put_pair({Key, Value}, Map) ->
    put_numbered(Key, 2, Value, Map).

-spec put_numbered(term(), pos_integer(), term(), map()) -> map().
put_numbered(Key, N, Value, Map) when is_map_key({Key, N}, Map) ->
    put_numbered(Key, N + 1, Value, Map);
put_numbered(Key, N, Value, Map) ->
    Map#{{Key, N} => Value}.

%%====================================================================
%% Logger events
%%====================================================================

-doc """
A logger event with the secret fields of the values in its report, its format
arguments and its metadata replaced. Text that is already formatted passes
unchanged. Never raises: if it fails, the message is replaced.
""".
-spec redact_event(logger:log_event()) -> logger:log_event().
redact_event(#{msg := Msg, meta := Meta} = Event) ->
    try
        Event#{msg := redact_message(Msg), meta := redact_metadata(Meta)}
    catch
        _:_ ->
            Event#{
                msg := {string, "[redacted]: the log message could not be searched for secrets"},
                meta := maps:with(?LOGGER_META_KEYS -- [report_cb], Meta)
            }
    end.

-spec redact_message(term()) -> term().
redact_message({string, _} = Text) ->
    Text;
redact_message({report, Report}) when is_map(Report) ->
    %% One by one, so that a huge part does not use up the bound for the others.
    {report, maps:map(fun(_Key, Value) -> redact(Value) end, Report)};
redact_message({report, Report}) ->
    {report, redact(Report)};
redact_message({Format, Args}) when is_list(Args) ->
    {Format, [redact(Arg) || Arg <- Args]}.

-spec redact_metadata(map()) -> map().
redact_metadata(Meta) ->
    maps:map(
        fun(Key, Value) ->
            case lists:member(Key, ?LOGGER_META_KEYS) andalso is_loggers_own(Key, Value) of
                true -> Value;
                false -> redact(Value)
            end
        end,
        Meta
    ).

%% A `Logger` send can have metadata of any key. Under `mfa` a formatter for text
%% prints the value, whatever it is.
-spec is_loggers_own(atom(), term()) -> boolean().
is_loggers_own(mfa, {Module, Function, Arity}) ->
    is_atom(Module) andalso is_atom(Function) andalso is_integer(Arity);
is_loggers_own(mfa, _Value) ->
    false;
is_loggers_own(_Key, _Value) ->
    true.
