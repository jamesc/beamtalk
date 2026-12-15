%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_interface).

%%% **DDD Context:** Object System Context

-moduledoc """
Method implementations for the `Beamtalk` sealed Object.

Implements methods for the `Beamtalk` class. `Beamtalk` is
a `sealed Object subclass:` (value type, no gen_server process). Methods
are called from the compiled Beamtalk module via `native:` delegation or the
ErlangModule proxy pattern: `(Erlang beamtalk_interface) fn: arg`.

The `dispatch/3` function is used by EUnit tests and runtime bootstrap.

All methods are stateless reads from the class registry; no process
dictionary or ETS state is required.

## Methods

| Selector          | Description                                       |
|-------------------|---------------------------------------------------|
| `allClasses'      | List of all registered classes (class objects)     |
| `classNamed:'     | Class object reference by name, or nil            |
| `help:'           | Formatted class documentation                     |
| `help:selector:'  | Formatted method documentation                    |
| `erlangHelp:'     | Formatted Erlang module documentation              |
| `erlangHelp:selector:' | Formatted Erlang function documentation       |
| `version'         | Beamtalk runtime version string                   |
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([dispatch/3]).
%% Direct exports for Erlang FFI calls from sealed Object Beamtalk
-export([
    allClasses/0,
    classesNamed/1,
    liveClassName/1,
    classNamed/1,
    findClass/1,
    help/1, help/2,
    erlangHelp/1, erlangHelp/2,
    version/0,
    findSendersIn/2,
    allSendsIn/1,
    findReferencesToIn/2,
    findFieldReadersIn/2,
    findFieldWritersIn/2,
    ffiSitesIn/4,
    announceSitesIn/1
]).

-ifdef(TEST).
%% Expose internal helpers for EUnit testing.
-export([
    log_compiler_diagnostics/2,
    class_object_for_pid/2,
    make_method_not_found_error/2,
    validated_own_categories/2,
    instance_selectors/1,
    method_sig_line/2,
    render_own_methods_part/2
]).
-endif.

%%% ============================================================================
%%% dispatch/3 — called from compiled bt@stdlib@beamtalk_interface for @primitives
%%% ============================================================================

-doc """
Dispatch a primitive method call for Beamtalk.

Called by the compiled `bt@stdlib@beamtalk_interface:dispatch/3`.
""".
-spec dispatch(atom(), list(), term()) -> term().
dispatch(allClasses, [], _Self) ->
    allClasses();
dispatch('classNamed:', [ClassName], _Self) ->
    handle_class_named(ClassName);
dispatch('help:', [ClassArg], _Self) ->
    case handle_help(ClassArg) of
        {error, Err} -> beamtalk_error:raise(Err);
        Result -> beamtalk_primitive:string_from_binary(Result)
    end;
dispatch('help:selector:', [ClassArg, SelectorArg], _Self) ->
    case handle_help_selector(ClassArg, SelectorArg) of
        {error, Err} -> beamtalk_error:raise(Err);
        Result -> beamtalk_primitive:string_from_binary(Result)
    end;
dispatch('erlangHelp:', [ModuleArg], _Self) ->
    beamtalk_primitive:string_from_binary(handle_erlang_help(ModuleArg));
dispatch('erlangHelp:selector:', [ModuleArg, SelectorArg], _Self) ->
    beamtalk_primitive:string_from_binary(handle_erlang_help(ModuleArg, SelectorArg));
dispatch(version, [], _Self) ->
    %% `version/0` already answers a String — return it directly.
    version();
dispatch(Selector, _Args, _Self) ->
    Err0 = beamtalk_error:new(does_not_understand, 'Beamtalk'),
    Err1 = beamtalk_error:with_selector(Err0, Selector),
    beamtalk_error:raise(Err1).

%%% ============================================================================
%%% Direct exports for Erlang FFI (called via ErlangModule proxy from sealed Object)
%%% ============================================================================

-doc """
Return list of all registered classes as class objects.
Called via `(Erlang beamtalk_interface) allClasses`.
""".
-spec allClasses() -> [beamtalk_class_object:class_object()].
allClasses() ->
    [
        beamtalk_class_object:new(Name, Pid)
     || {Name, _Mod, Pid} <- beamtalk_class_registry:live_class_entries()
    ].

-doc """
Resolve class names to class objects from the registry snapshot, dropping
any name that is no longer registered (BT-4095).

Called via `(Erlang beamtalk_interface) classesNamed: names` by
`SystemNavigation`'s tolerant class walk to turn an xref miss partition's
`fallback_classes` into a scope. Each name is resolved with
`whereis_class/1` plus `class_object_for_pid/2` (the ETS-backed
`module_name_safe/1`, which only calls the class process on a metadata miss),
so a fully registered class is resolved without a message and a class removed
since the partition was taken is skipped instead of raising. Order follows
`Names`.
""".
%% The argument is specced `term()`, not `[atom()]`: the FFI type checker's
%% unary `[T] -> [T]` heuristic would otherwise copy the caller's
%% `List(Symbol)` onto this function's result type.
-spec classesNamed(term()) -> [beamtalk_class_object:class_object()].
classesNamed(Names) when is_list(Names) ->
    lists:filtermap(
        fun
            (Name) when is_atom(Name) ->
                case beamtalk_class_registry:ensure_class(Name) of
                    Pid when is_pid(Pid) ->
                        %% Skip a class still inside `init/1` (no reverse-index
                        %% row yet), as `allClasses/0` does, so resolving it
                        %% never blocks on its `module_name` call.
                        case beamtalk_class_registry:class_name_for_pid(Pid) of
                            {ok, _} ->
                                case class_object_for_pid(Name, Pid) of
                                    nil -> false;
                                    ClassObj -> {true, ClassObj}
                                end;
                            not_found ->
                                false
                        end;
                    undefined ->
                        false
                end;
            (_) ->
                false
        end,
        Names
    );
classesNamed(_) ->
    beamtalk_error:raise_type_error(
        'Beamtalk', 'classesNamed:', <<"classesNamed: expects a list of class-name atoms">>
    ).

-doc """
The registered name of the class behind a class or metaclass object, or `nil`
if that class has been removed (BT-4095).

Called via `(Erlang beamtalk_interface) liveClassName: aClass` by
`SystemNavigation`'s tolerant class walk, before and after each per-class
step, to tell "this class was removed mid-walk" apart from a genuine error.

For a local class this is message-free: the pid's reverse-index row
(`class_name_for_pid/1`), which `terminate/2` deletes when the class is
removed, together with the rows of its earlier, crashed incarnations
(`forget_class_pids/2`). A crashed class keeps its row, whether it was killed
untrappably (which skips `terminate/2`) or a callback raised (`terminate/2`
does the removal teardown only for a deliberate stop, BT-4622), including
after a restart (BT-4552): it is crashed and awaiting or past auto-restart,
not removed, and still answers its name. The walk then
sends to it, `class_send_with_recovery` restarts it, and a genuine error from
it is re-raised rather than swallowed.

A class object whose pid is on another node answers `nil` without a message
(BT-5192). The walk enumerates this node's classes only (`allClasses` reads the
node-local members of `beamtalk_classes`), and a class object that crosses a
node is resolved by name on the receiving node (ADR 0126 §5), so a remote class
pid never belongs to it; calling into a peer's class process would block the
walk for the call timeout while that peer is silently partitioned.
""".
-spec liveClassName(term()) -> atom() | nil.
liveClassName({Tag, _Name, Pid}) when
    (Tag =:= ?BT_CLASS_OBJECT_TAG orelse Tag =:= ?BT_METACLASS_OBJECT_TAG),
    is_pid(Pid),
    node(Pid) =:= node()
->
    case beamtalk_class_registry:class_name_for_pid(Pid) of
        {ok, Name} -> Name;
        not_found -> nil
    end;
liveClassName(_) ->
    nil.

-doc """
Look up a class by name (atom or binary).
Called via `(Erlang beamtalk_interface) classNamed: className`.
""".
-spec classNamed(binary() | atom() | term()) -> tuple() | 'nil'.
classNamed(ClassName) ->
    case handle_class_named(ClassName) of
        {error, Err} -> beamtalk_error:raise(Err);
        Result -> Result
    end.

-doc """
Look up a class by name (atom or binary). Called via findClass: FFI.
Alias for classNamed/1 — used because classNamed: selector triggers compile-time validation.
""".
-spec findClass(binary() | atom() | term()) -> tuple() | 'nil'.
findClass(ClassName) ->
    case handle_class_named(ClassName) of
        {error, Err} -> beamtalk_error:raise(Err);
        Result -> Result
    end.

-doc """
Format class documentation (help: aClass).
Called via `(Erlang beamtalk_interface) help: aClass`.
""".
-spec help(term()) -> beamtalk_string:t().
help(ClassArg) ->
    case handle_help(ClassArg) of
        {error, Err} -> beamtalk_error:raise(Err);
        %% BT-4173: rendered help is text — answer a String.
        Result -> beamtalk_primitive:string_from_binary(Result)
    end.

-doc """
Format method documentation (help: aClass selector: aSelector).
Called via `(Erlang beamtalk_interface) help: aClass selector: aSelector`.
""".
-spec help(term(), Selector :: atom()) -> beamtalk_string:t().
help(ClassArg, SelectorArg) ->
    case handle_help_selector(ClassArg, SelectorArg) of
        {error, Err} -> beamtalk_error:raise(Err);
        %% BT-4173: rendered help is text — answer a String.
        Result -> beamtalk_primitive:string_from_binary(Result)
    end.

-doc """
Format Erlang module documentation (erlangHelp: moduleName).
Called via `(Erlang beamtalk_interface) erlangHelp: "lists"`.
""".
-spec erlangHelp(binary() | beamtalk_string:t()) -> beamtalk_string:t().
erlangHelp(ModuleArg) ->
    %% BT-4173: rendered help is text — answer a String.
    beamtalk_primitive:string_from_binary(handle_erlang_help(ModuleArg)).

-doc """
Format Erlang function documentation (erlangHelp: moduleName selector: #fn).
Called via `(Erlang beamtalk_interface) erlangHelp: "lists" selector: #reverse`.
""".
-spec erlangHelp(ModuleName :: binary() | beamtalk_string:t(), Selector :: atom() | binary()) ->
    beamtalk_string:t().
erlangHelp(ModuleArg, SelectorArg) ->
    beamtalk_primitive:string_from_binary(handle_erlang_help(ModuleArg, SelectorArg)).

-doc """
Return the Beamtalk runtime version string.
Called via `(Erlang beamtalk_interface) version`.
""".
-spec version() -> beamtalk_string:t().
version() ->
    %% BT-4173: the version is text — answer a String.
    beamtalk_primitive:string_from_binary(
        case application:get_key(beamtalk_runtime, vsn) of
            {ok, Vsn} when is_list(Vsn) -> list_to_binary(Vsn);
            {ok, Vsn} when is_binary(Vsn) -> Vsn;
            _ -> <<"unknown">>
        end
    ).

-doc """
Find call sites of a selector within a single method's source.

Backs `SystemNavigation sendersOf:`. Delegates to `beamtalk_compiler:find_senders_in_source/2`,
which parses the source via the OTP-port compiler and walks the AST for
matching `MessageSend` / `Cascade` nodes.

Called via `(Erlang beamtalk_interface) findSendersIn: source selector: aSelector`.
The selector argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]` if no senders are
found or the source cannot be parsed.
""".
-spec findSendersIn(binary() | beamtalk_string:t(), atom() | binary() | beamtalk_string:t()) ->
    [pos_integer()].
findSendersIn(SourceArg, SelectorArg) ->
    Message = <<
        "findSendersIn:selector: expects a binary source and an atom or "
        "binary selector"
    >>,
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'Beamtalk', 'findSendersIn:selector:', Message
    ),
    SelectorBin = name_arg(SelectorArg, 'findSendersIn:selector:', Message),
    case beamtalk_compiler:find_senders_in_source(Source, SelectorBin) of
        {ok, Lines} ->
            Lines;
        {error, Diagnostics} ->
            %% Log the diagnostics before returning []. We still return [] because
            %% the per-method fault-tolerance contract is unchanged: a transient port
            %% failure on one method's source must not abort the whole `sendersOf:`
            %% iteration. The log exists for systemic-failure visibility — if the
            %% compiler port is wedged, every call will emit a warning (or an
            %% error for port-unavailability) and operators can see the pattern
            %% in the log rather than getting silently empty results.
            log_compiler_diagnostics(Diagnostics, 'findSendersIn:selector:'),
            []
    end.

-doc """
Find every message send within a single method's source.

Backs `SystemNavigation unimplementedSelectors`. Single-pass companion to
`findSendersIn/2`: delegates to `beamtalk_compiler:find_all_sends_in_source/1`,
which parses the source via the OTP-port compiler and walks the AST collecting
EVERY `MessageSend` / `Cascade` send (selector, line, receiver kind) rather than
filtering by one selector.

Called via `(Erlang beamtalk_interface) allSendsIn: source`. Each compiler-side
send map `#{selector := Bin, line := Line, recv := Recv}` is converted to a
3-TUPLE `{Selector, Line, Recv}` where `Selector` is the selector atom and
`Recv` is `self`, `super`, `erlang_ffi`, or `other`. `binary_to_atom/2` (not
`binary_to_existing_atom`) is used because a send may reference a selector atom
that does not yet exist anywhere in the loaded image — that is precisely the
typo case the caller is hunting for. Returning 3-tuples lets BT code read the
data with `entry at: N`.

Returns a list of 3-tuples; returns `[]` if the source has no sends, cannot be
parsed, or the compiler port is unavailable. The degrade-on-error behaviour
mirrors `findSendersIn/2`: a transient port failure on one method's source must
not abort the whole `unimplementedSelectors` walk.
""".
-spec allSendsIn(binary() | beamtalk_string:t()) -> [{atom(), pos_integer(), atom()}].
allSendsIn(SourceArg) ->
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'Beamtalk', 'allSendsIn:', <<"allSendsIn: expects a binary source">>
    ),
    case beamtalk_compiler:find_all_sends_in_source(Source) of
        {ok, Sends} ->
            [
                {binary_to_atom(Sel, utf8), Line, Recv}
             || #{selector := Sel, line := Line, recv := Recv} <- Sends
            ];
        {error, _Diagnostics} ->
            %% Compiler port unavailable — degrade to "no sends found" rather
            %% than crashing the caller. Iteration in `unimplementedSelectors`
            %% should not be aborted by a transient port failure on one
            %% method's source.
            []
    end.

-doc """
Find every `announce:' emission within a single method's source.

Backs `SystemNavigation announcementsSentBy:' — the static dual of
`AnnouncementNavigation' (ADR 0093 §7). Delegates to
`beamtalk_compiler:find_announce_sites_in_source/1', which parses the source via
the OTP-port compiler and walks the AST for `announce:' / `announceAndWait:' /
`announceAndWait:timeout:' sends, resolving each event argument to its
announcement class name.

Called via `(Erlang beamtalk_interface) announceSitesIn: source'. Each
compiler-side site map `#{selector := _, line := Line, announcement_class :=
ClassBin}' is converted to a 2-TUPLE `{Line, ClassNameBinary}' accessed via
`entry at: N' (mirroring `allSendsIn:'). `ClassNameBinary' is the resolved
announcement class name, or the empty binary `<<>>' when the argument is
unresolvable (`Dynamic'-typed / indirect). The caller resolves the binary to a
live class via `findClass:' (which answers `nil' for the empty binary), so no
atom is interned here for an unresolvable site.

Returns a list of 2-tuples; returns `[]' if the source has no emissions, cannot
be parsed, or the compiler port is unavailable. The degrade-on-error behaviour
mirrors `allSendsIn/1': a transient port failure on one method's source must not
abort the whole `announcementsSentBy:' walk.
""".
-spec announceSitesIn(binary()) -> [{pos_integer(), binary()}].
announceSitesIn(SourceArg) ->
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg,
        'Beamtalk',
        'announceSitesIn:',
        <<"announceSitesIn: expects a binary source">>
    ),
    case beamtalk_compiler:find_announce_sites_in_source(Source) of
        {ok, Sites} ->
            [
                {Line, ClassBin}
             || #{line := Line, announcement_class := ClassBin} <- Sites
            ];
        {error, _Diagnostics} ->
            %% Compiler port unavailable — degrade to "no emissions found" rather
            %% than crashing the caller. Iteration in `announcementsSentBy:'
            %% should not be aborted by a transient port failure on one method's
            %% source.
            []
    end.

-doc """
Find references to a class within a single method's source.

Backs `SystemNavigation referencesTo:'. Delegates to
`beamtalk_compiler:find_references_to_in_source/2', which parses the source
via the OTP-port compiler and walks the AST for matching `ClassReference'
nodes (plus class names in type annotations).

Called via `(Erlang beamtalk_interface) findReferencesToIn: source class: aClassName'.
The class-name argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]' if no references are
found or the source cannot be parsed.
""".
-spec findReferencesToIn(binary(), atom() | binary()) -> [pos_integer()].
findReferencesToIn(SourceArg, ClassName) ->
    Message = <<
        "findReferencesToIn:class: expects a binary source and an atom or "
        "binary class name"
    >>,
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'Beamtalk', 'findReferencesToIn:class:', Message
    ),
    ClassNameBin = name_arg(ClassName, 'findReferencesToIn:class:', Message),
    case beamtalk_compiler:find_references_to_in_source(Source, ClassNameBin) of
        {ok, Lines} ->
            Lines;
        {error, Diagnostics} ->
            %% Log the diagnostics before returning []. We still return [] because
            %% the per-method fault-tolerance contract is unchanged: a transient port
            %% failure on one method's source must not abort the whole `referencesTo:'
            %% iteration. The log exists for systemic-failure visibility — if the
            %% compiler port is wedged, every call will emit a warning (or an
            %% error for port-unavailability) and operators can see the pattern
            %% in the log rather than getting silently empty results.
            log_compiler_diagnostics(Diagnostics, 'findReferencesToIn:class:'),
            []
    end.

-doc """
Find reads of an field within a single method's source.

Backs `SystemNavigation fieldReadersOf:in:`. Delegates to
`beamtalk_compiler:find_field_readers_in_source/2`, which parses the source
via the OTP-port compiler and walks the AST for `FieldAccess` nodes (`self.x`)
whose field name matches the slot and that are NOT an assignment target.

Called via `(Erlang beamtalk_interface) findFieldReadersIn: source field: aName`.
The slot-name argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]` if no reads are found
or the source cannot be parsed.
""".
-spec findFieldReadersIn(binary(), atom() | binary()) -> [pos_integer()].
findFieldReadersIn(Source, Field) ->
    find_field_access(Source, Field, readers, 'findFieldReadersIn:field:').

-doc """
Find writes of an field within a single method's source.

Backs `SystemNavigation fieldWritersOf:in:`. Delegates to
`beamtalk_compiler:find_field_writers_in_source/2`, which parses the source
via the OTP-port compiler and walks the AST for assignment targets (`self.x :=
...`) whose field name matches the slot.

Called via `(Erlang beamtalk_interface) findFieldWritersIn: source field: aName`.
The slot-name argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]` if no writes are found
or the source cannot be parsed.
""".
-spec findFieldWritersIn(binary(), atom() | binary()) -> [pos_integer()].
findFieldWritersIn(Source, Field) ->
    find_field_access(Source, Field, writers, 'findFieldWritersIn:field:').

-doc """
Shared driver for the field reader/writer FFI calls.

`Kind` selects the underlying compiler query (`readers' or `writers'); both
take a binary source and an field name and return a list of
1-based line numbers, so they share the validation and fault-tolerance path.
Mirrors `findSendersIn/2`: a transient port failure on one method's source is
logged and degraded to `[]` rather than aborting the caller's whole iteration.
""".
-spec find_field_access(binary(), atom() | binary(), readers | writers, atom()) ->
    [pos_integer()].
find_field_access(SourceArg, Field, Kind, Selector) ->
    Message = <<
        "expects a binary source and an atom or binary "
        "field name"
    >>,
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'Beamtalk', Selector, Message
    ),
    IVarBin = name_arg(Field, Selector, Message),
    Result =
        case Kind of
            readers -> beamtalk_compiler:find_field_readers_in_source(Source, IVarBin);
            writers -> beamtalk_compiler:find_field_writers_in_source(Source, IVarBin)
        end,
    case Result of
        {ok, Lines} ->
            Lines;
        {error, Diagnostics} ->
            %% Degrade to [] on a per-method basis (same contract as
            %% findSendersIn/2): a transient port failure on one method's
            %% source must not abort the whole fieldReadersOf:/fieldWritersOf:
            %% walk. The log gives systemic-failure visibility.
            log_compiler_diagnostics(Diagnostics, Selector),
            []
    end.

-doc """
Find Erlang FFI call sites within a single method's source.

Backs `SystemNavigation ffiSitesFor:`. Delegates to
`beamtalk_compiler:find_ffi_sites_in_source/4`, which parses the source via the
OTP-port compiler and walks the AST for `MessageSend` nodes that resolve through
the `Erlang` FFI bridge to the named function.

Called via
`(Erlang beamtalk_interface) ffiSitesIn: source module: m function: f arity: a`.
`Module` and `Function` are normalised to binaries so a Symbol from Beamtalk
and a String both work. `Arity` is a non-negative integer to constrain the match
to that argument count, or the atom `any` (the conventional Beamtalk encoding of
"any arity"). Returns a list of 1-based line numbers (relative to the supplied
source); returns `[]` if no sites are found or the source cannot be parsed.

Mirrors `findSendersIn/2`: a transient port failure on one method's source is
logged and degraded to `[]` rather than aborting the caller's whole iteration.
""".
-spec ffiSitesIn(binary(), atom() | binary(), atom() | binary(), non_neg_integer() | any) ->
    [pos_integer()].
ffiSitesIn(SourceArg, Module, Function, Arity) ->
    Selector = 'ffiSitesIn:module:function:arity:',
    Message = <<
        "ffiSitesIn:module:function:arity: expects a binary source, atom or "
        "binary module and function, and a non-negative integer arity or the "
        "atom any"
    >>,
    Source = beamtalk_text:unwrap_or_raise_message(SourceArg, 'Beamtalk', Selector, Message),
    ModuleBin = name_arg(Module, Selector, Message),
    FunctionBin = name_arg(Function, Selector, Message),
    (Arity =:= any orelse (is_integer(Arity) andalso Arity >= 0)) orelse
        beamtalk_error:raise_type_error_message('Beamtalk', Selector, Message),
    case beamtalk_compiler:find_ffi_sites_in_source(Source, ModuleBin, FunctionBin, Arity) of
        {ok, Lines} ->
            Lines;
        {error, Diagnostics} ->
            %% Degrade to [] on a per-method basis (same contract as
            %% findSendersIn/2): a transient port failure on one method's source
            %% must not abort the whole ffiSitesFor: walk. The log gives
            %% systemic-failure visibility.
            log_compiler_diagnostics(Diagnostics, 'ffiSitesIn:module:function:arity:'),
            []
    end.

%% A name argument that is an atom, a bare binary or a tagged `String`, as a
%% binary; anything else raises the `type_error` for `Selector` with `Message`.
-spec name_arg(term(), atom(), binary()) -> binary().
name_arg(Name, _Selector, _Message) when is_atom(Name) ->
    to_binary(Name);
name_arg(Name, Selector, Message) ->
    beamtalk_text:unwrap_or_raise_message(Name, 'Beamtalk', Selector, Message).

%% Delegates to the canonical `beamtalk_text:to_binary/1` rather than
%% hand-rolling an atom/binary-only copy that would raise `function_clause`
%% on a list input.
-spec to_binary(term()) -> binary().
to_binary(Name) -> beamtalk_text:to_binary(Name).

%%% ============================================================================
%%% Internal method implementations
%%% ============================================================================

-doc """
Log compiler-port diagnostics at the appropriate OTP logger level.

Called when `beamtalk_compiler' returns `{error, Diagnostics}' from a source-
analysis call (find_senders_in_source, find_references_to_in_source, etc.).

Uses `?LOG_ERROR' if the diagnostics indicate port unavailability (messages
containing "not available" or "timed out"), `?LOG_WARNING' otherwise (e.g. a
parse failure on a specific method's source).

Includes `domain => [beamtalk, stdlib]' metadata on every log call per project
convention (AGENTS.md).
""".
-spec log_compiler_diagnostics([map()], atom()) -> ok.
log_compiler_diagnostics(Diagnostics, Selector) ->
    IsPortUnavailable = lists:any(
        fun(D) ->
            Msg = maps:get(message, D, <<>>),
            %% Lowercase before matching so capitalised variants (e.g. "Timed out")
            %% are still classified as port-unavailability (error, not warning).
            %% BT-4173: decoded diagnostics may carry tagged Strings.
            MsgLc =
                case Msg of
                    {beamtalk_string, MsgBin} -> string:lowercase(MsgBin);
                    RawBin when is_binary(RawBin) -> string:lowercase(RawBin);
                    _ -> <<>>
                end,
            binary:match(MsgLc, <<"not available">>) =/= nomatch orelse
                binary:match(MsgLc, <<"timed out">>) =/= nomatch
        end,
        Diagnostics
    ),
    %% Include a short summary in the message body itself: in text log mode the
    %% handler template renders only `msg`, so the full `diagnostics` payload in
    %% metadata is invisible there (it only shows up in structured/JSON logs).
    Summary = summarise_diagnostics(Diagnostics),
    Meta = #{selector => Selector, diagnostics => Diagnostics},
    case IsPortUnavailable of
        true ->
            ?LOG_ERROR(
                "Compiler port unavailable in ~p: ~ts — returning [] (per-method fault-tolerance preserved)",
                [Selector, Summary],
                Meta#{domain => [beamtalk, stdlib]}
            );
        false ->
            ?LOG_WARNING(
                "Compiler port returned diagnostics in ~p: ~ts — returning [] (per-method fault-tolerance preserved)",
                [Selector, Summary],
                Meta#{domain => [beamtalk, stdlib]}
            )
    end.

-doc "Build a short human-readable summary of compiler diagnostics for a log message body.".
-spec summarise_diagnostics([map()]) -> binary().
summarise_diagnostics([]) ->
    <<"(no diagnostics)">>;
summarise_diagnostics([First | Rest]) ->
    MsgBin = diagnostic_message(First),
    case Rest of
        [] -> MsgBin;
        _ -> iolist_to_binary([MsgBin, " (+", integer_to_binary(length(Rest)), " more)"])
    end.

-doc "Extract a diagnostic's `message` as a binary, falling back to a printed term.".
-spec diagnostic_message(map()) -> binary().
diagnostic_message(D) ->
    case maps:get(message, D, <<"(no message)">>) of
        Msg when is_binary(Msg) -> Msg;
        Other -> beamtalk_error:chars_to_binary(io_lib:format("~tp", [Other]))
    end.

-doc "Format Erlang module help via beamtalk_erlang_help (dynamic call).".
-spec handle_erlang_help(binary() | beamtalk_string:t()) -> binary().
handle_erlang_help(ModuleArg) ->
    ModuleBin = beamtalk_text:unwrap_or_raise_message(
        ModuleArg,
        'Beamtalk',
        'erlangHelp:',
        <<"erlangHelp: expects a binary module name">>
    ),
    case beamtalk_text:to_existing_atom(ModuleBin) of
        {ok, Module} ->
            case beamtalk_erlang_help:format_module_help(Module) of
                {ok, Text} ->
                    Text;
                {error, not_found} ->
                    Err = beamtalk_error:new(not_found, 'Beamtalk'),
                    Err1 = beamtalk_error:with_message(
                        Err,
                        iolist_to_binary([<<"Erlang module '">>, ModuleBin, <<"' not found">>])
                    ),
                    Err2 = beamtalk_error:with_hint(
                        Err1,
                        <<"Check the module name and ensure it is available on the code path.">>
                    ),
                    beamtalk_error:raise(Err2)
            end;
        error ->
            Err = beamtalk_error:new(not_found, 'Beamtalk'),
            Err1 = beamtalk_error:with_message(
                Err,
                iolist_to_binary([<<"Erlang module '">>, ModuleBin, <<"' not found">>])
            ),
            Err2 = beamtalk_error:with_hint(
                Err1,
                <<"Check the module name and ensure it is available on the code path.">>
            ),
            beamtalk_error:raise(Err2)
    end.

-doc "Format Erlang function help via beamtalk_erlang_help (dynamic call).".
-spec handle_erlang_help(binary() | beamtalk_string:t(), atom() | binary()) -> binary().
handle_erlang_help(ModuleArg, SelectorArg) ->
    Message = <<"erlangHelp:selector: expects a binary module name and atom/binary function name">>,
    ModuleBin = beamtalk_text:unwrap_or_raise_message(
        ModuleArg, 'Beamtalk', 'erlangHelp:selector:', Message
    ),
    %% The function name admits an atom or a bare binary, but not a tagged
    %% `String` (kept as before this refactor).
    (is_atom(SelectorArg) orelse is_binary(SelectorArg)) orelse
        beamtalk_error:raise_type_error_message('Beamtalk', 'erlangHelp:selector:', Message),
    FunctionBin = to_binary(SelectorArg),
    case beamtalk_text:to_existing_atom(ModuleBin) of
        {ok, Module} ->
            case beamtalk_erlang_help:format_function_help(Module, FunctionBin) of
                {ok, Text} ->
                    Text;
                {error, not_found} ->
                    Err = beamtalk_error:new(not_found, 'Beamtalk'),
                    Err1 = beamtalk_error:with_message(
                        Err,
                        iolist_to_binary([ModuleBin, <<":">>, FunctionBin, <<" not found">>])
                    ),
                    Err2 = beamtalk_error:with_hint(
                        Err1,
                        iolist_to_binary([
                            <<"Use Beamtalk erlangHelp: \"">>,
                            ModuleBin,
                            <<"\" to see available functions.">>
                        ])
                    ),
                    beamtalk_error:raise(Err2)
            end;
        error ->
            Err = beamtalk_error:new(not_found, 'Beamtalk'),
            Err1 = beamtalk_error:with_message(
                Err,
                iolist_to_binary([<<"Erlang module '">>, ModuleBin, <<"' not found">>])
            ),
            Err2 = beamtalk_error:with_hint(
                Err1,
                <<"Check the module name and ensure it is available on the code path.">>
            ),
            beamtalk_error:raise(Err2)
    end.

-doc "Look up a class by name and return a wrapped class object or nil.".
-spec handle_class_named(binary() | atom() | term()) ->
    beamtalk_object() | 'nil' | {error, #beamtalk_error{}}.
handle_class_named(ClassName) when is_binary(ClassName) ->
    case beamtalk_text:to_existing_atom(ClassName) of
        {ok, ClassAtom} ->
            handle_class_named(ClassAtom);
        %% The full tag atom is not interned. It may still be a metaclass tag
        %% (`<<"Foo class">>`) whose base class is live — decode on the binary
        %% so resolution does not depend on the tag atom's interning history.
        error ->
            resolve_metaclass_tag(ClassName)
    end;
handle_class_named(ClassName) when is_atom(ClassName) ->
    case beamtalk_class_registry:ensure_class(ClassName) of
        undefined ->
            resolve_metaclass_tag(ClassName);
        Pid when is_pid(Pid) ->
            class_object_for_pid(ClassName, Pid)
    end;
handle_class_named(_ClassName) ->
    {error,
        beamtalk_error:new(
            type_error,
            'Beamtalk',
            'classNamed:',
            <<"classNamed: expects an atom or binary class name">>
        )}.

-doc """
Build the class object tuple for a resolved class `Pid`, tolerating a class
object process that is transiently unavailable.

`beamtalk_object_class:module_name/1` is a `gen_server:call` to the class
object process. A race between `whereis_class/1` handing back a live pid and
this call — the process restarting, or a busy scheduler under a heavy parallel
test load — can make the call exit with `noproc` / `timeout`, and a class
removed while the call is in flight makes it exit `normal` / `shutdown`
(BT-4095). We treat each as
"not currently resolvable" and return `nil` instead of letting the raw `exit`
surface to the caller as an `erlang_exit` error. This mirrors the
noproc/timeout guard already in `handle_help/1`, and in particular keeps batch
callers such as `SystemNavigation classesInPackage:` — which resolves *every*
class in a package via `findClass:` — from crashing the whole query on a
single transiently-unavailable class (nil results are filtered out by the
caller, consistent with the "stale entries dropped silently" miss policy).

Caveat: this is reachable from inside an ADR 0109 foreign-process block
(directly, or via the unrestricted `Erlang <module>` FFI gateway), so it
calls `module_name_safe/1` rather than an unsafe `gen_server:call`-based
precheck. That means the `noproc`/`timeout` catches above cannot detect a
class process killed via an untrappable `kill` signal before `terminate/2`
ran — see `beamtalk_object_class:module_name_safe/1`'s doc for the full
explanation.
""".
-spec class_object_for_pid(atom(), pid()) -> beamtalk_class_object:class_object() | 'nil'.
class_object_for_pid(ClassName, Pid) ->
    try beamtalk_object_class:module_name_safe(Pid) of
        _ModuleName ->
            beamtalk_class_object:new(ClassName, Pid)
    catch
        exit:{noproc, _} -> nil;
        exit:{timeout, _} -> nil;
        %% BT-4095: the class process exited (removed, `normal` / `shutdown`)
        %% while serving the `module_name` call.
        exit:{normal, {gen_server, call, _}} -> nil;
        exit:{shutdown, {gen_server, call, _}} -> nil;
        exit:{{shutdown, _}, {gen_server, call, _}} -> nil
    end.

-doc """
Resolve a metaclass display name (`'Foo class'`, as a user writes it to
`findClass:`/`classNamed:`) to the `Foo class` metaclass object, or nil when the
name is not a metaclass name or names no live class.

`whereis_class/1` has no entry for that name, so `findClass:`/`classNamed:` would
otherwise return nil for it. The name is decoded by
`beamtalk_class_registry:class_side_key_parse/1`, the one reader of the display
convention, the base class is resolved, and its metaclass object is returned
(`beamtalk_class_object:new_meta/2`, structurally identical to
`beamtalk_behaviour_intrinsics:classClass/1`, ADR 0036, so `==` against
`Foo class` holds).

Accepts an atom or binary. A binary is parsed without interning the full
`'Foo class'` atom.
""".
-spec resolve_metaclass_tag(atom() | binary()) -> beamtalk_class_object:metaclass_object() | 'nil'.
resolve_metaclass_tag(Tag) ->
    case beamtalk_class_registry:class_side_key_parse(Tag) of
        {BaseClass, true} ->
            case beamtalk_class_registry:ensure_class(BaseClass) of
                undefined -> nil;
                Pid when is_pid(Pid) -> beamtalk_class_object:new_meta(BaseClass, Pid)
            end;
        _ ->
            nil
    end.

-doc "Format class documentation for help:.".
-spec handle_help(term()) -> binary() | {error, #beamtalk_error{}}.
%% BT-6184: `Beamtalk help: Counter class` receives the metaclass object, and
%% answers the class-side protocol (`:help Counter class`).
handle_help({?BT_METACLASS_OBJECT_TAG, ClassName, _Pid}) when is_atom(ClassName) ->
    case beamtalk_class_registry:ensure_class(ClassName) of
        undefined ->
            {error, make_class_not_found_error(ClassName)};
        ClassPid ->
            try
                format_class_side_help(ClassName, ClassPid)
            catch
                exit:{noproc, _} -> {error, make_class_not_found_error(ClassName)};
                exit:{timeout, _} -> {error, make_class_not_found_error(ClassName)}
            end
    end;
handle_help(ClassArg) ->
    case resolve_class_name(ClassArg) of
        {error, Err} ->
            {error, Err};
        {ok, ClassName} ->
            case beamtalk_class_registry:ensure_class(ClassName) of
                undefined ->
                    {error, make_class_not_found_error(ClassName)};
                ClassPid ->
                    try
                        format_class_help(ClassName, ClassPid)
                    catch
                        exit:{noproc, _} -> {error, make_class_not_found_error(ClassName)};
                        exit:{timeout, _} -> {error, make_class_not_found_error(ClassName)}
                    end
            end
    end.

-doc """
Format method documentation for help:selector:.

Walks both the instance-side and class-side method tables, mirroring
the deprecated `docs` op's behaviour so `:help ClassName <classSideMethod>`
keeps working after that op was removed. The lookup order is:

  1. Metaclass — answered from the hardcoded metaclass method dictionary.
  2. Instance-side method (via beamtalk_method_resolver:resolve/2).
  3. Class-side method (via {class_method, Selector} on the class object).
  4. Class protocol fallback (resolve/2 against the `Class` class).

If none match, returns method_not_found.
""".
-spec handle_help_selector(term(), atom()) -> binary() | {error, #beamtalk_error{}}.
%% BT-6184: `Beamtalk help: Counter class selector: #sel` — class side only, so
%% an instance method of the same name is never reported for `Counter class`.
handle_help_selector({?BT_METACLASS_OBJECT_TAG, ClassName, _Pid}, SelectorArg) when
    is_atom(ClassName)
->
    case beamtalk_class_registry:ensure_class(ClassName) of
        undefined ->
            {error, make_class_not_found_error(ClassName)};
        ClassPid ->
            case ensure_atom(SelectorArg) of
                {error, Err} ->
                    {error, Err};
                SelectorAtom ->
                    try
                        resolve_class_side_help_method(ClassName, ClassPid, SelectorAtom)
                    catch
                        exit:{noproc, _} -> {error, make_class_not_found_error(ClassName)};
                        exit:{timeout, _} -> {error, make_class_not_found_error(ClassName)}
                    end
            end
    end;
handle_help_selector(ClassArg, SelectorArg) ->
    case resolve_class_name(ClassArg) of
        {error, Err} ->
            {error, Err};
        {ok, 'Metaclass'} ->
            %% Normalise via ensure_atom/1 so a binary selector becomes an
            %% atom before the not_found error path interpolates it.
            case ensure_atom(SelectorArg) of
                {error, Err} ->
                    {error, Err};
                SelectorAtom ->
                    handle_metaclass_help_selector(SelectorAtom)
            end;
        {ok, ClassName} ->
            case beamtalk_class_registry:ensure_class(ClassName) of
                undefined ->
                    {error, make_class_not_found_error(ClassName)};
                ClassPid ->
                    case ensure_atom(SelectorArg) of
                        {error, Err} ->
                            {error, Err};
                        SelectorAtom ->
                            try
                                resolve_help_method(ClassName, ClassPid, SelectorAtom)
                            catch
                                exit:{noproc, _} ->
                                    {error, make_class_not_found_error(ClassName)};
                                exit:{timeout, _} ->
                                    {error, make_class_not_found_error(ClassName)}
                            end
                    end
            end
    end.

%% Walk instance side first, then class side, then Class protocol.
-spec resolve_help_method(atom(), pid(), atom()) -> binary() | {error, #beamtalk_error{}}.
resolve_help_method(ClassName, ClassPid, SelectorAtom) ->
    case beamtalk_method_resolver:resolve(ClassPid, SelectorAtom) of
        MethodObj when is_map(MethodObj) ->
            DefiningClass = find_defining_class(ClassPid, SelectorAtom),
            format_method_help(ClassName, SelectorAtom, DefiningClass, MethodObj);
        nil ->
            resolve_class_side_help_method(ClassName, ClassPid, SelectorAtom)
    end.

%% Class-side table first, then the `Class` protocol (the class object's own
%% methods — e.g. `name`, `superclass`). Shared by the instance-first walk above
%% and by `Counter class selector:` (BT-6184).
-spec resolve_class_side_help_method(atom(), pid(), atom()) ->
    binary() | {error, #beamtalk_error{}}.
resolve_class_side_help_method(ClassName, ClassPid, SelectorAtom) ->
    case beamtalk_object_class_read:compiled_method_safe(ClassPid, class, SelectorAtom) of
        ClassMethodObj when is_map(ClassMethodObj) ->
            DefiningClass = find_defining_class_method(ClassPid, SelectorAtom),
            format_method_help(ClassName, SelectorAtom, DefiningClass, ClassMethodObj);
        nil ->
            case beamtalk_class_registry:whereis_class('Class') of
                undefined ->
                    {error, make_method_not_found_error(ClassName, SelectorAtom)};
                _ ->
                    case beamtalk_method_resolver:resolve('Class', SelectorAtom) of
                        ProtoObj when is_map(ProtoObj) ->
                            format_method_help(ClassName, SelectorAtom, 'Class', ProtoObj);
                        nil ->
                            {error, make_method_not_found_error(ClassName, SelectorAtom)}
                    end
            end
    end.

%% Walk the class hierarchy looking at *class-side* method tables
%% so the help header attributes the method to the class that actually
%% defines it (mirrors find_defining_class/2 for the instance side).
%% Delegates to beamtalk_hierarchy_docs:find_defining_class_method/2,
%% the implementation shared with beamtalk_repl_docs.
-spec find_defining_class_method(pid(), atom()) -> atom().
find_defining_class_method(ClassPid, Selector) ->
    beamtalk_hierarchy_docs:find_defining_class_method(ClassPid, Selector).

%% Hardcoded Metaclass method docs. metaclass_method_doc/1 itself is shared
%% with beamtalk_repl_docs via beamtalk_hierarchy_docs.
%% Caller must normalise SelectorArg via ensure_atom/1 first so a binary
%% selector cannot reach this path; that keeps make_method_not_found_error
%% unable to crash on a binary input.
-spec handle_metaclass_help_selector(atom()) ->
    binary() | {error, #beamtalk_error{}}.
handle_metaclass_help_selector(SelectorAtom) ->
    SelectorBin = atom_to_binary(SelectorAtom, utf8),
    case beamtalk_hierarchy_docs:metaclass_method_doc(SelectorBin) of
        {ok, Doc} ->
            iolist_to_binary([
                <<"== Metaclass >> ">>,
                SelectorBin,
                <<" ==">>,
                <<"\n  ">>,
                SelectorBin,
                <<"\n\n">>,
                Doc
            ]);
        not_found ->
            {error, make_method_not_found_error('Metaclass', SelectorAtom)}
    end.

-doc "Resolve a class argument to an atom class name.".
-spec resolve_class_name(term()) -> {ok, atom()} | {error, #beamtalk_error{}}.
resolve_class_name({?BT_CLASS_OBJECT_TAG, _Name, ClassPid}) when is_pid(ClassPid) ->
    %% BT-3832: deliberately the blocking `class_name/1`, not `class_name_safe/1`
    %% -- the `noproc`/`timeout` exits it raises are how this reports a dead or
    %% unresponsive class below, and `class_name_safe/1`'s retained reverse
    %% index would resolve a stale name for a killed class instead.
    try
        Name = beamtalk_object_class:class_name(ClassPid),
        {ok, Name}
    catch
        exit:{noproc, _} ->
            Error0 = beamtalk_error:new(class_not_found, 'Beamtalk'),
            {error, beamtalk_error:with_message(Error0, <<"Class process no longer alive">>)};
        exit:{timeout, _} ->
            Error0 = beamtalk_error:new(class_not_found, 'Beamtalk'),
            {error, beamtalk_error:with_message(Error0, <<"Class process not responding">>)}
    end;
resolve_class_name(Name) when is_atom(Name) ->
    {ok, Name};
resolve_class_name({beamtalk_string, Name}) when is_binary(Name) ->
    %% BT-4173: a String class name arrives tagged — unwrap to bytes.
    resolve_class_name(Name);
resolve_class_name(Name) when is_binary(Name) ->
    case beamtalk_text:to_existing_atom(Name) of
        {ok, _} = Ok -> Ok;
        error -> {error, make_class_not_found_error(Name)}
    end;
resolve_class_name(_Other) ->
    Error0 = beamtalk_error:new(type_error, 'Beamtalk'),
    {error, beamtalk_error:with_message(Error0, <<"Expected a class or symbol argument">>)}.

-doc "Ensure a selector argument is an existing atom.".
-spec ensure_atom(atom() | binary()) -> atom() | {error, #beamtalk_error{}}.
ensure_atom(A) when is_atom(A) -> A;
%% BT-4173: a String selector arrives tagged — unwrap to bytes.
ensure_atom({beamtalk_string, B}) when is_binary(B) -> ensure_atom(B);
ensure_atom(B) when is_binary(B) ->
    case beamtalk_text:to_existing_atom(B) of
        {ok, Atom} ->
            Atom;
        error ->
            Err0 = beamtalk_error:new(type_error, 'Beamtalk'),
            Err1 = beamtalk_error:with_selector(Err0, 'help:selector:'),
            {error,
                beamtalk_error:with_message(
                    Err1,
                    iolist_to_binary([<<"Unknown selector: ">>, B])
                )}
    end.

-doc "Format class-level help output.".
-spec format_class_help(atom(), pid()) -> binary().
format_class_help(ClassName, ClassPid) ->
    Superclass = beamtalk_object_class_read:superclass_safe(ClassPid),
    IsSealed = beamtalk_object_class:is_sealed(ClassPid),
    IsAbstract = beamtalk_object_class:is_abstract(ClassPid),
    ModuleDoc =
        case beamtalk_object_class_read:class_doc_safe(ClassPid) of
            none -> none;
            %% BT-4173: `doc: nil` stores the atom `nil`; unset is `none`.
            nil -> none;
            %% Class docs arrive tagged — unwrap for rendering.
            {beamtalk_string, TaggedDoc} when is_binary(TaggedDoc) -> TaggedDoc;
            Doc when is_binary(Doc) -> Doc
        end,

    Flattened = collect_flattened_methods(ClassName, ClassPid),

    {Own, Inherited} = maps:fold(
        fun(Selector, {DefClass, MethodInfo}, {OwnAcc, InhAcc}) ->
            case DefClass of
                ClassName ->
                    MethodSealed = maps:get(is_sealed, MethodInfo, false),
                    {[{Selector, MethodSealed} | OwnAcc], InhAcc};
                _ ->
                    {OwnAcc, [{Selector, DefClass} | InhAcc]}
            end
        end,
        {[], []},
        Flattened
    ),

    OwnSelectors = lists:sort([S || {S, _} <- Own]),
    SealedMap = maps:from_list(Own),
    OwnDocs = lists:map(
        fun(Sel) ->
            {Sig, _Doc} = get_method_sig(ClassPid, Sel),
            IsSealedMethod = maps:get(Sel, SealedMap, false),
            {Sel, Sig, IsSealedMethod}
        end,
        OwnSelectors
    ),
    %% Skip the source-file read + compiler-port round trip entirely when
    %% there is nothing to render either way (a class with no own instance
    %% methods, e.g. a pure factory whose only own methods are class-side) —
    %% `OwnMethodsPart` below renders `<<>>` for `OwnDocs =:= []` regardless
    %% of `OwnCategories`, so computing it would be pure waste.
    OwnCategories =
        case OwnDocs of
            [] -> undefined;
            _ -> own_method_categories(ClassName, ClassPid, SealedMap)
        end,

    InheritedGrouped = group_by_class(lists:sort(Inherited)),

    NameBin = atom_to_binary(ClassName, utf8),
    Header =
        case Superclass of
            none ->
                iolist_to_binary([<<"== ">>, NameBin, <<" ==">>]);
            Super ->
                iolist_to_binary([
                    <<"== ">>, NameBin, <<" < ">>, atom_to_binary(Super, utf8), <<" ==">>
                ])
        end,

    ModifierPart =
        case {IsSealed, IsAbstract} of
            {true, true} -> <<"\n[sealed] [abstract]">>;
            {true, false} -> <<"\n[sealed]">>;
            {false, true} -> <<"\n[abstract]">>;
            {false, false} -> <<>>
        end,

    DocPart =
        case ModuleDoc of
            none -> <<>>;
            Text -> iolist_to_binary([<<"\n">>, Text])
        end,

    OwnMethodsPart = render_own_methods_part(OwnDocs, OwnCategories),

    InheritedParts = render_inherited_parts(<<"Inherited from ">>, InheritedGrouped),

    %% BT-4166: class-side methods. Own class methods render with their full
    %% signature (the only way to learn e.g. `Binary fromBytes:`'s parameter
    %% type without a compile error); inherited ones are summarised per
    %% defining class, mirroring the instance side above.
    {OwnClassDocs, InheritedClassGrouped} = class_side_methods(ClassName, ClassPid),
    OwnClassMethodsPart = render_own_class_methods_part(OwnClassDocs),
    InheritedClassParts = render_inherited_parts(
        <<"Inherited class methods from ">>, InheritedClassGrouped
    ),

    HintPart = <<"\nUse Beamtalk help: ClassName selector: #method for method details.">>,

    AllParts =
        [Header, ModifierPart, DocPart, OwnMethodsPart, OwnClassMethodsPart] ++
            InheritedParts ++ InheritedClassParts ++ [HintPart],
    iolist_to_binary(
        lists:filter(
            fun
                (<<>>) -> false;
                (_) -> true
            end,
            lists:flatten(AllParts)
        )
    ).

-doc """
Class-side protocol help (`:help Counter class`, BT-6184): a `== Counter class ==`
header, then the own class methods with signatures and the inherited ones
summarised per defining class — the same sections `format_class_help/2` ends
with, so the two never disagree.
""".
-spec format_class_side_help(atom(), pid()) -> binary().
format_class_side_help(ClassName, ClassPid) ->
    NameBin = atom_to_binary(ClassName, utf8),
    {OwnClassDocs, InheritedClassGrouped} = class_side_methods(ClassName, ClassPid),
    Parts =
        [iolist_to_binary([<<"== ">>, NameBin, <<" class ==">>])] ++
            [render_own_class_methods_part(OwnClassDocs)] ++
            render_inherited_parts(<<"Inherited class methods from ">>, InheritedClassGrouped) ++
            [
                iolist_to_binary([
                    <<"\nUse Beamtalk help: ">>,
                    NameBin,
                    <<" class selector: #method for method details.">>
                ])
            ],
    iolist_to_binary([P || P <- Parts, P =/= <<>>]).

-doc """
Collect the class-side methods for `format_class_help/2`.

Returns `{OwnDocs, InheritedGrouped}`: `OwnDocs` is `[{Selector, Sig,
Sealed}]` for the class methods `ClassName` itself defines (sorted by
selector), with `Sig` the method's `__signature__` (falling back to the bare
selector); `InheritedGrouped` is the class methods inherited from ancestors,
grouped by defining class via `group_by_class/1`. The hierarchy walk is the
one `beamtalk_repl_docs` (`:h ClassName class`) and the `inherited-methods`
ws op share (`beamtalk_hierarchy_docs:collect_flattened_class_methods/2`).
""".
-spec class_side_methods(atom(), pid()) ->
    {[{atom(), binary(), boolean()}], [{atom(), [atom()]}]}.
class_side_methods(ClassName, ClassPid) ->
    Flat = beamtalk_hierarchy_docs:collect_flattened_class_methods(ClassName, ClassPid),
    {Own, Inherited} = maps:fold(
        fun
            (Sel, ClassName0, {OwnAcc, InhAcc}) when ClassName0 =:= ClassName ->
                {[Sel | OwnAcc], InhAcc};
            (Sel, DefClass, {OwnAcc, InhAcc}) ->
                {OwnAcc, [{Sel, DefClass} | InhAcc]}
        end,
        {[], []},
        Flat
    ),
    OwnDocs = [class_method_sig(ClassPid, Sel) || Sel <- lists:sort(Own)],
    {OwnDocs, group_by_class(lists:sort(Inherited))}.

-doc """
Signature line data for one class-side method: `{Selector, Sig, Sealed}`.
`Sig` is the method's compiled `__signature__` (e.g. `fromBytes: bytes ::
List(Integer) -> Binary`), or the bare selector when it carries none.
""".
-spec class_method_sig(pid(), atom()) -> {atom(), binary(), boolean()}.
class_method_sig(ClassPid, Selector) ->
    SelBin = atom_to_binary(Selector, utf8),
    case beamtalk_object_class_read:compiled_method_safe(ClassPid, class, Selector) of
        MethodObj when is_map(MethodObj) ->
            Sig =
                case maps:get('__signature__', MethodObj, nil) of
                    %% BT-4173: signatures arrive tagged — unwrap for rendering.
                    {beamtalk_string, TaggedSig} when is_binary(TaggedSig) -> TaggedSig;
                    SigBin when is_binary(SigBin) -> SigBin;
                    _ -> SelBin
                end,
            Sealed =
                case maps:get('__method_info__', MethodObj, #{}) of
                    Info when is_map(Info) -> maps:get(is_sealed, Info, false);
                    _ -> false
                end,
            {Selector, Sig, Sealed};
        _ ->
            {Selector, SelBin, false}
    end.

-doc """
Render `format_class_help/2`'s `Class methods:` section — one indented
signature line per own class method, `<<>>` when there are none.
""".
-spec render_own_class_methods_part([{atom(), binary(), boolean()}]) -> binary().
render_own_class_methods_part([]) ->
    <<>>;
render_own_class_methods_part(OwnClassDocs) ->
    Lines = [
        iolist_to_binary([<<"  ">>, method_sig_line(Sig, Sealed)])
     || {_Sel, Sig, Sealed} <- OwnClassDocs
    ],
    iolist_to_binary([<<"\nClass methods:\n">>, lists:join(<<"\n">>, Lines)]).

-doc """
Render one summary line per `{FromClass, Selectors}` group, prefixed by
`Label` (`Inherited from ` / `Inherited class methods from `). Up to five
selectors are listed in full; beyond that the first three plus a count.
""".
-spec render_inherited_parts(binary(), [{atom(), [atom()]}]) -> [binary()].
render_inherited_parts(Label, Grouped) ->
    lists:map(
        fun({FromClass, Selectors}) ->
            Count = length(Selectors),
            Summary =
                case Count =< 5 of
                    true ->
                        lists:join(<<", ">>, [atom_to_binary(S, utf8) || S <- Selectors]);
                    false ->
                        {First3, _} = lists:split(3, Selectors),
                        Remaining = Count - 3,
                        iolist_to_binary([
                            lists:join(<<", ">>, [atom_to_binary(S, utf8) || S <- First3]),
                            <<", ... (">>,
                            integer_to_binary(Remaining),
                            <<" more)">>
                        ])
                end,
            iolist_to_binary([
                <<"\n">>,
                Label,
                atom_to_binary(FromClass, utf8),
                <<" (">>,
                integer_to_binary(Count),
                <<" methods): ">>,
                Summary
            ])
        end,
        Grouped
    ).

-doc "Format method-level help output.".
-spec format_method_help(atom(), atom(), atom(), map()) -> binary().
format_method_help(ClassName, SelectorAtom, DefiningClass, MethodObj) ->
    SelectorBin = atom_to_binary(SelectorAtom, utf8),
    NameBin = atom_to_binary(ClassName, utf8),

    Header = iolist_to_binary([<<"== ">>, NameBin, <<" >> ">>, SelectorBin, <<" ==">>]),

    IsSealed =
        case maps:get('__method_info__', MethodObj, #{}) of
            MethodInfo when is_map(MethodInfo) ->
                maps:get(is_sealed, MethodInfo, false);
            _ ->
                false
        end,

    SealedLine =
        case IsSealed of
            true -> <<"\n[sealed]">>;
            false -> <<>>
        end,

    InheritedPart =
        case DefiningClass of
            ClassName ->
                <<>>;
            _ ->
                iolist_to_binary([
                    <<"\n(inherited from ">>, atom_to_binary(DefiningClass, utf8), <<")">>
                ])
        end,

    Signature =
        case maps:get('__signature__', MethodObj, nil) of
            nil -> SelectorBin;
            %% BT-4173: signatures/docs arrive tagged — unwrap for rendering.
            {beamtalk_string, TaggedSig} when is_binary(TaggedSig) -> TaggedSig;
            SigBin when is_binary(SigBin) -> SigBin
        end,

    SignatureLine = iolist_to_binary([<<"\n  ">>, Signature]),

    DocPart =
        case maps:get('__doc__', MethodObj, nil) of
            nil ->
                <<>>;
            {beamtalk_string, TaggedDoc} when is_binary(TaggedDoc) ->
                iolist_to_binary([<<"\n\n">>, TaggedDoc]);
            DocBin when is_binary(DocBin) -> iolist_to_binary([<<"\n\n">>, DocBin])
        end,

    iolist_to_binary([Header, SealedLine, InheritedPart, SignatureLine, DocPart]).

-doc """
Compute source-divider method categories for `ClassName''s own
(non-inherited) instance methods, or `undefined' when no such grouping is
available or safely usable.

Returns `undefined' when: `ClassPid''s module carries no `beamtalk_source'
attribute (a purely runtime-loaded class — `format_class_help/2' then
renders exactly as it did before this function existed); the on-disk file
can't be read; the compiler port can't parse/find the class in it
(stale/renamed source); the class's source has no `// === Name ===' dividers
at all (nothing to group by — the flat, alphabetical rendering is the
correct output here: a class with no dividers is unaffected); or the whole
resulting grouping (after `validated_own_categories/2''s
partial-trust reconciliation, see its doc) collapses to a single implicit
unnamed bucket covering every own selector — which renders identically to
the flat listing anyway, so there is no point in a lone "(uncategorized)"
header.

Otherwise returns `[{Name :: binary() | undefined, [atom()]}]` — every
instance-side selector from `SealedMap`, grouped and ordered exactly as
`beamtalk_core::source_analysis::categorize_methods' would (source order,
`undefined' name for the implicit leading category of methods before the
first divider), **plus** any live selector `SealedMap' has that the
on-disk categories never mentioned — a `Value subclass:`'s
compiler-generated slot accessors, an in-file standalone `ClassName >>
selector' method, or an unflushed `>>' patch's added method —
folded into that leading unnamed bucket (or a synthesized trailing one) so
a live method is never silently hidden.
""".
-spec own_method_categories(atom(), pid(), map()) ->
    undefined | [{binary() | undefined, [atom()]}].
own_method_categories(ClassName, ClassPid, SealedMap) ->
    try
        ModName = beamtalk_object_class:module_name_safe(ClassPid),
        case beamtalk_reflection:source_file_from_module(ModName) of
            nil ->
                undefined;
            SourceFile when is_binary(SourceFile) ->
                case file:read_file(SourceFile) of
                    {ok, SourceBin} ->
                        NameBin = atom_to_binary(ClassName, utf8),
                        case beamtalk_compiler:categorize_methods(SourceBin, NameBin) of
                            {ok, Categories} ->
                                validated_own_categories(Categories, SealedMap);
                            {error, _Reason, _Message} ->
                                undefined
                        end;
                    {error, _} ->
                        undefined
                end
        end
    catch
        _:_ -> undefined
    end.

%% Partial-trust reconciliation between the on-disk categorized
%% selectors and the live `SealedMap`. Filters the raw compiler-port
%% `Categories` shape to instance-side methods, converts each selector to
%% its atom, and — the safety property that matters — keeps a
%% category-mentioned selector only when it is actually a key of
%% `SealedMap`; a selector the live image doesn't have (e.g. a brand-new
%% `>>` patch method not yet flushed/reloaded) is silently dropped rather
%% than ever being invented into the rendered output. Category buckets left
%% empty after that filtering (all class-side, or entirely unflushed) are
%% dropped.
%%
%% Any `SealedMap` key that no category ends up covering — a `Value
%% subclass:`'s compiler-generated slot accessors, an in-file standalone
%% `ClassName >> selector` method (neither has a method
%% declaration in the AST `categorize_methods_in_source` walks), or an
%% unflushed `>>` patch that *replaced* a method's source without adding a
%% new selector — is folded into the leading unnamed bucket when one
%% exists, else appended as a synthesized trailing unnamed bucket, via
%% `fold_uncovered/2`. This is what lets a `Value subclass:` or a class with
%% standalone methods still group everything the source *does*
%% categorize instead of falling back to an all-or-nothing rendering.
%%
%% Finally, a single, unnamed bucket (no dividers found at all, or every
%% own selector ended up uncovered) returns `undefined` so the caller falls
%% back to the identical flat rendering rather than printing a
%% lone "(uncategorized)" header no one asked for.
-spec validated_own_categories([map()], map()) ->
    undefined | [{binary() | undefined, [atom()]}].
validated_own_categories(Categories, SealedMap) ->
    Grouped0 = lists:filtermap(
        fun(Category) ->
            Methods = maps:get(methods, Category, []),
            %% Never invent an entry for a selector the live image doesn't
            %% have — only a selector that is also a `SealedMap` key is kept.
            Selectors = [
                Sel
             || Sel <- instance_selectors(Methods), maps:is_key(Sel, SealedMap)
            ],
            case Selectors of
                [] -> false;
                _ -> {true, {maps:get(name, Category, undefined), Selectors}}
            end
        end,
        Categories
    ),
    Covered = lists:append([Selectors || {_Name, Selectors} <- Grouped0]),
    Uncovered = lists:sort(maps:keys(SealedMap) -- Covered),
    Grouped1 = fold_uncovered(Grouped0, Uncovered),
    case Grouped1 of
        [] -> undefined;
        [{undefined, _OnlyBucket}] -> undefined;
        _ -> Grouped1
    end.

%% Folds selectors present in `SealedMap` but not covered by any category
%% (see `validated_own_categories/2`'s doc) into the grouped-bucket list:
%% appended into the leading bucket when it is already the implicit unnamed
%% one, else appended as a new trailing unnamed bucket. A no-op when there
%% is nothing uncovered.
-spec fold_uncovered([{binary() | undefined, [atom()]}], [atom()]) ->
    [{binary() | undefined, [atom()]}].
fold_uncovered(Grouped, []) ->
    Grouped;
fold_uncovered([{undefined, Selectors} | Rest], Uncovered) ->
    [{undefined, Selectors ++ Uncovered} | Rest];
fold_uncovered(Grouped, Uncovered) ->
    Grouped ++ [{undefined, Uncovered}].

%% Instance-side selectors from one category's raw `methods` list, as
%% atoms, in source order. A selector that isn't a live atom (should be
%% unreachable — every selector came from the class's own compiled method
%% table) is dropped rather than crashing this call; even if it weren't,
%% `validated_own_categories/2`'s `SealedMap`-membership filter would drop
%% it right after, since a selector with no live atom can never be a
%% `SealedMap` key either.
-spec instance_selectors([map()]) -> [atom()].
instance_selectors(Methods) ->
    lists:filtermap(
        fun(Method) ->
            case maps:get(side, Method, undefined) of
                instance ->
                    SelBin = maps:get(selector, Method),
                    case beamtalk_text:to_existing_atom(SelBin) of
                        {ok, Sel} -> {true, Sel};
                        error -> false
                    end;
                _ ->
                    false
            end
        end,
        Methods
    ).

-doc "Render one method's signature line, with an optional `[sealed]' suffix.".
-spec method_sig_line(binary(), boolean()) -> binary().
method_sig_line(Sig, true) ->
    iolist_to_binary([Sig, <<" [sealed]">>]);
method_sig_line(Sig, false) ->
    Sig.

-doc """
Render `format_class_help/2''s `Instance methods:' section.

`OwnDocs' is `[{Selector, Sig, Sealed}]` (own instance methods, sorted
alphabetically). `OwnCategories' is `undefined' (render flat) or
`[{Name :: binary() | undefined, [atom()]}]` from
`own_method_categories/3` (render grouped, source order). Every method
line — flat or grouped — is indented two spaces under the `Instance
methods:` header, matching this repo's documented `:help` output
(`docs/beamtalk-tooling.md`'s `:help` example); split out as its own
function specifically so this indentation contract has a direct eunit test
independent of a live class/compiler-port round trip (see
`beamtalk_interface_tests:render_own_methods_part_*`).
""".
-spec render_own_methods_part(
    [{atom(), binary(), boolean()}],
    undefined
    | [
        {binary() | undefined, [atom()]}
    ]
) -> binary().
render_own_methods_part([], _OwnCategories) ->
    <<>>;
render_own_methods_part(OwnDocs, undefined) ->
    %% No source-backed category grouping available (no on-disk file, no
    %% dividers, or a disk/live-image mismatch) — render exactly as before:
    %% one flat, alphabetical list.
    Lines = [
        iolist_to_binary([<<"  ">>, method_sig_line(Sig, Sealed)])
     || {_Sel, Sig, Sealed} <- OwnDocs
    ],
    iolist_to_binary([<<"\nInstance methods:\n">>, lists:join(<<"\n">>, Lines)]);
render_own_methods_part(OwnDocs, Categories) ->
    %% Grouped by the class's `// === Name ===` source dividers,
    %% in source order — `Categories` is already validated
    %% (own_method_categories/3) to cover exactly `OwnDocs`'s selectors, so
    %% every `maps:get/2` below is total.
    SigOf = maps:from_list([{Sel, {Sig, Sealed}} || {Sel, Sig, Sealed} <- OwnDocs]),
    CategoryParts = lists:map(
        fun({Name, Selectors}) ->
            Header =
                case Name of
                    undefined -> <<"  (uncategorized)">>;
                    _ -> iolist_to_binary([<<"  === ">>, Name, <<" ===">>])
                end,
            MethodLines = [
                begin
                    {Sig, Sealed} = maps:get(Sel, SigOf),
                    iolist_to_binary([<<"  ">>, method_sig_line(Sig, Sealed)])
                end
             || Sel <- Selectors
            ],
            lists:join(<<"\n">>, [Header | MethodLines])
        end,
        Categories
    ),
    iolist_to_binary([<<"\nInstance methods:\n">>, lists:join(<<"\n">>, CategoryParts)]).

-doc "Get method signature from a class pid.".
-spec get_method_sig(pid(), atom()) -> {binary(), binary() | none}.
get_method_sig(ClassPid, Selector) ->
    case beamtalk_object_class_read:compiled_method_safe(ClassPid, instance, Selector) of
        nil ->
            {atom_to_binary(Selector, utf8), none};
        MethodObj when is_map(MethodObj) ->
            Doc =
                case maps:get('__doc__', MethodObj, nil) of
                    nil -> none;
                    %% BT-4173: method docs arrive tagged — unwrap for rendering.
                    {beamtalk_string, TaggedD} when is_binary(TaggedD) -> TaggedD;
                    D when is_binary(D) -> D
                end,
            {atom_to_binary(Selector, utf8), Doc}
    end.

-doc """
Walk the class hierarchy to collect flattened method map.

Delegates to `beamtalk_hierarchy_docs:collect_flattened_methods/2`,
the implementation shared with `beamtalk_repl_docs` (both apps depend on
`beamtalk_runtime`).
""".
-spec collect_flattened_methods(atom(), pid()) -> map().
collect_flattened_methods(ClassName, ClassPid) ->
    beamtalk_hierarchy_docs:collect_flattened_methods(ClassName, ClassPid).

-doc """
Find which class in the hierarchy defines a selector.

Delegates to `beamtalk_hierarchy_docs:find_defining_class/2`.
""".
-spec find_defining_class(pid(), atom()) -> atom().
find_defining_class(ClassPid, Selector) ->
    beamtalk_hierarchy_docs:find_defining_class(ClassPid, Selector).

-doc "Group inherited methods by defining class.".
-spec group_by_class([{atom(), atom()}]) -> [{atom(), [atom()]}].
group_by_class(Methods) ->
    Grouped = lists:foldl(
        fun({Selector, DefClass}, Acc) ->
            Existing = maps:get(DefClass, Acc, []),
            Acc#{DefClass => [Selector | Existing]}
        end,
        #{},
        Methods
    ),
    lists:sort(
        maps:fold(
            fun(Class, Selectors, Acc) ->
                [{Class, lists:sort(Selectors)} | Acc]
            end,
            [],
            Grouped
        )
    ).

-doc "Build a structured error for a class not found.".
-spec make_class_not_found_error(atom() | binary()) -> #beamtalk_error{}.
make_class_not_found_error(ClassName) ->
    NameBin = to_binary(ClassName),
    Err0 = beamtalk_error:new(class_not_found, 'Beamtalk'),
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([<<"Class '">>, NameBin, <<"' not found.">>])
    ),
    beamtalk_error:with_hint(
        Err1,
        <<"Use Beamtalk allClasses for available classes.">>
    ).

-doc "Build a structured error for a method not found.".
-spec make_method_not_found_error(atom(), atom()) -> #beamtalk_error{}.
make_method_not_found_error(ClassName, Selector) ->
    NameBin = atom_to_binary(ClassName, utf8),
    %% Don't hand-roll (and unquote) the DNU message — with_selector/2
    %% already regenerates it via the canonical beamtalk_error:generate_message/3,
    %% which quotes the selector (e.g. "Counter does not understand 'increment'").
    Err0 = beamtalk_error:new(does_not_understand, ClassName),
    Err1 = beamtalk_error:with_selector(Err0, Selector),
    beamtalk_error:with_hint(
        Err1,
        iolist_to_binary([<<"Use Beamtalk help: ">>, NameBin, <<" to see available methods.">>])
    ).
