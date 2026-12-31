%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_exception_handler).

%%% **DDD Context:** Object System Context

-moduledoc """
Exception handling runtime support for Beamtalk.

Provides exception wrapping, class matching, and Exception object field
access. Wraps `#beamtalk_error{}' records as exception hierarchy value
type objects (tagged maps). Called by compiler-generated try/catch code.

Exception objects are value types (tagged maps), not actors.
The `$beamtalk_class' is set based on error kind, or from the
error's class field if it is a user-defined exception subclass:
```
#{
  '$beamtalk_class' => 'MyCustomError',  %% user-defined, or RuntimeError, TypeError, etc.
  error => #beamtalk_error{kind, class, selector, message, hint, details}
}
```

**User-defined error subclasses.** When `signal` or `signal:` is
called on an instance of a user-defined Exception subclass (e.g.,
`Error subclass: MyCustomError`), the class name is preserved in the
`#beamtalk_error.class' field. `wrap/1' and `matches_class_name/2' use
`exception_class/1', which trusts `error.class' only for kinds produced by
signalling (`signal', and the kinds `class_to_kind/1' produces when the class
inherits from the kind's class and `signal_message/3'/`signal_from_class/1'
marked the error `signalled_class', BT-6622). For every other kind `error.class' is the
class the error was raised on (possibly an exception), so `kind_to_class/1'
decides (BT-6598).

The compiler generates inline Core Erlang try/catch for `on:do:` and
`ensure:` (structural intrinsics). This module provides the runtime
helpers called by that generated code: `wrap/1` and `matches_class/2`.
""".
-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").

%% BT-4115: the class-name atom a class-literal send (`Error signal: m`) passes
%% in place of the class object, on the hit path of its caller-safe raise key
%% (BT-4270: only while `static_call_target/4` certifies that the send still
%% resolves to `Exception`'s compiled signal primitive). `nil` is excluded: it is the class-self of a
%% direct-called class method (BT-4029), not a class name, and keeps the
%% generic `Exception` fallback.
-define(IS_CLASS_NAME_ATOM(X), (is_atom(X) andalso X =/= nil)).

-export([
    wrap/1,
    wrap_raw/1,
    wrap_raw/2,
    expired_block/1,
    ensure_wrapped/1,
    ensure_wrapped/2,
    ensure_wrapped/3,
    ensure_wrapped/4,
    reraise/1,
    reraise/3,
    reraise/4,
    raise_site_stacktrace/2,
    capture_stacktrace/1,
    matches_class/2,
    dispatch/3,
    frames/1,
    has_method/1,
    signal/1,
    signal_message/1,
    signal_message/2,
    signal_from_class/1,
    class_signal/1,
    class_signal_message/2,
    class_signal_message_reason/3,
    class_signal_kind/4,
    is_signal/1,
    kind_to_class/1,
    class_to_kind/1,
    classify_kind/1,
    contains_calling_self/1,
    is_exception_class/1,
    start_cause/1,
    bs_fail_value/1
]).
-ifdef(TEST).
-export([bs_fail_hide/2]).
-endif.

%% Small helpers of the caught-raise path (BT-6688).
-compile(
    {inline, [
        is_exception_class/1,
        signal_exception_class/1,
        matches_class_name/2,
        signal_matches/2,
        drop_legacy_stacktrace/1
    ]}
).

-doc """
Map an error kind atom to the appropriate exception class name.

Used by wrap/1 to set `$beamtalk_class` based on the error's kind field.
Falls back to 'Error' for unknown kinds (safe bootstrap default).

NOTE: When adding new error subclasses (e.g., IOError), add a clause here.
is_exception_class/1 and matches_class_name/2 derive hierarchy from the
class system automatically.
""".
-spec kind_to_class(atom()) -> atom().
kind_to_class(does_not_understand) -> 'RuntimeError';
kind_to_class(arity_mismatch) -> 'RuntimeError';
kind_to_class(immutable_value) -> 'RuntimeError';
kind_to_class(runtime_error) -> 'RuntimeError';
kind_to_class(index_out_of_bounds) -> 'RuntimeError';
%% Accessing an element of an empty collection (List/String/Array
%% first/last/at:, Interval first/last, Collection max/min/average).
kind_to_class(empty_collection) -> 'RuntimeError';
%% `empty_queue` is the same condition on Queue, and predates `empty_collection`
%% It kept its own kind for compatibility — callers catch
%% `#empty_queue` — but it classified as bare 'Error' while every other
%% empty-collection access is a 'RuntimeError'. RuntimeError is a subclass of
%% Error, so `on: Error do:` still catches it; `on: RuntimeError do:` now does
%% too, making the family uniform.
kind_to_class(empty_queue) -> 'RuntimeError';
%% A search that completed but matched nothing (`detect:`). Distinct
%% from `empty_collection` — the collection may be full, just of non-matches —
%% and from `key_error`, which names a *key* the receiver was asked for.
kind_to_class(not_found) -> 'RuntimeError';
kind_to_class(class_not_found) -> 'RuntimeError';
kind_to_class(class_unavailable) -> 'RuntimeError';
kind_to_class(no_superclass) -> 'RuntimeError';
kind_to_class(class_already_exists) -> 'RuntimeError';
%% ADR 0112: `Behaviour removeSelector:` on an absent selector —
%% deliberately not `does_not_understand` (the message itself was understood;
%% only its argument had nothing to remove). See beamtalk_behaviour_intrinsics's
%% `selector_not_found_error/2`.
kind_to_class(selector_not_found) -> 'RuntimeError';
kind_to_class(dispatch_error) -> 'RuntimeError';
kind_to_class(callback_failed) -> 'RuntimeError';
%% The other actor, or its node, is gone (BT-7308). A `timeout` belongs here only when
%% nobody answered, which the kind does not say: `exception_class/1` decides it.
kind_to_class(actor_dead) -> 'ConcurrencyError';
kind_to_class(no_such_process) -> 'ConcurrencyError';
kind_to_class(name_not_registered) -> 'ConcurrencyError';
%% BT-3968: `continueWith:` outside the actor's own dispatching callback.
kind_to_class(invalid_continuation) -> 'RuntimeError';
kind_to_class(invalid_defer) -> 'RuntimeError';
%% ADR 0168: a PendingCall made to its own sender, used by another process, or
%% answered by a `^` whose method has returned.
kind_to_class(invalid_pending_call) -> 'RuntimeError';
kind_to_class(internal_error) -> 'RuntimeError';
%% Classified raw-error kinds (bucket A user-input, bucket C resource/env).
%% No dedicated stdlib class exists for these yet, so they live under RuntimeError
%% for catchability (a future KeyError/ResourceError hierarchy can refine this).
kind_to_class(key_error) -> 'RuntimeError';
kind_to_class(pattern_mismatch) -> 'RuntimeError';
%% BT-4030: `new:`/`spawnWith:` with an undeclared initialiser key. No
%% dedicated stdlib class yet, so it lives under RuntimeError for
%% catchability like the neighbouring classified kinds.
kind_to_class(unknown_field) -> 'RuntimeError';
kind_to_class(argument_error) -> 'RuntimeError';
kind_to_class(resource_error) -> 'RuntimeError';
kind_to_class(process_not_found) -> 'RuntimeError';
kind_to_class(timeout_error) -> 'RuntimeError';
kind_to_class(type_error) -> 'TypeError';
kind_to_class(instantiation_error) -> 'InstantiationError';
%% BEAM interop exceptions (ADR 0028 §1)
kind_to_class(erlang_exit) -> 'ExitError';
kind_to_class(erlang_throw) -> 'ThrowError';
%% signal (from signal_message/1) stays Error — user decides semantics.
%% file_*/io_error/permission_denied stay Error — future IOError (ADR 0015 Phase 6).
kind_to_class(signal) -> 'Error';
%% ADR 0126 §7.1 (distribution and location-transparent actors, Phase 0):
%% every kind the ADR's error-mapping table adds or newly routes.
%% `invalid_node_name` is a caller mistake (a malformed `name@host`), so it
%% classifies like `type_error`; `node_down` is a `ConcurrencyError` (BT-7308), a
%% subclass of the `RuntimeError` that the ADR specifies for the rest.
kind_to_class(node_down) -> 'ConcurrencyError';
kind_to_class(remote_code_mismatch) -> 'RuntimeError';
kind_to_class(not_serialisable) -> 'RuntimeError';
kind_to_class(shape_version_ahead) -> 'RuntimeError';
kind_to_class(shape_migration_failed) -> 'RuntimeError';
kind_to_class(wire_version_unsupported) -> 'RuntimeError';
kind_to_class(insecure_distribution) -> 'RuntimeError';
kind_to_class(invalid_node_name) -> kind_to_class(type_error);
%% Codegen-emitted kinds (BT-4912): `uninitialized_state_error` is a `late`
%% slot read before it is set, `stateful_block_dispatch` a Tier 2 (stateful)
%% block reached through a plain dispatch path. Both are runtime faults of
%% the program, so they classify like the other `RuntimeError` kinds.
kind_to_class(uninitialized_state_error) -> 'RuntimeError';
kind_to_class(stateful_block_dispatch) -> 'RuntimeError';
kind_to_class(_) -> 'Error'.

-doc """
Derive the canonical error kind for a named exception class.

Inverse of kind_to_class/1 for the stdlib exception subclasses that have
a dedicated kind (InstantiationError and TypeError have canonical kinds
so that `SomeClass new signal: msg` produces the correct catchable kind).
User-defined subclasses without a dedicated kind use `signal`.
""".
-spec class_to_kind(atom()) -> atom().
class_to_kind('InstantiationError') -> instantiation_error;
class_to_kind('TypeError') -> type_error;
class_to_kind(_) -> signal.

-doc """
Check if a class name belongs to the exception hierarchy.

Delegates to the class system's superclass chain.
Returns true if ClassName is 'Exception' or any subclass of 'Exception'.
Returns false if class is not registered (safe during bootstrap).
Memoised in `beamtalk_class_derived_cache`, so it follows every class write.
""".
-spec is_exception_class(atom()) -> boolean().
is_exception_class(ClassName) ->
    beamtalk_class_derived_cache:inherits_from(ClassName, 'Exception').

-doc """
Check if an error matches the requested exception class.

Handles both raw `#beamtalk_error{}` records and wrapped Exception
tagged maps (ADR 0015). After signal-time wrapping, caught errors are
typically wrapped maps.

- nil → match all (no filter)
- Exception class object → match all (root of hierarchy)
- Error class object → match all (subclass of Exception)
- Other class object → match by error kind atom
- Atom → match by error kind directly
""".
-spec matches_class(term(), term()) -> boolean().
matches_class(nil, _Error) ->
    true;
matches_class(ClassName, #{?BT_CLASS_TAG_KEY := _, error := Error}) when is_atom(ClassName) ->
    matches_class_name(ClassName, Error);
matches_class(Filter, #{?BT_CLASS_TAG_KEY := _, error := Error}) ->
    matches_class(Filter, Error);
matches_class(Class, Error) when ?IS_CLASS_OBJECT(Class) ->
    matches_class_name(beamtalk_class_object:name(Class), Error);
matches_class(Meta, Error) when ?IS_METACLASS_OBJECT(Meta) ->
    %% `on: Foo class do:` filters on the metaclass, which no error is an instance of.
    matches_class_name('Metaclass', Error);
matches_class(ClassName, Error) when is_atom(ClassName) ->
    matches_class_name(ClassName, Error);
matches_class(_Other, _Error) ->
    %% Unknown filter type — catch all for safety
    true.

-doc """
Match by class name atom with hierarchy-aware matching.

Derives the error's class from kind_to_class/1, then uses the class
system's superclass chain to check if it matches the requested filter.
If the kind comes from signalling and the error's class field is an
exception class (a user-defined error subclass), uses it directly instead
of kind_to_class (see exception_class/1).
Raw Erlang errors (not #beamtalk_error{}) are wrapped first.
""".
-spec matches_class_name(atom(), term()) -> boolean().
matches_class_name(ClassName, #beamtalk_error{kind = signal, class = ErrorClass}) ->
    signal_matches(ErrorClass, ClassName);
matches_class_name(ClassName, #beamtalk_error{} = Error) ->
    beamtalk_class_derived_cache:inherits_from(exception_class(Error), ClassName);
matches_class_name(ClassName, RawError) when not is_map(RawError) ->
    %% Raw Erlang error (e.g. badarith) — wrap to get a kind, then match
    #{?BT_CLASS_TAG_KEY := _, error := Inner} = wrap(RawError),
    matches_class_name(ClassName, Inner);
matches_class_name(_ClassName, _Other) ->
    false.

%% Does a `signal` error of `ErrorClass` match the filter `ClassName`? One warm
%% cache read (BT-6688) for the two chain walks behind it: is `ErrorClass` an
%% exception class (`exception_class/1`), and does the class that answers
%% inherit from the filter. The verdict is asked of the class table at match
%% time, never taken from the map's class tag: the class may have been removed
%% or redefined since the raise, or not exist on this node.
-spec signal_matches(atom(), atom()) -> boolean().
signal_matches(ErrorClass, ClassName) ->
    ?DERIVED_CACHE_WARM(
        {signal_match, ErrorClass, ClassName},
        Verdict,
        Verdict,
        signal_matches_slow(ErrorClass, ClassName)
    ).

-spec signal_matches_slow(atom(), atom()) -> boolean().
signal_matches_slow(ErrorClass, ClassName) ->
    Key = {signal_match, ErrorClass, ClassName},
    beamtalk_class_derived_cache:fetch_registered(Key, ErrorClass, fun() ->
        beamtalk_class_registry:inherits_from(signal_exception_class(ErrorClass), ClassName)
    end).

-doc """
Wrap a `#beamtalk_error{}` record as an Exception tagged map.

Sets `$beamtalk_class` based on the error kind, or uses the
error's class field directly if it is a registered exception subclass
(a user-defined error subclass).
""".
-spec wrap(#beamtalk_error{} | term()) -> map().
wrap(#beamtalk_error{} = Error) ->
    #{?BT_CLASS_TAG_KEY => exception_class(Error), error => Error};
wrap(Other) ->
    wrap_raw(Other).

%% The `$beamtalk_class` a `#beamtalk_error{}` is wrapped as.
%%
%% The record's `class` field is the error's own class only for kinds produced by
%% signalling: `signal` (any exception class, user subclasses included) and the
%% kinds `class_to_kind/1` produces, where it must be a subclass of the kind's
%% class. For every other kind it is the class the error was raised *on* (the
%% receiver), which may itself be an exception (`does_not_understand`,
%% `immutable_value`, `arity_mismatch`, ... sent to an `Error`), so the class is
%% derived from the kind (BT-6586, BT-6598).
-spec exception_class(#beamtalk_error{}) -> atom().
exception_class(#beamtalk_error{kind = signal, class = ErrorClass}) ->
    signal_exception_class(ErrorClass);
exception_class(#beamtalk_error{kind = timeout} = Error) ->
    %% Many things run out of time; only an unanswered question is about
    %% another actor (BT-7308).
    case beamtalk_error:is_unanswered(Error) of
        true -> 'ConcurrencyError';
        false -> kind_to_class(timeout)
    end;
exception_class(#beamtalk_error{kind = Kind, class = ErrorClass, details = Details}) ->
    %% `signal_message/3` and `signal_from_class/1` mark the errors they build
    %% (`signalled_class`): only then is `class` the signalled class rather than
    %% the receiver the error was raised on (BT-6622). A kind comes from
    %% signalling when `class_to_kind/1` maps its class back to it, so the set is
    %% derived from the tables, never listed here.
    KindClass = kind_to_class(Kind),
    case
        is_map(Details) andalso maps:get(signalled_class, Details, false) andalso
            class_to_kind(KindClass) =:= Kind andalso
            beamtalk_class_derived_cache:inherits_from(ErrorClass, KindClass)
    of
        true -> ErrorClass;
        false -> KindClass
    end.

%% The class a `signal` error is wrapped as: its own when that is an exception
%% class, else the kind's.
-spec signal_exception_class(atom()) -> atom().
signal_exception_class(ErrorClass) ->
    case is_exception_class(ErrorClass) of
        true -> ErrorClass;
        false -> kind_to_class(signal)
    end.

-doc """
Map a raw Erlang error reason to its Beamtalk error kind.

The single source of truth for raw-error classification. `wrap_raw/2` uses it to
pick the kind for the error it builds; the runtime-only actor method-error path
(`beamtalk_actor:wrap_method_error/5`) borrows it to classify the kind while
keeping its own richer MFA message — so a raw error surfaces as the *same* kind
regardless of whether the failing method was compiled or runtime-defined.

Buckets: A user-input (`type_error`/`key_error`/`argument_error`), B internal
bugs (`internal_error`), C resource/env (`resource_error`/`process_not_found`/
`timeout_error`); anything unrecognised stays `runtime_error`.
""".
-spec classify_kind(term()) -> atom().
%% Bucket A — user-input
classify_kind(badarith) -> type_error;
classify_kind({badmap, _}) -> type_error;
classify_kind({?BT_ORDERING_TYPE_ERROR_TAG, _, _, _}) -> type_error;
classify_kind({badkey, _}) -> key_error;
classify_kind(badarg) -> argument_error;
%% Bucket B — internal bugs
classify_kind(function_clause) -> internal_error;
classify_kind(if_clause) -> internal_error;
classify_kind({case_clause, _}) -> internal_error;
classify_kind({badmatch, _}) -> internal_error;
classify_kind({try_clause, _}) -> internal_error;
%% Bucket C — resource/environment
classify_kind(system_limit) -> resource_error;
classify_kind(noproc) -> process_not_found;
classify_kind({noproc, _}) -> process_not_found;
classify_kind(timeout) -> timeout_error;
classify_kind({timeout, _}) -> timeout_error;
%% Fallback
classify_kind(_) -> runtime_error.

-doc """
Wrap a raw Erlang error into a classified Exception tagged map.

Equivalent to `wrap_raw/2` with no dispatch context. See `wrap_raw/2`.
""".
-spec wrap_raw(term()) -> map().
wrap_raw(Reason) ->
    wrap_raw(Reason, #{}).

-doc """
Does an exception reason carry OTP's `calling_self` exit
(`{calling_self, {gen_server, call, _}}`, a `gen_server:call` to the calling
process itself) anywhere inside it?

Accepts every shape such an exit takes on its way out of a Beamtalk send: the
raw exit reason, a `#beamtalk_error{}` recording it under `details.reason`
(`wrap_raw/2`, and the exit clause of `ensure_wrapped/3`), or a wrapped
exception map (`#{error := #beamtalk_error{}}`). The one predicate behind
`beamtalk_supervisor`'s config-error hint and
`beamtalk_class_dispatch`'s in-class-process `dispatch_error` (BT-4252).
""".
-spec contains_calling_self(term()) -> boolean().
contains_calling_self({calling_self, {gen_server, _, _}}) ->
    true;
contains_calling_self(T) when is_tuple(T) ->
    lists:any(fun contains_calling_self/1, tuple_to_list(T));
contains_calling_self(M) when is_map(M) ->
    lists:any(fun contains_calling_self/1, maps:values(M));
contains_calling_self(L) when is_list(L) ->
    contains_calling_self_list(L);
contains_calling_self(_) ->
    false.

%% Walk a possibly improper list.
-spec contains_calling_self_list(maybe_improper_list()) -> boolean().
contains_calling_self_list([]) ->
    false;
contains_calling_self_list([H | T]) ->
    contains_calling_self(H) orelse contains_calling_self_list(T);
contains_calling_self_list(Tail) ->
    contains_calling_self(Tail).

-doc """
Wrap a raw Erlang error into a well-classified `#beamtalk_error{}`.

Raw Erlang errors (`badarith`, `{badkey,K}`, `function_clause`, …) are sorted
into three buckets that are presented differently:

* **Bucket A — user-input** (`type_error`/`key_error`/`argument_error`):
  `badarith`, `{badkey,K}`, `{badmap,M}`, `badarg`, and the
  `{?BT_ORDERING_TYPE_ERROR_TAG, Left, Op, Right}` codegen raises for a
  `String` or `Symbol` ordered against another kind (BT-5213). Carries selector + value
  + an actionable hint.
* **Bucket B — internal bugs** (`internal_error`): `function_clause`,
  `case_clause`, `badmatch`, `if_clause`. Loud, "please report" — NOT dressed
  up as a user mistake (mislabeling a bug as a user error misdirects debugging).
* **Bucket C — resource/env** (`resource_error`/`process_not_found`/
  `timeout_error`): `system_limit`, `noproc`, `timeout`.

Every clause records the original raw term under `details.reason`, which
`Exception>>reason` exposes to Beamtalk code (BT-3954).

`Context` is the dispatch-layer breadcrumb: a map that may carry
`selector` and `class` for the active send. It disambiguates the overloaded
`badarg` and lets bucket-A errors render located messages
(e.g. `Tuple>>sum: …`). It is consulted only on this (error) path, so it adds
nothing to successful dispatch.

`Context` may also carry the caught `stacktrace` (`ensure_wrapped/2,3,4` add
it). It refines a `badarg` raised by a failed binary construction: the
message then names the failing segment and value from the `format_bs_fail`
`error_info` the BEAM attached (ADR 0143 § Runtime failures, BT-4406,
BT-4414), e.g. for `<<16:8, v/binary>>` with `v := 7`:
`binary construction: segment 2 of type 'binary': expected a binary but got: 7`.
Any other `badarg` keeps its generic message.
""".
-spec wrap_raw(term(), map()) -> map().
wrap_raw({badarity, {Fun, Args}}, _Context) when is_function(Fun), is_list(Args) ->
    {arity, Expected} = erlang:fun_info(Fun, arity),
    Actual = length(Args),
    Error = beamtalk_error:block_arity(Expected, Actual),
    wrap(
        beamtalk_error:with_details(Error, #{
            expected_args => Expected, actual_args => Actual, reason => {badarity, {Fun, Args}}
        })
    );
%%% --- Bucket A: user-input errors ----------------------------------------
wrap_raw(badarith, Context) ->
    {Sel, Cls} = breadcrumb(Context),
    {Core, Hint} = arithmetic_failure(Context),
    Message = located(Sel, Cls, Core),
    wrap_classified(classify_kind(badarith), Cls, Sel, Message, Hint, #{reason => badarith});
wrap_raw({?BT_ORDERING_TYPE_ERROR_TAG, Left, Op, Right} = Reason, _Context) ->
    %% BT-5213: a `String` or `Symbol` ordered against another kind. Codegen
    %% raises the raw term (a frame-free `erlang:error/1` arm); the receiver
    %% and operator it carries locate the error.
    LeftClass = beamtalk_primitive:class_of(Left),
    RightClass = beamtalk_primitive:class_of(Right),
    Core = beamtalk_error:chars_to_binary(
        io_lib:format("cannot order a ~ts against ~ts", [LeftClass, RightClass])
    ),
    Hint = beamtalk_error:chars_to_binary(
        io_lib:format(
            "'~ts' cannot order a ~ts against ~ts — the argument must be a ~ts",
            [Op, LeftClass, RightClass, LeftClass]
        )
    ),
    wrap_classified(
        classify_kind(Reason), LeftClass, Op, located(Op, LeftClass, Core), Hint, #{
            got => RightClass, reason => Reason
        }
    );
wrap_raw({badkey, Key}, Context) ->
    {Sel, Cls} = breadcrumb(Context),
    Core = beamtalk_error:format_text("key not found: ~tp", [Key]),
    Message = located(Sel, Cls, Core),
    Hint = <<"Use 'includesKey:' to test first, or 'at:ifAbsent:' to supply a default.">>,
    wrap_classified(classify_kind({badkey, Key}), Cls, Sel, Message, Hint, #{
        key => Key, reason => {badkey, Key}
    });
wrap_raw({badmap, Value}, Context) ->
    {Sel, Cls} = breadcrumb(Context),
    Message = located(Sel, Cls, <<"expected a Dictionary but got a non-map value">>),
    Hint = <<"This message is only understood by Dictionary values.">>,
    wrap_classified(classify_kind({badmap, Value}), Cls, Sel, Message, Hint, #{
        value => Value, reason => {badmap, Value}
    });
wrap_raw(badarg, Context) ->
    case binary_construction_failure(Context) of
        {ok, Core, Details} ->
            %% ADR 0143 § Runtime failures (BT-4406): a failed binary
            %% construction names its segment and value.
            {Sel, Cls} = breadcrumb(Context),
            Hint = <<
                "Check each segment's value against its type (integer, float, binary, "
                "utf8, ...) and that every size is a non-negative integer."
            >>,
            wrap_classified(
                classify_kind(badarg), Cls, Sel, located(Sel, Cls, Core), Hint, Details#{
                    reason => badarg
                }
            );
        none ->
            wrap_plain_badarg(Context)
    end;
%%% --- Bucket B: internal bugs --------------------------------------------
wrap_raw(Reason, Context) when
    Reason =:= function_clause orelse
        Reason =:= if_clause orelse
        (is_tuple(Reason) andalso tuple_size(Reason) =:= 2 andalso
            (element(1, Reason) =:= case_clause orelse
                element(1, Reason) =:= badmatch orelse
                element(1, Reason) =:= try_clause))
->
    {Sel, Cls} = breadcrumb(Context),
    Tag = internal_reason_tag(Reason),
    Message = located(
        Sel,
        Cls,
        beamtalk_error:chars_to_binary(
            io_lib:format("internal error (~ts) - this is a bug in Beamtalk", [Tag])
        )
    ),
    Hint = <<"Please report this with the code that triggered it; it should not happen.">>,
    wrap_classified(classify_kind(Reason), Cls, Sel, Message, Hint, #{reason => Reason});
%%% --- Bucket C: resource/environment -------------------------------------
wrap_raw(system_limit, Context) ->
    {Sel, Cls} = breadcrumb(Context),
    Message = located(Sel, Cls, <<"a system limit was reached">>),
    Hint = <<"The VM hit a hard limit (e.g. too many processes, atoms, or ports).">>,
    wrap_classified(classify_kind(system_limit), Cls, Sel, Message, Hint, #{reason => system_limit});
wrap_raw(Reason, Context) when
    Reason =:= noproc orelse
        (is_tuple(Reason) andalso tuple_size(Reason) >= 1 andalso element(1, Reason) =:= noproc)
->
    {Sel, Cls} = breadcrumb(Context),
    Message = located(Sel, Cls, <<"the target process no longer exists">>),
    Hint = <<"The actor or process may have already terminated.">>,
    wrap_classified(classify_kind(Reason), Cls, Sel, Message, Hint, #{reason => Reason});
wrap_raw(Reason, Context) when
    Reason =:= timeout orelse
        (is_tuple(Reason) andalso tuple_size(Reason) >= 1 andalso element(1, Reason) =:= timeout)
->
    {Sel, Cls} = breadcrumb(Context),
    Message = located(Sel, Cls, <<"the operation timed out">>),
    Hint = <<"The operation did not complete within its time limit.">>,
    wrap_classified(classify_kind(Reason), Cls, Sel, Message, Hint, #{reason => Reason});
%% A `^` that no method took (BT-7410).
wrap_raw(Nlr, _Context) when ?IS_NLR(Nlr) ->
    wrap(beamtalk_error:stray_return(Nlr));
%% BT-7286
wrap_raw({badfun, Fun} = Reason, Context) when is_function(Fun) ->
    case expired_block(Fun) of
        {ok, Message, Hint} ->
            wrap_classified(classify_kind(Reason), 'Block', undefined, Message, Hint, #{
                reason => Reason
            });
        none ->
            wrap_unclassified(Reason, Context)
    end;
wrap_raw(Other, Context) ->
    wrap_unclassified(Other, Context).

-doc """
The message and hint for a block that an evaluation on this node made and whose code is
no longer loaded, because the name of its module was used again
(`beamtalk_eval_module_pool`). `none` for any other fun.
""".
-spec expired_block(fun()) -> {ok, binary(), binary()} | none.
expired_block(Fun) ->
    {module, Module} = erlang:fun_info(Fun, module),
    {pid, Maker} = erlang:fun_info(Fun, pid),
    case beamtalk_module_name:repl_eval_index(Module) of
        {ok, _} when is_pid(Maker), node(Maker) =/= node() ->
            none;
        {ok, _} ->
            {ok, <<"this block comes from an old evaluation, whose code is no longer loaded">>,
                <<"Evaluate the block again. To keep it for good, put its code in a method of a class.">>};
        error ->
            none
    end.

%%% --- Fallback: unclassified ---------------------------------------------
-spec wrap_unclassified(term(), map()) -> map().
wrap_unclassified(Other, Context) ->
    {Sel, Cls} = breadcrumb(Context),
    wrap_classified(
        classify_kind(Other),
        Cls,
        Sel,
        beamtalk_error:term_text(Other),
        undefined,
        #{reason => Other}
    ).

%% Build a classified Exception tagged map from explicit error parts.
-spec wrap_classified(
    atom(), atom() | undefined, atom() | undefined, binary(), binary() | undefined, map()
) ->
    map().
wrap_classified(Kind, Class, Selector, Message, Hint, Details) ->
    %% `Class` is the *receiver* breadcrumb (already baked into the located
    %% Message). Do not store it as the error's class when it is itself an
    %% exception class: matches_class_name/2 treats #beamtalk_error.class as
    %% authoritative for hierarchy matching, so a raw error that merely
    %% occurred on an Exception-subclass receiver must not hijack catch matching.
    %% Fall back to undefined there, letting the kind-derived class drive matching.
    RecordClass =
        case Class =/= undefined andalso is_exception_class(Class) of
            true -> undefined;
            false -> Class
        end,
    %% BT-4170: message/hint fields are tagged `String`s (`~p`-rendered
    %% and static text is valid UTF-8 by construction).
    GenError = #beamtalk_error{
        kind = Kind,
        class = RecordClass,
        selector = Selector,
        message = beamtalk_primitive:string_from_binary(Message),
        hint = wrap_hint(Hint),
        details = Details
    },
    #{?BT_CLASS_TAG_KEY => kind_to_class(Kind), error => GenError}.

%% Extract the {Selector, Class} breadcrumb from a dispatch context.
-spec breadcrumb(map()) -> {atom() | undefined, atom() | undefined}.
breadcrumb(Context) ->
    {maps:get(selector, Context, undefined), maps:get(class, Context, undefined)}.

%% Prefix a core error message with its location (class/selector) when known.
-spec located(atom() | undefined, atom() | undefined, binary()) -> binary().
located(undefined, _Class, Core) ->
    Core;
%% ~ts (not ~s): an error formatter must never itself crash, even on an
%% interop-supplied class/selector atom carrying non-Latin1 codepoints.
located(Selector, undefined, Core) ->
    beamtalk_error:chars_to_binary(io_lib:format("'~ts': ~ts", [Selector, Core]));
located(Selector, Class, Core) ->
    beamtalk_error:chars_to_binary(io_lib:format("~ts>>~ts: ~ts", [Class, Selector, Core])).

%% Human-readable tag for a bucket-B internal reason.
-spec internal_reason_tag(term()) -> atom().
internal_reason_tag(Reason) when is_atom(Reason) -> Reason;
internal_reason_tag(Reason) when is_tuple(Reason) -> element(1, Reason).

%% The generic `badarg`: overloaded (user mistake vs internal misuse) and the
%% bare error can't tell which. With a dispatch breadcrumb we can locate it as
%% a user argument error; without one we still give it its own kind rather
%% than the generic runtime_error catch-all.
-spec wrap_plain_badarg(map()) -> map().
wrap_plain_badarg(Context) ->
    {Sel, Cls} = breadcrumb(Context),
    Message = located(Sel, Cls, <<"invalid argument">>),
    Hint = <<"Check the argument types and values for this message.">>,
    wrap_classified(classify_kind(badarg), Cls, Sel, Message, Hint, #{reason => badarg}).

%% What was wrong with a `badarith', from the operands that the stacktrace has: the VM puts them
%% there, and `beamtalk_message_dispatch:raise_division/3' for `/', in the `error_info'. Without them it can be any
%% of the three.
-spec arithmetic_failure(map()) -> {binary(), binary()}.
arithmetic_failure(#{stacktrace := [{erlang, Op, [Left, Right], _} | _]}) when
    Op =:= '/'; Op =:= 'div'; Op =:= 'rem'; Op =:= '+'; Op =:= '-'; Op =:= '*'
->
    arithmetic_failure(Op, Left, Right);
arithmetic_failure(#{stacktrace := [{_, _, _, Location} | _]}) ->
    case lists:keyfind(error_info, 1, Location) of
        {error_info, #{cause := {division, Left, Right}}} -> arithmetic_failure('/', Left, Right);
        _ -> arithmetic_failure(#{})
    end;
arithmetic_failure(_Context) ->
    {<<"bad arithmetic operation">>,
        <<"Arithmetic requires numbers; check for a non-numeric operand or division by zero.">>}.

-spec arithmetic_failure(atom(), term(), term()) -> {binary(), binary()}.
arithmetic_failure(Op, Left, Right) ->
    IsWhole = Op =:= 'div' orelse Op =:= 'rem',
    IsOperand = fun(V) -> is_integer(V) orelse (is_float(V) andalso not IsWhole) end,
    %% Not which side: the compiler can swap those of `+' and `*'.
    Kind =
        case IsWhole of
            true -> <<"Integer">>;
            false -> <<"a number">>
        end,
    Needs = fun(Value) ->
        Text = beamtalk_error:chars_to_binary(
            io_lib:format("an operand of '~ts' is ~ts, not ~ts", [
                operator_name(Op),
                beamtalk_primitive:class_of(Value),
                Kind
            ])
        ),
        {Text, <<"Convert it to ", Kind/binary, " first.">>}
    end,
    case {IsOperand(Left), IsOperand(Right)} of
        {false, _} ->
            Needs(Left);
        {true, false} ->
            Needs(Right);
        {true, true} when Right == 0, (Op =:= '/' orelse IsWhole) ->
            {<<"division by zero">>, <<"Test whether the divisor is 0 before you divide.">>};
        {true, true} ->
            {<<"the result is outside the Float range">>,
                <<"Calculate with Integers, which have no limit.">>}
    end.

-spec operator_name(atom()) -> atom().
operator_name('rem') -> '%';
operator_name('div') -> 'div:';
operator_name(Op) -> Op.

-doc """
Recognise a failed binary construction (ADR 0143 § Runtime failures, BT-4406).

A construction that fails raises a bare `badarg`; the BEAM attaches an
`error_info` naming OTP's `erl_erts_errors:format_bs_fail/2` and a
`{SegmentIndex, Type, Error, Value}` cause to the top stack frame. When the
`Context` carries that stacktrace (`ensure_wrapped/2,3,4` add it), answer the
message core and the `details` to record; otherwise `none`, and the `badarg`
keeps its generic "invalid argument" message.

The text is OTP's own (`format_bs_fail/2`), with scalar values rendered as
Beamtalk `printString`s (see `bs_fail_value/1`). The segment index is the
1-based source segment number the compiler annotated (BT-4414); a segment
without that annotation reports index 0, which is left out of the message
rather than shown as a position.

`details` records `segment_type`, `failure` (OTP's failure kind: `type`
when the value does not fit the segment's type, `size` for a bad size, and
`unit`, `short`, `no_float` or `invalid` otherwise), `value` (the offending
size for a `size` failure, the segment value otherwise) and, when known,
`segment`.
""".
-spec binary_construction_failure(map()) -> {ok, binary(), map()} | none.
binary_construction_failure(#{stacktrace := [{_M, _F, _A, Location} = Frame | Rest]}) when
    is_list(Location)
->
    case proplists:get_value(error_info, Location) of
        #{
            module := erl_erts_errors,
            function := format_bs_fail,
            cause := {Index, Type, Error, Value}
        } = ErrorInfo when is_integer(Index), is_atom(Type) ->
            Printer = ErrorInfo#{pretty_printer => fun bs_fail_value/1},
            Frame1 = setelement(4, Frame, [
                {error_info, Printer} | proplists:delete(error_info, Location)
            ]),
            %% An error formatter must never itself crash: an error_info
            %% shape this OTP cannot format keeps the generic message.
            Formatted =
                try
                    erl_erts_errors:format_bs_fail(badarg, [Frame1 | Rest])
                catch
                    _:_ -> #{}
                end,
            case Formatted of
                #{general := General} ->
                    Details0 = #{segment_type => Type, failure => Error, value => Value},
                    {Text, Details} =
                        case Index of
                            0 -> {strip_unknown_segment(General, Type), Details0};
                            _ -> {General, Details0#{segment => Index}}
                        end,
                    {ok, iolist_to_binary([<<"binary construction: ">>, Text]), Details};
                _ ->
                    none
            end;
        _ ->
            none
    end;
binary_construction_failure(_Context) ->
    none.

%% OTP prefixes the text with `segment ~p of type '~ts': `; for an
%% unannotated segment (index 0) drop the meaningless position.
-spec strip_unknown_segment(unicode:chardata(), atom()) -> unicode:chardata().
strip_unknown_segment(General, Type) ->
    Prefix = io_lib:format("segment 0 of type '~ts': ", [Type]),
    case string:prefix(General, Prefix) of
        nomatch -> General;
        Rest -> [io_lib:format("'~ts' segment: ", [Type]), Rest]
    end.

%% Render a value for an error message (a failing segment's value, the text a
%% `String` conversion cannot read), bounded so a large
%% binary or collection cannot flood it. A scalar — an integer, float, atom
%% (Symbol, `nil`, `true`, `false`), a String, or a bitstring capped to
%% ?BS_FAIL_VALUE_BYTES bytes — renders as its Beamtalk `printString`, whose
%% primitive printing runs no user code. Anything else (a list, tuple or map,
%% including a Value Object, a pid, a fun) renders with the
%% Erlang term format limited to depth 20 (`~0tP`), where a value whose class
%% overrides `printString` shows as `ClassName(...)`, not its fields: the
%% override may hide them (BT-6798). So the formatter runs no
%% user `printString`. Its cost is bounded by the
%% byte cap and the depth limit, not by the size of the value, with one
%% exception: an integer is printed in full before the message is cut, so a
%% very large Integer costs time that grows with its digit count (`~0tP`
%% does not bound integers either). It never crashes: a `printString` that
%% fails falls back to the term format.
-define(BS_FAIL_VALUE_BYTES, 32).
-define(BS_FAIL_VALUE_CHARS, 80).
-define(BS_FAIL_VALUE_DEPTH, 20).
-doc "The text of a value for an error message, cut to a bounded length.".
-spec bs_fail_value(term()) -> unicode:chardata().
bs_fail_value(Value) when is_bitstring(Value), byte_size(Value) > ?BS_FAIL_VALUE_BYTES ->
    <<Prefix:?BS_FAIL_VALUE_BYTES/binary, _/bitstring>> = Value,
    [bs_fail_value(Prefix), <<"...">>];
bs_fail_value({beamtalk_string, Bytes}) when
    is_binary(Bytes), byte_size(Bytes) > ?BS_FAIL_VALUE_BYTES
->
    <<Prefix:?BS_FAIL_VALUE_BYTES/binary, _/binary>> = Bytes,
    [bs_fail_value({beamtalk_string, Prefix}), <<"...">>];
bs_fail_value(Value) ->
    Printed =
        case bs_fail_scalar(Value) of
            true ->
                try
                    beamtalk_primitive:print_string(Value)
                catch
                    _:_ -> bs_fail_term(Value)
                end;
            false ->
                bs_fail_term(Value)
        end,
    bs_fail_truncate(Printed).

%% A value `bs_fail_value/1` renders as its `printString`: one whose printing
%% runs no user code and costs at most its (capped) size; an integer's cost
%% grows with its digit count.
-spec bs_fail_scalar(term()) -> boolean().
bs_fail_scalar(Value) when is_integer(Value); is_float(Value); is_atom(Value) -> true;
bs_fail_scalar(Value) when is_bitstring(Value) -> byte_size(Value) =< ?BS_FAIL_VALUE_BYTES;
bs_fail_scalar({beamtalk_string, Bytes}) when is_binary(Bytes) ->
    byte_size(Bytes) =< ?BS_FAIL_VALUE_BYTES;
bs_fail_scalar(_) ->
    false.

-spec bs_fail_term(term()) -> binary().
bs_fail_term(Value) ->
    case bs_fail_own_print(Value) of
        {true, ClassName} ->
            beamtalk_value_print:elided(ClassName);
        false ->
            Shown = bs_fail_hide(Value, ?BS_FAIL_VALUE_DEPTH),
            beamtalk_error:format_text("~0tP", [Shown, ?BS_FAIL_VALUE_DEPTH])
    end.

%% `Term` with each value whose class overrides `printString` replaced by
%% `{ClassName, '...'}`, and the secret fields of the others replaced (BT-6812).
%% `Depth` counts as `~P` does, one level per nesting and per list or tuple
%% element, and nothing is kept past it, so the cost has the same bound as the
%% message.
-spec bs_fail_hide(term(), integer()) -> term().
bs_fail_hide(Term, Depth) when
    Depth < 0, (is_list(Term) orelse is_map(Term) orelse is_tuple(Term))
->
    '...';
bs_fail_hide([Head | Tail], Depth) ->
    [bs_fail_hide(Head, Depth - 1) | bs_fail_hide(Tail, Depth - 1)];
bs_fail_hide(Tuple, Depth) when is_tuple(Tuple) ->
    %% Each element uses up a level, as in a list; `'...'` marks the cut.
    list_to_tuple(bs_fail_hide_elements(tuple_to_list(Tuple), Depth - 1));
bs_fail_hide(Map, Depth) when is_map(Map) ->
    case bs_fail_own_print(Map) of
        {true, ClassName} ->
            {ClassName, '...'};
        false ->
            Shown = beamtalk_value_redaction:redact_fields(Map),
            bs_fail_hide_entries(maps:next(maps:iterator(Shown)), Depth, ?BS_FAIL_VALUE_DEPTH)
    end;
bs_fail_hide(Term, _Depth) ->
    Term.

-spec bs_fail_hide_elements([term()], integer()) -> [term()].
bs_fail_hide_elements([_ | _], Depth) when Depth < 0 ->
    ['...'];
bs_fail_hide_elements([Element | Rest], Depth) ->
    [bs_fail_hide(Element, Depth) | bs_fail_hide_elements(Rest, Depth - 1)];
bs_fail_hide_elements([], _Depth) ->
    [].

%% The first `Left` entries only: `?BS_FAIL_VALUE_DEPTH` of them fill the message.
-spec bs_fail_hide_entries(
    none | {term(), term(), maps:iterator()}, integer(), non_neg_integer()
) -> map().
bs_fail_hide_entries({Key, Value, Next}, Depth, Left) when Left > 0 ->
    Rest = bs_fail_hide_entries(maps:next(Next), Depth, Left - 1),
    Rest#{bs_fail_hide(Key, Depth - 1) => bs_fail_hide(Value, Depth - 1)};
bs_fail_hide_entries(_Done, _Depth, _Left) ->
    #{}.

%% Whether `Term` is a value whose (user) class overrides `printString`. Yes if
%% that cannot be found out.
-spec bs_fail_own_print(term()) -> {true, atom()} | false.
bs_fail_own_print(#{?BT_CLASS_TAG_KEY := ClassName}) when is_atom(ClassName) ->
    try beamtalk_value_print:override(ClassName) of
        user -> {true, ClassName};
        _ -> false
    catch
        _:_ -> {true, ClassName}
    end;
bs_fail_own_print(_Term) ->
    false.

-spec bs_fail_truncate(unicode:chardata()) -> unicode:chardata().
bs_fail_truncate(Printed) ->
    case string:length(Printed) > ?BS_FAIL_VALUE_CHARS of
        true -> [string:slice(Printed, 0, ?BS_FAIL_VALUE_CHARS), <<"...">>];
        false -> Printed
    end.

-doc """
Idempotent exception wrapper (ADR 0015).

Ensures the value is a wrapped Exception tagged map. If already wrapped,
passes through unchanged. Used in `on:do:` catch clauses to handle both
pre-wrapped exceptions (from raise/1) and raw Erlang exceptions.
""".
-spec ensure_wrapped(term()) -> map().
ensure_wrapped(#{?BT_CLASS_TAG_KEY := _} = Already) ->
    Already;
ensure_wrapped(Other) ->
    wrap(Other).

-doc """
Wrap idempotently and re-raise as an Erlang error.

Shorthand for `error(ensure_wrapped(Reason))` — the standard way to
re-signal an exception that may or may not already be a wrapped
Exception tagged map. Contrast `beamtalk_error:raise/1`, which wraps
unconditionally and only accepts a raw `#beamtalk_error{}`.
""".
-spec reraise(term()) -> no_return().
reraise(Reason) ->
    error(ensure_wrapped(Reason)).

-doc """
Like reraise/1 but takes the Erlang exception class atom and stacktrace
from a try/catch `Type:Error:Stack` triple (see ensure_wrapped/3).
""".
-spec reraise(atom(), term(), list()) -> no_return().
reraise(Type, Reason, Stacktrace) ->
    error(ensure_wrapped(Type, Reason, Stacktrace)).

-doc """
Like reraise/3 but also attaches a selector/class breadcrumb context map
(see ensure_wrapped/4).
""".
-spec reraise(atom(), term(), list(), map()) -> no_return().
reraise(Type, Reason, Stacktrace, Context) ->
    error(ensure_wrapped(Type, Reason, Stacktrace, Context)).

-doc """
Idempotent exception wrapper with stacktrace capture.

Like ensure_wrapped/1 but also records the Erlang stacktrace on the
exception tagged map, under the internal `raw_stacktrace` key (BT-4115).

The stacktrace is stored raw (see `capture_stacktrace/1`) and only turned
into StackFrame objects when something reads it (`frames/1`). Building
frames resolves every module to its class with a scan of the whole class
table, and almost no handler reads `e stackTrace`, so doing it on every
catch made a raise far more expensive than it needed to be.
""".
-spec ensure_wrapped(term(), term()) -> map().
ensure_wrapped(#{?BT_CLASS_TAG_KEY := _} = Already, Stacktrace) ->
    keep_innermost_stacktrace(Already, Stacktrace);
ensure_wrapped(Other, Stacktrace) ->
    Wrapped = wrap_with_stacktrace(Other, Stacktrace),
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace)}.

-doc """
An already-wrapped exception keeps the stacktrace it carries: that one was
taken where the exception was raised, and a later catch (dispatch, a
`sync_call` relay, a reraise) sees only its own, shallower
stack. The catch stack backfills an exception that carries none, or only an
empty one (BT-4837). The cost is one map lookup on the error path; the success
path is untouched.
""".
-spec keep_innermost_stacktrace(map(), term()) -> map().
keep_innermost_stacktrace(#{raw_stacktrace := [_ | _]} = Already, _Stacktrace) ->
    drop_legacy_stacktrace(Already);
keep_innermost_stacktrace(Already, Stacktrace) ->
    %% None captured (or only a legacy `stacktrace`, which the raw capture replaces
    %% so the map keeps one stacktrace source).
    drop_legacy_stacktrace(Already#{raw_stacktrace => capture_stacktrace(Stacktrace)}).

%% Remove the `stacktrace` key only an older node or code version writes.
-spec drop_legacy_stacktrace(map()) -> map().
drop_legacy_stacktrace(#{stacktrace := _} = Exception) -> maps:remove(stacktrace, Exception);
drop_legacy_stacktrace(Exception) -> Exception.

-doc """
Idempotent exception wrapper with Erlang exception type.

Like ensure_wrapped/2 but also accepts the Erlang exception class atom
(error, exit, throw) from the try/catch <Type, Error, Stack> triple.
Maps exit → erlang_exit kind, throw → erlang_throw kind so that
ExitError/ThrowError classes are used instead of RuntimeError.
""".
-spec ensure_wrapped(atom(), term(), list()) -> map().
%% `erlang_class` records how `pass` re-raises (BT-4057). Rule: it is `exit`/`throw`
%% only when the wrapped exception's `details.reason` IS the caught term (the
%% generic exit/throw clauses below); every branch that substitutes a Beamtalk
%% exception for the caught term re-raises that exception as an `error`.
ensure_wrapped(_Type, #{?BT_CLASS_TAG_KEY := _} = Already, Stacktrace) ->
    (keep_innermost_stacktrace(Already, Stacktrace))#{erlang_class => error};
ensure_wrapped(_Type, #beamtalk_error{} = Error, Stacktrace) ->
    Wrapped = wrap(Error),
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace), erlang_class => error};
ensure_wrapped(error, undef, Stacktrace) ->
    %% BT-7120: compiled code calls the module of a class directly while that class has not changed.
    %% When that module can't be loaded, the class isn't there, as a send that looks it up says.
    case beamtalk_class_dispatch:missing_class_error(Stacktrace) of
        {ok, Error} -> ensure_wrapped(error, Error, Stacktrace);
        none -> wrap_undef(Stacktrace)
    end;
ensure_wrapped(exit, Reason, Stacktrace) ->
    Error = #beamtalk_error{
        kind = erlang_exit,
        class = undefined,
        selector = undefined,
        message = beamtalk_primitive:string_from_binary(
            beamtalk_error:term_text(Reason)
        ),
        hint = undefined,
        details = #{reason => Reason}
    },
    Wrapped = wrap(Error),
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace), erlang_class => exit};
ensure_wrapped(throw, Nlr, Stacktrace) when ?IS_NLR(Nlr) ->
    Wrapped = wrap_raw(Nlr),
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace), erlang_class => throw};
ensure_wrapped(throw, Reason, Stacktrace) ->
    Error = #beamtalk_error{
        kind = erlang_throw,
        class = undefined,
        selector = undefined,
        message = beamtalk_primitive:string_from_binary(
            beamtalk_error:term_text(Reason)
        ),
        hint = undefined,
        details = #{reason => Reason}
    },
    Wrapped = wrap(Error),
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace), erlang_class => throw};
ensure_wrapped(_Type, Other, Stacktrace) ->
    Wrapped = wrap_with_stacktrace(Other, Stacktrace),
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace), erlang_class => error}.

%% An `undef` that is no missing class.
-spec wrap_undef(term()) -> map().
wrap_undef(Stacktrace) ->
    %% A Beamtalk class is shown as `Class>>selector`; foreign Erlang stays
    %% `module:function/arity` (ADR 0139). Any compiled Beamtalk module also
    %% carries the raw MFA in `details`: for one that is not a registered
    %% class it usually means a compiler bug, and the raw name is the diagnosis.
    {Message, Details} =
        case Stacktrace of
            [{Mod, Fun, ArgsOrArity, _} | _] ->
                Arity =
                    if
                        is_list(ArgsOrArity) -> length(ArgsOrArity);
                        is_integer(ArgsOrArity) -> ArgsOrArity;
                        true -> 0
                    end,
                Mfa = {Mod, Fun, Arity},
                Rendered = beamtalk_stack_frame:render_mfa(Mfa),
                Msg = <<"Undefined function: ", Rendered/binary>>,
                case beamtalk_module_name:is_compiled_beamtalk_module(Mod) of
                    true -> {Msg, #{reason => undef, mfa => beamtalk_stack_frame:raw_mfa(Mfa)}};
                    false -> {Msg, #{reason => undef}}
                end;
            _ ->
                {<<"Undefined function">>, #{reason => undef}}
        end,
    GenError = #beamtalk_error{
        kind = runtime_error,
        class = undefined,
        selector = undefined,
        message = beamtalk_primitive:string_from_binary(Message),
        hint = beamtalk_primitive:string_from_binary(
            <<"Check that the module is loaded and the function exists">>
        ),
        details = Details
    },
    Wrapped = #{?BT_CLASS_TAG_KEY => kind_to_class(runtime_error), error => GenError},
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace), erlang_class => error}.

%% `wrap/1`, but a raw reason is classified with the caught stacktrace in its
%% context, so `wrap_raw/2` can read the `error_info` the BEAM attached (a
%% failed binary construction names its segment, BT-4406).
-spec wrap_with_stacktrace(term(), term()) -> map().
wrap_with_stacktrace(#beamtalk_error{} = Error, _Stacktrace) ->
    wrap(Error);
wrap_with_stacktrace(Reason, Stacktrace) when is_list(Stacktrace) ->
    wrap_raw(Reason, #{stacktrace => Stacktrace});
wrap_with_stacktrace(Reason, _Stacktrace) ->
    wrap_raw(Reason).

-doc """
The error that made a start fail, from the `Reason` of its `{error, Reason}`:
the exception object that was raised, or the Erlang term.

Two shapes carry the error together with a stacktrace: `{Class, Error, Stack}`, the
stop reason of a generated actor whose `initialize` raised, and `{Error, Stack}`,
what OTP makes of a raise in a callback. `Stack` tells them from a term of the same
size that somebody stopped with (`{error, enoent, Path}`), which is the error itself.
In the first one `Stack` is the raw trace of `safe_dispatch`, which only generated code
can turn into frames, if the actor was compiled before BT-6936. A Beamtalk error keeps the frames there are, as one caught by `on:do:`
does; for an Erlang term they are dropped. `{'EXIT', Reason}` is what a supervisor
makes of a start function that raised. Any other reason (`timeout`, a
`{stop, Reason}` of a backing gen_server) is the error itself.
""".
-spec start_cause(term()) -> term().
start_cause({Class, Error, Stack} = Reason) when
    Class =:= error; Class =:= exit; Class =:= throw
->
    case is_frames(Stack) orelse is_raw_trace(Stack) of
        true -> start_cause(Error, Stack);
        false -> Reason
    end;
start_cause({Error, Stack} = Reason) when is_list(Stack) ->
    case is_frames(Stack) of
        true -> start_cause(Error, Stack);
        false -> Reason
    end;
start_cause({'EXIT', Reason}) ->
    start_cause(Reason);
start_cause(#beamtalk_error{} = Error) ->
    wrap(Error);
start_cause(Reason) ->
    Reason.

-spec start_cause(term(), term()) -> term().
start_cause(#beamtalk_error{} = Error, Stack) ->
    ensure_wrapped(wrap(Error), Stack);
start_cause(#{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{}} = Exception, Stack) ->
    ensure_wrapped(Exception, Stack);
start_cause(Term, _Stack) ->
    Term.

-spec is_frames(term()) -> boolean().
is_frames([{Module, Function, _, _} | _]) -> is_atom(Module) andalso is_atom(Function);
is_frames(_) -> false.

%% A trace as Core Erlang's `catch` binds it, before `primop 'build_stacktrace'`:
%% the VM's `{Trace, true | Args, ErrorInfo}`. `start_cause_of_a_raw_trace_test_`
%% checks the shape against the VM.
-spec is_raw_trace(term()) -> boolean().
is_raw_trace({Trace, Args, ErrorInfo}) ->
    is_integer(Trace) andalso (Args =:= true orelse is_list(Args)) andalso is_list(ErrorInfo);
is_raw_trace(_) ->
    false.

-doc """
Idempotent exception wrapper with a dispatch breadcrumb.

Like ensure_wrapped/3 but threads a dispatch `Context` (a map that may carry
`selector` and `class` for the active send) into `wrap_raw/2`, so raw Erlang
errors escaping a send are classified *and* located.

The breadcrumb is consulted only here, on the error path, so successful
dispatch is unaffected. Already-wrapped exceptions pass through untouched so
the *innermost* frame's classification wins — an outer frame never overwrites a
more specific inner one. `undef`, `exit`, `throw`, and `#beamtalk_error{}` keep
their existing ensure_wrapped/3 handling.
""".
-spec ensure_wrapped(atom(), term(), list(), map()) -> map().
ensure_wrapped(_Type, #{?BT_CLASS_TAG_KEY := _} = Already0, Stacktrace, _Context) ->
    Already = Already0#{erlang_class => error},
    %% Innermost classification already applied — preserve it and any stacktrace it
    %% already carries. Backfill from this frame only when absent, so stacktrace
    %% capture never regresses versus ensure_wrapped/3 (which always attached one).
    case has_stacktrace(Already) of
        true -> Already;
        false -> Already#{raw_stacktrace => capture_stacktrace(Stacktrace)}
    end;
ensure_wrapped(error, Reason, Stacktrace, Context) when
    map_size(Context) > 0, Reason =/= undef, not is_record(Reason, beamtalk_error)
->
    Wrapped = wrap_raw(Reason, Context#{stacktrace => Stacktrace}),
    Wrapped#{raw_stacktrace => capture_stacktrace(Stacktrace), erlang_class => error};
ensure_wrapped(Type, Reason, Stacktrace, _Context) ->
    ensure_wrapped(Type, Reason, Stacktrace).

-doc """
Dispatch a message to an Exception object.

Exception objects expose the underlying `#beamtalk_error{}` fields.
Matches any exception hierarchy class (Exception, Error, RuntimeError, etc.).
""".
-spec dispatch(atom(), list(), map()) -> term().
dispatch('message', [], #{error := Error}) ->
    %% BT-4173: the record type guarantees a tagged String (all
    %% constructors tag; see beamtalk.hrl).
    Error#beamtalk_error.message;
dispatch('hint', [], #{error := Error}) ->
    case Error#beamtalk_error.hint of
        undefined -> nil;
        Hint -> Hint
    end;
dispatch('kind', [], #{error := Error}) ->
    Error#beamtalk_error.kind;
dispatch('selector', [], #{error := Error}) ->
    case Error#beamtalk_error.selector of
        undefined -> nil;
        Selector -> Selector
    end;
dispatch('errorClass', [], #{error := Error}) ->
    %% BT-4227: raw exit/throw/undef and `signal_message/1` errors carry no
    %% class (`undefined`); answer nil rather than leaking the sentinel.
    case Error#beamtalk_error.class of
        undefined -> nil;
        Class -> Class
    end;
dispatch('reason', [], #{error := #beamtalk_error{details = Details}}) ->
    raw_reason(Details);
dispatch('reason', [], _) ->
    nil;
dispatch('details', [], #{error := #beamtalk_error{details = Details}}) ->
    %% BT-4174: a nested raw record answers as an Exception object.
    %% BT-4159: `signal_reason` is surfaced by `reason`, not `details`; so is
    %% the original error of a failed start. The other keys are marks for the runtime.
    maps:map(
        fun(_Key, Value) -> wrap_detail(Value) end,
        maps:without(
            [
                signal_reason,
                signalled_class,
                ?BT_START_CAUSE_KEY,
                ?BT_CONFIG_REJECTION_KEY,
                ?BT_UNANSWERED_KEY,
                ?BT_NEAR_KEY
            ],
            Details
        )
    );
dispatch('details', [], _) ->
    #{};
dispatch('printString', [], #{error := Error}) ->
    %% BT-4170: `format/1` renders raw bytes; `printString` answers a `String`.
    beamtalk_primitive:string_from_binary(beamtalk_error:format(Error));
dispatch('stackTrace', [], Self) ->
    %% `[]` when no stacktrace was captured (e.g. a signal-time error without
    %% a catch).
    %% Default visibility (ADR 0139): hidden frames are collapsed, not dropped;
    %% `frames/1` answers the full ordered list.
    beamtalk_stack_frame:visible_frames(frames(Self));
dispatch('fullStackTrace', [], Self) ->
    %% Every captured frame, innermost first, hidden ones flagged (`isHidden`).
    frames(Self);
dispatch('class', [], #{?BT_CLASS_TAG_KEY := Class}) ->
    %% BT-6638: the class object, as `x perform: #class` and `x class` agree.
    beamtalk_primitive:class_of_object_by_name(Class);
dispatch('signal', [], Self) ->
    signal_instance(Self);
dispatch('pass', [], #{erlang_class := Class} = Self) ->
    pass(Class, raise_stacktrace(Self), Self);
dispatch('pass', [], Self) ->
    %% Never caught (e.g. a fresh `Exception new`) — behaves exactly like signal.
    signal_instance(Self);
dispatch('signal:', [Message], #{error := #beamtalk_error{} = Error}) ->
    %% BT-6198: re-signalling a caught exception keeps its kind and class.
    resignal_message(Message, Error);
dispatch('signal:', [Message], #{?BT_CLASS_TAG_KEY := ClassName}) ->
    %% Preserve exception class name from the signaling object
    signal_message(Message, ClassName).

-doc "Wrap a possibly-undefined hint for `wrap_classified/6` (BT-4170).".
-spec wrap_hint(binary() | undefined) -> {beamtalk_string, binary()} | undefined.
wrap_hint(undefined) ->
    undefined;
wrap_hint(Hint) when is_binary(Hint) ->
    beamtalk_primitive:string_from_binary(Hint).

-spec signal_instance(map()) -> no_return().
signal_instance(#{error := Error}) ->
    raise_signal(Error);
signal_instance(#{?BT_CLASS_TAG_KEY := ClassName}) ->
    %% New exception instance (no error field yet) — create and raise
    signal_from_class(ClassName).

-doc """
Re-raise a caught exception unchanged (`Exception>>pass`, BT-4057).

`erlang_class` (set by `ensure_wrapped/3,4`) is `exit`/`throw` only when the
wrapped exception's `details.reason` is exactly the term that was caught, and
`pass` then re-raises that term with that class. Every other case re-raises the
wrapped exception itself as an `error` (the caught value already was a Beamtalk
exception, or was substituted by one). The
stacktrace is the one captured at catch time (`raise_stacktrace/1`; argument
values were already dropped then).
""".
-spec pass(atom(), list(), map()) -> no_return().
pass(Class, Stacktrace, #{error := #beamtalk_error{details = #{reason := Reason}}}) when
    Class =:= exit; Class =:= throw
->
    erlang:raise(Class, Reason, Stacktrace);
pass(_Class, Stacktrace, Self) ->
    erlang:raise(error, Self, Stacktrace).

-doc """
Normalise a caught Erlang stacktrace for storage under `raw_stacktrace`
(BT-4115).

A frame whose third element is the argument list (the top frame of a
`function_clause`/`undef`) is reduced to its arity, so no argument terms (funs,
pids, large binaries) are retained or shipped across processes or nodes, just
as the StackFrame objects built from it never carried them. Everything else is
kept as caught, so `pass` can re-raise it directly.

This runs on every caught raise, and almost no stacktrace holds arguments, so
the list is copied only when one does; otherwise it is answered as it is
(BT-6688). It cannot be left for the first read: until then the exception would
keep the arguments alive, and carry them when it is sent or logged. Every
frame is checked, not only the top one: `erlang:raise/3` accepts any list.
""".
-spec capture_stacktrace(term()) -> list().
capture_stacktrace(Stacktrace) when is_list(Stacktrace) ->
    case has_frame_args(Stacktrace) of
        true -> [drop_frame_args(Frame) || Frame <- Stacktrace];
        false -> Stacktrace
    end;
capture_stacktrace(_) ->
    [].

%% Does any frame hold an argument list? The first clause only makes the common
%% case cheap: it passes four argument-free frames per call.
-spec has_frame_args(list()) -> boolean().
has_frame_args([{_, _, A1, _}, {_, _, A2, _}, {_, _, A3, _}, {_, _, A4, _} | Rest]) when
    is_integer(A1), is_integer(A2), is_integer(A3), is_integer(A4)
->
    has_frame_args(Rest);
has_frame_args([{_, _, Args, _} | _]) when is_list(Args) ->
    true;
has_frame_args([_ | Rest]) ->
    has_frame_args(Rest);
has_frame_args([]) ->
    false.

-spec drop_frame_args(term()) -> term().
drop_frame_args({M, F, Args, Location}) when is_list(Args) ->
    {M, F, length(Args), Location};
drop_frame_args(Frame) ->
    Frame.

-doc """
Whether an exception already carries a captured stacktrace, under either a
non-empty `raw_stacktrace` (an empty one is none, so a later catch backfills it, BT-4850) or the legacy `stacktrace` key (StackFrame objects, as
built by an older node or code version before BT-4115).
""".
-spec has_stacktrace(map()) -> boolean().
has_stacktrace(#{raw_stacktrace := [_ | _]}) -> true;
has_stacktrace(#{raw_stacktrace := _}) -> false;
has_stacktrace(Exception) -> is_map_key(stacktrace, Exception).

-doc """
The StackFrame objects for an exception's captured stacktrace (BT-4115).

Built here, when read, from the raw stacktrace stored at catch time, so class
names are resolved at read time rather than at catch time. An exception that
arrived from another node therefore resolves its class names against the
reading node's class table, not the node that caught it. Falls back to a
legacy `stacktrace` key (already-built StackFrame objects from an older node or
code version), and answers `[]` when nothing was captured.
""".
-spec frames(map()) -> list().
frames(#{raw_stacktrace := Raw}) ->
    beamtalk_stack_frame:wrap(Raw);
frames(#{stacktrace := Frames}) when is_list(Frames) ->
    Frames;
frames(_) ->
    [].

-doc """
The stacktrace to show for a caught exception: the raise-site stack the
exception carries when it has one, else the stack of the catch (BT-4850).

An exception that crossed a process (an actor reply)
keeps the callee's stack, which is the one that names where it
happened; the catch stack of the process that finally caught it only shows the
caller. A bare Erlang reason carries nothing, so its catch stack is the only
one. The single rule behind the `beamtalk run` and `beamtalk test` traces.
""".
-spec raise_site_stacktrace(term(), list()) -> list().
raise_site_stacktrace(#{?BT_CLASS_TAG_KEY := _} = Exception, CatchStacktrace) ->
    case raise_stacktrace(Exception) of
        [] -> CatchStacktrace;
        Carried -> Carried
    end;
raise_site_stacktrace(_Reason, CatchStacktrace) ->
    CatchStacktrace.

%% The Erlang stacktrace `pass` re-raises with: the raw capture as-is, else one
%% rebuilt from legacy StackFrame objects, else none.
-spec raise_stacktrace(map()) -> list().
raise_stacktrace(#{raw_stacktrace := Raw}) ->
    Raw;
raise_stacktrace(#{stacktrace := Frames}) ->
    rebuild_stacktrace(Frames);
raise_stacktrace(_) ->
    [].

-spec rebuild_stacktrace(term()) -> list().
rebuild_stacktrace(Frames) when is_list(Frames) ->
    lists:filtermap(
        fun
            (
                #{
                    module := M,
                    function := F,
                    arity := A,
                    file := File,
                    line := Line
                }
            ) when
                is_atom(M), M =/= undefined, is_atom(F), F =/= undefined, is_integer(A), A >= 0
            ->
                FileInfo =
                    case File of
                        File0 when is_binary(File0) -> [{file, binary_to_list(File0)}];
                        _ -> []
                    end,
                LineInfo =
                    case Line of
                        Line0 when is_integer(Line0) -> [{line, Line0}];
                        _ -> []
                    end,
                {true, {M, F, A, FileInfo ++ LineInfo}};
            (_) ->
                false
        end,
        Frames
    );
rebuild_stacktrace(_) ->
    [].

-doc """
The raw Erlang term an exception wraps, for `Exception>>reason` (BT-3954).

Producers record it under different `details` keys, checked in order:

* `?BT_START_CAUSE_KEY` — the original error of a failed start
  (`beamtalk_error:with_start_cause/2`): an Exception, or an Erlang term;
* `signal_reason` — `signal:reason:` (BT-4159), any term, including `nil`;
* `reason` — `wrap_raw/2` (raw `error:` via `on:do:`, the `R` of an FFI
  `{error, R}`) and `ensure_wrapped/3` (`exit:`/`throw:`/`undef`);
* `erlang_error` — the FFI proxy's specific `badarg`/`badarith`/
  `function_clause` clauses (`beamtalk_erlang_proxy:raise_wrapped_error/7`);
* `original_reason` — raw errors escaping a runtime-defined actor method or
  DNU handler (`beamtalk_actor`).

Under the last three keys, a recorded value that is itself a Beamtalk exception
(a `#beamtalk_error{}` or its wrapped map, e.g. `Error signal:` inside a
runtime-defined actor method) is not a raw Erlang term, so it answers `nil`, as
does an exception with no recorded term.
""".
-spec raw_reason(map()) -> term().
raw_reason(#{?BT_START_CAUSE_KEY := Cause}) ->
    wrap_detail(Cause);
raw_reason(#{signal_reason := Reason}) ->
    %% BT-4159: the caller-supplied term, answered as-is (a raw record, or an
    %% Exception passed as the reason, comes back as an Exception).
    wrap_detail(Reason);
raw_reason(Details) ->
    raw_reason_from(Details, [reason, erlang_error, original_reason]).

-spec raw_reason_from(map(), [atom()]) -> term().
raw_reason_from(_Details, []) ->
    nil;
raw_reason_from(Details, [Key | Rest]) ->
    case Details of
        #{Key := #beamtalk_error{}} -> nil;
        #{Key := #{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{}}} -> nil;
        #{Key := Reason} -> Reason;
        _ -> raw_reason_from(Details, Rest)
    end.

-doc """
Present one `details` value to Beamtalk, for `Exception>>details` (BT-4174).

A nested raw `#beamtalk_error{}` answers as an Exception object and Erlang's
`undefined` as `nil`, as `hint`/`selector` do. Every other value is the
recorded term as-is: a raw binary stays a `Binary` (only its producer knows
whether it is text).
""".
-spec wrap_detail(term()) -> term().
wrap_detail(#beamtalk_error{} = Error) -> wrap(Error);
wrap_detail(undefined) -> nil;
wrap_detail(Value) -> Value.

-doc "Check if Exception responds to a selector.".
-spec has_method(atom()) -> boolean().
has_method('message') -> true;
has_method('hint') -> true;
has_method('kind') -> true;
has_method('selector') -> true;
has_method('errorClass') -> true;
has_method('reason') -> true;
has_method('details') -> true;
has_method('printString') -> true;
has_method('stackTrace') -> true;
has_method('fullStackTrace') -> true;
has_method('class') -> true;
has_method('signal') -> true;
has_method('signal:') -> true;
has_method('pass') -> true;
has_method(_) -> false.

-doc """
Raise `Error` as a deliberate Beamtalk signal (BT-4115).

The Exception signal API (`signal`, `signal:`, `signal:reason:`, class- and
instance-side) raises through here. It wraps like `beamtalk_error:raise/1` and
also sets the internal `'$beamtalk_signal'` marker, which `is_signal/1` tests.
Errors raised by `beamtalk_error:raise/1` never carry it: runtime errors
(does_not_understand, type_error, arity, FFI errors), and also `self error:`
and `signalKind:class:selector:hint:`, which stdlib code uses for runtime
errors such as index_out_of_bounds. So the marker tells a deliberate signal
from a runtime failure whatever kind a caller chose.
""".
-spec raise_signal(#beamtalk_error{}) -> no_return().
raise_signal(#beamtalk_error{} = Error) ->
    %% Built in one step, not wrap/1 then an update, to allocate one map.
    error(#{
        ?BT_CLASS_TAG_KEY => exception_class(Error),
        error => Error,
        '$beamtalk_signal' => true
    }).

-doc """
Was this raised value a deliberate signal (`raise_signal/1`), rather than a
runtime error or a raw Erlang crash? It is the one place that reads the
marker `raise_signal/1` sets.
""".
-spec is_signal(term()) -> boolean().
is_signal(#{'$beamtalk_signal' := true, error := #beamtalk_error{}}) -> true;
is_signal(_) -> false.

-doc """
Raise an exception.

Used internally for various error signaling scenarios.
""".
-spec signal(Kind :: atom()) -> no_return().
signal(Kind) when is_atom(Kind) ->
    Error = beamtalk_error:new(Kind, 'Exception'),
    raise_signal(Error).

-doc """
Raise a new Error exception with the given message.

Usage: `Exception signal: 'something went wrong'`
""".
-spec signal_message(term()) -> no_return().
signal_message({beamtalk_string, _} = Message) ->
    %% BT-4170: a `String` message stores tagged, as-is.
    Error = #beamtalk_error{
        kind = signal,
        class = undefined,
        selector = undefined,
        message = Message,
        hint = undefined,
        details = #{}
    },
    raise_signal(Error);
signal_message(Message) when is_binary(Message) ->
    signal_message(beamtalk_primitive:string_from_binary(Message));
signal_message(Message) when is_atom(Message) ->
    signal_message(atom_to_binary(Message, utf8));
signal_message(Message) ->
    %% Convert other types to binary for robustness
    signal_message(beamtalk_error:term_text(Message)).

-doc """
Raise a new exception with a message, preserving the exception class.

Used when signal: is called on a user-defined exception instance.
The exception class is taken from the signaling object's $beamtalk_class.
""".
-spec signal_message(term(), atom()) -> no_return().
signal_message(Message, ExceptionClass) ->
    signal_message(Message, ExceptionClass, #{}).

-spec signal_message(term(), atom(), map()) -> no_return().
signal_message(Message, ExceptionClass, Details) ->
    Error = #beamtalk_error{
        kind = class_to_kind(ExceptionClass),
        class = ExceptionClass,
        selector = undefined,
        message = to_message(Message),
        hint = undefined,
        details = Details#{signalled_class => true}
    },
    raise_signal(Error).

-doc """
Normalise a signal message to the tagged `String` a `#beamtalk_error{}` stores
(BT-4170): a tagged string as-is, a binary or atom converted, anything else
rendered with `~tp`.
""".
-spec to_message(term()) -> {beamtalk_string, binary()}.
to_message({beamtalk_string, _} = Message) ->
    Message;
to_message(Message) when is_binary(Message) ->
    beamtalk_primitive:string_from_binary(Message);
to_message(Message) when is_atom(Message) ->
    to_message(atom_to_binary(Message, utf8));
to_message(Message) ->
    to_message(beamtalk_error:term_text(Message)).

-doc """
Re-signal a caught exception with a new message (`e signal: msg`, BT-6198).

The caught `#beamtalk_error{}` is kept whole (kind, class, selector, hint,
details), so a handler for the original error still matches. Rebuilding it
from the class name alone would lose any kind `class_to_kind/1` cannot derive.
""".
-spec resignal_message(term(), #beamtalk_error{}) -> no_return().
resignal_message(Message, #beamtalk_error{} = Error) ->
    raise_signal(Error#beamtalk_error{message = to_message(Message)}).

-doc """
Raise a new exception from a class instance without a message.

Used when signal (no args) is called on a new exception instance
that has $beamtalk_class but no error field yet.
""".
-spec signal_from_class(atom()) -> no_return().
signal_from_class(ClassName) ->
    Error = #beamtalk_error{
        kind = class_to_kind(ClassName),
        class = ClassName,
        selector = undefined,
        message = beamtalk_primitive:string_from_binary(atom_to_binary(ClassName, utf8)),
        hint = undefined,
        details = #{signalled_class => true}
    },
    raise_signal(Error).

-doc """
Class-side signal: raise an exception with message from a class object.

Called by `Exception signal: "msg"` or `MyCustomError signal: "msg"`.
Extracts the class name from the ClassSelf record and delegates to signal_message/2.
""".
-spec class_signal_message(term(), beamtalk_class_object:t() | atom() | term()) -> no_return().
class_signal_message(Message, ClassSelf) when ?IS_CLASS_OBJECT(ClassSelf) ->
    signal_message(Message, beamtalk_class_object:name(ClassSelf));
class_signal_message(Message, ClassName) when ?IS_CLASS_NAME_ATOM(ClassName) ->
    %% BT-4115: a class-literal send (`Error signal: m`) raises in the caller
    %% and passes the class-name atom, used as-is.
    signal_message(Message, ClassName);
class_signal_message(Message, _ClassSelf) ->
    %% Fallback: if ClassSelf is not a beamtalk_object, signal as generic Exception
    signal_message(Message, 'Exception').

-doc """
Class-side `signal:reason:` (BT-4159): like `class_signal_message/2` but records
`Reason` (any term) under `details.signal_reason`, which `Exception>>reason`
answers (checked before the FFI-wrapper keys) and `beamtalk_error:format/1`
shows in uncaught reports. Being plain data in the record, it survives
cross-process propagation.
""".
-spec class_signal_message_reason(term(), term(), beamtalk_class_object:t() | term()) ->
    no_return().
class_signal_message_reason(Message, Reason, ClassSelf) when ?IS_CLASS_OBJECT(ClassSelf) ->
    signal_message(Message, beamtalk_class_object:name(ClassSelf), #{signal_reason => Reason});
class_signal_message_reason(Message, Reason, ClassName) when ?IS_CLASS_NAME_ATOM(ClassName) ->
    %% BT-4115: class-literal send raised in the caller (see class_signal_message/2).
    signal_message(Message, ClassName, #{signal_reason => Reason});
class_signal_message_reason(Message, Reason, _ClassSelf) ->
    signal_message(Message, 'Exception', #{signal_reason => Reason}).

-doc """
Class-side signal: raise an exception from a class object (no message).

Called by `Exception signal` or `MyCustomError signal`.
Extracts the class name from the ClassSelf record and delegates to signal_from_class/1.
""".
-spec class_signal(beamtalk_class_object:t() | atom() | term()) -> no_return().
class_signal(ClassSelf) when ?IS_CLASS_OBJECT(ClassSelf) ->
    signal_from_class(beamtalk_class_object:name(ClassSelf));
class_signal(ClassName) when ?IS_CLASS_NAME_ATOM(ClassName) ->
    %% BT-4115: class-literal send raised in the caller (see class_signal_message/2).
    signal_from_class(ClassName);
class_signal(_ClassSelf) ->
    signal_from_class('Exception').

-doc """
Signal a named error kind with a caller-supplied hint, from pure Beamtalk.

Backs `Exception class >> signalKind:class:selector:hint:` — the
sanctioned, first-class way for pure-Beamtalk code (core or third-party
package) to signal any named kind (`index_out_of_bounds`, `empty_collection`,
or any kind in the Beamtalk `ExceptionKind` type) with a hint specific to the
call site, instead of the generic `user_error` kind `self error:` always
raises. Unlike `class_signal_message/2`/`class_signal/1`,
`Kind`/`Class`/`Selector`/`Hint` are all caller-supplied, so the receiver's
own class plays no role here — this is exported by selector name only, not
by which `Exception` subclass it was sent to.
""".
-spec class_signal_kind(atom(), atom(), atom(), {beamtalk_string, binary()} | binary()) ->
    no_return().
class_signal_kind(Kind, Class, Selector, Hint) ->
    %% Not raise_signal/1: stdlib collections use this for runtime errors
    %% (index_out_of_bounds, empty_collection), which must keep an error-level
    %% record when they escape a class method (BT-4115).
    beamtalk_error:raise(beamtalk_error:new(Kind, Class, Selector, Hint)).
