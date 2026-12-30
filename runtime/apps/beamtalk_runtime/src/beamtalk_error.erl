%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_error).
-moduledoc """
Error construction and formatting helpers.

This module provides helper functions for creating and formatting
beamtalk_error records. All runtime errors should use these helpers
to ensure consistent error messages and structure.

See docs/internal/design-self-as-object.md Section 3.8 for error taxonomy.
""".
-ifdef(TEST).
-export([format_with_near/2]).
-endif.

-include("beamtalk.hrl").
-include("beamtalk_removed_names.hrl").

-export([
    chars_to_binary/1,
    format_text/2,
    term_text/1,
    new/2,
    new/3,
    new/4,
    new_fmt/5,
    bad_value/5,
    supervisor_reserved_name/3,
    name_registered/3,
    with_message_fmt/3,
    with_message/2,
    render_text/1,
    with_selector/2,
    with_hint/2,
    with_details/2,
    with_near/3,
    with_start_cause/2,
    as_config_rejection/1,
    is_config_rejection/1,
    as_unanswered/1,
    is_unanswered/1,
    format/1,
    format_with_near/1,
    format_safe/1,
    format_safe/2,
    extract_beamtalk_error/2,
    raise/1,
    node_down/3,
    timeout/3,
    timeout/4,
    actor_timeout/1,
    actor_timeout/3,
    slow_actor/4,
    block_arity/2,
    stray_return/1,
    actor_dead/2,
    actor_dead/3,
    stale_handle/3,
    does_not_understand/2,
    class_does_not_understand/2,
    method_not_there/4,
    no_class_message/1,
    raise_type_error/3,
    raise_type_error/4,
    raise_type_error_message/3,
    raise_subclass_responsibility/4,
    raise_arg_type/6,
    raise_late_unassigned/4,
    raise_pattern_mismatch/2,
    generate_message/3,
    format_reason/2,
    is_does_not_understand/1,
    removed_method_hint/3,
    removed_class_hint/2,
    is_unknown_field/1,
    start_reason_hint/1,
    former_actor_hint/1,
    tag_start_failure/1
]).

%% The hint of `does_not_understand/2`. Compiled modules hold it too, also those of
%% before BT-7377.
-define(DNU_HINT, <<"Check spelling or use 'respondsTo:' to verify method exists">>).
%% The hint of `actor_dead/2`.
-define(ACTOR_DEAD_HINT, <<"Use 'isAlive' to check, or use monitors for lifecycle events">>).

%% The hint of `actor_timeout/3`.
-define(ACTOR_TIMEOUT_HINT, <<
    "Actor did not respond within the timeout period. "
    "The actor may be slow, overloaded, or deadlocked"
>>).
%% The hint of `block_arity/2`.
-define(BLOCK_ARITY_HINT, <<
    "Check that your block has the right number of parameters "
    "(e.g., [:x | ...] for 1 argument)"
>>).

%% Type definition for the internal error record.
-type error() :: #beamtalk_error{}.

-doc """
Type representing a Beamtalk Exception tagged map (the wrapped form
visible to Beamtalk code and returned inside Result error values).

```erlang
-spec my_function(term()) -> beamtalk_result:t(binary(), beamtalk_error:t()).
```
""".
-type t() :: #{
    ?BT_CLASS_TAG_KEY := atom(),
    error := #beamtalk_error{}
}.
%% The name that is wrong and those near it, in the order of the text.
-type near() :: none | #{name := binary(), near := [binary(), ...]}.

-export_type([error/0, near/0, t/0]).

-doc """
Create a new error with the specified kind and class.

The message is generated automatically based on kind and class.
Use with_selector/2, with_hint/2, and with_details/2 to add more context.

Example:
  Error = beamtalk_error:new(does_not_understand, 'Integer')
""".
-spec new(atom(), atom()) -> #beamtalk_error{}.
new(Kind, Class) ->
    %% BT-4170: error messages are `String` values (tagged), so `.bt`
    %% readers (`e message`) get text that dispatches as text.
    Message = beamtalk_primitive:string_from_binary(generate_message(Kind, Class, undefined)),
    #beamtalk_error{
        kind = Kind,
        class = Class,
        selector = undefined,
        message = Message,
        hint = undefined,
        details = #{}
    }.

-doc "Create a new error with kind, class, and selector.".
-spec new(atom(), atom(), atom()) -> #beamtalk_error{}.
new(Kind, Class, Selector) ->
    with_selector(new(Kind, Class), Selector).

-doc "Create a new error with kind, class, selector, and hint.".
-spec new(atom(), atom(), atom(), term()) -> #beamtalk_error{}.
new(Kind, Class, Selector, Hint) ->
    with_hint(new(Kind, Class, Selector), Hint).

-doc """
Set the message on an existing error.

Overrides the auto-generated message with a custom one.
Used by Object>>error: for user-supplied error messages.

Example:
  Error0 = beamtalk_error:new(user_error, 'Counter'),
  Error = beamtalk_error:with_message(Error0, <<"invalid state">>)
""".
-spec with_message(#beamtalk_error{}, term()) -> #beamtalk_error{}.
with_message(Error, {beamtalk_string, _} = Message) ->
    Error#beamtalk_error{message = Message};
with_message(Error, Message) when is_binary(Message) ->
    %% BT-4170: raw binaries wrap unchecked — callers pass `~s`-formatted
    %% ASCII or already-validated text (generate_message/3, repl_errors);
    %% arbitrary bytes must go through a validating boundary first.
    Error#beamtalk_error{message = beamtalk_primitive:string_from_binary(Message)};
with_message(Error, Message) when is_atom(Message) ->
    Error#beamtalk_error{
        message = beamtalk_primitive:string_from_binary(atom_to_binary(Message, utf8))
    };
with_message(Error, Message) ->
    Error#beamtalk_error{
        message = beamtalk_primitive:string_from_binary(
            term_text(Message)
        )
    }.

-doc """
Add a selector to an existing error.

This is used when the error is related to a specific method call.
The message is regenerated to include the selector.

Example:
  Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
  Error = beamtalk_error:with_selector(Error0, 'foo')
""".
-spec with_selector(#beamtalk_error{}, atom()) -> #beamtalk_error{}.
with_selector(#beamtalk_error{kind = Kind, class = Class} = Error, Selector) ->
    %% BT-4170: see new/2 — messages are tagged `String` values.
    Message = beamtalk_primitive:string_from_binary(generate_message(Kind, Class, Selector)),
    Error#beamtalk_error{
        selector = Selector,
        message = Message
    }.

-doc """
Add a hint to an existing error.

Hints provide actionable suggestions for fixing the error.

Example:
  Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
  Error = beamtalk_error:with_hint(Error0, <<"Check spelling">>)
""".
-spec with_hint(#beamtalk_error{}, term()) -> #beamtalk_error{}.
with_hint(Error, undefined) ->
    Error;
with_hint(Error, {beamtalk_string, _} = Hint) ->
    Error#beamtalk_error{hint = Hint};
with_hint(Error, Hint) when is_binary(Hint) ->
    %% BT-4170: hints are `String` values (tagged); raw binaries wrap
    %% unchecked — see with_message/2 for the precondition.
    Error#beamtalk_error{hint = beamtalk_primitive:string_from_binary(Hint)};
with_hint(Error, Hint) when is_atom(Hint) ->
    Error#beamtalk_error{
        hint = beamtalk_primitive:string_from_binary(atom_to_binary(Hint, utf8))
    };
with_hint(Error, Hint) ->
    Error#beamtalk_error{
        hint = beamtalk_primitive:string_from_binary(
            term_text(Hint)
        )
    }.

-doc """
Add additional context details to an error.

Details is a map with additional context like arity, expected types, etc.

Example:
  Error0 = beamtalk_error:new(arity_mismatch, 'Counter'),
  Error = beamtalk_error:with_details(Error0, #{expected => 1, got => 0})
""".
-spec with_details(#beamtalk_error{}, map()) -> #beamtalk_error{}.
with_details(Error, Details) ->
    Error#beamtalk_error{details = Details}.

-doc """
Give `Error`, about a name that nothing has, the hint `Otherwise`, for when no name is
near the one `Query` tells. `format/1` looks for the near ones and puts them in the text
instead of the hint (BT-7377). `with_details/2` replaces all details, so call this last.
""".
-spec with_near(#beamtalk_error{}, beamtalk_near_names:query(), term()) -> #beamtalk_error{}.
with_near(Error, Query, Otherwise) ->
    #beamtalk_error{details = Details} = Error1 = with_hint(Error, Otherwise),
    Error1#beamtalk_error{details = Details#{?BT_NEAR_KEY => Query}}.

-doc """
Record on `Error`, the error of a start that failed, what made it fail:
`StartReason` is the `Reason` of the start's `{error, Reason}`.
`Exception>>reason` then answers the original error
(`beamtalk_exception_handler:start_cause/1`). Message, hint and the other details
stay as they are; the hint is where the reason is shown as text.

Every way to start a process that can fail in `initialize` uses this: the generated
`spawn` functions, the named and remote spawns, and the supervisor starts.
""".
-spec with_start_cause(#beamtalk_error{}, term()) -> #beamtalk_error{}.
with_start_cause(#beamtalk_error{details = Details} = Error, StartReason) ->
    Cause = beamtalk_exception_handler:start_cause(StartReason),
    Error#beamtalk_error{details = Details#{?BT_START_CAUSE_KEY => Cause}}.

-doc """
The hint of an `instantiation_error`: the `Reason` of the start's `{error, Reason}`. An
error that is itself the reason reads as its message, wrapped as an exception (the
uninitialized-field check) or not (a `native:` backing's `{stop, Error}`). A class that calls
`init` of a superclass which has none was compiled when that was an actor (BT-7128).
`with_hint/2` writes any other term out.
""".
-spec start_reason_hint(term()) -> term().
start_reason_hint(#beamtalk_error{} = Error) ->
    %% Made when the start fails, not when it is shown, so without the near names.
    {Text, none} = format_with_near(Error, fun(_Query) -> [] end),
    Text;
start_reason_hint(#{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{} = Error}) ->
    start_reason_hint(Error);
start_reason_hint({undef, [{Module, init, _Args, _Location} | _]} = Reason) ->
    case beamtalk_module_activation:extract_class_names(Module) of
        [Superclass | _] ->
            former_actor_hint(Superclass);
        [] ->
            Reason
    end;
start_reason_hint(Reason) ->
    Reason.

-doc "Why a class that was compiled as an actor can't be started: `Superclass` is no actor now.".
-spec former_actor_hint(atom()) -> binary().
former_actor_hint(Superclass) ->
    format_text(
        "its superclass ~ts was an actor and is not one any more. Load the class again",
        [Superclass]
    ).

-doc """
Tell an error that a start failed with from a refusal of the spawn itself, for the
named and remote spawns, which answer both as `{error, _}` (BT-6936). An actor's
`{stop, #beamtalk_error{}}` becomes `{error, {start_failed, Error}}`, of which
`beamtalk_actor_ffi:generic_spawn_error/3` makes the `instantiation_error`. Its
rejection of the caller's options (`as_config_rejection/1`) and any other result stay as
they are.
""".
-spec tag_start_failure(Result) -> Result | {error, {start_failed, #beamtalk_error{}}} when
    Result :: term().
tag_start_failure({error, #beamtalk_error{} = Error} = Result) ->
    case is_config_rejection(Error) of
        true -> Result;
        false -> {error, {start_failed, Error}}
    end;
tag_start_failure(Result) ->
    Result.

-doc """
Mark `Error` as an actor's rejection of the options the caller passed to
`spawnWith:`. A generated actor does it for an unknown field
(`beamtalk_class_instantiation:check_spawn_args/5`, BT-6936), and the backing of a
`native:` actor for its own options (BT-6933) by stopping with it from `init/1`:

```erlang
{stop, beamtalk_error:as_config_rejection(Error)}
```

The class's `spawn`/`spawnWith:` then raises `Error` itself. Any other stop of `init/1`,
whatever error it holds, is a failed start and raises `instantiation_error`.
""".
-spec as_config_rejection(#beamtalk_error{}) -> #beamtalk_error{}.
as_config_rejection(#beamtalk_error{details = Details} = Error) ->
    Error#beamtalk_error{details = Details#{?BT_CONFIG_REJECTION_KEY => true}}.

-doc """
Is the `Reason` of a start's `{error, Reason}` a rejection made by
`as_config_rejection/1`? Only the reason itself counts: an error inside a crash
report or a larger term was raised by other code.
""".
-spec is_config_rejection(term()) -> boolean().
is_config_rejection(#beamtalk_error{details = #{?BT_CONFIG_REJECTION_KEY := true}}) -> true;
is_config_rejection(_) -> false.

-doc """
Mark the `timeout` error `Error` as one where an actor, a supervisor or another node did
not answer in time. That makes it a `ConcurrencyError` (BT-7308); any other `timeout`, such
as a program that ran too long, is a plain `Error`. `Exception>>details` leaves the mark
out. `with_details/2` replaces all details, so mark last. `timeout/3,4` do it themselves.
""".
-spec as_unanswered(#beamtalk_error{}) -> #beamtalk_error{}.
as_unanswered(#beamtalk_error{kind = timeout, details = Details} = Error) ->
    Error#beamtalk_error{details = Details#{?BT_UNANSWERED_KEY => true}}.

-doc "Was the error marked by `as_unanswered/1`?".
-spec is_unanswered(#beamtalk_error{}) -> boolean().
is_unanswered(#beamtalk_error{details = #{?BT_UNANSWERED_KEY := true}}) -> true;
is_unanswered(#beamtalk_error{}) -> false.

-doc """
Format an error for user-facing display.

Returns a formatted error message as a binary, suitable for printing
or returning to the user. Uses user-facing names (e.g., 'self' not 'Self').

For a class or a method that is not there, the text gives the names near the one that
was asked for. They are looked for here, when the error is shown, and never when it is
raised: a program that catches it pays nothing (BT-7377).

Always returns a raw binary (Erlang-side rendering, not a `String`
value): callers that surface it to `.bt` as text must wrap it via
`beamtalk_primitive:string_from_binary/1`.

Example:
  beamtalk_error:format(Error)
  % => <<"Integer has no `iszero`. Did you mean `isZero`?">>
""".
-spec format(#beamtalk_error{}) -> binary().
format(#beamtalk_error{} = Error) ->
    {Text, _Near} = format_with_near(Error),
    Text.

-doc """
`format/1`, with the near names of the text on their own for a client that makes them
clickable: `none` when the text has none, else the name that is wrong and those names.
""".
-spec format_with_near(#beamtalk_error{}) -> {binary(), near()}.
format_with_near(Error) ->
    format_with_near(Error, fun beamtalk_near_names:find/1).

-spec format_with_near(#beamtalk_error{}, fun((beamtalk_near_names:query()) -> [binary()])) ->
    {binary(), near()}.
format_with_near(
    #beamtalk_error{message = Message, hint = Hint, details = #{signal_reason := Reason}}, _Find
) ->
    %% BT-4159: `signal:reason:` — show the reason in uncaught reports.
    Text = format_parts(Message, Hint),
    {<<Text/binary, "\nReason: ", (format_reason_term(Reason))/binary>>, none};
format_with_near(#beamtalk_error{} = Error, Find) ->
    {Message, Hint, Near} = shown_parts(Error, Find),
    {format_parts(Message, Hint), Near}.

%% The message and the hint as they are shown, and the near names in the message. A hint
%% that knows better than a near name stands; a general one gives way to it, and those that
%% only tell what the message says already are not shown at all. `Find` looks for the names.
-spec shown_parts(#beamtalk_error{}, fun((beamtalk_near_names:query()) -> [binary()])) ->
    {term(), term(), near()}.
shown_parts(Error, Find) ->
    #beamtalk_error{message = Message, hint = Hint0, details = Details} =
        Enriched = maybe_enrich_dnu_hint(Error),
    Enhanced = Hint0 =/= Error#beamtalk_error.hint,
    Hint = without_general_hint(Hint0, Message),
    Missed =
        case Details of
            #{?BT_NEAR_KEY := Query} when not Enhanced -> Query;
            _ when Hint =:= undefined -> missed(Enriched);
            _ -> none
        end,
    case Missed =/= none andalso Find(Missed) of
        [_ | _] = Near ->
            Text = beamtalk_near_names:with_near(render_text(Message), Near),
            {Text, undefined, #{name => beamtalk_near_names:name(Missed), near => Near}};
        _ ->
            {Message, Hint, none}
    end.

%% The class or method that an error without `?BT_NEAR_KEY` misses.
-spec missed(#beamtalk_error{}) -> beamtalk_near_names:query() | none.
missed(#beamtalk_error{kind = does_not_understand, class = Class, selector = Selector}) when
    Selector =/= undefined
->
    {selector, Class, instance, Selector};
missed(#beamtalk_error{kind = class_not_found, class = Class, message = Message}) when
    Class =/= unknown
->
    %% Some errors have the class that raised them there, and name the missing one in the text.
    case binary:match(render_text(Message), <<"`", (atom_to_binary(Class))/binary, "`">>) of
        nomatch -> none;
        _ -> {class, Class}
    end;
missed(_Error) ->
    none.

%% The hints that go with every error of a kind say nothing about this one, and a hint that
%% the message ends with is said already.
-spec without_general_hint(term(), term()) -> term().
without_general_hint(undefined, _Message) ->
    undefined;
without_general_hint(Hint, Message) ->
    case render_text(Hint) of
        ?DNU_HINT ->
            undefined;
        ?ACTOR_DEAD_HINT ->
            undefined;
        ?ACTOR_TIMEOUT_HINT ->
            undefined;
        ?BLOCK_ARITY_HINT ->
            undefined;
        Text ->
            Said = iolist_to_binary([" ", full_stop(Text)]),
            case binary:longest_common_suffix([Said, render_text(Message)]) =:= byte_size(Said) of
                true -> undefined;
                false -> Hint
            end
    end.

-doc """
Safely format any error term as a human-readable binary.

If the term is a `#beamtalk_error{}`, uses `format/1` to produce a rich
message with hints. For any other term, falls back to `~0p` formatting.
Never crashes — used by generated `handle_continue` to log initialize failures.
""".
-spec format_safe(term()) -> binary().
format_safe(#beamtalk_error{} = Error) ->
    try
        format(Error)
    catch
        _:_ -> format_text("~0tp", [Error])
    end;
format_safe(Nlr) when ?IS_NLR(Nlr) ->
    format_safe(stray_return(Nlr));
format_safe(Term) ->
    format_text("~0tp", [Term]).

-doc """
Safely format an error term, searching the stacktrace for a
`#beamtalk_error{}` if the primary reason is not informative (e.g.,
`{error, function_clause}`).

Used by generated `handle_continue` to produce useful log messages even
when the Erlang-level reason is a raw function_clause or case_clause.
""".
-spec format_safe(term(), term()) -> binary().
format_safe(#beamtalk_error{} = Error, _Stacktrace) ->
    format_safe(Error);
format_safe(#{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{} = Error}, _Stacktrace) ->
    format_safe(Error);
format_safe(Nlr, _Stacktrace) when ?IS_NLR(Nlr) ->
    format_safe(Nlr);
format_safe(Reason, Stacktrace) ->
    %% Try to extract a beamtalk_error from the stacktrace args
    case extract_beamtalk_error(Stacktrace, 4) of
        undefined ->
            %% Also try the reason itself (may be nested)
            case extract_beamtalk_error(Reason, 3) of
                undefined -> format_safe(Reason);
                Error -> format_safe(Error)
            end;
        Error ->
            format_safe(Error)
    end.

-doc """
Recursively search a term for a `#beamtalk_error{}` record.
Depth-limited to avoid traversing enormous state maps.
""".
-spec extract_beamtalk_error(term(), non_neg_integer()) -> #beamtalk_error{} | undefined.
%% Direct matches succeed at any depth — depth only limits further recursion
extract_beamtalk_error(#beamtalk_error{} = E, _Depth) ->
    E;
extract_beamtalk_error(#{error := #beamtalk_error{} = E}, _Depth) ->
    E;
extract_beamtalk_error(_Term, 0) ->
    undefined;
extract_beamtalk_error(T, Depth) when is_tuple(T) ->
    extract_from_tuple(T, 1, tuple_size(T), Depth - 1);
extract_beamtalk_error([H | T], Depth) ->
    case extract_beamtalk_error(H, Depth - 1) of
        undefined -> extract_beamtalk_error(T, Depth);
        Found -> Found
    end;
extract_beamtalk_error(_, _Depth) ->
    undefined.

%% Scan tuple elements for a beamtalk_error.
-spec extract_from_tuple(tuple(), pos_integer(), non_neg_integer(), non_neg_integer()) ->
    #beamtalk_error{} | undefined.
extract_from_tuple(_T, I, Size, _Depth) when I > Size ->
    undefined;
extract_from_tuple(T, I, Size, Depth) ->
    case extract_beamtalk_error(element(I, T), Depth) of
        undefined -> extract_from_tuple(T, I + 1, Size, Depth);
        Found -> Found
    end.

%% BT-4159 / BT-4230: render a `signal:reason:` term Beamtalk-style.
%% A small walker that never messages an actor directly:
%% strings print quoted, symbols with `#`, lists as `#(..)`, wrapped Exceptions
%% via `format/1`. A value object whose class overrides `printString` (it may
%% hide a field) prints through the override, bounded and never raising
%% (`beamtalk_value_print`, BT-6787); any other map is walked like a list.
%% Depth and total size are bounded so a large reason cannot flood a report.
-define(REASON_MAX_DEPTH, 20).
-define(REASON_MAX_BYTES, 2048).
-define(REASON_MAX_ELEMS, 50).
%% Total node budget: bounds the *work* (shared subterms can expand
%% exponentially), not just the output size.
-define(REASON_MAX_NODES, 500).
-spec format_reason_term(term()) -> binary().
format_reason_term(Reason) ->
    {Doc, _Left} = beamtalk_value_print:with_scope(fun() ->
        reason_doc(Reason, ?REASON_MAX_DEPTH, ?REASON_MAX_NODES)
    end),
    case unicode:characters_to_binary(Doc) of
        Bin when is_binary(Bin) ->
            truncate_reason(Bin);
        _ ->
            %% Invalid encoding somewhere inside: never raise from the formatter.
            truncate_reason(
                chars_to_binary(
                    io_lib:format(
                        "~0tP", [beamtalk_value_redaction:redact(Reason), ?REASON_MAX_DEPTH], [
                            {chars_limit, ?REASON_MAX_BYTES}
                        ]
                    )
                )
            )
    end.

-spec truncate_reason(binary()) -> binary().
truncate_reason(Bin) when byte_size(Bin) =< ?REASON_MAX_BYTES ->
    Bin;
truncate_reason(Bin) ->
    %% Cut on a UTF-8 boundary: drop trailing partial sequence bytes.
    Safe = beamtalk_text:utf8_prefix(Bin, ?REASON_MAX_BYTES),
    <<Safe/binary, "...">>.

-spec reason_doc(term(), integer(), integer()) -> {iodata(), integer()}.
reason_doc(_Term, Depth, Budget) when Depth =< 0; Budget =< 0 ->
    {<<"...">>, Budget};
reason_doc({beamtalk_string, Bin}, _Depth, B) when is_binary(Bin) ->
    {Cut, Marker} = cut_binary(Bin),
    {[beamtalk_primitive:print_string({beamtalk_string, Cut}), Marker], B - 1};
reason_doc(#{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{} = Err}, _Depth, B) ->
    {format(Err), B - 1};
reason_doc(#beamtalk_error{} = Err, _Depth, B) ->
    {format(Err), B - 1};
reason_doc('$reason_elided', _Depth, B) ->
    {<<"...">>, B};
reason_doc(true, _Depth, B) ->
    {<<"true">>, B - 1};
reason_doc(false, _Depth, B) ->
    {<<"false">>, B - 1};
reason_doc(nil, _Depth, B) ->
    {<<"nil">>, B - 1};
reason_doc(Atom, _Depth, B) when is_atom(Atom) ->
    %% BT-6247: the source literal, quoted when the bare spelling would not read back.
    {beamtalk_primitive:symbol_literal(atom_to_binary(Atom, utf8)), B - 1};
reason_doc(N, _Depth, B) when is_integer(N) ->
    {integer_to_binary(N), B - 1};
reason_doc(F, _Depth, B) when is_float(F) ->
    {float_to_binary(F, [short]), B - 1};
reason_doc(Bin, _Depth, B) when is_binary(Bin) ->
    %% A bare binary prints the way `Binary printString` does (pure clause).
    {Cut, Marker} = cut_binary(Bin),
    {[beamtalk_primitive:print_string(Cut), Marker], B - 1};
reason_doc(List, Depth, B) when is_list(List) ->
    %% Split before rendering so the work is bounded by the element cap, not by
    %% the list's length.
    {Heads, Rest} = beamtalk_list_shape:split(List, ?REASON_MAX_ELEMS),
    {Elements, Tail} =
        case Rest of
            [_ | _] -> {Heads ++ ['$reason_elided'], []};
            _ -> {Heads, Rest}
        end,
    {Elems, B1} = reason_elems(Elements, Depth - 1, B - 1),
    {TailDocs, B2} = reason_tail(Tail, Depth - 1, B1),
    {[<<"#(">>, lists:join(<<", ">>, Elems), TailDocs, <<")">>], B2};
reason_doc(Tuple, Depth, B) when is_tuple(Tuple) ->
    {Elems, B1} = reason_elems(cap_elems(tuple_to_list(Tuple)), Depth - 1, B - 1),
    {[<<"{">>, lists:join(<<", ">>, Elems), <<"}">>], B1};
reason_doc(Map, Depth, B) when is_map(Map) ->
    reason_map(beamtalk_tagged_map:class_of(Map), Map, Depth, B);
reason_doc(Other, Depth, B) ->
    {io_lib:format("~0tP", [Other, Depth], [{chars_limit, ?REASON_MAX_BYTES}]), B - 1}.

-spec reason_map(atom(), map(), integer(), integer()) -> {iodata(), integer()}.
reason_map(undefined, Map, Depth, B) ->
    {Pairs, B1} = reason_pairs(cap_pairs(Map), <<" => ">>, Depth - 1, B - 1),
    {[<<"#{">>, lists:join(<<", ">>, Pairs), <<"}">>], B1};
reason_map('Array', Map, Depth, B) ->
    {Elems, B1} = reason_elems(
        cap_elems(beamtalk_tagged_map:array_to_list(Map)), Depth - 1, B - 1
    ),
    {[<<"#[">>, lists:join(<<", ">>, Elems), <<"]">>], B1};
reason_map('Set', Map, Depth, B) ->
    {Elems, B1} = reason_elems(cap_elems(beamtalk_set:elements(Map)), Depth - 1, B - 1),
    {[<<"Set(">>, lists:join(<<", ">>, Elems), <<")">>], B1};
reason_map(Class, Map, Depth, B) ->
    case beamtalk_value_print:override(Class) of
        none ->
            Fields = maps:with(
                beamtalk_tagged_map:user_field_keys(Map),
                beamtalk_value_redaction:redact_fields(Map)
            ),
            {Pairs, B1} = reason_pairs(cap_pairs(Fields), <<": ">>, Depth - 1, B - 1),
            {[atom_to_binary(Class, utf8), <<"(">>, lists:join(<<", ">>, Pairs), <<")">>], B1};
        _ ->
            {truncate_reason(beamtalk_value_print:render(Map, Class)), B - 1}
    end.

%% `key => value` for each pair of a plain map; `name: value` for each field.
-spec reason_pairs([{term(), term()} | '$reason_elided'], binary(), integer(), integer()) ->
    {[iodata()], integer()}.
reason_pairs([], _Sep, _Depth, B) ->
    {[], B};
reason_pairs(_Pairs, _Sep, _Depth, B) when B =< 0 ->
    {[<<"...">>], B};
reason_pairs(['$reason_elided' | _], _Sep, _Depth, B) ->
    {[<<"...">>], B};
reason_pairs([{Key, Value} | Rest], Sep, Depth, B) ->
    {KeyDoc, B1} =
        case Sep of
            <<": ">> when is_atom(Key) -> {atom_to_binary(Key, utf8), B};
            _ -> reason_doc(Key, Depth, B)
        end,
    {ValueDoc, B2} = reason_doc(Value, Depth, B1),
    {Docs, B3} = reason_pairs(Rest, Sep, Depth, B2),
    {[[KeyDoc, Sep, ValueDoc] | Docs], B3}.

%% At most ?REASON_MAX_ELEMS pairs, by key; a marker stands for the rest.
-spec cap_pairs(map()) -> [{term(), term()} | '$reason_elided'].
cap_pairs(Map) ->
    cap_elems(lists:sort(maps:to_list(Map))).

%% Cut a binary *before* rendering so the work is bounded by the output cap,
%% not by the binary's size. A cut that lands mid-character drops the partial
%% sequence; genuinely invalid bytes are kept (they render as hex).
-spec cut_binary(binary()) -> {binary(), binary()}.
cut_binary(Bin) when byte_size(Bin) =< ?REASON_MAX_BYTES ->
    {Bin, <<>>};
cut_binary(Bin) ->
    Cut = binary:part(Bin, 0, ?REASON_MAX_BYTES),
    case unicode:characters_to_binary(Cut, utf8, utf8) of
        {incomplete, Good, _} -> {Good, <<"...">>};
        _ -> {Cut, <<"...">>}
    end.

%% Render elements, threading the remaining node budget.
-spec reason_elems(list(), integer(), integer()) -> {[iodata()], integer()}.
reason_elems([], _Depth, B) ->
    {[], B};
reason_elems(_Elems, _Depth, B) when B =< 0 ->
    {[<<"...">>], B};
reason_elems([E | Rest], Depth, B) ->
    {Doc, B1} = reason_doc(E, Depth, B),
    {Docs, B2} = reason_elems(Rest, Depth, B1),
    {[Doc | Docs], B2}.

%% At most ?REASON_MAX_ELEMS elements; a marker element stands for the rest.
-spec cap_elems(list()) -> list().
cap_elems(List) ->
    case length(List) =< ?REASON_MAX_ELEMS of
        true -> List;
        false -> lists:sublist(List, ?REASON_MAX_ELEMS) ++ ['$reason_elided']
    end.

%% The ` | tail` of an improper list; nothing for a proper (or cut) one.
-spec reason_tail(term(), integer(), integer()) -> {iodata(), integer()}.
reason_tail([], _Depth, B) ->
    {[], B};
reason_tail(Tail, Depth, B) ->
    {Doc, B1} = reason_doc(Tail, Depth, B),
    {[<<" | ">>, Doc], B1}.

%% Format message with optional hint.
-spec format_parts(term(), term()) -> binary().
format_parts(Message, undefined) ->
    render_text(Message);
format_parts(Message, Hint) ->
    iolist_to_binary([render_text(Message), <<"\nHint: ">>, render_text(Hint)]).

-doc """
Render a message/hint field to raw bytes for `format/1`.

BT-4170: fields built via `new/2`/`with_message/2`/`with_hint/2` are
tagged `String` values and unwrap here; a hand-built record carrying a
raw binary still renders (defensive — records can be constructed
literally, bypassing the setters).
""".
-spec render_text(term()) -> binary().
render_text({beamtalk_string, Bin}) when is_binary(Bin) -> Bin;
render_text(Bin) when is_binary(Bin) -> Bin;
render_text(Other) -> term_text(Other).

-doc """
Wrap an error as an Exception object and raise it.

This is the canonical way to signal errors in the Beamtalk runtime.
It wraps the `#beamtalk_error{}` record as an Exception tagged map
before throwing, ensuring all exceptions are Beamtalk objects at
signal time (ADR 0015).

Example:
  Error = beamtalk_error:new(does_not_understand, 'Integer'),
  beamtalk_error:raise(Error)
""".
-spec raise(#beamtalk_error{}) -> no_return().
raise(#beamtalk_error{} = Error) ->
    Wrapped = beamtalk_exception_handler:wrap(Error),
    error(Wrapped).

-doc "Raise a type_error for a given class, selector, and hint term. Shared helper used by stdlib modules.".
-spec raise_type_error(atom(), atom(), term()) -> no_return().
raise_type_error(Class, Selector, Hint) ->
    raise(new(type_error, Class, Selector, Hint)).

-doc """
Raise a type_error whose message is overridden with `Message` (no hint).
For call sites that author the full message text rather than a hint.
""".
-spec raise_type_error_message(atom(), atom(), term()) -> no_return().
raise_type_error_message(Class, Selector, Message) ->
    raise(with_message(new(type_error, Class, Selector), Message)).

-doc """
Raise the error for a send that reached an abstract method (BT-6635): one
whose whole body is `self subclassResponsibility`. The compiler lowers that
body to this call, so the error names the method, which
`Object>>subclassResponsibility` alone cannot know.

`DeclaringClass` is the class that declares the method, `ClassSide` whether it
is a class-side method, and `Selector` the method's selector. The error is a
`user_error` (as `Object>>subclassResponsibility` raises) of the receiver's
class, with `selector` set and the message
`` `withAll:` is abstract in Collection class: MyBag class must define it ``.
""".
-spec raise_subclass_responsibility(term(), atom(), boolean(), atom()) -> no_return().
raise_subclass_responsibility(Receiver, DeclaringClass, ClassSide, Selector) ->
    Class = beamtalk_primitive:class_of(Receiver),
    Declared =
        case ClassSide of
            true -> io_lib:format("~ts class", [DeclaringClass]);
            false -> atom_to_list(DeclaringClass)
        end,
    Error0 = new(user_error, Class, Selector),
    Error1 = with_message_fmt(
        Error0,
        "`~ts` is abstract in ~ts: ~ts must define it",
        [Selector, Declared, Class]
    ),
    %% Marking the receiver's class abstract is no remedy when it is the class
    %% that declares the method.
    Hint =
        case atom_to_list(Class) =:= lists:flatten(Declared) of
            true -> <<"Send the message to a subclass that defines the method">>;
            false -> <<"Define the method in the receiver's class, or mark that class `abstract`">>
        end,
    raise(with_hint(Error1, Hint)).

-doc """
Raise the one `type_error` for a wrong-typed stdlib argument (ADR 0160
decisions 4 and 5): `Argument N of 'sel' on Class expects X, got Y`.

`Class` is the receiver's class (`'List class'` on the class side), `Selector`
is the selector the user called, `N` the 1-based argument position, `ParamName`
the declared parameter name and `Expected` the declared type's head, without
generic arguments. `got Y` is the class name of `Value`
(`beamtalk_primitive:class_of/1`), never `~p` of the term.

The message is in `message` (built with `with_message_fmt/3`, so there is no
hint) and `details` holds class names only: the raw argument value is not
stored. Both the generated callee prologue and the call-site emitters call
this function, so the wording cannot differ by path. The wording is pinned
against the compile-time formatter by
`test/fixtures/arg_type_error_conformance.json`.
""".
-spec raise_arg_type(atom(), atom(), pos_integer(), atom(), atom(), term()) -> no_return().
raise_arg_type(Class, Selector, N, ParamName, Expected, Value) ->
    Actual = beamtalk_primitive:class_of(Value),
    Error0 = new(type_error, Class, Selector),
    Error1 = with_message_fmt(
        Error0,
        "Argument ~B of '~ts' on ~ts expects ~ts, got ~ts",
        [N, Selector, Class, Expected, Actual]
    ),
    raise(
        with_details(Error1, #{
            argument => N,
            parameter => ParamName,
            expected => Expected,
            actual => Actual
        })
    ).

-doc """
Raise the error for a read of a `late` field that has no value yet. Compiled
code calls this where it reads such a field, in the method `Selector` of
`Class`. `Type` is the field's declared type as source text.
""".
-spec raise_late_unassigned(atom(), atom(), atom(), binary()) -> no_return().
raise_late_unassigned(Class, Selector, Field, Type) ->
    raise(
        new_fmt(
            uninitialized_state_error,
            Class,
            Selector,
            "~ts field '~ts' (:: ~ts) is declared `late` and has not been assigned yet",
            [Class, Field, Type]
        )
    ).

-doc """
Raise the error for a `Value` no pattern matches (BT-3943). Compiled code calls
this in the last arm of a `match:` and where a destructuring assignment fails;
`Selector` is `'match:'` or `destructure`.
""".
-spec raise_pattern_mismatch('match:' | destructure, term()) -> no_return().
raise_pattern_mismatch(Selector, Value) ->
    Hint =
        case Selector of
            'match:' -> <<"no match: arm matches the value">>;
            destructure -> <<"value does not match the destructuring pattern">>
        end,
    raise(with_details(new(pattern_mismatch, 'Object', Selector, Hint), #{value => Value})).

-doc """
Like `raise_type_error/3`, with a details map. With `got`, the value that was rejected, the
message says what came, and then the hint: "`readAll:` got a List. Path must be a String."
The error keeps the value only when the message shows it, else the name of its class.
""".
-spec raise_type_error(atom(), atom(), term(), map()) -> no_return().
raise_type_error(Class, Selector, Hint, #{got := Got} = Details) when Selector =/= undefined ->
    Error = with_details(new(type_error, Class, Selector, Hint), without_value(Details)),
    More =
        case Hint of
            undefined -> "";
            _ -> [" ", full_stop(render_text(Hint))]
        end,
    raise(
        with_message(
            Error,
            chars_to_binary(["`", atom_to_binary(Selector), "` got ", got_words(Got), ".", More])
        )
    );
raise_type_error(Class, Selector, Hint, Details) ->
    raise(with_details(new(type_error, Class, Selector, Hint), without_value(Details))).

%% The error keeps no more of the value than its message shows: a secret that was passed by
%% mistake must not travel in the exception (ADR 0160).
-spec without_value(map()) -> map().
without_value(#{got := Got} = Details) ->
    case is_shown(Got) of
        true -> Details;
        false -> Details#{got := beamtalk_primitive:class_of(Got)}
    end;
without_value(Details) ->
    Details.

%% Whether a message shows the value itself: a number, `nil` or a Boolean is short enough.
-spec is_shown(term()) -> boolean().
is_shown(Got) when is_integer(Got) -> abs(Got) < 1 bsl 64;
is_shown(Got) -> is_boolean(Got) orelse Got =:= nil.

-spec full_stop(binary()) -> iodata().
full_stop(Text) ->
    case binary:last(<<".", Text/binary>>) of
        $. -> Text;
        _ -> [Text, "."]
    end.

%% What came, in words: the value when it `is_shown/1`, else its class.
-spec got_words(term()) -> iodata().
got_words([]) ->
    "an empty List";
got_words(Got) when is_function(Got) ->
    case erlang:fun_info(Got, arity) of
        {arity, 0} -> "a Block without arguments";
        {arity, 1} -> "a Block with 1 argument";
        {arity, N} -> ["a Block with ", integer_to_binary(N), " arguments"]
    end;
got_words(Got) ->
    case is_shown(Got) of
        true ->
            format_text("~tp", [Got]);
        false ->
            Class = atom_to_binary(beamtalk_primitive:class_of(Got)),
            case Class of
                <<C, _/binary>> when C =:= $A; C =:= $E; C =:= $I; C =:= $O -> ["an ", Class];
                _ -> ["a ", Class]
            end
    end.

-doc """
Predicate: does this error represent a genuine "selector not found anywhere
in the hierarchy" (`does_not_understand`)?

`beamtalk_dispatch:super/5` (and the `lookup/5` path it shares via
`lookup_in_class_chain/5`) returns `{error, E}` for two
semantically different situations — the selector was never found, or the
selector was found and invoked but the method itself raised. Generated
dispatch code uses this predicate to tell them apart instead of pattern
matching the record's raw tuple layout, so it can re-raise real errors
instead of masking them as a fabricated `does_not_understand`.

A method that was invoked and raised answers the wrapped exception map
(BT-4593: the walk never unwraps a raise back to a record). That is never a
lookup miss, so it answers `false` — even when the raised error is itself a
`does_not_understand` from inside the method body.

Total: any other term answers `false` too, like `is_unknown_field/1`. A `^`
non-local return or a `Program exit:` throw never reaches here as an
`{error, _}` result (the walk and the value-class `dispatch/4` adapter
re-raise them), so a non-record is always a real error to re-raise.

Example:
  beamtalk_error:is_does_not_understand(beamtalk_error:new(does_not_understand, 'Integer'))
  % => true
""".
-spec is_does_not_understand(term()) -> boolean().
is_does_not_understand(#beamtalk_error{kind = does_not_understand}) -> true;
is_does_not_understand(_) -> false.

-doc """
Predicate: is this error an `unknown_field` initialiser rejection?

Only actors compiled before BT-6936 call this, from their `spawn/0` and `spawn/1`; it
stays so that such a module keeps working on this runtime. Newer ones ask
`is_config_rejection/1`.

Total: `undefined` (no error found in the start reason) and any other
term answer `false`, so generated code can call it directly on
`extract_beamtalk_error/2`'s result.
""".
-spec is_unknown_field(term()) -> boolean().
is_unknown_field(#beamtalk_error{kind = unknown_field}) -> true;
is_unknown_field(_) -> false.

-doc """
Generate a human-readable error message from kind, class, and optional selector.

Selector is normally an atom, but callers that only have an unregistered
method name as a binary (e.g. `binary_to_existing_atom/2` failed, so there is
no atom to attach to the record's `selector` field) may pass a binary
instead — both format identically via `~ts`. This keeps the
canonical `does_not_understand` wording reachable from
call sites that can't safely mint a new atom.

The words for a class and for a method that is not there are the compiler's too:
`near_names_conformance.json` holds both to them (BT-7377).
""".
-spec generate_message(atom(), atom(), atom() | binary() | undefined) -> binary().
generate_message(does_not_understand, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts does not understand message", [Class]));
generate_message(does_not_understand, 'UndefinedObject', Selector) ->
    chars_to_binary(io_lib:format("nil has no `~ts`.", [Selector]));
generate_message(does_not_understand, Class, Selector) ->
    chars_to_binary(io_lib:format("~ts has no `~ts`.", [Class, Selector]));
generate_message(immutable_value, Class, undefined) ->
    chars_to_binary(io_lib:format("Cannot mutate ~ts (immutable value)", [Class]));
generate_message(immutable_value, Class, Selector) ->
    chars_to_binary(io_lib:format("Cannot call '~ts' on ~ts (immutable value)", [Selector, Class]));
generate_message(stateful_block_dispatch, Class, undefined) ->
    chars_to_binary(
        io_lib:format("~ts cannot be invoked via perform: with these arguments", [Class])
    );
generate_message(stateful_block_dispatch, Class, Selector) ->
    %% The underlying check (erlang:is_function/2 arity
    %% comparison) cannot distinguish "this block captures mutable state and
    %% needs StateAcc threading" from "this block was simply called with the
    %% wrong argument count" — both shapes present as the same raw fun arity.
    %% Don't assert a specific cause the check hasn't actually confirmed.
    chars_to_binary(
        io_lib:format(
            "Cannot call '~ts' on ~ts via perform: (wrong number of arguments, or the block captures mutable state and must be invoked directly)",
            [Selector, Class]
        )
    );
generate_message(arity_mismatch, Class, undefined) ->
    chars_to_binary(io_lib:format("Wrong number of arguments to ~ts method", [Class]));
generate_message(arity_mismatch, Class, Selector) ->
    chars_to_binary(io_lib:format("Wrong number of arguments to '~ts' on ~ts", [Selector, Class]));
generate_message(type_error, Class, undefined) ->
    chars_to_binary(io_lib:format("Type error in ~ts", [Class]));
generate_message(type_error, Class, Selector) ->
    chars_to_binary(io_lib:format("Type error in '~ts' on ~ts", [Selector, Class]));
%% Empty-collection access is a distinct condition from a dispatch
%% failure — the receiver understands the selector, it just has no element to
%% answer. Naming it lets `on:do:` discriminate it from a genuine typo.
generate_message(empty_collection, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts is empty", [Class]));
generate_message(empty_collection, Class, Selector) ->
    %% Selector is quoted because keyword selectors already end in `:` —
    %% an unquoted `at:` would render as `at:: List is empty`.
    chars_to_binary(io_lib:format("'~ts': ~ts is empty", [Selector, Class]));
generate_message(index_out_of_bounds, Class, undefined) ->
    chars_to_binary(io_lib:format("Index out of bounds for ~ts", [Class]));
generate_message(index_out_of_bounds, Class, Selector) ->
    chars_to_binary(io_lib:format("'~ts': index out of bounds for ~ts", [Selector, Class]));
%% A lookup that ran to completion without finding anything.
%% `key_error` was the closest existing kind for `List detect:` but names a key
%% the receiver was asked for, which a predicate search has none of; and
%% `empty_collection` says the wrong thing when the collection is full of
%% non-matches.
%%
%% Deliberately generic wording: `not_found` also covers non-collection
%% receivers (`AtomicCounter named:`, `Ets named:`, `Beamtalk`), which
%% otherwise fall through to the `~ts error in ...` fallback. A collection-
%% flavoured "no matching element" would read as nonsense on those. The
%% specifics belong in the hint, which every call site already sets.
generate_message(not_found, Class, undefined) ->
    chars_to_binary(io_lib:format("Not found in ~ts", [Class]));
generate_message(not_found, Class, Selector) ->
    %% Selector is quoted because keyword selectors already end in `:`.
    chars_to_binary(io_lib:format("'~ts': not found in ~ts", [Selector, Class]));
generate_message(actor_dead, Class, _Selector) ->
    chars_to_binary([actor_words(Class), " has ended."]);
%% ADR 0126 §7.1: the target node is unreachable — down, partitioned, or
%% never connected — distinct from actor_dead (the node answered, the
%% actor specifically is gone). Class is 'unknown' at every call site
%% (a partition is discovered before the actor's class can be resolved),
%% mirroring actor_dead's own generic wording above.
generate_message(node_down, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts: node is unreachable", [Class]));
generate_message(node_down, Class, Selector) ->
    chars_to_binary(
        io_lib:format("Cannot send '~ts' to ~ts (node is unreachable)", [Selector, Class])
    );
generate_message(instantiation_error, Class, undefined) ->
    chars_to_binary(io_lib:format("Cannot instantiate ~ts", [Class]));
generate_message(instantiation_error, Class, Selector) ->
    chars_to_binary(io_lib:format("Cannot call '~ts' on ~ts", [Selector, Class]));
generate_message(file_not_found, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts: file not found", [Class]));
generate_message(file_not_found, Class, Selector) ->
    chars_to_binary(io_lib:format("~ts '~ts': file not found", [Class, Selector]));
generate_message(permission_denied, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts: permission denied", [Class]));
generate_message(permission_denied, Class, Selector) ->
    chars_to_binary(io_lib:format("~ts '~ts': permission denied", [Class, Selector]));
generate_message(io_error, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts: I/O error", [Class]));
generate_message(io_error, Class, Selector) ->
    chars_to_binary(io_lib:format("~ts '~ts': I/O error", [Class, Selector]));
generate_message(user_error, _Class, undefined) ->
    <<"Error">>;
generate_message(user_error, _Class, Selector) ->
    term_text(Selector);
generate_message(stdlib_shadowing, Class, undefined) ->
    chars_to_binary(io_lib:format("Cannot redefine stdlib class '~ts'", [Class]));
generate_message(stdlib_shadowing, Class, Selector) ->
    chars_to_binary(
        io_lib:format("Cannot redefine stdlib class '~ts' (via '~ts')", [Class, Selector])
    );
generate_message(class_not_found, Class, _Selector) ->
    no_class_message(Class);
generate_message(no_superclass, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts has no superclass", [Class]));
generate_message(no_superclass, Class, Selector) ->
    chars_to_binary(
        io_lib:format("~ts has no superclass (cannot resolve '~ts' via super)", [Class, Selector])
    );
generate_message(class_already_exists, Class, undefined) ->
    chars_to_binary(io_lib:format("Class '~ts' already exists", [Class]));
generate_message(class_already_exists, Class, Selector) ->
    chars_to_binary(io_lib:format("Class '~ts' already exists (via '~ts')", [Class, Selector]));
generate_message(internal_error, Class, undefined) ->
    chars_to_binary(io_lib:format("Internal error in ~ts", [Class]));
generate_message(internal_error, Class, Selector) ->
    chars_to_binary(io_lib:format("Internal error in '~ts' on ~ts", [Selector, Class]));
generate_message(dispatch_error, Class, undefined) ->
    chars_to_binary(io_lib:format("Dispatch error for ~ts", [Class]));
generate_message(dispatch_error, Class, Selector) ->
    chars_to_binary(io_lib:format("Dispatch error for '~ts' on ~ts", [Selector, Class]));
generate_message(callback_failed, Class, undefined) ->
    chars_to_binary(io_lib:format("Callback failed for ~ts", [Class]));
generate_message(callback_failed, Class, Selector) ->
    chars_to_binary(io_lib:format("Callback '~ts' failed for ~ts", [Selector, Class]));
generate_message(uninitialized_state_error, Class, undefined) ->
    chars_to_binary(io_lib:format("UninitializedStateError in ~ts", [Class]));
generate_message(uninitialized_state_error, Class, Selector) ->
    chars_to_binary(io_lib:format("UninitializedStateError in '~ts' on ~ts", [Selector, Class]));
%% BT-4030: `new:`/`spawnWith:` with an undeclared initialiser key. The
%% `check_init_args/5` call site overrides this with a message naming the
%% key; these clauses keep a bare `new(unknown_field, ...)` readable.
generate_message(unknown_field, Class, undefined) ->
    chars_to_binary(io_lib:format("Unknown field for ~ts", [Class]));
generate_message(unknown_field, Class, Selector) ->
    chars_to_binary(io_lib:format("'~ts': unknown field for ~ts", [Selector, Class]));
generate_message(Kind, Class, undefined) ->
    chars_to_binary(io_lib:format("~ts error in ~ts", [Kind, Class]));
generate_message(Kind, Class, Selector) ->
    chars_to_binary(io_lib:format("~ts error in '~ts' on ~ts", [Kind, Selector, Class])).

-spec actor_words(atom()) -> string().
actor_words(Class) when Class =:= unknown; Class =:= undefined -> "This actor";
actor_words(Class) -> "This " ++ atom_to_list(Class).

%% Enrich DNU hint when the selector is a class-side message.
%%
%% If the instance doesn't understand a selector but the class hierarchy does
%% (e.g., `methods`, `allMethods`, `superclass`), suggest using `class` to
%% access it. Degrades gracefully if the class registry is unavailable.
-spec maybe_enrich_dnu_hint(#beamtalk_error{}) -> #beamtalk_error{}.
maybe_enrich_dnu_hint(#beamtalk_error{kind = Kind} = Error) when Kind =/= does_not_understand ->
    Error;
maybe_enrich_dnu_hint(#beamtalk_error{class = Class, selector = Selector} = Error) when
    is_atom(Class),
    (Selector =:= await orelse Selector =:= awaitForever orelse Selector =:= 'await:')
->
    %% BT-5973: `await` is not a message since BT-5909 (no class understands
    %% it), so a mistaken `await` says so and names the receiver's class.
    SelBin = atom_to_binary(Selector, utf8),
    Hint = iolist_to_binary([
        <<"'">>,
        SelBin,
        <<"' is not a message (BT-5909); this receiver is ">>,
        atom_to_binary(Class, utf8),
        <<". Actor sends are synchronous and return the value directly, so drop the '">>,
        SelBin,
        <<"'. To run work side by side and wait for all of it, use Parallel">>
    ]),
    Error#beamtalk_error{hint = beamtalk_primitive:string_from_binary(Hint)};
maybe_enrich_dnu_hint(#beamtalk_error{class = Class, selector = Selector} = Error) when
    is_map_key({Class, Selector}, ?BT_REMOVED_METHODS)
->
    Error#beamtalk_error{hint = removed_method_hint(Class, Selector, undefined)};
maybe_enrich_dnu_hint(
    #beamtalk_error{class = 'Binary', selector = Selector, details = Details} = Error
) when
    is_atom(Selector), Selector =/= undefined, not is_map_key(?BT_NEAR_KEY, Details)
->
    %% BT-6919: text read from Erlang is often a raw binary, which is not a String.
    case understands_as_string(Selector) of
        true ->
            Error#beamtalk_error{
                hint = beamtalk_primitive:string_from_binary(?BT_BINARY_IS_NOT_A_STRING)
            };
        false ->
            enrich_class_side_hint(Error)
    end;
maybe_enrich_dnu_hint(#beamtalk_error{selector = '++'} = Error) ->
    Error#beamtalk_error{
        hint = beamtalk_primitive:string_from_binary(
            <<
                "'++' joins two Strings or two Lists; to build text from another object, "
                "send it 'displayString' or use string interpolation (\"{x}\")"
            >>
        )
    };
maybe_enrich_dnu_hint(#beamtalk_error{class = Class, selector = Selector} = Error) when
    is_atom(Class), is_atom(Selector), Selector =/= undefined
->
    enrich_class_side_hint(Error);
maybe_enrich_dnu_hint(Error) ->
    Error.

-doc """
The hint for a method that a release removed (BT-7096), from the table the
compiler reads too; `Default` for any other method.
""".
-spec removed_method_hint(atom(), atom(), term()) -> term().
removed_method_hint(Class, Selector, Default) ->
    case ?BT_REMOVED_METHODS of
        #{{Class, Selector} := Hint} -> beamtalk_primitive:string_from_binary(Hint);
        #{} -> Default
    end.

-doc """
The hint for a class that a release removed; `Default` for any other name. For
where the generic hint would stand: a class of that name of the user's own that
was renamed or refused at load has a better one.
""".
-spec removed_class_hint(atom(), term()) -> term().
removed_class_hint(Class, Default) ->
    case ?BT_REMOVED_CLASSES of
        #{Class := Hint} -> beamtalk_primitive:string_from_binary(Hint);
        #{} -> Default
    end.

-spec enrich_class_side_hint(#beamtalk_error{}) -> #beamtalk_error{}.
enrich_class_side_hint(#beamtalk_error{selector = Selector} = Error) ->
    try beamtalk_dispatch:responds_to(Selector, 'Class') of
        true ->
            SelBin = atom_to_binary(Selector, utf8),
            Hint = iolist_to_binary([
                <<"'">>,
                SelBin,
                <<"' is a class-side message; use 'class ">>,
                SelBin,
                <<"' to send it to an instance's class">>
            ]),
            Error#beamtalk_error{
                hint = beamtalk_primitive:string_from_binary(Hint)
            };
        false ->
            Error
    catch
        _:_ -> Error
    end.

-spec understands_as_string(atom()) -> boolean().
understands_as_string(Selector) ->
    try
        beamtalk_primitive:responds_to(beamtalk_primitive:string_from_binary(<<>>), Selector)
    catch
        %% The class registry is unavailable.
        _:_ -> false
    end.

-doc """
Format an exception class + reason as a compact human-readable binary.

Extracts the message from #beamtalk_error{} records and Exception wrappers
instead of dumping raw Erlang tuples. Used by debug-level logging in
dispatch catch blocks to avoid verbose ~tp output.
""".
-spec format_reason(atom(), term()) -> binary().
format_reason(_ErrClass, #beamtalk_error{kind = Kind, class = Class, message = Msg}) ->
    %% BT-4170: the message field is a tagged `String` (or raw bytes in a
    %% hand-built record) — render it before `~s`-formatting.
    chars_to_binary(io_lib:format("~ts (~ts:~ts)", [render_text(Msg), Class, Kind]));
format_reason(_ErrClass, #{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{} = Err}) ->
    format_reason(error, Err);
format_reason(ErrClass, Reason) ->
    format_text("~tp:~tp", [ErrClass, Reason]).

-doc """
Encode formatted text (e.g. `io_lib:format/2` output) as a UTF-8 binary.

`iolist_to_binary/1` raises `badarg` on codepoints above 255, which `~ts` emits
for e.g. a selector like `x_λ:`; this is the one place that encodes formatted
error text. Raises `badarg` rather than returning an `{error, _, _}` tuple, so a
bad input fails at the call site instead of landing in a message field.
""".
-spec chars_to_binary(unicode:chardata()) -> binary().
chars_to_binary(Chars) ->
    case unicode:characters_to_binary(Chars) of
        Bin when is_binary(Bin) -> Bin;
        _ -> erlang:error(badarg, [Chars])
    end.

%%% ============================================================================
%%% Formatted-text constructors (BT-4793)
%%% ============================================================================

-doc """
Like `new/4`, with the hint built from `io_lib:format(Fmt, Args)` and encoded
through `chars_to_binary/1` (so `~ts` is safe for any codepoint).
""".
-spec new_fmt(atom(), atom(), atom(), io:format(), [term()]) -> #beamtalk_error{}.
new_fmt(Kind, Class, Selector, Fmt, Args) ->
    new(Kind, Class, Selector, format_text(Fmt, Args)).

-doc "Like `with_message/2`, with the message built from `io_lib:format(Fmt, Args)`.".
-spec with_message_fmt(#beamtalk_error{}, io:format(), [term()]) -> #beamtalk_error{}.
with_message_fmt(Error, Fmt, Args) ->
    with_message(Error, format_text(Fmt, Args)).

-doc """
`io_lib:format(Fmt, Args)` as UTF-8 text, with the secret fields of the values in
`Args` redacted (`class secretFields`, BT-6812). Use this for every text with a
`~p` that a user can see, never `chars_to_binary(io_lib:format(...))`.
""".
-spec format_text(io:format(), [term()]) -> binary().
format_text(Fmt, Args) ->
    chars_to_binary(io_lib:format(Fmt, [beamtalk_value_redaction:redact(Arg) || Arg <- Args])).

-doc """
`Term` as Erlang term text (`~tp`), with the secret fields of the values in it
redacted (`class secretFields`, BT-6812). For any text a user can see that quotes
a term which may hold a value.
""".
-spec term_text(term()) -> binary().
term_text(Term) ->
    format_text("~tp", [Term]).

-doc """
A `type_error` for a rejected argument: the formatted text is the hint and the
offending `Value` is carried in `details`.
""".
-spec bad_value(atom(), atom(), io:format(), [term()], term()) -> #beamtalk_error{}.
bad_value(Class, Selector, Fmt, Args, Value) ->
    with_details(new_fmt(type_error, Class, Selector, Fmt, Args), #{value => Value}).

-doc "A `reserved_name` error for a supervisor started under a reserved `Name`.".
-spec supervisor_reserved_name(atom(), atom(), term()) -> #beamtalk_error{}.
supervisor_reserved_name(Class, Selector, Name) ->
    new_fmt(
        reserved_name, Class, Selector, "Cannot start a supervisor under reserved name '~ts'", [
            Name
        ]
    ).

-doc "A `name_registered` error: `Name` is already taken.".
-spec name_registered(atom(), atom(), term()) -> #beamtalk_error{}.
name_registered(Class, Selector, Name) ->
    new_fmt(name_registered, Class, Selector, "Name '~ts' is already registered", [Name]).

%%% ============================================================================
%%% Shared system-error constructors (BT-4676)
%%% ============================================================================
%%% Shared hints for `node_down`, `actor_dead`, `does_not_understand` and the
%%% actor-send `timeout` live here; `timeout/3` and `stale_handle/3` take the
%%% hint from the caller.

-doc "A `node_down` error: `Node` is unreachable. The hint is shared by every site.".
-spec node_down(atom(), atom(), node()) -> #beamtalk_error{}.
node_down(Class, Selector, Node) ->
    with_details(
        new(
            node_down,
            Class,
            Selector,
            <<"The node may come back; retry, or use monitors to detect when it does">>
        ),
        #{node => Node}
    ).

-doc """
The `timeout` error for an actor, a supervisor or another node that did not answer in time
(`as_unanswered/1`). The hint says what ran out of time. Build any other `timeout` with
`new/4`.
""".
-spec timeout(atom(), atom(), binary()) -> #beamtalk_error{}.
timeout(Class, Selector, Hint) ->
    timeout(Class, Selector, Hint, #{}).

-doc "`timeout/3` with details.".
-spec timeout(atom(), atom(), binary(), map()) -> #beamtalk_error{}.
timeout(Class, Selector, Hint, Details) ->
    as_unanswered(with_details(new(timeout, Class, Selector, Hint), Details)).

-doc "`actor_timeout/3` when nothing is known of the actor.".
-spec actor_timeout(atom()) -> #beamtalk_error{}.
actor_timeout(Selector) ->
    actor_timeout(unknown, Selector, undefined).

-doc """
The `timeout` error for an actor that did not answer the send of `Selector` in time:
"This Account did not answer `slow` in time (0.1668.0). It may be busy, or waiting for another
actor." `Class` and `Receiver` are as in `actor_dead/3`; `Receiver` may be `undefined`.
""".
-spec actor_timeout(atom(), atom(), pid() | {atom(), node()} | undefined) -> #beamtalk_error{}.
actor_timeout(Class, Selector, Receiver) ->
    %% The record says `unknown`, as before: a program may compare it.
    Error = timeout(unknown, Selector, ?ACTOR_TIMEOUT_HINT),
    slow_actor(Error, Class, Receiver, <<" It may be busy, or waiting for another actor.">>).

-doc "`Error`, a `timeout`, with the message that names the slow actor, and `More` after it.".
-spec slow_actor(
    #beamtalk_error{}, atom(), pid() | {atom(), node()} | undefined, binary()
) -> #beamtalk_error{}.
slow_actor(#beamtalk_error{selector = Selector} = Error, Class, Receiver, More) ->
    Message = [
        [actor_words(Class), " did not answer `", atom_to_binary(Selector), "` in time"],
        [actor_identity(Receiver), ".", More]
    ],
    with_message(Error, chars_to_binary(Message)).

-doc "The `arity_mismatch` error for a block of `Expected` parameters that got `Actual` arguments.".
-spec block_arity(non_neg_integer(), non_neg_integer()) -> #beamtalk_error{}.
block_arity(Expected, Actual) ->
    Takes =
        case Expected of
            0 -> <<"no arguments">>;
            1 -> <<"1 argument">>;
            _ -> [integer_to_binary(Expected), <<" arguments">>]
        end,
    Got =
        case Actual of
            0 -> <<"none">>;
            _ -> integer_to_binary(Actual)
        end,
    with_message(
        new(arity_mismatch, 'Block', undefined, ?BLOCK_ARITY_HINT),
        iolist_to_binary([<<"This block takes ">>, Takes, <<", but got ">>, Got, <<".">>])
    ).

-doc """
The error for `Nlr`, a `^` that no method took. The block's method has ended (`?NLR`'s
throw found no frame of it), or it runs in another process than the block.
""".
-spec stray_return(tuple()) -> #beamtalk_error{}.
stray_return(Nlr) ->
    Error = new(
        runtime_error,
        'Block',
        undefined,
        <<"Without the `^`, the block answers its last value to whoever runs it">>
    ),
    with_details(
        with_message(
            Error,
            <<"The method that this `^` returns from has ended, or runs in another process.">>
        ),
        #{reason => Nlr}
    ).

-doc "An `actor_dead` error with the shared lifecycle hint.".
-spec actor_dead(atom(), atom()) -> #beamtalk_error{}.
actor_dead(Class, Selector) when is_atom(Class) ->
    new(actor_dead, Class, Selector, ?ACTOR_DEAD_HINT).

-doc """
The `actor_dead` error for a send of `Selector` to `Receiver`, a pid or the name and node
of a process, that says which actor ended: `This Account has ended (0.1668.0).` `Class`
is the class of the actor, `unknown` when the caller can't tell.
""".
-spec actor_dead(atom(), atom(), pid() | {atom(), node()} | undefined) -> #beamtalk_error{}.
actor_dead(Class, Selector, Receiver) ->
    %% The record says `unknown`, as before: a program may compare it.
    Message = chars_to_binary([
        actor_words(Class), " has ended", actor_identity(Receiver), "."
    ]),
    with_message(actor_dead(unknown, Selector), Message).

%% What the print string of the actor has in its parentheses, with them; nothing for an
%% actor that is not known.
-spec actor_identity(pid() | {atom(), node()} | undefined) -> iodata().
actor_identity(undefined) ->
    "";
actor_identity({Name, Node}) ->
    [" (", beamtalk_primitive:identity_inner({registered, Name, Node}), ")"];
actor_identity(Pid) ->
    [" (", beamtalk_primitive:identity_inner(Pid), ")"].

-doc "A `stale_handle` error; `Hint` names what the handle pointed at.".
-spec stale_handle(atom(), atom(), binary()) -> #beamtalk_error{}.
stale_handle(Class, Selector, Hint) ->
    new(stale_handle, Class, Selector, Hint).

-doc "A `does_not_understand` error with the shared `respondsTo:` hint.".
-spec does_not_understand(atom(), atom()) -> #beamtalk_error{}.
does_not_understand(Class, Selector) ->
    new(does_not_understand, Class, Selector, ?DNU_HINT).

-doc "The message for a class name that no class has: a binary when no atom has it.".
-spec no_class_message(atom() | binary()) -> binary().
no_class_message(Name) ->
    format_text("No class is called `~ts`.", [Name]).

-doc """
The error of a question about a method that `Class` does not have on its class side, or on
neither side, such as `:help Counter foo`. `Selector` is a binary when no atom of that
name exists. `Hint` is shown when no name is near.
""".
-spec method_not_there(atom(), both | class, atom() | binary(), binary()) ->
    #beamtalk_error{}.
method_not_there(Class, Side, Selector, Hint) ->
    Error0 = new(does_not_understand, Class),
    Error1 =
        case is_atom(Selector) of
            true -> with_selector(Error0, Selector);
            false -> Error0
        end,
    Message =
        case Side of
            both -> generate_message(does_not_understand, Class, Selector);
            class -> class_has_no(Class, Selector)
        end,
    with_near(with_message(Error1, Message), {selector, Class, Side, Selector}, Hint).

-spec class_has_no(atom(), atom() | binary()) -> binary().
class_has_no(Class, Selector) ->
    format_text("~ts class has no `~ts`.", [Class, Selector]).

-doc "`does_not_understand/2` for a message to the class itself.".
-spec class_does_not_understand(atom(), atom()) -> #beamtalk_error{}.
class_does_not_understand(Class, Selector) ->
    %% `Class` alone reads like an instance of it was the receiver.
    Error = with_message(
        does_not_understand(Class, Selector), class_has_no(Class, Selector)
    ),
    with_details(Error, #{side => class, ?BT_NEAR_KEY => {selector, Class, class, Selector}}).
