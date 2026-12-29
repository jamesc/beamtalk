%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_stream).

%%% **DDD Context:** Object System Context

-moduledoc """
Runtime helper operations for Stream (closure-based lazy sequences).

Stream is Beamtalk's universal interface for sequential data.
Lazy operations wrap the generator in a new closure; terminal operations
pull elements through the chain.

Streams are represented as tagged maps:
  #{'$beamtalk_class' => 'Stream', generator => fun() -> {element, NextFun} | done,
    description => binary(),
    peek_key => reference(),         %% one-slot peek buffer key (see `isEmpty/1`)
    finalizer => fun(() -> term())}  %% optional — called by terminal ops for cleanup

where generator is a zero-arity function that returns either
`{element, NextFun}` (an element and the continuation) or `done`.

`isEmpty/1` is the one operation that looks at a stream without consuming it.
A stream is an immutable value, so the peeked first step is parked in the
calling process's dictionary under the stream's `peek_key`, and the stream's
(outermost) generator hands it back on its next call instead of pulling a fresh
step. That keeps the element for sources that cannot be replayed (file and
subprocess lines) and stops a `collect:` block running twice for one element.
The buffer is per process, like every stream generator (ADR 0021): peek in one
process and consume in another and the peeked step is not seen.
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-export([
    %% Constructors
    from/1,
    from/2,
    on/1,
    %% Stream construction (used by other modules, e.g. beamtalk_file)
    make_stream/2,
    make_stream/3,
    %% Lazy operations
    'select'/2,
    'collect'/2,
    'reject'/2,
    'drop'/2,
    %% Terminal operations
    take/2,
    do/2,
    inject/3,
    detect/2,
    detect/3,
    asList/1,
    anySatisfy/2,
    allSatisfy/2,
    noneSatisfy/2,
    count/2,
    isEmpty/1,
    %% Display
    printString/1
]).

-type t() :: #{?BT_CLASS_TAG_KEY := 'Stream', atom() => term()}.
-export_type([t/0]).

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc "Create a Stream tagged map from a generator and description.".
-spec make_stream(fun(() -> {term(), fun()} | done), binary()) -> t().
make_stream(Generator, Description) ->
    PeekKey = make_ref(),
    #{
        ?BT_CLASS_TAG_KEY => 'Stream',
        generator => make_peekable_gen(PeekKey, Generator),
        description => Description,
        peek_key => PeekKey
    }.

-doc """
Create a Stream tagged map with an optional finalizer callback.
The finalizer is called when any terminal operation completes (for cleanup of resources like file handles).
""".
-spec make_stream(fun(() -> {term(), fun()} | done), binary(), fun(() -> term())) -> t().
make_stream(Generator, Description, Finalizer) when is_function(Finalizer, 0) ->
    (make_stream(Generator, Description))#{finalizer => Finalizer}.

%%% ============================================================================
%%% Constructors
%%% ============================================================================

-doc """
Create an infinite Stream starting from Start, incrementing by 1.
`Stream from: 1` => 1, 2, 3, ...
""".
-spec from(integer()) -> t().
from(Start) when is_integer(Start) ->
    make_stream(
        make_successor_gen(Start),
        iolist_to_binary([<<"Stream(from: ">>, integer_to_binary(Start), <<")">>])
    );
from(Other) ->
    beamtalk_error:raise_type_error('Stream', 'from:', <<"Expected an Integer argument">>, #{
        got => Other
    }).

-doc """
Create an infinite Stream starting from Start, applying StepFun to get next.
`Stream from: 1 by: [:n | n * 2]` => 1, 2, 4, 8, ...
""".
-spec from(term(), fun((term()) -> term())) -> t().
from(Start, StepFun) when is_function(StepFun, 1) ->
    make_stream(
        make_step_gen(Start, StepFun),
        iolist_to_binary([<<"Stream(from: ">>, format_value(Start), <<" by: [...])">>])
    );
from(_, Other) ->
    beamtalk_error:raise_type_error(
        'Stream', 'from:by:', <<"Expected a Block as step function">>, #{got => Other}
    ).

-doc """
Create a Stream from a collection (list, set, or string).
`Stream on: #(1, 2, 3)` => 1, 2, 3
Supports List, Set and String receivers.
""".
-spec on(term()) -> t().
on(List) when is_list(List) ->
    make_stream(make_list_gen(List), <<"Stream(on: [...])">>);
on(Bin) when is_binary(Bin) ->
    %% BT-4173: a bare `Binary` streams byte `Integer`s (like `Binary do:`),
    %% while a tagged `String` streams grapheme `String`s.
    make_stream(make_list_gen(binary_to_list(Bin)), <<"Stream(on: Binary)">>);
on({beamtalk_string, Str}) when is_binary(Str) ->
    %% BT-4170: a `String` streams grapheme `String`s (tagged like the input).
    Graphemes = [
        beamtalk_primitive:string_from_binary(unicode:characters_to_binary([G]))
     || G <- string:to_graphemes(Str)
    ],
    make_stream(make_list_gen(Graphemes), <<"Stream(on: '...')">>);
on(Map) when is_map(Map) ->
    case beamtalk_tagged_map:class_of(Map) of
        'Set' ->
            Elements = beamtalk_set:elements(Map),
            make_stream(make_list_gen(Elements), <<"Stream(on: Set(...))">>);
        undefined ->
            beamtalk_error:raise_type_error(
                'Stream',
                'on:',
                <<"Dictionary is not streamable; use doWithKey: or keys/values">>
            );
        Other ->
            beamtalk_error:raise_type_error(
                'Stream',
                'on:',
                iolist_to_binary([
                    <<"Expected a streamable collection, got ">>,
                    atom_to_binary(Other, utf8)
                ])
            )
    end;
on(Other) ->
    beamtalk_error:raise_type_error(
        'Stream', 'on:', <<"Expected a collection (List, String, Binary, or Set)">>, #{got => Other}
    ).

%%% ============================================================================
%%% Lazy Operations (return new Stream)
%%% ============================================================================

-doc "Filter elements matching predicate.".
-spec 'select'(t(), fun((term()) -> boolean())) -> t().
'select'(
    #{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen, description := Desc} = Stream, Pred
) when is_function(Pred, 1) ->
    NewGen = make_filter_gen(Gen, Pred, 'select:'),
    NewDesc = iolist_to_binary([Desc, <<" | select: [...]">>]),
    propagate_finalizer(Stream, make_stream(NewGen, NewDesc));
'select'(_, Other) ->
    beamtalk_error:raise_type_error('Stream', 'select:', <<"Expected a Block with 1 argument">>, #{
        got => Other
    }).

-doc "Transform each element.".
-spec 'collect'(t(), fun((term()) -> term())) -> t().
'collect'(
    #{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen, description := Desc} = Stream, MapFun
) when is_function(MapFun, 1) ->
    NewGen = make_map_gen(Gen, MapFun),
    NewDesc = iolist_to_binary([Desc, <<" | collect: [...]">>]),
    propagate_finalizer(Stream, make_stream(NewGen, NewDesc));
'collect'(_, Other) ->
    beamtalk_error:raise_type_error(
        'Stream', 'collect:', <<"Expected a Block with 1 argument">>, #{got => Other}
    ).

-doc "Inverse filter — exclude elements matching predicate.".
-spec 'reject'(t(), fun((term()) -> boolean())) -> t().
'reject'(
    #{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen, description := Desc} = Stream, Pred
) when is_function(Pred, 1) ->
    NewGen = make_filter_gen(Gen, negated(Pred), 'reject:'),
    NewDesc = iolist_to_binary([Desc, <<" | reject: [...]">>]),
    propagate_finalizer(Stream, make_stream(NewGen, NewDesc));
'reject'(_, Other) ->
    beamtalk_error:raise_type_error('Stream', 'reject:', <<"Expected a Block with 1 argument">>, #{
        got => Other
    }).

-doc "Skip first N elements.".
-spec 'drop'(t(), Count :: non_neg_integer()) -> t().
'drop'(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen, description := Desc} = Stream, N) when
    is_integer(N), N >= 0
->
    NewGen = make_drop_gen(Gen, N),
    NewDesc = iolist_to_binary([Desc, <<" | drop: ">>, integer_to_binary(N)]),
    propagate_finalizer(Stream, make_stream(NewGen, NewDesc));
'drop'(_, Other) ->
    beamtalk_error:raise_type_error('Stream', 'drop:', <<"Expected a non-negative Integer">>, #{
        got => Other
    }).

%%% ============================================================================
%%% Terminal Operations (force evaluation, return result)
%%% ============================================================================

-doc "Return first N elements as a List.".
-spec take(t(), Count :: non_neg_integer()) -> list().
take(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, N) when is_integer(N), N >= 0 ->
    with_finalizer(Stream, fun() -> take_loop(Gen, N, []) end);
take(_, Other) ->
    beamtalk_error:raise_type_error('Stream', 'take:', <<"Expected a non-negative Integer">>, #{
        got => Other
    }).

-doc "Iterate with side effects, return nil.".
-spec do(t(), Block :: fun((term()) -> term())) -> 'nil'.
do(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Block) when is_function(Block, 1) ->
    with_finalizer(Stream, fun() -> do_loop(Gen, Block) end),
    nil;
do(_, Other) ->
    beamtalk_error:raise_type_error('Stream', 'do:', <<"Expected a Block with 1 argument">>, #{
        got => Other
    }).

-doc "Fold/reduce: inject initial value, accumulate with block.".
-spec inject(t(), Init :: term(), Into :: fun((term(), term()) -> term())) -> term().
inject(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Initial, Block) when
    is_function(Block, 2)
->
    with_finalizer(Stream, fun() -> inject_loop(Gen, Initial, Block) end);
inject(_, _, Other) ->
    beamtalk_error:raise_type_error(
        'Stream', 'inject:into:', <<"Expected a Block with 2 arguments">>, #{got => Other}
    ).

-doc """
Return first element matching predicate, raising `not_found` if none does.

An exhausted stream is the degenerate no-match case, so it raises the same
`not_found` kind `List>>detect:` does rather than answering `nil`.
`detect/3` (`detect:ifNone:`) is the non-raising form.
""".
-spec detect(t(), fun((term()) -> boolean())) -> term().
detect(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Pred) when
    is_function(Pred, 1)
->
    Result =
        with_finalizer(Stream, fun() -> detect_loop(Gen, Pred, 'detect:') end),
    case Result of
        not_found ->
            beamtalk_collection:raiseDetectNotFound('Stream');
        {ok, Elem} ->
            Elem
    end;
detect(_, Other) ->
    beamtalk_error:raise_type_error('Stream', 'detect:', <<"Expected a Block with 1 argument">>, #{
        got => Other
    }).

-doc """
Return first element matching predicate, or the `Default` value if none does.

Mirrors `detect:ifNone:` on the other collections: `Default` is evaluated only
when the stream runs to exhaustion without a match, and a zero-arity function
is called rather than answered, so `ifNone: [0]` yields `0`.
""".
-spec detect(t(), fun((term()) -> boolean()), term()) -> term().
detect(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Pred, Default) when
    is_function(Pred, 1)
->
    Result =
        with_finalizer(Stream, fun() -> detect_loop(Gen, Pred, 'detect:ifNone:') end),
    case Result of
        not_found when is_function(Default, 0) -> Default();
        not_found -> Default;
        {ok, Elem} -> Elem
    end;
detect(_, Other, _) ->
    beamtalk_error:raise_type_error(
        'Stream', 'detect:ifNone:', <<"Expected a Block with 1 argument">>, #{got => Other}
    ).

-doc "Materialize entire stream to a List.".
-spec asList(t()) -> list().
asList(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream) ->
    with_finalizer(Stream, fun() -> as_list_loop(Gen, []) end).

-doc "Return true if any element satisfies predicate.".
-spec anySatisfy(t(), fun((term()) -> boolean())) -> boolean().
anySatisfy(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Pred) when
    is_function(Pred, 1)
->
    with_finalizer(Stream, fun() -> any_satisfy_loop(Gen, Pred, 'anySatisfy:') end);
anySatisfy(_, Other) ->
    beamtalk_error:raise_type_error(
        'Stream', 'anySatisfy:', <<"Expected a Block with 1 argument">>, #{got => Other}
    ).

-doc "Return true if all elements satisfy predicate.".
-spec allSatisfy(t(), fun((term()) -> boolean())) -> boolean().
allSatisfy(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Pred) when
    is_function(Pred, 1)
->
    with_finalizer(Stream, fun() -> all_satisfy_loop(Gen, Pred) end);
allSatisfy(_, Other) ->
    beamtalk_error:raise_type_error(
        'Stream', 'allSatisfy:', <<"Expected a Block with 1 argument">>, #{got => Other}
    ).

-doc "Return true if no element satisfies predicate (the negation of `anySatisfy:`).".
-spec noneSatisfy(t(), fun((term()) -> boolean())) -> boolean().
noneSatisfy(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Pred) when
    is_function(Pred, 1)
->
    not with_finalizer(Stream, fun() -> any_satisfy_loop(Gen, Pred, 'noneSatisfy:') end);
noneSatisfy(_, Other) ->
    beamtalk_error:raise_type_error(
        'Stream', 'noneSatisfy:', <<"Expected a Block with 1 argument">>, #{got => Other}
    ).

-doc """
Return how many elements satisfy predicate. Terminal: consumes the stream, so
it does not return on an infinite one.
""".
-spec count(t(), fun((term()) -> boolean())) -> non_neg_integer().
count(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen} = Stream, Pred) when
    is_function(Pred, 1)
->
    with_finalizer(Stream, fun() -> count_loop(Gen, Pred, 0) end);
count(_, Other) ->
    beamtalk_error:raise_type_error('Stream', 'count:', <<"Expected a Block with 1 argument">>, #{
        got => Other
    }).

-doc """
Return true if the stream has no elements.

Pulls at most one step. The step is buffered under the stream's `peek_key`, so
the same stream still yields that element to a later terminal operation. Unlike
the other terminals it does not run the finalizer unless the stream turned out
to be empty (nothing is left to read, so the source can be released).
""".
-spec isEmpty(t()) -> boolean().
isEmpty(#{?BT_CLASS_TAG_KEY := 'Stream', generator := Gen, peek_key := Key} = Stream) ->
    %% The wrapped generator drains the buffer; put the step straight back.
    Step = Gen(),
    put(Key, Step),
    case Step of
        done ->
            call_finalizer(Stream),
            true;
        {_Elem, _Next} ->
            false
    end.

%%% ============================================================================
%%% Display
%%% ============================================================================

-doc """
Return the pipeline description as a String.

The stored `description` stays a raw binary for `print_string_map` splicing;
user-facing text answers a String (BT-4173).
""".
-spec printString(t()) -> beamtalk_string:t().
printString(#{?BT_CLASS_TAG_KEY := 'Stream', description := Desc}) ->
    beamtalk_primitive:string_from_binary(Desc).

%%% ============================================================================
%%% Generator Constructors (internal)
%%% ============================================================================

%% Successor generator: Start, Start+1, Start+2, ...
make_successor_gen(Current) ->
    fun() -> {Current, make_successor_gen(Current + 1)} end.

%% Step generator: Start, StepFun(Start), StepFun(StepFun(Start)), ...
make_step_gen(Current, StepFun) ->
    fun() -> {Current, make_step_gen(StepFun(Current), StepFun)} end.

%% List generator: elements of a list, then done.
make_list_gen([]) ->
    fun() -> done end;
make_list_gen([H | T]) ->
    fun() -> {H, make_list_gen(T)} end.

%% Wrap `Gen` so its first step comes from the peek buffer when `isEmpty/1`
%% filled it. Only the first step goes through here: the continuation a step
%% carries is the raw one, so a running terminal loop never pays for this.
make_peekable_gen(Key, Gen) ->
    fun() ->
        case erase(Key) of
            undefined -> Gen();
            Step -> Step
        end
    end.

%% Filter generator: skip elements not matching predicate.
make_filter_gen(Gen, Pred, Selector) ->
    fun() -> filter_next(Gen, Pred, Selector) end.

%% An answer that is no Boolean goes through, for `filter_next/3` to refuse.
negated(Pred) ->
    fun(X) ->
        case Pred(X) of
            true -> false;
            false -> true;
            Other -> Other
        end
    end.

filter_next(Gen, Pred, Selector) ->
    case Gen() of
        done ->
            done;
        {Elem, NextGen} ->
            case Pred(Elem) of
                true -> {Elem, make_filter_gen(NextGen, Pred, Selector)};
                false -> filter_next(NextGen, Pred, Selector);
                Other -> error(beamtalk_condition:not_boolean('Stream', Selector, Other))
            end
    end.

%% Map generator: transform each element.
make_map_gen(Gen, MapFun) ->
    fun() ->
        case Gen() of
            done -> done;
            {Elem, NextGen} -> {MapFun(Elem), make_map_gen(NextGen, MapFun)}
        end
    end.

%% Drop generator: skip first N elements.
make_drop_gen(Gen, 0) ->
    Gen;
make_drop_gen(Gen, N) ->
    fun() ->
        case Gen() of
            done -> done;
            {_Elem, NextGen} -> (make_drop_gen(NextGen, N - 1))()
        end
    end.

%%% ============================================================================
%%% Terminal Loops (internal)
%%% ============================================================================

take_loop(_Gen, 0, Acc) ->
    lists:reverse(Acc);
take_loop(Gen, N, Acc) ->
    case Gen() of
        done -> lists:reverse(Acc);
        {Elem, NextGen} -> take_loop(NextGen, N - 1, [Elem | Acc])
    end.

do_loop(Gen, Block) ->
    case Gen() of
        done ->
            ok;
        {Elem, NextGen} ->
            Block(Elem),
            do_loop(NextGen, Block)
    end.

inject_loop(Gen, Acc, Block) ->
    case Gen() of
        done -> Acc;
        {Elem, NextGen} -> inject_loop(NextGen, Block(Acc, Elem), Block)
    end.

%% Answers `{ok, Elem}` / `not_found` rather than the element itself, so a
%% stream that legitimately contains `nil` is not mistaken for a no-match.
detect_loop(Gen, Pred, Selector) ->
    case Gen() of
        done ->
            not_found;
        {Elem, NextGen} ->
            case Pred(Elem) of
                true -> {ok, Elem};
                false -> detect_loop(NextGen, Pred, Selector);
                Other -> error(beamtalk_condition:not_boolean('Stream', Selector, Other))
            end
    end.

count_loop(Gen, Pred, N) ->
    case Gen() of
        done ->
            N;
        {Elem, NextGen} ->
            case Pred(Elem) of
                true -> count_loop(NextGen, Pred, N + 1);
                false -> count_loop(NextGen, Pred, N);
                Other -> error(beamtalk_condition:not_boolean('Stream', 'count:', Other))
            end
    end.

as_list_loop(Gen, Acc) ->
    case Gen() of
        done -> lists:reverse(Acc);
        {Elem, NextGen} -> as_list_loop(NextGen, [Elem | Acc])
    end.

any_satisfy_loop(Gen, Pred, Selector) ->
    case Gen() of
        done ->
            false;
        {Elem, NextGen} ->
            case Pred(Elem) of
                true -> true;
                false -> any_satisfy_loop(NextGen, Pred, Selector);
                Other -> error(beamtalk_condition:not_boolean('Stream', Selector, Other))
            end
    end.

all_satisfy_loop(Gen, Pred) ->
    case Gen() of
        done ->
            true;
        {Elem, NextGen} ->
            case Pred(Elem) of
                false -> false;
                true -> all_satisfy_loop(NextGen, Pred);
                Other -> error(beamtalk_condition:not_boolean('Stream', 'allSatisfy:', Other))
            end
    end.

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc """
Run `Fun`, then the stream's finalizer, even if `Fun` raises.
""".
-spec with_finalizer(t(), fun(() -> Result)) -> Result when Result :: term().
with_finalizer(Stream, Fun) ->
    try
        Fun()
    after
        call_finalizer(Stream)
    end.

-doc """
Invoke a stream's finalizer if present. An error in it does not replace the result
of the stream's operation, or the error that ended it; it is logged (BT-7290).
""".
-spec call_finalizer(t()) -> ok.
call_finalizer(#{finalizer := Finalizer}) when is_function(Finalizer, 0) ->
    try
        _ = Finalizer(),
        ok
    catch
        Class:Reason:Stack ->
            beamtalk_callback_log:warn(<<"The finalizer of a Stream">>, Class, Reason, Stack, #{
                domain => [beamtalk, stdlib], callback => Finalizer
            })
    end;
call_finalizer(_) ->
    ok.

-doc "Copy finalizer from source stream to a new stream, if present.".
-spec propagate_finalizer(t(), t()) -> t().
propagate_finalizer(#{finalizer := Finalizer}, NewStream) ->
    NewStream#{finalizer => Finalizer};
propagate_finalizer(_, NewStream) ->
    NewStream.

%% Format a value for description strings.
format_value(V) when is_integer(V) -> integer_to_binary(V);
format_value(V) when is_float(V) -> float_to_binary(V, [{decimals, 4}, compact]);
format_value(V) when is_binary(V) -> <<"'", V/binary, "'">>;
format_value(V) when is_atom(V) -> atom_to_binary(V, utf8);
format_value(_) -> <<"...">>.
