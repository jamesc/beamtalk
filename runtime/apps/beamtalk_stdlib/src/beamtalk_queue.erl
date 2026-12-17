%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_queue).

%%% **DDD Context:** Object System Context

-moduledoc """
Queue class implementation — O(1) amortised FIFO queue via Erlang's :queue module.

Queue is a value-type Erlang-backed class wrapping Erlang's built-in `:queue`
module. Each mutation (enqueue, dequeue) returns a new Queue map rather than
modifying the receiver in place. The `:queue` module provides O(1) amortised
enqueue and dequeue using a pair of lists internally.

Queue objects are represented as tagged maps:
```
#{
  '$beamtalk_class' => 'Queue',
  queue => ErlangQueue  %% opaque :queue data structure
}
```

## Class Methods

| Selector  | Description                |
|-----------|----------------------------|
| `new`     | Create an empty queue      |

## Instance Methods

| Selector       | Description                                        |
|----------------|----------------------------------------------------|
| `enqueue:`     | Add element to back; returns new Queue             |
| `dequeue`      | Remove front element; returns `{Value, NewQueue}`  |
| `peek`         | Return front element without removing              |
| `isEmpty`      | True if the queue has no elements                  |
| `size`         | Number of elements                                 |
| `asList`       | Elements as a List, front first                    |

## References

- Erlang `:queue` module documentation
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

%% Class methods
-define(RECEIVER_HINT, <<"Receiver must be a Queue instance">>).

-export(['new'/0]).

%% Instance methods — no-colon forms used by the FFI proxy
-export([enqueue/2, dequeue/1, peek/1, isEmpty/1, size/1, asList/1, printString/1]).

-type t() :: #{?BT_CLASS_TAG_KEY := 'Queue', atom() => term()}.
-export_type([t/0]).

%%% ============================================================================
%%% Class Methods
%%% ============================================================================

-doc "Create a new empty Queue.".
-spec 'new'() -> t().
'new'() ->
    make_queue(queue:new()).

%%% ============================================================================
%%% Instance Methods
%%%
%%% All instance methods receive the Queue tagged map as the first argument.
%%% The FFI proxy calls these by stripping the first keyword from the selector:
%%%   `enqueue: self elem: elem` → selector `enqueue:elem:` → `enqueue(Self, Elem)`
%%% ============================================================================

-doc """
Add an element to the back of the queue. Returns a new Queue.

O(1) amortised.
""".
-spec enqueue(t(), Elem :: term()) -> t().
enqueue(#{?BT_CLASS_TAG_KEY := 'Queue', queue := Q}, Elem) ->
    make_queue(queue:in(Elem, Q));
enqueue(_Self, _Elem) ->
    beamtalk_error:raise_type_error('Queue', 'enqueue:', ?RECEIVER_HINT).

-doc """
Remove and return the front element as `{Value, NewQueue}`.

Returns a 2-tuple `{Value, NewQueue}` where `NewQueue` is a Queue map.
Raises `empty_queue` if the queue is empty.
""".
-spec dequeue(t()) -> {term(), t()}.
dequeue(#{?BT_CLASS_TAG_KEY := 'Queue', queue := Q}) ->
    case queue:out(Q) of
        {empty, _} ->
            empty_queue_error('dequeue');
        {{value, Value}, NewQ} ->
            {Value, make_queue(NewQ)}
    end;
dequeue(_Self) ->
    beamtalk_error:raise_type_error('Queue', 'dequeue', ?RECEIVER_HINT).

-doc """
Return the front element without removing it.

Raises `empty_queue` if the queue is empty.
""".
-spec peek(t()) -> term().
peek(#{?BT_CLASS_TAG_KEY := 'Queue', queue := Q}) ->
    case queue:peek(Q) of
        empty -> empty_queue_error('peek');
        {value, Value} -> Value
    end;
peek(_Self) ->
    beamtalk_error:raise_type_error('Queue', 'peek', ?RECEIVER_HINT).

-doc "Return true if the queue contains no elements.".
-spec isEmpty(t()) -> boolean().
isEmpty(#{?BT_CLASS_TAG_KEY := 'Queue', queue := Q}) ->
    queue:is_empty(Q);
isEmpty(_Self) ->
    beamtalk_error:raise_type_error('Queue', 'isEmpty', ?RECEIVER_HINT).

-doc "Return the number of elements in the queue.".
-spec size(t()) -> non_neg_integer().
size(#{?BT_CLASS_TAG_KEY := 'Queue', queue := Q}) ->
    queue:len(Q);
size(_Self) ->
    beamtalk_error:raise_type_error('Queue', 'size', ?RECEIVER_HINT).

-doc "Return the elements as a List, front first.".
-spec asList(t()) -> [term()].
asList(#{?BT_CLASS_TAG_KEY := 'Queue', queue := Q}) ->
    queue:to_list(Q);
asList(_Self) ->
    beamtalk_error:raise_type_error('Queue', 'asList', ?RECEIVER_HINT).

-doc "Debug representation, the one a Value without its own `printString` gets.".
-spec printString(t()) -> term().
printString(#{?BT_CLASS_TAG_KEY := 'Queue'} = Self) ->
    beamtalk_primitive:string_from_binary(beamtalk_object_printer:structural_from_state(Self));
printString(_Self) ->
    beamtalk_error:raise_type_error('Queue', 'printString', ?RECEIVER_HINT).

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc "Build a Queue tagged map wrapping the given Erlang queue data structure.".
-spec make_queue(term()) -> t().
make_queue(Q) ->
    #{?BT_CLASS_TAG_KEY => 'Queue', queue => Q}.

-doc "Raise an empty_queue error for the given selector.".
-spec empty_queue_error(atom()) -> no_return().
empty_queue_error(Selector) ->
    Error0 = beamtalk_error:new(empty_queue, 'Queue'),
    Error1 = beamtalk_error:with_selector(Error0, Selector),
    Error2 = beamtalk_error:with_hint(Error1, <<"Cannot dequeue or peek from an empty Queue">>),
    beamtalk_error:raise(Error2).
