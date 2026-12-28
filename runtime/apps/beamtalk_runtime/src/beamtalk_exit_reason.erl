%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_exit_reason).

%%% **DDD Context:** Actor System Context

-moduledoc """
Why an actor ended (ADR 0172 §3): makes the `ExitReason` value that the method of
`self watch: actor then: selector` gets, from the reason that Erlang gives.
""".

-include("beamtalk.hrl").

-export([from_term/1]).

-type kind() :: normal | shutdown | crashed | killed | gone | disconnected.
-type t() :: #{?BT_CLASS_TAG_KEY := 'ExitReason', atom() => term()}.
-export_type([kind/0, t/0]).

-doc "The `ExitReason` of the raw exit reason `Raw`.".
-spec from_term(term()) -> t().
from_term(Raw) ->
    Kind = kind(Raw),
    #{
        ?BT_CLASS_TAG_KEY => 'ExitReason',
        kind => Kind,
        error => error_of(Kind, Raw),
        raw => Raw
    }.

-spec kind(term()) -> kind().
kind(normal) -> normal;
kind(shutdown) -> shutdown;
kind({shutdown, _}) -> shutdown;
kind(killed) -> killed;
kind(noproc) -> gone;
kind(noconnection) -> disconnected;
kind(_) -> crashed.

%% The exception that crashed the actor. A crash always has one: any other term,
%% such as the reason of `stopWith: #broken`, is wrapped as `on:do:` would.
-spec error_of(kind(), term()) -> map() | nil.
error_of(crashed, Raw) ->
    case beamtalk_exception_handler:start_cause(Raw) of
        #{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{}} = Exception -> Exception;
        Cause -> beamtalk_exception_handler:wrap(Cause)
    end;
error_of(_Kind, _Raw) ->
    nil.
