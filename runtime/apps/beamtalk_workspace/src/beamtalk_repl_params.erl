%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_params).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Request-parameter validation shared by the REPL op modules.

* `nonempty_binary/2` — a required, non-empty string param;
  `nonempty_or_undefined/1` — an optional one (`""` reads as absent).
* `existing_atom_param/2` — "name → *existing* atom" with an **explicit
  unknown-name policy**, so client text never creates an atom and each op says
  what an unknown name means for it:
  * `sentinel` — an unknown name answers `{ok, unknown_name()}`; the query then
    finds nothing (an empty result), not a validation failure (`senders:`,
    `implementors:`, `browse-source`, ...).
  * `{error, Fun}` — an unknown name answers `{error, Fun(Name)}` (a
    not-found message).
* `actor_pid/1`, `validate_actor_pid/1`, `invalid_pid_error/2` — the
  actor-pid param used by `inspect`, `kill` and `pid-stats`.
* `process_pid/2` — a pid param that need not be an actor (`children`,
  `process-info`).

A pid param is the node-local pid text (`<0.123.0>`, what a WebSocket client
sends) or, from a client attached over Erlang distribution, the live pid
itself. The live form needs no `pid_to_list` on the client, which could not
format a remote pid in the form this node parses (BT-5205).
""".

-export([
    absent/2,
    nonempty_binary/2,
    nonempty_or_undefined/1,
    existing_atom_param/2,
    actor_pid/1,
    process_pid/2,
    side/1
]).

%% Exported for white-box tests only (no production caller).
-ifdef(TEST).
-export([
    unknown_name/0,
    validate_actor_pid/1,
    is_known_actor/1
]).
-endif.

-export_type([unknown_policy/0]).

-type unknown_policy() :: sentinel | {error, fun((binary()) -> term())}.

-doc """
The single placeholder atom `existing_atom_param/2` answers under the
`sentinel` policy for a name that is not an existing atom. No registry knows
this atom, so every lookup keyed by it misses.
""".
-spec unknown_name() -> atom().
unknown_name() -> '$beamtalk_unknown_name'.

-doc """
The keys of `Keys` that `Params` does not carry, in the order given (BT-6243).
A key is absent only when it is not in the map: a `null`, empty or mistyped
value is present, and the op's handler judges it. `beamtalk_repl_ops:dispatch/4`
calls it with an op's required params from the op table.
""".
-spec absent(map(), [binary()]) -> [binary()].
absent(Params, Keys) ->
    [Key || Key <- Keys, not maps:is_key(Key, Params)].

-doc "Fetch `Key` from `Params`: `{ok, Bin}` for a non-empty binary, else `error`.".
-spec nonempty_binary(map(), binary()) -> {ok, binary()} | error.
nonempty_binary(Params, Key) ->
    case maps:get(Key, Params, undefined) of
        Bin when is_binary(Bin), byte_size(Bin) > 0 -> {ok, Bin};
        _ -> error
    end.

-doc """
The `side` param of a method op: `{ok, instance | class}`, `{ok, undefined}`
when absent, or `{error, Value}` for anything else (the op decides whether
absence is allowed and words its own error). The one reader of `side` for
`save-method`, `revert-method` and the browse ops (BT-5421).
""".
-spec side(map()) -> {ok, instance | class | undefined} | {error, term()}.
side(Params) ->
    case maps:get(<<"side">>, Params, undefined) of
        undefined -> {ok, undefined};
        <<"instance">> -> {ok, instance};
        <<"class">> -> {ok, class};
        Other -> {error, Other}
    end.

-doc """
Normalise an optional string param: `""` is treated the same as absent, and so
is a wrong-typed value (a number, list or map from a malformed request) — the
op then reports the param as missing instead of crashing. Answers the
non-empty binary, or `undefined`.
""".
-spec nonempty_or_undefined(term()) -> binary() | undefined.
nonempty_or_undefined(<<>>) -> undefined;
nonempty_or_undefined(undefined) -> undefined;
nonempty_or_undefined(Bin) when is_binary(Bin) -> Bin;
nonempty_or_undefined(_WrongType) -> undefined.

-doc "Resolve a name to an existing atom, applying the `Policy` for an unknown name.".
-spec existing_atom_param(binary(), unknown_policy()) -> {ok, atom()} | {error, term()}.
existing_atom_param(Name, Policy) ->
    case beamtalk_text:to_existing_atom(Name) of
        {ok, _} = Ok -> Ok;
        error -> unknown(Name, Policy)
    end.

-spec unknown(binary(), unknown_policy()) -> {ok, atom()} | {error, term()}.
unknown(_Name, sentinel) -> {ok, unknown_name()};
unknown(Name, {error, Fun}) -> {error, Fun(Name)}.

-doc """
Read the `actor` param as a pid and check it is a registered actor. Answers
`{ok, Pid, PidBin}`, or `{error, #beamtalk_error{}}` for an invalid or
unknown pid (see `invalid_pid_error/2`). A missing or non-string `actor`
param is an `invalid_pid` error like any other unparseable pid.
""".
-spec actor_pid(map()) -> {ok, pid(), binary()} | {error, beamtalk_error:error()}.
actor_pid(Params) ->
    PidStr = actor_param_string(maps:get(<<"actor">>, Params, <<>>)),
    case validate_actor_pid(PidStr) of
        {ok, Pid} -> {ok, Pid, list_to_binary(PidStr)};
        {error, Reason} -> {error, invalid_pid_error(Reason, PidStr)}
    end.

-doc """
Read the param `Key` as a pid that need not be an actor: `{ok, Pid, PidBin}`,
or `{error, #beamtalk_error{}}` (`invalid_pid`) when it is neither a live pid
nor the text of one. The pid may be dead; the op decides what that means.
""".
-spec process_pid(map(), binary()) -> {ok, pid(), binary()} | {error, beamtalk_error:error()}.
process_pid(Params, Key) ->
    case maps:get(Key, Params, <<>>) of
        Pid when is_pid(Pid) ->
            {ok, Pid, list_to_binary(pid_to_list(Pid))};
        Other ->
            PidStr = pid_param_string(Other),
            try list_to_pid(PidStr) of
                Pid -> {ok, Pid, list_to_binary(PidStr)}
            catch
                _:_ -> {error, invalid_pid_error(invalid_pid, PidStr)}
            end
    end.

%% A live pid reads as its own node-local text, then takes the same checks as
%% the text form.
-spec actor_param_string(term()) -> string().
actor_param_string(Pid) when is_pid(Pid) -> pid_to_list(Pid);
actor_param_string(Other) -> pid_param_string(Other).

%% A wrong-typed `actor` value is never echoed (it can be arbitrarily large and
%% hold code points `list_to_binary/1` rejects); the error shows a placeholder.
%% It can never parse as a pid, so `validate_actor_pid/1` answers `invalid_pid`.
-spec pid_param_string(term()) -> string().
pid_param_string(Bin) when is_binary(Bin) -> binary_to_list(Bin);
pid_param_string(_Other) -> "<not a string>".

-spec validate_actor_pid(string()) -> {ok, pid()} | {error, invalid_pid | unknown_actor}.
validate_actor_pid(PidStr) ->
    try
        Pid = list_to_pid(PidStr),
        case is_known_actor(Pid) of
            true -> {ok, Pid};
            false -> {error, unknown_actor}
        end
    catch
        _:_ -> {error, invalid_pid}
    end.

-spec is_known_actor(pid()) -> boolean().
is_known_actor(Pid) when is_pid(Pid) ->
    case beamtalk_workspace_actors:lookup(Pid) of
        {ok, _} -> true;
        {error, not_found} -> false
    end.

-doc "Structured error for a pid param that is not a (known) actor.".
-spec invalid_pid_error(atom(), string()) -> beamtalk_error:error().
invalid_pid_error(Reason, PidStr) ->
    PidBin = list_to_binary(PidStr),
    beamtalk_repl_errors:make(
        Reason,
        'Actor',
        iolist_to_binary([<<"Invalid actor PID: ">>, PidBin]),
        <<"Use :actors to list valid actor PIDs.">>
    ).
