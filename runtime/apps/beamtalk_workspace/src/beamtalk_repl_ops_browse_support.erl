%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_browse_support).

%%% **DDD Context:** Workspace Context

-moduledoc """
Shared leaf helpers for the system-browser ops: argument/not-found error builders and the defensive class-call / null-coercion shapes used by every browse op. Moved verbatim out of `beamtalk_repl_ops_browse` (BT-4907).
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([
    arg_error/2,
    atom_or_null/1,
    not_found_error/2,
    safe_bool/1,
    safe_class_read/1
]).

-spec atom_or_null(atom() | none) -> binary() | null.
atom_or_null(none) -> null;
atom_or_null(A) when is_atom(A) -> atom_to_binary(A, utf8).

-spec safe_bool(fun(() -> boolean())) -> boolean().
safe_bool(F) ->
    try F() of
        B when is_boolean(B) -> B
    catch
        _:_ -> false
    end.

%% A class reflection read (ADR 0158: answered from the class row). A class that was removed
%% in the meantime never crashes a browse.
-spec safe_class_read(fun(() -> term())) -> term().
safe_class_read(Read) ->
    try
        Read()
    catch
        _:_ -> undefined
    end.

%%% ====================================================================
%%% Errors
%%% ====================================================================

-spec arg_error(binary(), binary()) -> {error, #beamtalk_error{}}.
arg_error(Op, Reason) ->
    {error,
        beamtalk_repl_errors:make(
            argument_error, 'REPL', iolist_to_binary([Op, <<": ">>, Reason])
        )}.

-spec not_found_error(binary(), atom()) -> {error, #beamtalk_error{}}.
not_found_error(Op, ClassName) ->
    arg_error(Op, beamtalk_repl_errors:class_not_found_message(ClassName)).
