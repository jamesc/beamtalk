%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_process_ops).

%%% **DDD Context:** Runtime Context

-moduledoc """
Process primitives behind `Pid>>send:`, `Reference new` and
`Actor>>processLabel:` / `processLabel` (BT-4049), plus `Pid current`,
`Pid>>monitor` and `Block>>fork` (BT-4077), and `Pid>>mailboxSize`,
`Pid>>memory` and `Pid>>stackTrace` (BT-7267).

Each function is a thin wrapper over a BIF or `proc_lib`, and the module opts
out of the FFI result coercion (`beamtalk_ffi_raw_results/0`). The terms it
handles are user data. A message sent with `send/2` or a label read back with
`labelOf/1` may be `ok`, `{ok, _}` or a list of small integers, and must not
turn into a `Result` or a String on the way back. No function here signals
success or failure through an `ok`/`{error, _}` return.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([send/2, makeRef/0, setLabel/1, labelOf/1]).
-export([current/0, monitor/1, mailboxSize/1, memory/1, stackTrace/1, fork/1]).
-export([dictPut/2, dictGet/1, dictErase/1]).
-export([beamtalk_ffi_raw_results/0]).

-doc """
Send `Msg` to `Pid` as a plain Erlang message (`erlang:send/2`). Answers
`nil`. Sending to a dead process is a no-op.
""".
-spec send(pid(), term()) -> nil.
send(Pid, Msg) when is_pid(Pid) ->
    _ = erlang:send(Pid, Msg),
    nil.

-doc """
`erlang:put/2` for `ProcessDictionary at:put:` (BT-6527). A Beamtalk-owned
module receives its arguments untouched, so a `String` value is stored as the
tagged `{beamtalk_string, Bin}` and reads back as a `String`, not a `Binary`.
Answers the previous value, or `undefined`.
""".
-spec dictPut(term(), term()) -> term().
dictPut(Key, Value) ->
    erlang:put(Key, Value).

-doc "`erlang:get/1` for `ProcessDictionary at:`; `undefined` when absent (BT-6527).".
-spec dictGet(term()) -> term().
dictGet(Key) ->
    erlang:get(Key).

-doc "`erlang:erase/1` for `ProcessDictionary erase:`; the old value or `undefined` (BT-6527).".
-spec dictErase(term()) -> term().
dictErase(Key) ->
    erlang:erase(Key).

-doc "A fresh unique reference (`erlang:make_ref/0`).".
-spec makeRef() -> reference().
makeRef() ->
    erlang:make_ref().

-doc """
Label the calling process with `Label` (`proc_lib:set_label/1`, OTP 27+).
Answers `nil`.
""".
-spec setLabel(term()) -> nil.
setLabel(Label) ->
    ok = proc_lib:set_label(Label),
    nil.

-doc """
The label of `Pid` (`proc_lib:get_label/1`), or `nil` when it has none.
Erlang reports "no label" as `undefined`, so a label of `undefined` also
answers `nil`.
""".
-spec labelOf(pid()) -> term().
labelOf(Pid) when is_pid(Pid) ->
    case proc_lib:get_label(Pid) of
        undefined -> nil;
        Label -> Label
    end.

-doc """
The calling process (`erlang:self/0`). Answers a `Pid`.
""".
-spec current() -> pid().
current() ->
    erlang:self().

-doc """
Monitor `Pid` (`erlang:monitor/2` with type `process`), the same underlying
call as `Actor>>monitor`, so the `'DOWN'` tuple a Server receives in
`handleInfo:` has the identical shape. Answers the monitor `Reference`.
Monitoring a dead pid still delivers `DOWN` (reason `noproc`). Cancel with
`Reference>>demonitor`.
""".
-spec monitor(pid()) -> reference().
monitor(Pid) when is_pid(Pid) ->
    beamtalk_pid:monitor_established(Pid).

-doc """
How many messages wait in the mailbox of `Pid`, or `nil` if it has ended. The
node of a remote pid is asked, as for `Pid>>isAlive`.
""".
-spec mailboxSize(pid()) -> non_neg_integer() | nil.
mailboxSize(Pid) when is_pid(Pid) ->
    beamtalk_pid:mailbox_size(Pid).

-doc "How many bytes `Pid` uses, or `nil` if it has ended; a remote pid as in `mailboxSize/1`.".
-spec memory(pid()) -> non_neg_integer() | nil.
memory(Pid) when is_pid(Pid) ->
    beamtalk_pid:memory(Pid).

-doc """
Where `Pid` is now, as a list of `StackFrame`s, or `nil` if it has ended; a remote
pid as in `mailboxSize/1`.
""".
-spec stackTrace(pid()) -> [beamtalk_stack_frame:t()] | nil.
stackTrace(Pid) when is_pid(Pid) ->
    beamtalk_pid:stack_trace(Pid).

-doc """
Run `Block` in a fresh unlinked process (`erlang:spawn/1`) and answer the
worker's `Pid` immediately. `Block` must be a zero-argument Block
(`is_function(Block, 0)`, mirroring `Parallel.validate_blocks`); anything
else raises a structured `type_error`.

The worker body catches only a `^` non-local return (a `throw` matching
`?IS_NLR`, which has no home method to return to across the process
boundary) and exits with reason `{fork_non_local_return, ValueOrNil}`.
Everything else crashes the worker naturally with its original
class/reason/stack and a normal crash report — observable via `monitor/1` —
while the unlinked caller carries on.
""".
-spec fork(fun(() -> term())) -> pid().
fork(Block) when is_function(Block, 0) ->
    %% BT-5842: the worker acts for the same session author as its parent.
    erlang:spawn(beamtalk_refactor_support:with_session_author(fun() -> fork_worker(Block) end));
fork(Block) ->
    raise_fork_type_error(Block).

-doc """
Worker body for `fork/1`: evaluate `Block`, turning only a stray `^` into
the `{fork_non_local_return, _}` exit reason. Any other exception propagates
out of the worker untouched.
""".
-spec fork_worker(fun(() -> term())) -> ok.
fork_worker(Block) ->
    try Block() of
        _Value -> ok
    catch
        throw:Nlr when ?IS_NLR(Nlr) ->
            exit({fork_non_local_return, fork_nlr_value(Nlr)})
    end.

-doc """
The value carried by an in-flight `^` (a `?IS_NLR` tuple): `element(3)` of
the state-carrying 4-tuple, `nil` for the legacy 3-tuple, which carries no
value. Uses `tuple_size/1` and `element/2`, never a literal tuple pattern
(`just lint-nlr-tuple-matches` rejects hand-rolled matches).
""".
-spec fork_nlr_value(tuple()) -> term().
fork_nlr_value(Nlr) when ?IS_NLR(Nlr), tuple_size(Nlr) =:= 4 ->
    element(3, Nlr);
fork_nlr_value(Nlr) when ?IS_NLR(Nlr) ->
    nil.

-spec raise_fork_type_error(term()) -> no_return().
raise_fork_type_error(Block) ->
    beamtalk_error:raise_type_error(
        'Block', fork, <<"fork needs a zero-argument Block">>, #{got => Block}
    ).

-doc """
Marker read by `beamtalk_erlang_proxy:coerce_ffi_result/2`: results of this
module are user data and reach Beamtalk unchanged.
""".
-spec beamtalk_ffi_raw_results() -> true.
beamtalk_ffi_raw_results() -> true.
