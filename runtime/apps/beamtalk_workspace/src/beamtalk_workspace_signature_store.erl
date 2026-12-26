%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_signature_store).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
Per-selector signature-generation store (ADR 0105 Phase 1).

Hot-patching clears a method's type metadata on install (the
IDE-save/`compile:source:` recompile path overwrites it with the *new*
generation, losing the *previous* one). Either way, once a patch installs, the pre-patch signature is gone
from live class state. This store is the plumbing that survives the wipe: the
install hook (`beamtalk_repl_loader_methods:load_recompiled_method/8`) calls
`capture/4` with the freshly-compiled signature *before* the patch installs,
so the diff always compares the new generation against the one actually
recorded at the previous patch — never against wiped/overwritten class state.

## Generation handling

`capture/4` is the whole contract: given the newly-compiled signature for
`{Class, Selector, Side}`, it looks up whatever was recorded at the *last*
patch (or seeds from the class's original, never-patched `__beamtalk_meta/0`
when this is the first patch this session), classifies the change via
`beamtalk_signature_diff:diff/2`, records the new signature as the entry for
the next patch, and returns `{PreviousSignature, Classification}`. Repeated
edits to the same method therefore chain correctly: generation N's "previous"
is always exactly what generation N-1 installed, not generation 0.

## Session-only, never persisted

State lives in this gen_server's process dictionary-free `#state{}` map —
plain in-memory, no ETS, no disk. It is supervised under
`beamtalk_workspace_sup` alongside `beamtalk_workspace_meta`, so a workspace
restart (a fresh BEAM node) starts a fresh, empty store — exactly the ADR's
"session state, never persisted to the artifact" requirement. `Workspace
changes revert:` does not call `clear/0` — a revert re-installs a method
through the normal `capture/4`/`rollback/4` path, which already keeps this
store's per-selector generations correct one selector at a time. `clear/0` is
test-only: it gives tests an explicit full reset without a restart.
""".

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, capture/4, previous/3, record/5, rollback/4, clear/0]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-ifdef(TEST).
-export([seed_from_meta/3]).
-endif.

-export_type([side/0, signature/0, maybe_signature/0]).

-type side() :: instance | class.
-type signature() :: #{return_type := binary(), param_types := [binary()]}.
-type maybe_signature() :: signature() | removed | undefined.
-type key() :: {binary(), binary(), side()}.

-record(state, {sigs = #{} :: #{key() => signature() | removed}}).

%%====================================================================
%% API
%%====================================================================

-doc "Start the signature-generation store (one per workspace).".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Capture the newly-compiled signature for `{ClassName, Selector, Side}`,
diffing it against whatever was recorded at the previous patch (or the
class's original `__beamtalk_meta/0` for a never-patched method).

`NewSignature` is either a `signature()` map (a patch installing a method) or
the atom `removed` (a method being deleted; a removal records it with `record/5` instead).

**Must be called *before* the install** (before `code:load_binary/3` for a
patch, before the recompile-without-the-method for a removal) — never after.
The install reloads the class's compiled module under its *existing* atom, so
a call made after install would read the *new* code's `__beamtalk_meta/0` when
seeding a first-ever capture, silently comparing the new generation against
itself (`no_op` every time) instead of the true original. Calling before
install means a load/reload failure would otherwise leave the store holding a
generation that was never actually live — pair every `capture/4` call with a
`rollback/4` call on that failure path (see `rollback/4`).

Returns `{PreviousSignature, Classification}` — the caller (the
re-check orchestration) uses `Classification` to decide whether a re-check is
warranted at all (`no_op` short-circuits it).
""".
-spec capture(binary(), binary(), side(), signature() | removed) ->
    {maybe_signature(), beamtalk_signature_diff:classification()}.
capture(ClassName, Selector, Side, NewSignature) when
    is_binary(ClassName), is_binary(Selector), (Side =:= instance orelse Side =:= class)
->
    gen_server:call(?MODULE, {capture, ClassName, Selector, Side, NewSignature}).

-doc """
Read-only lookup of the signature that `capture/4` would currently treat as
"previous" for `{ClassName, Selector, Side}` — from the store if this
selector has been patched this session, else seeded from `__beamtalk_meta/0`.
Does not mutate the store. Exposed for the re-check orchestration
and for tests.
""".
-spec previous(binary(), binary(), side()) -> maybe_signature().
previous(ClassName, Selector, Side) when
    is_binary(ClassName), is_binary(Selector), (Side =:= instance orelse Side =:= class)
->
    gen_server:call(?MODULE, {previous, ClassName, Selector, Side}).

-doc """
Record the signature that `{ClassName, Selector, Side}` has now that its class is loaded:
`Signature`, or with `live` what the loaded class says (`removed` when it has no such method).
`PreviousSignature` is what `previous/3` answered *before* that load. Answers how the signature
changed, as `capture/4` does.

Nothing is recorded before the load, so an edit that ends early has nothing to undo (BT-7208). To
do it twice is the same as once.
""".
-spec record(binary(), binary(), side(), maybe_signature(), signature() | live) ->
    beamtalk_signature_diff:classification().
record(ClassName, Selector, Side, PreviousSignature, Signature) when
    is_binary(ClassName), is_binary(Selector), (Side =:= instance orelse Side =:= class)
->
    gen_server:call(?MODULE, {record, ClassName, Selector, Side, PreviousSignature, Signature}).

-doc """
Undo a `capture/4` call whose install/removal turned out to fail, restoring
`{ClassName, Selector, Side}` to `PreviousSignature` (the first element of the
`{PreviousSignature, Classification}` pair that `capture/4` returned).

`capture/4` must run *before* the install it describes (to seed correctly from
still-live pre-patch class state — see its doc), which means its write can't
simply be deferred until success is known. `rollback/4` is the other half:
call it when the install/removal that followed `capture/4` failed, so a failed
attempt never leaves the store holding a generation that was never actually
live. `PreviousSignature` of `undefined` removes the key entirely — the
correct state when the failed attempt was itself the first-ever capture for
this selector (nothing should be there at all).
""".
-spec rollback(binary(), binary(), side(), maybe_signature()) -> ok.
rollback(ClassName, Selector, Side, PreviousSignature) when
    is_binary(ClassName), is_binary(Selector), (Side =:= instance orelse Side =:= class)
->
    gen_server:call(?MODULE, {rollback, ClassName, Selector, Side, PreviousSignature}).

-doc """
Clear every recorded generation. Test-only (not called on the
`Workspace changes revert:` path — see the moduledoc). The next `capture/4`
for any selector re-seeds from `__beamtalk_meta/0` as if this were a fresh
workspace.
""".
-spec clear() -> ok.
clear() ->
    gen_server:call(?MODULE, clear).

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    {ok, #state{}}.

handle_call({capture, ClassName, Selector, Side, NewSignature}, _From, State = #state{sigs = Sigs}) ->
    Key = {ClassName, Selector, Side},
    Prev =
        case maps:find(Key, Sigs) of
            {ok, V} -> V;
            error -> seed_from_meta(ClassName, Selector, Side)
        end,
    Classification = beamtalk_signature_diff:diff(Prev, NewSignature),
    NewSigs = Sigs#{Key => NewSignature},
    {reply, {Prev, Classification}, State#state{sigs = NewSigs}};
handle_call({previous, ClassName, Selector, Side}, _From, State = #state{sigs = Sigs}) ->
    Key = {ClassName, Selector, Side},
    Prev =
        case maps:find(Key, Sigs) of
            {ok, V} -> V;
            error -> seed_from_meta(ClassName, Selector, Side)
        end,
    {reply, Prev, State};
handle_call(
    {record, ClassName, Selector, Side, Prev, Signature}, _From, State = #state{sigs = Sigs}
) ->
    Now =
        case Signature of
            live ->
                case seed_from_meta(ClassName, Selector, Side) of
                    undefined -> removed;
                    Live -> Live
                end;
            _ ->
                Signature
        end,
    Key = {ClassName, Selector, Side},
    {reply, beamtalk_signature_diff:diff(Prev, Now), State#state{sigs = Sigs#{Key => Now}}};
handle_call({rollback, ClassName, Selector, Side, undefined}, _From, State = #state{sigs = Sigs}) ->
    Key = {ClassName, Selector, Side},
    {reply, ok, State#state{sigs = maps:remove(Key, Sigs)}};
handle_call(
    {rollback, ClassName, Selector, Side, PreviousSignature}, _From, State = #state{sigs = Sigs}
) ->
    Key = {ClassName, Selector, Side},
    {reply, ok, State#state{sigs = Sigs#{Key => PreviousSignature}}};
handle_call(clear, _From, State) ->
    {reply, ok, State#state{sigs = #{}}};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%====================================================================
%% Internal functions
%%====================================================================

-doc """
Seed the "original" (never-patched) signature from the class's compiled
`__beamtalk_meta/0`, for the first `capture/4` this session against a
selector. Best-effort: any resolution failure (class not registered, no
`__beamtalk_meta/0` exported, selector not a known method) returns
`undefined` — "no baseline to compare against" — rather than raising, since a
brand-new method or a not-yet-loaded class are both ordinary, not errors. The
ordinary/expected failure modes (`badarg`, `{badmatch, not_found}`, `undef`)
degrade silently; anything else is logged at `?LOG_WARNING` before degrading,
since an unrecognised failure is more likely a real bug than routine absence.
""".
-spec seed_from_meta(binary(), binary(), side()) -> maybe_signature().
seed_from_meta(ClassName, Selector, Side) ->
    try
        ClassAtom = binary_to_existing_atom(ClassName, utf8),
        {ok, Module} = beamtalk_class_metadata:lookup_module(ClassAtom),
        %% read_meta_autoload/1 loads an as-yet-unloaded module first (a bare
        %% erlang:function_exported/3 guard would report `false` for a module
        %% nobody has touched yet — a rarely-hit class mid-session). A module
        %% with no `__beamtalk_meta/0` (or no code) reads `none`.
        case beamtalk_class_metadata:read_meta_autoload(Module) of
            {ok, Meta} -> signature_from_meta(Meta, Selector, Side);
            none -> undefined;
            {invalid, Why} -> error({invalid_meta, Why})
        end
    catch
        %% Expected, ordinary resolution failures — silent, no log:
        %%   badarg   — ClassName/Selector isn't an atom yet (brand-new this session).
        %%   {badmatch, not_found} — class not registered in beamtalk_class_metadata.
        error:badarg ->
            undefined;
        error:{badmatch, not_found} ->
            undefined;
        %% Anything else is unexpected — still degrade to `undefined` (this
        %% function must never crash the capture hook), but log it so a real
        %% bug (e.g. a __beamtalk_meta/0 shape this module doesn't understand)
        %% doesn't silently masquerade as "no baseline to compare against".
        Class:Reason:Stack ->
            ?LOG_WARNING(
                "Unexpected failure seeding signature from __beamtalk_meta/0",
                #{
                    error_class => Class,
                    reason => Reason,
                    stack => Stack,
                    class => ClassName,
                    selector => Selector,
                    side => Side,
                    domain => [beamtalk, runtime]
                }
            ),
            undefined
    end.

-spec signature_from_meta(map(), binary(), side()) -> maybe_signature().
signature_from_meta(Meta, Selector, Side) ->
    InfoKey =
        case Side of
            instance -> method_info;
            class -> class_method_info
        end,
    MethodInfoMap = maps:get(InfoKey, Meta, #{}),
    SelectorAtom = binary_to_existing_atom(Selector, utf8),
    case maps:find(SelectorAtom, MethodInfoMap) of
        {ok, Entry} ->
            Return = beamtalk_meta_type:to_binary(maps:get(return_type, Entry, none)),
            Params = [
                beamtalk_meta_type:to_binary(T)
             || T <- maps:get(param_types, Entry, [])
            ],
            Signature = #{return_type => Return, param_types => Params},
            case
                lists:any(
                    fun(Text) -> binary:match(Text, <<"Dictionary">>) =/= nomatch end,
                    [Return | Params]
                )
            of
                true -> Signature#{shapes_erased => true};
                false -> Signature
            end;
        error ->
            undefined
    end.
