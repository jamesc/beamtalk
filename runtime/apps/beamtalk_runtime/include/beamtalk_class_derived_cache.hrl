%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% BT-5986/BT-5987: the warm-tier hit path of `beamtalk_class_derived_cache`.
%%%
%%% The one definition of the warm tier's key layout and hit rule, so
%%% `beamtalk_class_derived_cache:fetch/2,3` and the per-object instantiation
%%% reads (`beamtalk_class_instantiation`) cannot disagree about it. A macro
%%% rather than a function so a hit costs no call into the cache module: it is
%%% two BIFs (`persistent_term:get/2` twice, BT-6629).

%% The counter array's key. Since BT-6629 nothing reads slot 1 of it to tag or
%% check an entry: every tier is tagged with the memo generation below. Slot 1
%% is still bumped by `invalidate/0`, so a caller module not yet upgraded (it
%% inlines the old `?DERIVED_CACHE_WARM` that compares against slot 1) cannot
%% serve a warm entry an old version stored. Drop slot 1 in a later release.
-define(DERIVED_CACHE_GEN_KEY, {beamtalk_class_derived_cache, generation}).
-define(DERIVED_CACHE_WARM_KEY(Key), {beamtalk_class_derived_cache, warm, Key}).
%% Slot 1 of the counter array is the retired generation (slot 2 counts warm keys, slot 3 flags a promotion in flight).
-define(DERIVED_CACHE_GEN_SLOT, 1).

%% BT-6608: the generation per-process memos are tagged with
%% (`beamtalk_class_derived_cache:generation/0`). A negative integer in
%% `persistent_term`, compared with `=:=` only, so a read is one BIF and replacing it costs no global GC
%% (the old value is an immediate). `undefined` means no generation: memoise
%% nothing. Read it inline with `?DERIVED_CACHE_GENERATION` on a hot path.
-define(DERIVED_CACHE_GENERATION_KEY, {beamtalk_class_derived_cache, memo_generation}).
-define(DERIVED_CACHE_GENERATION,
    persistent_term:get(?DERIVED_CACHE_GENERATION_KEY, undefined)
).

%% `Hit` runs with `Value` bound when `Key` has a warm entry for the current
%% generation; `Miss` runs otherwise (no generation yet, no entry, stale entry).
%% `Miss` appears in several branches, so pass a call, not a large expression.
%% The macro binds `DerivedGen__` in the enclosing clause: use it at most once
%% per function clause. The entry is tagged with the memo generation (BT-6629),
%% a negative integer, so an entry an older version stored, tagged with the
%% non-negative counter, can never be served.
-define(DERIVED_CACHE_WARM(Key, Value, Hit, Miss),
    case persistent_term:get(?DERIVED_CACHE_WARM_KEY(Key), undefined) of
        {DerivedGen__, Value} ->
            case ?DERIVED_CACHE_GENERATION of
                DerivedGen__ -> Hit;
                _ -> Miss
            end;
        _ ->
            Miss
    end
).
