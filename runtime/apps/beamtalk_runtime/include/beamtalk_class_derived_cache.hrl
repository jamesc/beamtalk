%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% BT-5986/BT-5987: the warm-tier hit path of `beamtalk_class_derived_cache`.
%%%
%%% The one definition of the warm tier's key layout and hit rule, so
%%% `beamtalk_class_derived_cache:fetch/2,3` and the per-object instantiation
%%% reads (`beamtalk_class_instantiation`) cannot disagree about it. A macro
%%% rather than a function so a hit costs no call into the cache module: it is
%%% three BIFs (`persistent_term:get/2` twice, `atomics:get/2`).

-define(DERIVED_CACHE_GEN_KEY, {beamtalk_class_derived_cache, generation}).
-define(DERIVED_CACHE_WARM_KEY(Key), {beamtalk_class_derived_cache, warm, Key}).
%% Slot 1 of the counter array is the generation (slot 2 counts warm keys, slot 3 flags a promotion in flight).
-define(DERIVED_CACHE_GEN_SLOT, 1).

%% BT-6608: the generation per-process memos are tagged with
%% (`beamtalk_class_derived_cache:generation/0`). A small negative integer in
%% `persistent_term`, so a read is one BIF and replacing it costs no global GC
%% (the old value is an immediate). `undefined` means no generation: memoise
%% nothing. Read it inline with `?DERIVED_CACHE_GENERATION` on a hot path.
-define(DERIVED_CACHE_GENERATION_KEY, {beamtalk_class_derived_cache, memo_generation}).
-define(DERIVED_CACHE_GENERATION,
    persistent_term:get(?DERIVED_CACHE_GENERATION_KEY, undefined)
).

%% `Hit` runs with `Value` bound when `Key` has a warm entry for the current
%% generation; `Miss` runs otherwise (no counter yet, no entry, stale entry).
%% `Miss` appears in several branches, so pass a call, not a large expression.
%% The macro binds `DerivedRef__` and `DerivedGen__` in the enclosing clause:
%% use it at most once per function clause.
-define(DERIVED_CACHE_WARM(Key, Value, Hit, Miss),
    case persistent_term:get(?DERIVED_CACHE_GEN_KEY, undefined) of
        undefined ->
            Miss;
        DerivedRef__ ->
            case persistent_term:get(?DERIVED_CACHE_WARM_KEY(Key), undefined) of
                {DerivedGen__, Value} ->
                    case atomics:get(DerivedRef__, ?DERIVED_CACHE_GEN_SLOT) of
                        DerivedGen__ -> Hit;
                        _ -> Miss
                    end;
                _ ->
                    Miss
            end
    end
).
