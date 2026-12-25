%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard).

%%% **DDD Context:** Object System Context

-moduledoc """
Whether anything that compiled code took for granted about a class stopped being so (BT-7120).

Compiled code calls the module of a class directly while the class is in it. It has to ask before
each call, and nearly always the answer is that no class ever moved. So it calls `changed/0`, which
costs less than half of the `persistent_term` read that it stands for:

```erlang
case case beamtalk_class_guard:changed() of
         false -> 'bt@app@counter';
         _ -> persistent_term:get('$bt_superclass_module:Counter', 'bt@app@counter')
     end
of
    'bt@app@counter' -> Direct;
    _ -> AskTheRuntime
end
```

The other facts that code leaves the look-up out for are in `beamtalk_class_assumptions`.

Before the first class moves, or such a fact breaks, `beamtalk_class_guard_swap:note_change/1` loads another version of this
module, whose `changed/0` answers `true`. From then on each site makes its look-up. There is
no way back: that version stays until the node stops.

**This module holds nothing else.** No process ever waits in it, so replacing it can stop none. Loading
the file again must not put `false` back, so `on_load` refuses it on a node where that happened. An `.appup` must not list this module: the instruction would fail there.
""".

-export([changed/0]).
-on_load(refuse_after_change/0).

-doc "`false` until something that compiled code relies on changes in this node.".
-spec changed() -> boolean().
changed() ->
    false.

-spec refuse_after_change() -> ok | {error, class_changed}.
refuse_after_change() ->
    case persistent_term:get(beamtalk_class_guard_swap, undefined) of
        undefined -> ok;
        _ -> {error, class_changed}
    end.
