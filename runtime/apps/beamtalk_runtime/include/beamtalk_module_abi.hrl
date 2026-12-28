%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% The `module_abi` value compiled modules declare in `__beamtalk_meta/0`.
%% It must equal codegen's `MODULE_ABI` (`class_meta.rs`); the Rust test
%% `module_abi_matches_the_runtime_header` enforces that.
%%
%% History: 1-3 were the class-variable ABI generations of ADR 0130 / 0137 /
%% 0142. ADR 0153 removed class variables, deleting the runtime modules that
%% modules of those generations call, so the number moved to 4 under a new key:
%% a module that declares no `module_abi` is refused with a clear message.
%% ADR 0156 moved it to 5: every compiled actor method is a cell-mode method
%% (stores its `State` argument to the cell on entry, answers the cell), so a
%% module of ABI 4, which threads `State`, is refused rather than mixed in.
%% ADR 0167 moved it to 6: a class object is `{'$beamtalk_class', Name}`, and a
%% module of ABI 5 builds the older one with a pid behind the name.
%% BT-6714 moved it to 7: a class has no process. A module of ABI 6 asks the VM
%% for one by its registered name and would take every class for a missing one.
%% BT-7120 moved it to 8: compiled code asks a guard module of each class that it
%% knows something about, and a runtime of ABI 7 makes no such modules.
%% BT-7085 moved it to 9: an actor module's spawn functions call
%% `beamtalk_actor_start:spawn_instance/4`, which a runtime of ABI 8 does not have.
%% BT-7074, in the same number, compiles an instance method `foo` of any class to
%% the function `__method_foo`.
%% BT-7317 moved it to 10: a `Server`'s `handle_info/2` first asks
%% `beamtalk_actor_waits:intercept/3`, which a runtime of ABI 9 does not have. A
%% `Server` of ABI 9 would hand a message that an inherited method sent with
%% `(self after: ms) ...` to `handleInfo:`.

-ifndef(BEAMTALK_MODULE_ABI_HRL).
-define(BEAMTALK_MODULE_ABI_HRL, true).

-define(BT_MODULE_ABI, 10).

-endif.
