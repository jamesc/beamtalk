%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_exists_flag).

%%% **DDD Context:** Object System Context

-moduledoc """
One `persistent_term` flag per class: set while the class has a row in
`beamtalk_class_metadata` (BT-7069).

Compiled code asks whether a class exists on entry to `on: X do:`, for a typed `x class` and for
`isKindOf: X` (`beamtalk_class_registry:class_exists/1`). The flag answers in about 20 ns, the row
in about 110.

**A set flag implies a row, while the class table exists.** `beamtalk_class_metadata` sets it when the class is published and clears it
before it drops the row, and only `beamtalk_class_registrar` writes and drops rows. The row stays the
only truth: a flag that is not set says nothing, and the reader asks the row. So a registrar that is
killed between a row and its flag leaves a class that exists and is a little slower to ask for, and
the next registrar sets the flag (`sync/1`). The flags outlive the table: from the stop of the runtime
until it starts again they answer for classes that are gone, and `beamtalk_class_metadata:new/0`
clears them.

**Cost of a write.** A flag is written once when a class is first defined, not when it is redefined,
and cleared when the class is removed or renamed. The value is an atom, so neither makes the processes
of the node look for the old term, as replacing or erasing a larger term does. Measured on OTP 28
and 29: an erase takes 1 to 4 µs beside 100,000 processes, and 1,000 new flags under 1 ms in all.
""".

-export([is_set/1, set/1, clear/1, sync/1]).

-define(KEY(Name), {?MODULE, Name}).

-doc "Whether the flag of `Name` is set: `true` means the class exists, `false` says nothing.".
-spec is_set(atom()) -> boolean().
is_set(Name) ->
    persistent_term:get(?KEY(Name), false).

-doc "Set the flag of `Name`, whose row is there. Setting it again costs nothing.".
-spec set(atom()) -> ok.
set(Name) ->
    persistent_term:put(?KEY(Name), true).

-doc "Clear the flag of `Name`, whose row is about to go.".
-spec clear(atom()) -> ok.
clear(Name) ->
    _ = persistent_term:erase(?KEY(Name)),
    ok.

-doc """
Make the flags agree with the classes that have a row, `Names`. It reads every `persistent_term` of
the node, so it is for the start of the registrar and a new class table, not for a class.
""".
-spec sync([atom()]) -> ok.
sync(Names) ->
    Flagged = [Name || {?KEY(Name), true} <- persistent_term:get()],
    lists:foreach(fun clear/1, Flagged -- Names),
    lists:foreach(fun set/1, Names).
