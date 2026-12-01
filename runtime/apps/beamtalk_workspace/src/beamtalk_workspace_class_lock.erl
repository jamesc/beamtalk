%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_class_lock).

%%% **DDD Context:** Workspace Context

-moduledoc """
Serialise the live edits of one class (BT-5415).

A method save reads the class's stored source, compiles the merged class and
loads its module (`beamtalk_repl_loader_methods`). Several sessions saving
methods of one class at once used to overlap there, with two results:

  - the later `code:load_binary/3` found the earlier load's old code still in
    use and failed with `not_purged`, so its method was lost;
  - two saves that read the same stored source each compiled it with only
    their own method, and the later load dropped the earlier one's method
    from the live class.

`with_class/2` runs the whole read, compile, load and source update under one
lock per class, so saves of one class run one after another while saves of
different classes still run side by side. The lock is a node-local
`global:trans/4` lock, released if the holder dies. Take it only at an edit's
entry point (a method save, a method removal, the REPL's `Class >> sel =>`),
never in a helper those call: `global` locks are not counted, so a nested
`with_class/2` would release the outer lock early.
""".

-export([with_class/2]).

-doc "Run `Fun` holding the edit lock for class `ClassName`.".
-spec with_class(binary() | atom(), fun(() -> T)) -> T.
with_class(ClassName, Fun) when is_atom(ClassName) ->
    with_class(atom_to_binary(ClassName, utf8), Fun);
with_class(ClassName, Fun) when is_binary(ClassName) ->
    global:trans({{?MODULE, ClassName}, self()}, Fun, [node()], infinity).
