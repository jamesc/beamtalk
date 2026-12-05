%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_edit).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for the code-editing writes: `save-method`, `save-class`,
`revert-method` and `reload-file` (BT-5203), and the structural refactors
`remove-method`, `remove-class`, `rename-class` and `rename-method` (BT-5728).

Each is the one implementation of an edit that LiveView's System Browser,
the MCP `save_method` / `save_class` tools and any wire client share. They
take structured params (a class name, a selector, a source String), never a
Beamtalk expression assembled from those values, so nothing needs escaping
and no user text is ever re-parsed as Beamtalk source. Each wraps the runtime
chokepoint that `compile:source:`, `Workspace newClass:at:`, `Workspace
changes revert:` and `Workspace reload` already converge on, so validation,
ChangeLog recording and diagnostics are exactly theirs:

| Op | Chokepoint |
|----|------------|
| `save-method` | `beamtalk_repl_eval:compile_method/6` |
| `save-class` | `beamtalk_repl_loader_newclass:new_class/2` |
| `revert-method` | `beamtalk_workspace_interface_primitives:revert_method/3` |
| `reload-file` | `beamtalk_repl_eval:reload_file/1` |
| `remove-method` | `beamtalk_class_refactor:classRemoveSelector/2` (`removeSelector:`) |
| `remove-class` | `beamtalk_behaviour_intrinsics:classRemoveFromSystem/1` (`removeFromSystem`) |
| `rename-class` | `beamtalk_class_refactor:classRenameTo/2` (`renameTo:`) |
| `rename-method` | `beamtalk_selector_refactor:classRenameSelector/3` (`renameSelector:to:`) |

The four refactor ops call the primitive behind the Beamtalk message of the
same meaning on the class object (or, for `side: class`, its metaclass), so
refusals, ChangeLog recording and its warnings are exactly the message's. The
class is looked up by name; it is never spliced into an expression.

`handle_term/4` returns `{value, Map}` of scalars on success, or
`{error, #beamtalk_error{}}` (compile diagnostics ride in the error as terms).
`handle/4` is the WebSocket-edge JSON wrapper. The ops ignore `SessionPid`:
they are workspace-global, like the browse ops.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([handle/4, handle_term/4, describe_ops/0, bound_author/1]).

%% The longest audit `author` a save records, in bytes (`author/2`, BT-5728).
%% A longer one is cut to this on a character boundary. Documented in
%% `docs/repl-protocol.md`.
-define(AUTHOR_MAX_BYTES, 256).

-doc "WebSocket-edge wrapper: encodes the term result to JSON.".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for the editing ops.

* `save-method` (`class`, `selector`, `source`; optional `side` =
  `instance` (the default) | `class`, `author`, `author_kind` = `human` |
  `agent`) → `{value, #{<<"class">> => _,
  <<"selector">> => _}}`, plus `<<"warnings">>` (a list of Strings) when the
  ChangeLog entry could not be recorded, so `flush` will not write it. The
  patch is durable: installed in memory and logged
  as a keepable ChangeLog entry. Without `author` the author is the one the
  calling process is stamped with (`repl` / `human` when nothing stamps it).
  An `author` over 256 bytes is cut to at most 256 bytes on a character
  boundary; one that is not a String is refused (`invalid_argument`).
* `save-class` (`source`, `path`; optional `author`, `author_kind` as for
  `save-method`) → `{value, #{<<"path">> => _}}`, plus `<<"warnings">>` when the
  ChangeLog entry could not be recorded.
* `revert-method` (`class`, `selector`; optional `side` = `instance` | `class`)
  → `{value, #{<<"class">> => _, <<"selector">> => _}}`.
* `reload-file` (`path`) → `{value, #{<<"classes">> => [Name]}}`.
* `remove-method` (`class`, `selector`; optional `side` = `instance` (the
  default) | `class`, `author`, `author_kind`) → `{value, #{<<"class">> => _,
  <<"selector">> => _, <<"side">> => _}}`.
* `remove-class` (`class`; optional `author`, `author_kind`) →
  `{value, #{<<"class">> => _}}`, plus `<<"flushable">>` (the recorded
  `remove-class` entry's flag) when the entry was recorded.
* `rename-class` (`class`, `new_name`; optional `author`, `author_kind`) →
  `{value, #{<<"class">> => NewName, <<"old_class">> => OldName}}`.
* `rename-method` (`class`, `selector`, `new_selector`; optional `side`,
  `author`, `author_kind`) → `{value, #{<<"class">> => _, <<"selector">> =>
  NewSelector, <<"old_selector">> => _, <<"side">> => _}}`.

Each refactor reply also carries `<<"warnings">>` when its ChangeLog entry could
not be recorded, as `save-method` does. A class that is not loaded is
`class_not_found`; the primitive's own refusals (`selector_not_found`, a
collision, a stdlib class, …) come back as its `#beamtalk_error{}`.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"save-method">>, Params, _Msg, _SessionPid) ->
    case
        fields([
            {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)},
            {<<"selector">>, beamtalk_repl_params:nonempty_binary(Params, <<"selector">>)},
            {<<"source">>, beamtalk_repl_params:nonempty_binary(Params, <<"source">>)}
        ])
    of
        {ok, [Class, Selector, Source]} ->
            case method_side(<<"save-method">>, beamtalk_repl_params:side(Params)) of
                {ok, Side} ->
                    save_method(Class, Selector, Source, Side, Params);
                {error, _} = Err ->
                    Err
            end;
        {missing, Key} ->
            missing_param(<<"save-method">>, Key)
    end;
handle_term(<<"save-class">>, Params, _Msg, _SessionPid) ->
    case
        fields([
            {<<"source">>, beamtalk_repl_params:nonempty_binary(Params, <<"source">>)},
            {<<"path">>, beamtalk_repl_params:nonempty_binary(Params, <<"path">>)}
        ])
    of
        {ok, [Source, Path]} ->
            case author(<<"save-class">>, Params) of
                {ok, Author} ->
                    save_class(Source, Path, Author);
                {error, _} = Err ->
                    Err
            end;
        {missing, Key} ->
            missing_param(<<"save-class">>, Key)
    end;
handle_term(<<"revert-method">>, Params, _Msg, _SessionPid) ->
    case
        fields([
            {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)},
            {<<"selector">>, beamtalk_repl_params:nonempty_binary(Params, <<"selector">>)}
        ])
    of
        {ok, [Class, Selector]} ->
            case revert_side(beamtalk_repl_params:side(Params)) of
                {ok, Side} ->
                    case
                        beamtalk_workspace_interface_primitives:revert_method(Class, Selector, Side)
                    of
                        {ok, _ClassObject} ->
                            {value, #{<<"class">> => Class, <<"selector">> => Selector}};
                        {error, Reason} ->
                            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
                    end;
                {error, _} = Err ->
                    Err
            end;
        {missing, Key} ->
            missing_param(<<"revert-method">>, Key)
    end;
handle_term(<<"reload-file">>, Params, _Msg, _SessionPid) ->
    case fields([{<<"path">>, beamtalk_repl_params:nonempty_binary(Params, <<"path">>)}]) of
        {ok, [Path]} ->
            case project_bt_path(Path) of
                {ok, AbsPath} ->
                    case beamtalk_repl_eval:reload_file(unicode:characters_to_list(AbsPath)) of
                        {ok, ClassNames} ->
                            {value, #{<<"classes">> => ClassNames}};
                        {error, Reason} ->
                            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
                    end;
                {error, _} = Err ->
                    Err
            end;
        {missing, Key} ->
            missing_param(<<"reload-file">>, Key)
    end;
handle_term(<<"remove-method">>, Params, _Msg, _SessionPid) ->
    Op = <<"remove-method">>,
    with_fields(
        Op,
        [
            {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)},
            {<<"selector">>, beamtalk_repl_params:nonempty_binary(Params, <<"selector">>)}
        ],
        fun([Class, Selector]) ->
            with_method_side(Op, Params, fun(Side) ->
                refactor(Op, Params, Class, fun(ClassObject) ->
                    Receiver = side_receiver(ClassObject, Side),
                    _ = beamtalk_class_refactor:classRemoveSelector(
                        Receiver, existing_selector(Receiver, Selector)
                    ),
                    #{
                        <<"class">> => Class,
                        <<"selector">> => Selector,
                        <<"side">> => atom_to_binary(Side)
                    }
                end)
            end)
        end
    );
handle_term(<<"remove-class">>, Params, _Msg, _SessionPid) ->
    Op = <<"remove-class">>,
    with_fields(
        Op,
        [{<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)}],
        fun([Class]) ->
            refactor(Op, Params, Class, fun(ClassObject) ->
                Floor = latest_seq(),
                nil = beamtalk_behaviour_intrinsics:classRemoveFromSystem(ClassObject),
                with_flushable(#{<<"class">> => Class}, Class, Floor)
            end)
        end
    );
handle_term(<<"rename-class">>, Params, _Msg, _SessionPid) ->
    Op = <<"rename-class">>,
    with_fields(
        Op,
        [
            {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)},
            {<<"new_name">>, beamtalk_repl_params:nonempty_binary(Params, <<"new_name">>)}
        ],
        fun([Class, NewName]) ->
            refactor(Op, Params, Class, fun(ClassObject) ->
                %% The new name is checked before it becomes an atom, so a
                %% name that fails the check leaves none behind; the
                %% primitive checks it again (that covers eval).
                ok = beamtalk_class_refactor:ensure_valid_class_name(
                    class_atom(Class), NewName
                ),
                _ = beamtalk_class_refactor:classRenameTo(
                    ClassObject, name_atom(Op, <<"new_name">>, NewName)
                ),
                #{<<"class">> => NewName, <<"old_class">> => Class}
            end)
        end
    );
handle_term(<<"rename-method">>, Params, _Msg, _SessionPid) ->
    Op = <<"rename-method">>,
    with_fields(
        Op,
        [
            {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)},
            {<<"selector">>, beamtalk_repl_params:nonempty_binary(Params, <<"selector">>)},
            {<<"new_selector">>, beamtalk_repl_params:nonempty_binary(Params, <<"new_selector">>)}
        ],
        fun([Class, Selector, NewSelector]) ->
            with_method_side(Op, Params, fun(Side) ->
                refactor(Op, Params, Class, fun(ClassObject) ->
                    Receiver = side_receiver(ClassObject, Side),
                    %% The existing selector first: an absent one creates no
                    %% atom for either name. Then the new selector is checked
                    %% before it becomes an atom, so one that fails the check
                    %% leaves none behind; the primitive checks it again (that
                    %% covers eval).
                    OldAtom = existing_selector(Receiver, Selector),
                    ok = beamtalk_selector_refactor:ensure_valid_new_selector(
                        class_atom(Class), NewSelector
                    ),
                    NewAtom = name_atom(Op, <<"new_selector">>, NewSelector),
                    _ = beamtalk_selector_refactor:classRenameSelector(
                        Receiver, OldAtom, NewAtom
                    ),
                    #{
                        <<"class">> => Class,
                        <<"selector">> => NewSelector,
                        <<"old_selector">> => Selector,
                        <<"side">> => atom_to_binary(Side)
                    }
                end)
            end)
        end
    ).

%%% Internal helpers

%%====================================================================
%% Structural refactors (BT-5728)
%%====================================================================

%% Run `Fun` with the op's required params (as `fields/1` takes them), or
%% answer which one is missing.
-spec with_fields(binary(), [{binary(), {ok, binary()} | error}], fun(([binary()]) -> Result)) ->
    Result | {error, #beamtalk_error{}}
when
    Result :: beamtalk_repl_ops:op_result().
with_fields(Op, Fields, Fun) ->
    case fields(Fields) of
        {ok, Values} -> Fun(Values);
        {missing, Key} -> missing_param(Op, Key)
    end.

-spec with_method_side(binary(), map(), fun((instance | class) -> Result)) ->
    Result | {error, #beamtalk_error{}}
when
    Result :: beamtalk_repl_ops:op_result().
with_method_side(Op, Params, Fun) ->
    case method_side(Op, beamtalk_repl_params:side(Params)) of
        {ok, Side} -> Fun(Side);
        {error, _} = Err -> Err
    end.

%% A selector the class must already define, as its Symbol. No atom is created:
%% a selector with no atom names no method, so it is the primitive's own
%% `selector_not_found`, raised here (BT-5728).
-spec existing_selector(#beamtalk_object{}, binary()) -> atom().
existing_selector(Receiver, Selector) ->
    case beamtalk_text:to_existing_atom(Selector) of
        {ok, Atom} ->
            Atom;
        error ->
            beamtalk_error:raise(
                beamtalk_class_refactor:selector_not_found_error(Receiver, Selector)
            )
    end.

%% A NEW selector or class name as the Symbol the Beamtalk message receives
%% (its `#name` literal creates the atom too). Called once the class (and any
%% existing selector) is resolved and the name has passed its check (a class
%% name by `beamtalk_class_refactor:ensure_valid_class_name/2`, pinned to the
%% compiler's rule by a shared fixture; a selector by
%% `beamtalk_selector_refactor:ensure_valid_new_selector/2`, likewise), so a name that
%% fails its name check creates no atom. A name that passes the check but is
%% then refused by the primitive (a stdlib class, a collision) has already
%% been made an atom, as `#name` through eval would. A value no atom can hold (over 255
%% characters) raises a structured `invalid_argument`, which `run_refactor/4`
%% answers.
-spec name_atom(binary(), binary(), binary()) -> atom().
name_atom(Op, Key, Value) ->
    try
        binary_to_atom(Value, utf8)
    catch
        error:_ ->
            beamtalk_error:raise(
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Workspace',
                    iolist_to_binary([Op, <<": ">>, Key, <<" is not a valid name">>]),
                    <<"Pass a name of at most 255 characters.">>
                )
            )
    end.

%% Resolve `Class` (a loaded class, never a new atom), then run `Fun` on its
%% class object as the request's author, collecting the ChangeLog warnings the
%% primitive queues. A raised `#beamtalk_error{}` is the reply; anything else
%% raised is logged and answered as a structured error.
-spec refactor(binary(), map(), binary(), fun((#beamtalk_object{}) -> map())) ->
    beamtalk_repl_ops:op_result().
refactor(Op, Params, Class, Fun) ->
    case author(Op, Params) of
        {ok, Author} ->
            case class_object(Class) of
                {ok, ClassObject} ->
                    with_author(Author, fun() -> run_refactor(Op, Class, ClassObject, Fun) end);
                {error, _} = Err ->
                    Err
            end;
        {error, _} = Err ->
            Err
    end.

-spec run_refactor(binary(), binary(), #beamtalk_object{}, fun((#beamtalk_object{}) -> map())) ->
    beamtalk_repl_ops:op_result().
run_refactor(Op, Class, ClassObject, Fun) ->
    {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
        try
            {ok, Fun(ClassObject)}
        catch
            error:#{error := #beamtalk_error{} = Err} ->
                {error, Err};
            Kind:Reason:Stack ->
                ?LOG_ERROR(
                    #{
                        msg => "refactor op failed",
                        op => Op,
                        class => Class,
                        kind => Kind,
                        reason => Reason,
                        stacktrace => Stack
                    },
                    #{domain => [beamtalk, runtime]}
                ),
                {error, beamtalk_repl_errors:ensure_structured_error({eval_error, Kind, Reason})}
        end
    end),
    case Result of
        {ok, Value} ->
            {value,
                case Warnings of
                    [] -> Value;
                    _ -> Value#{<<"warnings">> => Warnings}
                end};
        {error, _} = Err ->
            Err
    end.

%% The class object for a loaded class's name. A name with no atom names no
%% class, so it is `class_not_found` without creating one.
-spec class_object(binary()) -> {ok, #beamtalk_object{}} | {error, #beamtalk_error{}}.
class_object(Class) ->
    Resolved =
        case beamtalk_text:to_existing_atom(Class) of
            {ok, Name} -> beamtalk_class_registry:resolve_class_object(Name);
            error -> undefined
        end,
    case Resolved of
        #beamtalk_object{} = ClassObject -> {ok, ClassObject};
        undefined -> {error, beamtalk_repl_errors:class_not_found(Class, repl)}
    end.

%% `Counter` for the instance side, `Counter class` for the class side: the
%% receiver the Beamtalk message would have.
-spec side_receiver(#beamtalk_object{}, instance | class) -> #beamtalk_object{}.
side_receiver(ClassObject, instance) -> ClassObject;
side_receiver(ClassObject, class) -> beamtalk_behaviour_intrinsics:classClass(ClassObject).

%% The name of a class `refactor/4` has already resolved, for the errors
%% the new-name check raises. Its atom exists (`class_object/1` found the
%% class by it), and asking the binary rather than the class process means a
%% class removed meanwhile still gets the primitive's structured refusal.
-spec class_atom(binary()) -> atom().
class_atom(Class) ->
    {ok, Name} = beamtalk_text:to_existing_atom(Class),
    Name.

%% The highest ChangeLog seq so far (0 for an empty log): entries appended
%% after this call have a higher one.
-spec latest_seq() -> non_neg_integer().
latest_seq() ->
    lists:max([
        0
        | [beamtalk_workspace_changelog:entry_seq(E) || E <- beamtalk_workspace_changelog:entries()]
    ]).

%% Add the `flushable` flag of the `remove-class` entry this removal appended
%% for `Class` (seq above `Floor`), so the caller learns whether a confirmed
%% flush can delete the file. No such entry (a failed append, reported as a
%% warning) adds nothing; an older removal of a same-named class never counts.
%% The entry type is opaque, so it is read through the ChangeLog's accessors.
-spec with_flushable(map(), binary(), non_neg_integer()) -> map().
with_flushable(Value, Class, Floor) ->
    Entries = [
        {beamtalk_workspace_changelog:entry_seq(E), E}
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_kind(E) =:= 'remove-class',
        beamtalk_workspace_changelog:entry_class(E) =:= Class,
        beamtalk_workspace_changelog:entry_seq(E) > Floor
    ],
    case lists:keysort(1, Entries) of
        [] ->
            Value;
        Sorted ->
            {_, Latest} = lists:last(Sorted),
            Value#{<<"flushable">> => beamtalk_workspace_changelog:entry_flushable(Latest)}
    end.

%% `side` is absent (side-agnostic: the highest-seq entry wins) or exactly
%% `instance` / `class`. Anything else is refused rather than silently widened
%% to side-agnostic, which could revert the other side's patch.
-spec revert_side({ok, instance | class | undefined} | {error, term()}) ->
    {ok, binary() | undefined} | {error, #beamtalk_error{}}.
revert_side({ok, undefined}) ->
    {ok, undefined};
revert_side({ok, Side}) ->
    {ok, atom_to_binary(Side)};
revert_side({error, _Other}) ->
    {error,
        beamtalk_repl_errors:make(
            invalid_argument,
            'Workspace',
            <<"revert-method: side must be \"instance\" or \"class\"">>,
            <<"Omit side to revert the newest entry for the selector.">>
        )}.

%% A method op's side (`save-method`, `remove-method`, `rename-method`): absent
%% is the instance side (the historical default); `class` acts on the class-side
%% method (BT-5421). Anything else is refused rather than guessed, which would
%% act on the method on the wrong side.
-spec method_side(binary(), {ok, instance | class | undefined} | {error, term()}) ->
    {ok, instance | class} | {error, #beamtalk_error{}}.
method_side(_Op, {ok, undefined}) ->
    {ok, instance};
method_side(_Op, {ok, Side}) ->
    {ok, Side};
method_side(Op, {error, _Other}) ->
    {error,
        beamtalk_repl_errors:make(
            invalid_argument,
            'Workspace',
            <<Op/binary, ": side must be \"instance\" or \"class\"">>,
            <<"Omit side to act on the instance-side method.">>
        )}.

%% `reload-file` takes the project-relative `.bt` path a git operation just
%% restored (the form `git-status` reports), resolved against the project root,
%% never the node's cwd, by the shared path policy (`beamtalk_repl_paths`,
%% BT-5727): inside the root once symlinks are followed, `.bt` only.
-spec project_bt_path(binary()) -> {ok, binary()} | {error, #beamtalk_error{}}.
project_bt_path(Path) ->
    case beamtalk_repl_paths:project_root() of
        {ok, Root} ->
            case
                filename:extension(Path) =:= <<".bt">> andalso
                    beamtalk_repl_paths:resolve(Root, Path)
            of
                {ok, AbsPath} ->
                    {ok, AbsPath};
                _ ->
                    {error,
                        beamtalk_repl_errors:make(
                            invalid_argument,
                            'Workspace',
                            <<"reload-file requires a .bt path inside the project">>,
                            <<"Pass a path relative to the project root, such as src/Counter.bt, without '..'.">>
                        )}
            end;
        {error, _} ->
            {error,
                beamtalk_repl_errors:make(
                    file_not_found,
                    'Workspace',
                    <<"reload-file needs a workspace with a project root">>,
                    <<"Open a project directory to reload its files.">>
                )}
    end.

-spec save_method(binary(), binary(), binary(), instance | class, map()) ->
    beamtalk_repl_ops:op_result().
save_method(Class, Selector, Source, Side, Params) ->
    case author(<<"save-method">>, Params) of
        {ok, {Author, AuthorKind}} ->
            %% A failed ChangeLog append for a patch that is already live is queued
            %% as a warning (BT-5084), not raised: collect it and return it, as
            %% `save-class` does, so the caller learns `flush` will not write it.
            {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                beamtalk_repl_eval:compile_method(
                    Class, Selector, Source, durable, Author, AuthorKind, Side
                )
            end),
            case Result of
                {ok, ClassName} ->
                    Value = #{<<"class">> => ClassName, <<"selector">> => Selector},
                    {value,
                        case Warnings of
                            [] -> Value;
                            _ -> Value#{<<"warnings">> => Warnings}
                        end};
                {error, Reason} ->
                    {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
            end;
        {error, _} = Err ->
            Err
    end.

%% `save-class` records a `new-class` ChangeLog entry whose author is read from
%% the process dictionary (`beamtalk_repl_loader_changelog_entries`), so stamp the
%% request's author there for the duration of the call and put back what was
%% there. A failed ChangeLog append for the new class is queued as a warning
%% (BT-5084), not raised: collect it and return it, so the caller learns `flush`
%% will not write the file.
-spec save_class(binary(), binary(), {binary(), human | agent}) -> beamtalk_repl_ops:op_result().
save_class(Source, Path, Author) ->
    Collected = with_author(Author, fun() ->
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_newclass:new_class(Source, Path)
        end)
    end),
    case Collected of
        {{ok, _ClassObjects}, Warnings} ->
            Value = #{<<"path">> => Path},
            {value,
                case Warnings of
                    [] -> Value;
                    _ -> Value#{<<"warnings">> => Warnings}
                end};
        {{error, Reason}, _Warnings} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
    end.

%% Run `Fun` with the request's author stamped in the process dictionary, where
%% ChangeLog recording reads it (`current_author_context/0`), and put back what
%% was there afterwards.
-spec with_author({binary(), human | agent}, fun(() -> Result)) -> Result when Result :: term().
with_author({Author, AuthorKind}, Fun) ->
    Prev = {erlang:get('$beamtalk_author'), erlang:get('$beamtalk_author_kind')},
    erlang:put('$beamtalk_author', Author),
    erlang:put('$beamtalk_author_kind', AuthorKind),
    try
        Fun()
    after
        restore_author(Prev)
    end.

-spec restore_author({term(), term()}) -> ok.
restore_author({Author, Kind}) ->
    restore_key('$beamtalk_author', Author),
    restore_key('$beamtalk_author_kind', Kind).

-spec restore_key(atom(), term()) -> ok.
restore_key(Key, undefined) ->
    _ = erlang:erase(Key),
    ok;
restore_key(Key, Value) ->
    _ = erlang:put(Key, Value),
    ok.

%% The audit author: explicit `author` / `author_kind` params, else whatever
%% the calling process is stamped with. Every op that records a ChangeLog entry
%% (`save-method`, `save-class` and the four refactor ops) reads the
%% client-supplied author here and nowhere else, so the
%% bound lives here (BT-5728): an absent, JSON `null` or empty `author` is the
%% caller's own (an absent or `null` `author_kind` likewise);
%% a String longer than `?AUTHOR_MAX_BYTES` is cut to at most that many bytes on
%% a character boundary (the save still happens, under the bounded name);
%% anything that is not a UTF-8 String is refused, as a bad `author_kind` is.
-spec author(binary(), map()) -> {ok, {binary(), human | agent}} | {error, #beamtalk_error{}}.
author(Op, Params) ->
    {DefaultAuthor, DefaultKind} = beamtalk_refactor_support:current_author_context(),
    case author_name(maps:get(<<"author">>, Params, undefined), DefaultAuthor) of
        {ok, Author} ->
            author_kind(Op, maps:get(<<"author_kind">>, Params, undefined), Author, DefaultKind);
        error ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Workspace',
                    <<Op/binary, ": author must be a String">>,
                    <<"Omit author to use the caller's own.">>
                )}
    end.

-spec author_name(term(), binary()) -> {ok, binary()} | error.
author_name(undefined, Default) ->
    {ok, Default};
author_name(null, Default) ->
    {ok, Default};
author_name(<<>>, Default) ->
    {ok, Default};
author_name(Name, _Default) ->
    bound_author(Name).

-doc """
A client-supplied audit author, bounded: a UTF-8 String is cut to at most
`?AUTHOR_MAX_BYTES` bytes on a character boundary; anything else is `error`.
The one bound for every author a client names: an op's `author` param here,
and a session's `author` meta (`beamtalk_session_sup:start_session/2`, BT-5805).
""".
-spec bound_author(term()) -> {ok, binary()} | error.
bound_author(Name) when is_binary(Name) ->
    case unicode:characters_to_binary(Name, utf8, utf8) of
        Name -> {ok, beamtalk_text:utf8_prefix(Name, ?AUTHOR_MAX_BYTES)};
        _ -> error
    end;
bound_author(_Other) ->
    error.

-spec author_kind(binary(), term(), binary(), human | agent) ->
    {ok, {binary(), human | agent}} | {error, #beamtalk_error{}}.
author_kind(_Op, Absent, Author, DefaultKind) when Absent =:= undefined; Absent =:= null ->
    {ok, {Author, DefaultKind}};
author_kind(_Op, <<"human">>, Author, _DefaultKind) ->
    {ok, {Author, human}};
author_kind(_Op, <<"agent">>, Author, _DefaultKind) ->
    {ok, {Author, agent}};
author_kind(Op, _Other, _Author, _DefaultKind) ->
    {error,
        beamtalk_repl_errors:make(
            invalid_argument,
            'Workspace',
            <<Op/binary, ": author_kind must be \"human\" or \"agent\"">>,
            <<"Omit author_kind to use the caller's own.">>
        )}.

%% `{ok, Values}` when every required param is present, else the first missing
%% one by name.
-spec fields([{binary(), {ok, binary()} | error}]) -> {ok, [binary()]} | {missing, binary()}.
fields(Fields) ->
    fields(Fields, []).

fields([], Acc) ->
    {ok, lists:reverse(Acc)};
fields([{_Key, {ok, Value}} | Rest], Acc) ->
    fields(Rest, [Value | Acc]);
fields([{Key, error} | _Rest], _Acc) ->
    {missing, Key}.

-spec missing_param(binary(), binary()) -> {error, #beamtalk_error{}}.
missing_param(Op, Key) ->
    {error,
        beamtalk_repl_errors:make(
            invalid_argument,
            'Workspace',
            iolist_to_binary([Op, <<" requires a non-empty ">>, Key]),
            iolist_to_binary([<<"Pass ">>, Key, <<" as a String.">>])
        )}.

%%====================================================================
%% Op descriptors for dynamic describe
%%====================================================================

-doc "Return op descriptors for the editing ops.".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe_for(?MODULE).
