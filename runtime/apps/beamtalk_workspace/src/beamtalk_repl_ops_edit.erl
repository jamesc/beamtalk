%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_edit).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for the code-editing writes: `save-method`, `save-class`,
`save-class-comment`, `read-file` and `save-file` (BT-7490),
`revert-method` and `reload-file` (BT-5203), `revert-entries` (BT-6876), `put-back-entries` (BT-7507), and the
structural refactors `remove-method`, `remove-class`, `rename-class` and
`rename-method` (BT-5728).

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
| `save-class-comment` | `beamtalk_repl_loader_redefine:comment/3` |
| `read-file`, `save-file` | `beamtalk_workspace_text_files:read/1`, `change/4` |
| `revert-method` | `beamtalk_workspace_revert:undo_method/3` |
| `revert-entries` | `beamtalk_workspace_revert_set:revert_entries/1` |
| `put-back-entries` | `beamtalk_workspace_revert_set:put_back_entries/1` |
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

%% A page compares the old and the new one line by line.
-define(MAX_COMMENT_BYTES, 65536).

-export([handle/4, handle_term/4, describe_ops/0]).
%% How an op reads its params, shared with beamtalk_repl_ops_tools.
-export([
    author/2, class_object/1, side_receiver/2, blank_param/2, with_fields/3, with_method_side/3
]).

-doc "WebSocket-edge wrapper: encodes the term result to JSON.".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for the editing ops.

* `save-method` (`class`, `selector`, `source`; optional `side` =
  `instance` (the default) | `class`, `author`, `author_kind` = `human` |
  `agent`, `base_version`) → `{value, #{<<"class">> => _,
  <<"selector">> => _, <<"version">> => _, <<"replaced">> => _}}` (`replaced`
  is the version that ran before, `"none"` for a new method), plus `<<"source">>`, the
  method as it was recorded, when that isn't the text that was sent (it is laid out as
  `beamtalk fmt` does it, and keeps a comment: BT-7486), and `<<"warnings">>` (a list of Strings) for the
  compiler's warnings (BT-6757) and when the ChangeLog entry could not be
  recorded, so `flush` will not write it, and `<<"lints">>` (a list of Strings) for what
  `beamtalk lint` finds in the method and did not find before the edit (BT-7491). The
  patch is durable: installed in memory and logged
  as a keepable ChangeLog entry. Without `author` the author is the one the
  calling process is stamped with (`repl` / `human` when nothing stamps it).
  An `author` over 256 bytes is cut to at most 256 bytes on a character
  boundary; one that is not a String is refused (`invalid_argument`).
  `base_version` is the `version` that `browse-method-source` or an earlier
  `save-method` answered for the source the edit started from, `"none"` for a
  method that is new. When the running method has another version, nothing is
  installed and the error is `stale_edit` (ADR 0169). Without it the save
  replaces whatever runs. A `source` with a `base_version` is the whole method: when it has the
  header, a `///` comment or an `@expect` that it leaves out is deleted. Without a
  `base_version`, or in a body only, it is kept (BT-7103).
* `save-class` (`source`, `path`; optional `author`, `author_kind` as for
  `save-method`) → `{value, #{<<"path">> => _}}`, plus `<<"source">>` as for
  `save-method`, `<<"lints">>` for the findings of `beamtalk lint` in the class, and
  `<<"warnings">>` when the
  compiler has warnings, or the ChangeLog entry could not be recorded.
* `save-class-comment` (`class`, `comment`; optional `author`, `author_kind` and
  `base_version` as for `save-method`) → `{value, #{<<"class">> => _,
  <<"version">> => _, <<"replaced">> => _}}`, plus `<<"lints">>` and `<<"warnings">>`. `comment` is the
  whole new comment as plain text, without the `///`. Its header, fields and methods
  stay. `base_version` is the `comment_version` of `browse-class-definition`,
  `"none"` for a class without a comment. A class without a file and a protocol are
  refused, and so is a comment that is blank or longer than 64 KiB.
* `read-file` (`path`, relative to the project) → `{value, #{<<"path">> => _, <<"text">> => _,
  <<"version">> => _, <<"unsaved">> => Boolean}}`: the text with its unsaved change. What the
  workspace keeps closed, for reading and for changing, is in
  `beamtalk_workspace_text_files`.
* `save-file` (`path`, and `text`, the whole new text, or `old_text`, a passage that is there
  once, with `new_text`; optional `author`, `author_kind`, and `base_version`, the `version` of
  `read-file`, which a file that exists needs) → `{value, #{<<"path">> => _, <<"version">> =>
  _, <<"unsaved">> => _}}`. The change is a ChangeLog entry of kind `file`; `flush` writes it.
* `revert-method` (`class`, `selector`; optional `side` = `instance` | `class`)
  → `{value, #{<<"class">> => _, <<"selector">> => _, <<"put_back">> => [Seq]}}`. The numbers
  are what `put-back-entries` takes to make the undone edit again. There are none when it was
  not an edit of a method.
* `revert-entries` (`seqs`, the `seq` of each ChangeLog entry to undo) →
  `{value, #{<<"reverted">> => Count, <<"put_back">> => [Seq], <<"left">> => [Left]}}`. The
  numbers are those of the undone entries, for `put-back-entries`. Each `Left`
  is an entry that was left alone: `class`, `selector` (`null` for a whole class),
  or `file` for a file of the project,
  and `reason`, with `edited_by` (`human` | `agent`) when the reason is a later edit.
  See `ChangeLog>>revertAll:`.
* `put-back-entries` (`seqs`, the `put_back` that `revert-entries` or `revert-method` answered) →
  `{value, #{<<"put_back">> => Count, <<"left">> => [Left]}}`, where `Count` is that of the
  methods which have their undone text again, and each `Left` is as above. Only edits of
  methods are put back.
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
        {blank, Key} ->
            blank_param(<<"save-method">>, Key)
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
        {blank, Key} ->
            blank_param(<<"save-class">>, Key)
    end;
handle_term(<<"save-class-comment">>, Params, _Msg, _SessionPid) ->
    Op = <<"save-class-comment">>,
    with_fields(
        Op,
        [
            {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)},
            {<<"comment">>, comment_text(Params)}
        ],
        fun([Class, Comment]) ->
            maybe
                ok ?= comment_size(Comment),
                {ok, Author} ?= author(Op, Params),
                {ok, BaseVersion} ?= base_version(Op, Params),
                save_class_comment(Class, Comment, BaseVersion, Author)
            end
        end
    );
handle_term(<<"read-file">>, Params, _Msg, _SessionPid) ->
    with_fields(
        <<"read-file">>,
        [{<<"path">>, beamtalk_repl_params:nonempty_binary(Params, <<"path">>)}],
        fun([Path]) ->
            maybe
                {ok, Text} ?= beamtalk_workspace_text_files:read(Path),
                {value, file_text(Text)}
            end
        end
    );
handle_term(<<"save-file">>, Params, _Msg, _SessionPid) ->
    Op = <<"save-file">>,
    with_fields(
        Op,
        [{<<"path">>, beamtalk_repl_params:nonempty_binary(Params, <<"path">>)}],
        fun([Path]) ->
            maybe
                {ok, Change} ?= file_change(Params),
                {ok, Author} ?= author(Op, Params),
                {ok, BaseVersion} ?= base_version(Op, Params),
                {ok, Text} ?=
                    beamtalk_workspace_text_files:change(Path, Change, BaseVersion, Author),
                {value, maps:remove(<<"text">>, file_text(Text))}
            end
        end
    );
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
                    case beamtalk_workspace_revert:undo_method(Class, Selector, Side) of
                        {ok, Undone} ->
                            {value, #{
                                <<"class">> => Class,
                                <<"selector">> => Selector,
                                <<"put_back">> => Undone
                            }};
                        {error, Reason} ->
                            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
                    end;
                {error, _} = Err ->
                    Err
            end;
        {blank, Key} ->
            blank_param(<<"revert-method">>, Key)
    end;
handle_term(<<"revert-entries">>, Params, _Msg, _SessionPid) ->
    with_seqs(<<"revert-entries">>, Params, fun revert_entries/1);
handle_term(<<"put-back-entries">>, Params, _Msg, _SessionPid) ->
    with_seqs(<<"put-back-entries">>, Params, fun put_back_entries/1);
handle_term(<<"reload-file">>, Params, _Msg, _SessionPid) ->
    case fields([{<<"path">>, beamtalk_repl_params:nonempty_binary(Params, <<"path">>)}]) of
        {ok, [Path]} ->
            case project_bt_path(Path) of
                {ok, AbsPath} ->
                    %% BT-5776: a protocol recheck that kept the reloaded
                    %% classes on the old provisions queues a warning.
                    {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(
                        fun() ->
                            beamtalk_repl_eval:reload_file(beamtalk_native_text:to_native(AbsPath))
                        end
                    ),
                    case Result of
                        {ok, ClassNames} ->
                            {value,
                                beamtalk_repl_ops:with_warnings(
                                    #{<<"classes">> => ClassNames}, Warnings
                                )};
                        {error, Reason} ->
                            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
                    end;
                {error, _} = Err ->
                    Err
            end;
        {blank, Key} ->
            blank_param(<<"reload-file">>, Key)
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
                refactor(Op, Params, Class, fun(ClassObject, Author) ->
                    Receiver = side_receiver(ClassObject, Side),
                    _ = beamtalk_class_refactor:classRemoveSelector(
                        Receiver, existing_selector(Receiver, Selector), Author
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
            refactor(Op, Params, Class, fun(ClassObject, Author) ->
                Seq = beamtalk_behaviour_intrinsics:remove_class_recorded(ClassObject, Author),
                with_flushable(#{<<"class">> => Class}, Seq)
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
            refactor(Op, Params, Class, fun(ClassObject, Author) ->
                %% The new name is checked before it becomes an atom, so a
                %% name that fails the check leaves none behind; the
                %% primitive checks it again (that covers eval).
                ok = beamtalk_class_refactor:ensure_valid_class_name(
                    class_atom(Class), NewName
                ),
                _ = beamtalk_class_refactor:classRenameTo(
                    ClassObject, name_atom(Op, <<"new_name">>, NewName), Author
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
                refactor(Op, Params, Class, fun(ClassObject, Author) ->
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
                        Receiver, OldAtom, NewAtom, Author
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

%% Run `Fun` with the op's params (as `fields/1` takes them), or answer which
%% one is blank or not a String.
-spec with_fields(binary(), [{binary(), {ok, binary()} | error}], fun(([binary()]) -> Result)) ->
    Result | {error, #beamtalk_error{}}
when
    Result :: beamtalk_repl_ops:op_result().
with_fields(Op, Fields, Fun) ->
    case fields(Fields) of
        {ok, Values} -> Fun(Values);
        {blank, Key} -> blank_param(Op, Key)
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
-spec existing_selector(beamtalk_class_object:t(), binary()) -> atom().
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
%% class object and the request's author (passed to the primitive, never stamped
%% on the process, ADR 0157), collecting the ChangeLog warnings the
%% primitive queues. A raised `#beamtalk_error{}` is the reply; anything else
%% raised is logged and answered as a structured error.
-spec refactor(
    binary(),
    map(),
    binary(),
    fun((beamtalk_class_object:class_object(), beamtalk_refactor_support:author()) -> map())
) ->
    beamtalk_repl_ops:op_result().
refactor(Op, Params, Class, Fun) ->
    case author(Op, Params) of
        {ok, Author} ->
            case class_object(Class) of
                {ok, ClassObject} ->
                    run_refactor(Op, Class, ClassObject, Author, Fun);
                {error, _} = Err ->
                    Err
            end;
        {error, _} = Err ->
            Err
    end.

-spec run_refactor(
    binary(),
    binary(),
    beamtalk_class_object:class_object(),
    beamtalk_refactor_support:author(),
    fun((beamtalk_class_object:class_object(), beamtalk_refactor_support:author()) -> map())
) ->
    beamtalk_repl_ops:op_result().
run_refactor(Op, Class, ClassObject, Author, Fun) ->
    {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
        try
            {ok, Fun(ClassObject, Author)}
        catch
            Kind:Reason:Stack ->
                {error,
                    beamtalk_repl_errors:from_raise(Kind, Reason, Stack, #{
                        msg => "refactor op failed", op => Op, class => Class
                    })}
        end
    end),
    case Result of
        {ok, Value} ->
            {value, beamtalk_repl_ops:with_warnings(Value, Warnings)};
        {error, _} = Err ->
            Err
    end.

%% The class object for a loaded class's name. A name with no atom names no
%% class, so it is `class_not_found` without creating one.
-spec class_object(binary()) ->
    {ok, beamtalk_class_object:class_object()} | {error, #beamtalk_error{}}.
class_object(Class) ->
    case beamtalk_runtime_api:find_class(Class) of
        {ok, Name} -> {ok, beamtalk_class_object:new(Name)};
        _ -> {error, beamtalk_repl_errors:class_not_found(Class, repl)}
    end.

%% `Counter` for the instance side, `Counter class` for the class side: the
%% receiver the Beamtalk message would have.
-spec side_receiver(beamtalk_class_object:class_object(), instance | class) ->
    beamtalk_class_object:t().
side_receiver(ClassObject, instance) -> ClassObject;
side_receiver(ClassObject, class) -> beamtalk_behaviour_intrinsics:classClass(ClassObject).

%% The name of a class `refactor/4` has already resolved, for the errors
%% the new-name check raises. Its atom exists (`class_object/1` found the
%% class by it), and asking the binary rather than the class means a
%% class removed meanwhile still gets the primitive's structured refusal.
-spec class_atom(binary()) -> atom().
class_atom(Class) ->
    {ok, Name} = beamtalk_text:to_existing_atom(Class),
    Name.

%% Add the `flushable` flag of the `remove-class` entry this removal appended
%% (`Seq`, BT-5819), so the caller learns whether a confirmed flush can delete
%% the file. No entry (no workspace, a failed append reported as a warning, or
%% pending entries retired instead) adds nothing. The entry type is opaque, so
%% it is read through the ChangeLog's accessors.
-spec with_flushable(map(), non_neg_integer() | undefined) -> map().
with_flushable(Value, undefined) ->
    Value;
with_flushable(Value, Seq) ->
    case
        [
            E
         || E <- beamtalk_workspace_changelog:entries(),
            beamtalk_workspace_changelog:entry_seq(E) =:= Seq
        ]
    of
        [Entry] ->
            Value#{<<"flushable">> => beamtalk_workspace_changelog:entry_flushable(Entry)};
        _ ->
            Value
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

-spec with_seqs(binary(), map(), fun(([integer()]) -> beamtalk_repl_ops:op_result())) ->
    beamtalk_repl_ops:op_result().
with_seqs(Op, Params, Fun) ->
    case maps:get(<<"seqs">>, Params, []) of
        [_ | _] = Seqs ->
            case lists:all(fun is_integer/1, Seqs) of
                true -> Fun(Seqs);
                false -> {error, bad_seqs_error(Op)}
            end;
        _ ->
            {error, bad_seqs_error(Op)}
    end.

-spec put_back_entries([integer()]) -> beamtalk_repl_ops:op_result().
put_back_entries(Seqs) ->
    case beamtalk_workspace_revert_set:put_back_entries(Seqs) of
        {ok, #{put_back := Count, left := Left}} ->
            {value, #{<<"put_back">> => Count, <<"left">> => [left(L) || L <- Left]}};
        {error, Error} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Error)}
    end.

-spec revert_entries([integer()]) -> beamtalk_repl_ops:op_result().
revert_entries(Seqs) ->
    case beamtalk_workspace_revert_set:revert_entries(Seqs) of
        {ok, #{reverted := Reverted, undone := Undone, left := Left}} ->
            {value, #{
                <<"reverted">> => Reverted,
                <<"put_back">> => Undone,
                <<"left">> => [left(L) || L <- Left]
            }};
        {error, Error} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Error)}
    end.

-spec left(beamtalk_workspace_revert_set:left()) -> #{binary() => binary() | null}.
left(#{className := Class, selector := Selector, reason := Reason} = Left) ->
    Target = #{
        <<"class">> => selector_or_null(Class),
        <<"selector">> => selector_or_null(Selector),
        <<"reason">> => Reason
    },
    Wire =
        case Left of
            #{file := File} -> Target#{<<"file">> => File};
            _ -> Target
        end,
    case Left of
        #{editedBy := Kind} -> Wire#{<<"edited_by">> => atom_to_binary(Kind, utf8)};
        _ -> Wire
    end.

-spec selector_or_null(atom()) -> binary() | null.
selector_or_null(nil) -> null;
selector_or_null(Selector) -> atom_to_binary(Selector, utf8).

-spec bad_seqs_error(binary()) -> #beamtalk_error{}.
bad_seqs_error(Op) ->
    beamtalk_repl_errors:make(
        invalid_argument,
        'Workspace',
        <<Op/binary, ": seqs must be a list of ChangeLog sequence numbers">>,
        <<"Pass the seq of each entry, as the changes operation answers them.">>
    ).

-spec save_method(binary(), binary(), binary(), instance | class, map()) ->
    beamtalk_repl_ops:op_result().
save_method(Class, Selector, Source, Side, Params) ->
    case {author(<<"save-method">>, Params), base_version(<<"save-method">>, Params)} of
        {{ok, {Author, AuthorKind}}, {ok, BaseVersion}} ->
            %% A failed ChangeLog append for a patch that is already live is queued
            %% as a warning (BT-5084), not raised: collect it and return it, as
            %% `save-class` does, so the caller learns `flush` will not write it. The
            %% compiler's warnings of the method come the same way.
            Text =
                case BaseVersion of
                    any -> Source;
                    %% Edited from the whole text of the method.
                    _ -> {whole, Source}
                end,
            Was = beamtalk_workspace_lint:text(Class),
            {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                save_from_version(BaseVersion, Class, Selector, Side, fun() ->
                    beamtalk_repl_eval:compile_method(
                        Class, Selector, Text, durable, Author, AuthorKind, Side
                    )
                end)
            end),
            case Result of
                {ok, ClassName, Replaced, Installed} ->
                    Version = beamtalk_repl_ops_browse:version_of(Installed),
                    Versions = #{<<"replaced">> => Replaced, <<"version">> => Version},
                    Known = maps:filter(fun(_Key, V) -> is_binary(V) end, Versions),
                    Now =
                        case Installed of
                            {ok, InstalledText} -> InstalledText;
                            _ -> undefined
                        end,
                    Recorded = beamtalk_workspace_layout:recorded(Source, Now),
                    Lints = beamtalk_workspace_lint:findings(ClassName, Was, {Side, Selector}),
                    {value,
                        beamtalk_repl_ops:with_warnings(
                            with_lints(
                                (maps:merge(Known, Recorded))#{
                                    <<"class">> => ClassName, <<"selector">> => Selector
                                },
                                Lints
                            ),
                            Warnings
                        )};
                {error, Reason} ->
                    {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
            end;
        {{error, _} = Err, _} ->
            Err;
        {_, {error, _} = Err} ->
            Err
    end.

%% Compare, save and read what was installed as one edit of the single writer (ADR
%% 0157), so that no other edit lands in between. The install inside runs inline.
-spec save_from_version(
    binary() | any, binary(), binary(), instance | class, fun(
        () -> {ok, binary()} | {error, term()}
    )
) -> {ok, binary(), Version, Installed} | {error, term()} when
    Version :: binary() | unknown | unreadable,
    Installed :: {ok, binary()} | none | unknown | unreadable.
save_from_version(BaseVersion, Class, Selector, Side, Save) ->
    beamtalk_repl_loader_support:edit_module_classes(
        [Class],
        fun() ->
            case beamtalk_repl_ops_browse:method_version(Class, Side, Selector) of
                %% The check that was asked for cannot be made.
                unknown when BaseVersion =/= any ->
                    {error, beamtalk_repl_errors:class_not_found(Class, repl)};
                unreadable when BaseVersion =/= any ->
                    {error, version_unreadable_error(<<Class/binary, ">>", Selector/binary>>)};
                Current when BaseVersion =:= any; Current =:= BaseVersion ->
                    case Save() of
                        {ok, ClassName} ->
                            {ok, ClassName, Current,
                                beamtalk_repl_ops_browse:method_text(Class, Side, Selector)};
                        {error, _} = Err ->
                            Err
                    end;
                _Other ->
                    {error, stale_edit_error(Class, Selector)}
            end
        end,
        fun(Busy) -> {error, Busy} end
    ).

-spec version_unreadable_error(binary()) -> #beamtalk_error{}.
version_unreadable_error(What) ->
    beamtalk_repl_errors:make(
        version_unreadable,
        'Workspace',
        <<"Could not tell whether ", What/binary, " has changed">>,
        <<"Nothing was saved. Try again.">>
    ).

-spec stale_edit_error(binary(), binary()) -> #beamtalk_error{}.
stale_edit_error(Class, Selector) ->
    beamtalk_repl_errors:make(
        stale_edit,
        'Workspace',
        <<Class/binary, ">>", Selector/binary, " has changed since this edit was started">>,
        <<"Nothing was saved. Read the method again and make the edit on what runs now.">>
    ).

-spec base_version(binary(), map()) -> {ok, binary() | any} | {error, #beamtalk_error{}}.
base_version(Op, Params) ->
    case maps:get(<<"base_version">>, Params, null) of
        null ->
            {ok, any};
        Version when is_binary(Version), Version =/= <<>> ->
            {ok, Version};
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Workspace',
                    <<Op/binary, ": base_version must be a non-empty String">>,
                    <<"Pass the version that the edit started from, or omit it.">>
                )}
    end.

%% The comment without the line breaks around it, `error` when nothing is left or it is
%% not UTF-8 text.
-spec comment_text(map()) -> {ok, binary()} | error.
comment_text(Params) ->
    maybe
        {ok, Given} ?= beamtalk_repl_params:nonempty_binary(Params, <<"comment">>),
        Text = unicode:characters_to_binary(Given),
        true ?= is_binary(Text),
        <<_, _/binary>> ?= Ended = string:trim(Text, trailing),
        {ok, string:trim(Ended, leading, ["\r\n", $\r, $\n])}
    else
        _ -> error
    end.

-spec comment_size(binary()) -> ok | {error, #beamtalk_error{}}.
comment_size(Comment) when byte_size(Comment) =< ?MAX_COMMENT_BYTES -> ok;
comment_size(_Comment) ->
    {error,
        beamtalk_repl_errors:make(
            invalid_argument,
            'Workspace',
            <<"The comment of a class can have at most 64 KiB">>,
            <<"Nothing was saved. Put a long text in a file of the project.">>
        )}.

-spec file_text(beamtalk_workspace_text_files:text()) -> map().
file_text(#{path := Path, text := Text, version := Version, waiting := Waiting}) ->
    #{
        <<"path">> => Path,
        <<"text">> => Text,
        <<"version">> => Version,
        <<"unsaved">> => Waiting
    }.

%% The whole new text, or one passage and what takes its place.
-spec file_change(map()) ->
    {ok, beamtalk_workspace_text_files:change()} | {error, #beamtalk_error{}}.
file_change(Params) ->
    case
        {
            maps:get(<<"text">>, Params, null),
            maps:get(<<"old_text">>, Params, null),
            maps:get(<<"new_text">>, Params, null)
        }
    of
        {Text, null, null} when is_binary(Text) ->
            {ok, {text, Text}};
        {null, Old, New} when is_binary(Old), Old =/= <<>>, is_binary(New) ->
            {ok, {replace, Old, New}};
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Workspace',
                    <<"save-file needs the file's new text">>,
                    <<"Pass text, or old_text with a passage of the file and new_text for it.">>
                )}
    end.

-spec save_class_comment(
    binary(), binary(), binary() | any, beamtalk_refactor_support:author()
) -> beamtalk_repl_ops:op_result().
save_class_comment(ClassRef, Comment, BaseVersion, Author) ->
    maybe
        {ok, Name} ?= beamtalk_runtime_api:find_class(ClassRef),
        false ?= beamtalk_runtime_api:is_protocol(Name),
        Class = atom_to_binary(Name),
        Was = beamtalk_workspace_lint:text(Class),
        {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            comment_from_version(BaseVersion, Class, fun() ->
                beamtalk_repl_loader_redefine:comment(Class, Comment, Author)
            end)
        end),
        {ok, Replaced, Version, #{warnings := Compiler}} ?= Result,
        Texts = [beamtalk_repl_protocol:warning_text(W) || W <- Compiler],
        Value = maps:filter(fun(_Key, V) -> is_binary(V) end, #{
            <<"class">> => Class, <<"version">> => Version, <<"replaced">> => Replaced
        }),
        Lints = beamtalk_workspace_lint:findings(Class, Was, class),
        {value, beamtalk_repl_ops:with_warnings(with_lints(Value, Lints), Texts ++ Warnings)}
    else
        true ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Workspace',
                    <<ClassRef/binary, " is a protocol: its comment cannot be changed here">>,
                    <<"Change it in the protocol's file and load the file.">>
                )};
        {error, Reason} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Reason)};
        _NotFound ->
            {error, beamtalk_repl_errors:class_not_found(ClassRef, repl)}
    end.

%% Compare, save and read the new version as one edit, as `save_from_version/5` does.
-spec comment_from_version(binary() | any, binary(), fun(() -> {ok, Saved} | {error, term()})) ->
    {ok, Version, Version, Saved} | {error, term()}
when
    Version :: binary() | unknown | unreadable.
comment_from_version(BaseVersion, Class, Save) ->
    beamtalk_repl_loader_support:edit_module_classes(
        [Class],
        fun() ->
            case beamtalk_repl_ops_browse:comment_version(Class) of
                unreadable when BaseVersion =/= any ->
                    {error, version_unreadable_error(<<"the comment of ", Class/binary>>)};
                Current when BaseVersion =:= any; Current =:= BaseVersion ->
                    maybe
                        {ok, Saved} ?= Save(),
                        {ok, Current, beamtalk_repl_ops_browse:comment_version(Class), Saved}
                    end;
                _Other ->
                    {error,
                        beamtalk_repl_errors:make(
                            stale_edit,
                            'Workspace',
                            <<"The comment of ", Class/binary,
                                " has changed since this edit was started">>,
                            <<"Nothing was saved. Read the comment again and make the edit on it.">>
                        )}
            end
        end,
        fun(Busy) -> {error, Busy} end
    ).

%% `save-class` records a `new-class` ChangeLog entry for the request's author,
%% which is passed to `new_class/3` (ADR 0157). A failed ChangeLog append for the
%% new class is queued as a warning (BT-5084), not raised: collect it and return
%% it, so the caller learns `flush` will not write the file. The compiler's warnings
%% of the class come the same way.
-spec save_class(binary(), binary(), beamtalk_refactor_support:author()) ->
    beamtalk_repl_ops:op_result().
save_class(Source, Path, Author) ->
    Collected = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
        beamtalk_repl_loader_newclass:new_class(Source, Path, Author)
    end),
    case Collected of
        {{ok, [ClassObject | _]}, Warnings} ->
            Name = atom_to_binary(beamtalk_class_object:name(ClassObject)),
            Recorded = beamtalk_workspace_layout:recorded(
                Source, beamtalk_workspace_class_source:text(Name)
            ),
            Lints = beamtalk_workspace_lint:findings(Name, undefined, class),
            Value = with_lints(Recorded#{<<"path">> => Path}, Lints),
            {value, beamtalk_repl_ops:with_warnings(Value, Warnings)};
        {{error, Reason}, _Warnings} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
    end.

-spec with_lints(map(), [binary()]) -> map().
with_lints(Value, []) -> Value;
with_lints(Value, Lints) -> Value#{<<"lints">> => Lints}.

%% The audit author: explicit `author` / `author_kind` params, else whatever
%% the calling process is stamped with. Every op that records a ChangeLog entry
%% (`save-method`, `save-class` and the four refactor ops) reads the
%% client-supplied author here and nowhere else. An absent, JSON `null` or
%% empty `author` is the caller's own (an absent or `null` `author_kind`
%% likewise); a String longer than 256 bytes is cut to at most that many bytes
%% on a character boundary by `beamtalk_refactor_support:bound_author/1`, where
%% the bound lives (BT-5728; the save still happens, under the bounded name);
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
    beamtalk_refactor_support:bound_author(Name).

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

%% `{ok, Values}` when every param is a non-empty String, else the first one
%% that is not, by name. Absence is `dispatch/4`'s (`missing_parameter`); this is
%% the typed check on what is there.
-spec fields([{binary(), {ok, binary()} | error}]) -> {ok, [binary()]} | {blank, binary()}.
fields(Fields) ->
    fields(Fields, []).

fields([], Acc) ->
    {ok, lists:reverse(Acc)};
fields([{_Key, {ok, Value}} | Rest], Acc) ->
    fields(Rest, [Value | Acc]);
fields([{Key, error} | _Rest], _Acc) ->
    {blank, Key}.

-spec blank_param(binary(), binary()) -> {error, #beamtalk_error{}}.
blank_param(Op, Key) ->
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
