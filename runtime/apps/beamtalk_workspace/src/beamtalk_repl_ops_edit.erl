%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_edit).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for the code-editing writes: `save-method`, `save-class`,
`revert-method` and `reload-file` (BT-5203).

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

`handle_term/4` returns `{value, Map}` of scalars on success, or
`{error, #beamtalk_error{}}` (compile diagnostics ride in the error as terms).
`handle/4` is the WebSocket-edge JSON wrapper. The ops ignore `SessionPid`:
they are workspace-global, like the browse ops.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, describe_ops/0]).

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
            case save_side(beamtalk_repl_params:side(Params)) of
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
    end.

%%% Internal helpers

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

%% `save-method`'s side: absent is the instance side (the historical default);
%% `class` installs a class-side method (BT-5421). Anything else is refused
%% rather than guessed, which would install the method on the wrong side.
-spec save_side({ok, instance | class | undefined} | {error, term()}) ->
    {ok, instance | class} | {error, #beamtalk_error{}}.
save_side({ok, undefined}) ->
    {ok, instance};
save_side({ok, Side}) ->
    {ok, Side};
save_side({error, _Other}) ->
    {error,
        beamtalk_repl_errors:make(
            invalid_argument,
            'Workspace',
            <<"save-method: side must be \"instance\" or \"class\"">>,
            <<"Omit side to save an instance-side method.">>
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
save_class(Source, Path, {Author, AuthorKind}) ->
    Prev = {erlang:get('$beamtalk_author'), erlang:get('$beamtalk_author_kind')},
    erlang:put('$beamtalk_author', Author),
    erlang:put('$beamtalk_author_kind', AuthorKind),
    try
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_newclass:new_class(Source, Path)
        end)
    of
        {{ok, _ClassObjects}, Warnings} ->
            Value = #{<<"path">> => Path},
            {value,
                case Warnings of
                    [] -> Value;
                    _ -> Value#{<<"warnings">> => Warnings}
                end};
        {{error, Reason}, _Warnings} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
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
%% the calling process is stamped with. Every save op (`save-method`,
%% `save-class`) reads the client-supplied author here and nowhere else, so the
%% bound lives here (BT-5728): an absent or empty `author` is the caller's own;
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
author_name(<<>>, Default) ->
    {ok, Default};
author_name(Name, _Default) when is_binary(Name) ->
    case unicode:characters_to_binary(Name, utf8, utf8) of
        Name -> {ok, cap_author(Name)};
        _ -> error
    end;
author_name(_Other, _Default) ->
    error.

%% `Name` is valid UTF-8; a cut that lands inside a character drops that
%% character's leading bytes.
-spec cap_author(binary()) -> binary().
cap_author(Name) when byte_size(Name) =< ?AUTHOR_MAX_BYTES ->
    Name;
cap_author(Name) ->
    case unicode:characters_to_binary(binary:part(Name, 0, ?AUTHOR_MAX_BYTES)) of
        Cut when is_binary(Cut) -> Cut;
        {incomplete, Cut, _Rest} -> Cut
    end.

-spec author_kind(binary(), term(), binary(), human | agent) ->
    {ok, {binary(), human | agent}} | {error, #beamtalk_error{}}.
author_kind(_Op, undefined, Author, DefaultKind) ->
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
