%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_state).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for workspace state: `flush`, `changes`, `info` (BT-5204),
`agent-turn` (BT-7372) and `start-application` (BT-7373).

Each is the one implementation of a capability that LiveView's Changes pane,
the MCP `flush` tool and any wire client share, where each used to reach
`beamtalk_workspace_flush`, `beamtalk_workspace_changelog_views`,
`beamtalk_workspace_meta` and `beamtalk_version` on its own:

| Op | Chokepoint |
|----|------------|
| `flush` | `beamtalk_workspace_flush` (`flush/0`, `flush/2`, `flush_including_destructive/0`) |
| `changes` | `beamtalk_workspace_changelog_views:change_entries/1` |
| `unsaved-files` | `beamtalk_workspace_unsaved_files:files/0` |
| `agent-turn` | `beamtalk_workspace_turns` (`open/3`, `close/1`) |
| `info` | `beamtalk_version:get/0`, `beamtalk_workspace_meta`, `beamtalk_workspace_application:status/0` |
| `start-application` | `beamtalk_workspace_application:start/0` |

The findings snapshot is the existing `reload-findings` op.

All answer `{value, Map}` (`handle_term/4`), wire-shaped: binary keys,
`null` for an absent value, atoms as their names. `handle/4` is the
WebSocket-edge JSON wrapper. They ignore `SessionPid`: workspace-global, like
the browse and editing ops, so `info` also answers a caller that has no
session yet (LiveView's readiness probe).

## `flush`

Optional params: at most one of `class`, `file`, `kind` (scope) or a
`selector` (a method selector such as `increment` or `at:put:`, which may be
combined with `class` to flush one method of one class; with `file` or `kind`
it is refused), and
`confirm_destructive` (a JSON boolean, default `false`). The destructive tier
(ADR 0113) is only ever applied when `confirm_destructive` is exactly `true`;
a non-boolean value is refused, never read as false or true, and no setting
can imply it. Unscoped plus `confirm_destructive` is
`beamtalk_workspace_flush:flush_including_destructive/0`. A hard runtime error
is `{error, #beamtalk_error{}}`; conflicts and skipped (Tier 2, non-flushable)
entries are in the summary, which is `{value, Summary}`:
`flushed`, `files`, `newClasses`, `removedClasses`, `skipped`, `conflicts`.

## `changes`

`{value, #{<<"entries">> => [Entry], <<"truncated">> => boolean(),
<<"pending_truncated">> => boolean(), <<"dirty">> => #{Class => [Selector]},
<<"open_turns">> => [Turn], <<"defined_classes">> => #{Turn => [Class]}}}`.
`open_turns` are the questions that an IDE's agent works on now, and `defined_classes` the
classes that code evaluated for a question defined, which are no entries
(`beamtalk_workspace_turns:defined/0`). `dirty` is `Workspace changes dirtyMethods`, never cut. `entries` is at
most 500 ChangeLog entries, oldest first, with the `active` / `shadowed` /
`clean` flags a client uses to pick the pending view. Past 500, pending
(active) entries are kept first, then the newest others; `truncated` says
whether any were left out, and only the kept entries are built.
`pending_truncated` says whether a pending one may be among those left out: when
an entry that is not pending was kept, every pending one was (BT-5791). Entry keys are `seq`, `className`, `selector`, `kind`, `side`,
`intent`, `flushable`, `authorKind`, `turn`, `loggedAt`, `sourceFile`, `orphan`, `priorEpoch`,
`flushed`, `active`, `shadowed`, `clean`, `diff`, `oldClass`, `oldSelector`, `files`,
`holdsAutoflush`, `hiddenByTries`. An entry of kind `file` has no `className`, and its path in
the project as `file`.
`turn` names the question of the IDE's agent that the entry was made for (ADR 0169 Decision 4),
or is `null` when that is not known for certain. `loggedAt` is when the entry was made, in
milliseconds since 1970.
`files` lists every file the entry still has to change on disk: for a rename, also those
of the other classes it rewrote. `holdsAutoflush` is whether autoflush is on and waits because of
the entry: it is not saved, and was made on a connection without `save` access (ADR 0169 Decision 4).
`hiddenByTries` lists the `seq`s of later tries of the same method that hide the entry although a
flush still writes it, and is empty for any other. Such an entry is `shadowed` and has its `diff`;
other shadowed ones have none. Undo it together with them (`revert-entries`): undoing the newest
alone brings the entry back.

## `info`

`{value, #{<<"version">> => VersionReport, <<"node">> => _,
<<"workspace_id">> => _, <<"settings">> => #{<<"autoflush">> => Bool},
<<"project">> => #{<<"name">> => _, <<"dependencies">> => [_] | null,
<<"supervisor">> => _ | null, <<"texts">> => [_]} | null,
<<"application">> => Application}}`.
`VersionReport` is `beamtalk_version:get/0` (`runtime_version`,
`protocol_version`, `otp_release`, `erts_version`) with binary keys. `project` is
`null` in a workspace without a package; its `dependencies` are the packages it depends on
itself, and `null` while its application is not loaded. `supervisor` is the class that its
`[application]` names, and `texts` are those of `README.md` and `AGENTS.md` that it has. `Application` has the keys `state`
(`none`, `starting`, `running`, `stopped`, `failed` or `not_started`), `name`, `reason` (one
line), `report` (all that the start reported), `unset` (the words of the report that could
name an environment variable this node doesn't have) and `missing` (those that the report
says are missing).

## `project-text`

`{value, #{<<"name">> => _, <<"text">> => _, <<"truncated">> => Bool}}` for one of the
project's `texts`: `README.md` or `AGENTS.md` in its folder, and no other file. At most
256 KiB of it. If it is a link, only one to the other of the two is followed.

## `start-application`

Starts the project's application if it doesn't run, and answers `Application` as `info` does,
also if it did not start.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, describe_ops/0]).
%% For `beamtalk_repl_ops_permit'.
-export([flushed/1, waiting_file/1]).

%% Exported for white-box tests of the wire projection.
-ifdef(TEST).
-export([wire/1]).
-endif.

%% Most ChangeLog entries a `changes` reply carries (BT-5728).
-define(MAX_CHANGES, 500).

%% What `project-text` reads.
-define(TEXTS, [<<"README.md">>, <<"AGENTS.md">>]).

-doc "WebSocket-edge wrapper: encodes the term result to JSON.".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc "Term-returning handler for the ops of this module.".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"flush">>, Params, _Msg, _SessionPid) ->
    handle_flush(Params);
handle_term(<<"changes">>, _Params, _Msg, _SessionPid) ->
    {Entries, Truncated} = beamtalk_workspace_changelog_views:change_entries(?MAX_CHANGES),
    Holding = holding_autoflush(),
    Hidden = hidden_by_tries(),
    Wire = [
        with_hidden(
            (with_file(wire(E)))#{
                <<"holdsAutoflush">> => lists:member(maps:get(seq, E), Holding)
            },
            Hidden
        )
     || E <- Entries
    ],
    {value, #{
        <<"entries">> => Wire,
        <<"truncated">> => Truncated,
        <<"pending_truncated">> =>
            Truncated andalso lists:all(fun(#{<<"active">> := Active}) -> Active end, Wire),
        <<"dirty">> => dirty_methods(),
        <<"open_turns">> => beamtalk_workspace_turns:open_turns(),
        <<"defined_classes">> => beamtalk_workspace_turns:defined()
    }};
handle_term(<<"unsaved-files">>, _Params, _Msg, _SessionPid) ->
    {value, #{
        <<"files">> => [
            maps:merge(#{<<"path">> => File}, unsaved_text(Text))
         || {File, Text} <- beamtalk_workspace_unsaved_files:files()
        ]
    }};
handle_term(<<"agent-turn">>, Params, _Msg, _SessionPid) ->
    handle_agent_turn(Params);
handle_term(<<"info">>, _Params, _Msg, _SessionPid) ->
    {value, #{
        <<"version">> => wire(beamtalk_version:get()),
        <<"node">> => atom_to_binary(node(), utf8),
        <<"workspace_id">> => workspace_id(),
        <<"settings">> => #{
            <<"autoflush">> => autoflush_setting()
        },
        <<"project">> => project(),
        <<"application">> => wire(beamtalk_workspace_application:status())
    }};
handle_term(<<"project-text">>, Params, _Msg, _SessionPid) ->
    project_text(maps:get(<<"name">>, Params));
handle_term(<<"start-application">>, _Params, _Msg, _SessionPid) ->
    {value, wire(beamtalk_workspace_application:start())}.

%% A process can't come over a socket. So only an IDE over distribution can open a question, and it
%% ends with that IDE's process.
-spec handle_agent_turn(map()) -> beamtalk_repl_ops:op_result().
handle_agent_turn(Params) ->
    Key = maps:get(<<"key">>, Params, undefined),
    Turn = maps:get(<<"turn">>, Params, undefined),
    case maps:get(<<"owner">>, Params, undefined) of
        _ when is_binary(Key), Turn =:= undefined ->
            ok = beamtalk_workspace_turns:close(Key),
            {value, #{<<"turn">> => null}};
        Owner when
            is_binary(Key), Key =/= <<>>, is_binary(Turn), Turn =/= <<>>, is_pid(Owner)
        ->
            %% An entry can't hold a longer one: its edits would silently have none.
            case beamtalk_refactor_support:bound_author(Turn) of
                {ok, Turn} ->
                    ok = beamtalk_workspace_turns:open(Key, Turn, Owner),
                    {value, #{<<"turn">> => Turn}};
                _ ->
                    {error,
                        invalid_scope(
                            <<"agent-turn: turn must be valid UTF-8 of at most 256 bytes">>,
                            <<"Send a shorter id.">>
                        )}
            end;
        _ ->
            {error,
                invalid_scope(
                    <<"agent-turn: key and turn must be non-empty Strings, and owner a process">>,
                    <<"Only an IDE that is attached over distribution can send a process.">>
                )}
    end.

-spec unsaved_text({ok, binary()} | deleted | {error, binary()}) -> #{binary() => binary() | null}.
unsaved_text({ok, Text}) -> #{<<"source">> => Text};
unsaved_text(deleted) -> #{<<"source">> => null};
unsaved_text({error, Why}) -> #{<<"error">> => Why}.

%% The edits that a save writes although a later try hides them, each with its diff, which a
%% shadowed entry does not have otherwise: somebody has to save or undo it and should see it.
-spec hidden_by_tries() -> #{non_neg_integer() => {[non_neg_integer()], binary() | null}}.
hidden_by_tries() ->
    #{
        beamtalk_workspace_changelog:entry_seq(E) =>
            {Tries, wire(beamtalk_workspace_changelog_views:diff(E))}
     || {E, Tries} <- beamtalk_workspace_changelog:hidden_by_tries()
    }.

%% What a client calls a changed file, as `read-file` takes it.
-spec with_file(map()) -> map().
with_file(#{<<"kind">> := <<"file">>, <<"sourceFile">> := File} = Entry) when is_binary(File) ->
    Entry#{<<"file">> => beamtalk_repl_paths:in_project(File)};
with_file(Entry) ->
    Entry.

-spec with_hidden(map(), #{non_neg_integer() => {[non_neg_integer()], binary() | null}}) -> map().
with_hidden(#{<<"seq">> := Seq} = Entry, Hidden) ->
    case Hidden of
        #{Seq := {Tries, Diff}} -> Entry#{<<"hiddenByTries">> => Tries, <<"diff">> => Diff};
        #{} -> Entry#{<<"hiddenByTries">> => []}
    end.

%% Nothing waits where autoflush is off.
-spec holding_autoflush() -> [non_neg_integer()].
holding_autoflush() ->
    case autoflush_setting() of
        true ->
            [
                beamtalk_workspace_changelog:entry_seq(E)
             || E <- beamtalk_workspace_changelog:waiting_for_save()
            ];
        false ->
            []
    end.

-spec dirty_methods() -> #{binary() => [binary()]}.
dirty_methods() ->
    #{
        atom_to_binary(Class, utf8) =>
            lists:sort([atom_to_binary(S, utf8) || S <- beamtalk_set:as_list(Selectors)])
     || Class := Selectors <- beamtalk_workspace_changelog_views:dirtyMethods()
    }.

%%====================================================================
%% flush
%%====================================================================

-spec handle_flush(map()) -> beamtalk_repl_ops:op_result().
handle_flush(Params) ->
    case {scope(Params), confirm_destructive(Params)} of
        {{ok, Scope}, {ok, Confirm}} ->
            flushed(fun() -> run_flush(Scope, Confirm) end);
        {{error, _} = Err, _} ->
            Err;
        {_, {error, _} = Err} ->
            Err
    end.

-doc """
The unsaved file that isn't code with this path in the project, as `read-file` takes it and
`changes` says it, by the name that its ChangeLog entries have.
""".
-spec waiting_file(term()) -> {ok, binary()} | none.
waiting_file(Path) ->
    Files = [
        beamtalk_workspace_changelog:entry_source_file(E)
     || E <- beamtalk_workspace_changelog:flushable_pending(),
        beamtalk_workspace_changelog:entry_kind(E) =:= file
    ],
    case [F || F <- Files, beamtalk_repl_paths:in_project(F) =:= Path] of
        [File | _] -> {ok, File};
        [] -> none
    end.

-doc "What an op answers that flushes with `Flush`.".
-spec flushed(fun(() -> {ok, map()} | {error, term()})) -> beamtalk_repl_ops:op_result().
flushed(Flush) ->
    %% BT-5776: a flush that reloads a moved class whose protocol
    %% recheck kept it on the old provisions queues a warning.
    case beamtalk_refactor_support:collect_changelog_warnings(Flush) of
        {{ok, Summary}, Warnings} when is_map(Summary) ->
            {value, beamtalk_repl_ops:with_warnings(wire(Summary), Warnings)};
        {{error, Reason}, _Warnings} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Reason)}
    end.

%% Unscoped: Tier 1 only, or Tier 1 and Tier 2 when confirmed. Scoped: the
%% filter form each surface already used (`Workspace flush: aClass`, a
%% Symbol, `#{ #file => ... }`).
-spec run_flush(
    none | {class | file | kind, term()} | {method, binary() | any, binary()}, boolean()
) ->
    {ok, map()} | {error, term()}.
run_flush(none, false) ->
    beamtalk_workspace_flush:flush();
run_flush(none, true) ->
    beamtalk_workspace_flush:flush_including_destructive();
run_flush({class, Class}, Confirm) ->
    flush_class(Class, fun() -> beamtalk_workspace_flush:flush(Class, Confirm) end);
run_flush({method, any, Selector}, Confirm) ->
    beamtalk_workspace_flush:flush_method(any, Selector, Confirm);
run_flush({method, Class, Selector}, Confirm) ->
    flush_class(Class, fun() ->
        beamtalk_workspace_flush:flush_method(Class, Selector, Confirm)
    end);
run_flush({file, File}, Confirm) ->
    Source =
        case waiting_file(File) of
            {ok, Known} -> Known;
            none -> File
        end,
    beamtalk_workspace_flush:flush(#{file => Source}, Confirm);
run_flush({kind, Kind}, Confirm) ->
    beamtalk_workspace_flush:flush(Kind, Confirm).

%% `Flush` for a class that is there or has pending entries, `class_not_found` for any other.
-spec flush_class(binary(), fun(() -> {ok, map()} | {error, term()})) ->
    {ok, map()} | {error, term()}.
flush_class(Class, Flush) ->
    case beamtalk_workspace_changelog_views:class_or_entries_exist(Class) of
        true -> Flush();
        false -> {error, no_class_to_flush(Class)}
    end.

%% After a rename the error names the new name, under which the rename itself is recorded.
-spec no_class_to_flush(binary()) -> #beamtalk_error{}.
no_class_to_flush(Class) ->
    Unknown = beamtalk_repl_errors:class_not_found(Class, repl),
    case beamtalk_repl_errors:safe_to_existing_atom(Class) of
        {ok, Name} ->
            case beamtalk_refactor_support:class_not_found_error(Name) of
                #beamtalk_error{details = #{renamed_to := _}} = Renamed -> Renamed;
                _ -> Unknown
            end;
        {error, badarg} ->
            Unknown
    end.

-spec scope(map()) ->
    {ok, none | {class | file | kind, term()} | {method, binary() | any, binary()}}
    | {error, #beamtalk_error{}}.
scope(Params) ->
    case
        {
            scope_param(<<"class">>, maps:get(<<"class">>, Params, undefined)),
            scope_param(<<"file">>, maps:get(<<"file">>, Params, undefined)),
            scope_param(<<"kind">>, maps:get(<<"kind">>, Params, undefined)),
            scope_param(<<"selector">>, maps:get(<<"selector">>, Params, undefined))
        }
    of
        {{error, _} = Err, _, _, _} ->
            Err;
        {_, {error, _} = Err, _, _} ->
            Err;
        {_, _, {error, _} = Err, _} ->
            Err;
        {_, _, _, {error, _} = Err} ->
            Err;
        {{ok, Class}, {ok, File}, {ok, Kind}, {ok, Selector}} when Selector =/= undefined ->
            %% A selector narrows a class (or all classes); a file or kind is
            %% a different axis, so combining them is refused, not ignored.
            case {File, Kind} of
                {undefined, undefined} ->
                    case bare_selector(Selector) of
                        <<>> ->
                            {error,
                                invalid_scope(
                                    <<"flush: selector must not be empty">>,
                                    <<"Pass selector as a non-empty String, or omit it.">>
                                )};
                        Bare ->
                            {ok, {method, selector_class(Class), Bare}}
                    end;
                _ ->
                    {error,
                        invalid_scope(
                            <<"flush: selector combines only with class">>,
                            <<"Pass selector alone, or with class; not with file or kind.">>
                        )}
            end;
        {{ok, Class}, {ok, File}, {ok, Kind}, {ok, undefined}} ->
            case
                [{N, V} || {N, V} <- [{class, Class}, {file, File}, {kind, Kind}], V =/= undefined]
            of
                [] ->
                    {ok, none};
                [{class, V}] ->
                    {ok, {class, V}};
                [{file, V}] ->
                    {ok, {file, V}};
                [{kind, V}] ->
                    kind_atom(V);
                _ ->
                    {error,
                        invalid_scope(
                            <<"flush: class, file and kind are mutually exclusive">>,
                            <<"Pass at most one of class, file or kind.">>
                        )}
            end
    end.

-spec selector_class(binary() | undefined) -> binary() | any.
selector_class(undefined) -> any;
selector_class(Class) -> Class.

%% `#increment`, `#'at:put:'` and `increment` all name the selector as written.
-spec bare_selector(binary()) -> binary().
bare_selector(Selector) ->
    string:trim(Selector, both, "#'").

%% A scope param is a non-empty String or absent. Any other type, and the empty
%% String, is refused: reading it as absent would widen a scoped flush into an
%% unscoped one.
-spec scope_param(binary(), term()) -> {ok, binary() | undefined} | {error, #beamtalk_error{}}.
scope_param(_Key, undefined) ->
    {ok, undefined};
scope_param(Key, <<>>) ->
    {error,
        invalid_scope(
            iolist_to_binary([<<"flush: ">>, Key, <<" must not be empty">>]),
            iolist_to_binary([<<"Pass ">>, Key, <<" as a non-empty String, or omit it.">>])
        )};
scope_param(_Key, Bin) when is_binary(Bin) ->
    {ok, Bin};
scope_param(Key, _Other) ->
    {error,
        invalid_scope(
            iolist_to_binary([<<"flush: ">>, Key, <<" must be a String">>]),
            iolist_to_binary([<<"Pass ">>, Key, <<" as a non-empty String, or omit it.">>])
        )}.

-spec invalid_scope(binary(), binary()) -> #beamtalk_error{}.
invalid_scope(Message, Hint) ->
    beamtalk_repl_errors:make(invalid_argument, 'Workspace', Message, Hint).

%% A kind is one of the entry kinds `flush` selects by kind (see
%% `beamtalk_workspace_flush:is_kind_filter/1`), resolved to an existing atom so
%% request text never creates one. Anything else is refused: another name would
%% be read as a class or a method selector.
-spec kind_atom(binary()) -> {ok, {kind, atom()}} | {error, #beamtalk_error{}}.
kind_atom(Kind) ->
    Bare = string:trim(Kind, both, "#'"),
    case beamtalk_text:to_existing_atom(Bare) of
        {ok, Atom} ->
            case beamtalk_workspace_flush:is_kind_filter(Atom) of
                true -> {ok, {kind, Atom}};
                false -> unknown_kind(Kind)
            end;
        error ->
            unknown_kind(Kind)
    end.

-spec unknown_kind(binary()) -> {error, #beamtalk_error{}}.
unknown_kind(Kind) ->
    {error,
        invalid_scope(
            iolist_to_binary([<<"flush: unknown kind ">>, Kind]),
            iolist_to_binary([
                <<"Use one of ">>,
                lists:join(<<", ">>, [
                    atom_to_binary(K, utf8)
                 || K <- beamtalk_workspace_flush:kind_filters()
                ]),
                <<".">>
            ])
        )}.

%% Exactly `true` confirms. Absent is `false`; anything else is refused so a
%% malformed value can neither silently skip nor silently apply the
%% destructive tier.
-spec confirm_destructive(map()) -> {ok, boolean()} | {error, #beamtalk_error{}}.
confirm_destructive(Params) ->
    case maps:get(<<"confirm_destructive">>, Params, false) of
        Bool when is_boolean(Bool) ->
            {ok, Bool};
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Workspace',
                    <<"flush: confirm_destructive must be a boolean">>,
                    <<"Pass true to apply pending destructive entries, or omit it.">>
                )}
    end.

%%====================================================================
%% info
%%====================================================================

-spec workspace_id() -> binary().
workspace_id() ->
    case beamtalk_workspace_meta:get_metadata() of
        {ok, Meta} -> maps:get(workspace_id, Meta, <<>>);
        {error, _} -> <<>>
    end.

-spec project() -> map() | null.
project() ->
    case beamtalk_workspace_meta:get_package_name() of
        undefined ->
            null;
        Name ->
            #{
                <<"name">> => Name,
                <<"dependencies">> => dependencies(Name),
                <<"supervisor">> => supervisor(Name),
                <<"texts">> => [Text || Text <- ?TEXTS, {ok, _} <- [text_file(Text)]]
            }
    end.

-spec supervisor(binary()) -> binary() | null.
supervisor(Package) ->
    maybe
        {ok, App} ?= beamtalk_package:find_app_for_package(Package),
        {ok, Class} ?= application:get_env(App, supervisor),
        true ?= is_atom(Class),
        atom_to_binary(Class)
    else
        _ -> null
    end.

-spec project_text(term()) -> beamtalk_repl_ops:op_result().
project_text(Name) ->
    maybe
        {ok, Path} ?= text_file(Name),
        {ok, Start, Truncated} ?= beamtalk_text_file:read_start(Path),
        Text = <<_/binary>> ?= unicode:characters_to_binary(Start),
        {value, #{<<"name">> => Name, <<"text">> => Text, <<"truncated">> => Truncated}}
    else
        {Invalid, _, _} when Invalid =:= error; Invalid =:= incomplete ->
            {error, beamtalk_repl_errors:make(io_error, 'Workspace', <<"It is not UTF-8 text">>)};
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    file_not_found,
                    'Workspace',
                    <<"The project has no such text">>,
                    <<"`info` lists those it has, of README.md and AGENTS.md.">>
                )}
    end.

%% The file of one of `?TEXTS`, if the project has it.
-spec text_file(term()) -> {ok, binary()} | none.
text_file(Name) ->
    maybe
        true ?= lists:member(Name, ?TEXTS),
        {ok, Root} ?= beamtalk_repl_paths:project_root(),
        {ok, Path} ?= beamtalk_repl_paths:resolve(Root, Name),
        text_path(Path, file:read_link(Path))
    else
        _ -> none
    end.

%% A project can come from anywhere, with a link to a file that is nobody else's business,
%% such as `.env`. But one of the texts is often a link to the other. This is a check before
%% the read: who can change the project's files at that moment can read them anyway.
-spec text_path(binary(), {ok, file:filename_all()} | {error, term()}) -> {ok, binary()} | none.
text_path(Path, {error, _NoLink}) ->
    case filelib:is_regular(Path) of
        true -> {ok, Path};
        false -> none
    end;
text_path(Path, {ok, Target}) ->
    maybe
        true ?= lists:member(unicode:characters_to_binary(Target), ?TEXTS),
        Other = filename:join(filename:dirname(Path), Target),
        {error, _NoLink} ?= file:read_link(Other),
        text_path(Other, {error, einval})
    else
        _ -> none
    end.

%% The packages the project itself depends on, without those that came with them. `null`
%% while its application is not loaded, which is where the names are.
-spec dependencies(binary()) -> [binary()] | null.
dependencies(Package) ->
    case beamtalk_package:find_app_for_package(Package) of
        {ok, _App} -> wire(beamtalk_package:dependencies(Package));
        error -> null
    end.

%% A workspace without the meta server (run mode) has no setting: `false`,
%% the default. A non-boolean stored value reads as `false` too.
-spec autoflush_setting() -> boolean().
autoflush_setting() ->
    case beamtalk_workspace_meta:get_setting(autoflush, false) of
        Flag when is_boolean(Flag) -> Flag;
        _ -> false
    end.

%%====================================================================
%% Wire projection
%%====================================================================

-doc false.
-spec wire(term()) -> term().
wire(Term) -> beamtalk_repl_wire:project(Term).

%%====================================================================
%% Op descriptors for dynamic describe
%%====================================================================

-doc "Return op descriptors for the workspace-state ops.".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe_for(?MODULE).
