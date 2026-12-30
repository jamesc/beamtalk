%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_text_files).

%%% **DDD Context:** Workspace Context

-moduledoc """
The text files of the project that aren't code: reading one, and changing one in memory
(ADR 0169 Amendment 6, BT-7490).

A change is a ChangeLog entry of kind `file` with the text before and after. Nothing is
written until a flush, so `read/1` answers the newest unsaved text, and a program that
reads the file still gets the old one.

These files are closed to reading and changing, for every client:

- what is outside the project, and a link or anything below a folder that is one;
- `.git`, `_build` and `~/.beamtalk`;
- files whose names say that they hold keys (`key_patterns/0`);
- what Git ignores.

Names are compared without regard to capitals, as macOS and Windows open `.ENV` for `.env`.
Code goes through the operations for code: a `.bt` file that a flush wrote from here would
part from the running program, and so would an Erlang file.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/file.hrl").
-include("beamtalk_workspace_flush.hrl").

-export([read/1, change/4, prepare/2, waiting/0, pending/1, key_patterns/0]).

-ifdef(TEST).
-export([holds_keys/1]).
-endif.

-define(LOG, beamtalk_workspace_changelog).
-define(MAX_BYTES, 1048576).

%% The new text, or one passage and what takes its place.
-type change() :: {text, binary()} | {replace, binary(), binary()}.
%% A file of the project: its path there with `/`, and its absolute name.
-type place() :: #{path := binary(), file := binary()}.
-type text() :: #{path := binary(), text := binary(), version := binary(), waiting := boolean()}.
-export_type([change/0, text/0]).

%% Names of files that hold keys, in the form of `.gitignore`: `!` makes an exception from
%% what is before it, and they match in every folder. The front has the same list for what
%% Claude Code reads itself; tests/conformance/closed_files_conformance.json holds both to it.
-spec key_patterns() -> [binary()].
key_patterns() ->
    [
        <<".env">>,
        <<".env.*">>,
        <<"*.env">>,
        <<"*.env.*">>,
        <<".envrc">>,
        <<"!*.env.example">>,
        <<"!*.env.sample">>,
        <<"!*.env.template">>,
        <<"*.pem">>,
        <<"*.key">>,
        <<"*.p12">>,
        <<"*.pfx">>,
        <<"id_rsa">>,
        <<"id_dsa">>,
        <<"id_ecdsa">>,
        <<"id_ecdsa_sk">>,
        <<"id_ed25519">>,
        <<"id_ed25519_sk">>,
        <<".netrc">>,
        <<".npmrc">>,
        <<".pypirc">>,
        <<".git-credentials">>
    ].

-doc "The text of a file with its unsaved change, and the version that `change/4` compares.".
-spec read(binary()) -> {ok, text()} | {error, #beamtalk_error{}}.
read(Path) ->
    maybe
        {ok, Place} ?= open_place(Path),
        {ok, Text, _Before, Pending} ?= current(Place),
        {ok, text(Place, Text, Pending =/= [])}
    end.

-doc """
Change a file, or make a new one, in memory. `BaseVersion` is the version that the edit
started from; a file that exists needs one, so that nobody's text is replaced unseen.
""".
-spec change(binary(), change(), binary() | any, beamtalk_refactor_support:author()) ->
    {ok, text()} | {error, #beamtalk_error{}}.
change(Path, Change, BaseVersion, Author) ->
    beamtalk_repl_loader_support:run_edit_of(
        Path,
        fun() ->
            maybe
                {ok, Place} ?= open_place(Path),
                {ok, Old, Before} ?= text_of_version(Place, BaseVersion),
                {ok, New} ?= changed(Place, Old, Change),
                ok ?= check_text(Place, New),
                ok ?= record(Place, Old, New, Before, Author),
                ok = beamtalk_repl_loader_methods:maybe_autoflush(durable),
                %% Autoflush may have written it already.
                {ok, _, _, Pending} ?= current(Place),
                {ok, text(Place, New, Pending =/= [])}
            end
        end,
        fun(Busy) -> {error, Busy} end
    ).

-doc "The files with an unsaved change, as paths of the project.".
-spec waiting() -> [binary()].
waiting() ->
    [
        ?LOG:entry_name(E)
     || E <- ?LOG:written_by_a_flush(),
        ?LOG:entry_kind(E) =:= file,
        not beamtalk_workspace_changelog_views:is_clean(E)
    ].

-doc """
Stage the text of the file for a flush. The file has to say what it said when the change
was made, or say the new text already; and it may not have become a closed one since.
""".
-spec prepare(binary(), [beamtalk_workspace_changelog:entry(), ...]) ->
    {ok, #prepared{}} | {conflict, map()} | {error, #beamtalk_error{}}.
prepare(File, Entries) ->
    Entry = lists:last(Entries),
    Conflict = fun(Reason, Detail) ->
        {conflict, beamtalk_workspace_flush_support:conflict_map(File, Reason, Entries, Detail)}
    end,
    case {?LOG:read_source_body(Entry), before_of(Entry), open_place(?LOG:entry_name(Entry))} of
        {{error, Reason}, _, _} ->
            {error, beamtalk_workspace_flush_support:source_body_error(File, Reason)};
        {_, {error, Reason}, _} ->
            {error, beamtalk_workspace_flush_support:prev_source_error(File, Reason)};
        {_, _, {error, #beamtalk_error{message = Message}}} ->
            Conflict(<<"file_closed">>, message_text(Message));
        {{ok, New}, {ok, Before}, {ok, Place}} ->
            case on_disk(Place) of
                {ok, Disk} when Disk =:= Before; Disk =:= New ->
                    stage(File, New, Entries, Disk =/= absent);
                {ok, absent} ->
                    Conflict(
                        <<"external_edit">>,
                        <<"The file was deleted since it was changed here. Undo the change, or bring the file back">>
                    );
                {ok, _} ->
                    Conflict(
                        <<"external_edit">>,
                        <<
                            "The file was changed outside of the workspace since it was changed "
                            "here. Undo the change here and make it again on the file as it is now"
                        >>
                    );
                {error, #beamtalk_error{message = Message}} ->
                    Conflict(<<"source_file_unreadable">>, message_text(Message))
            end
    end.

-spec stage(binary(), binary(), [beamtalk_workspace_changelog:entry()], boolean()) ->
    {ok, #prepared{}} | {error, #beamtalk_error{}}.
stage(File, New, Entries, Exists) ->
    case beamtalk_workspace_flush_support:stage_text(File, New) of
        {ok, Tmp} ->
            {ok, #prepared{file = File, tmp = Tmp, entries = Entries, pre_existing = Exists}};
        {error, _} = Err ->
            Err
    end.

%%% ----------------------------------------------------------------------------
%%% The text and its versions
%%% ----------------------------------------------------------------------------

-spec text(place(), binary(), boolean()) -> text().
text(#{path := Path}, Text, Waiting) ->
    #{
        path => Path,
        text => Text,
        version => beamtalk_workspace_diff:text_version(Text),
        waiting => Waiting
    }.

%% The text as it is with the unsaved change, what a flush has to find on disk, and the
%% unsaved entries.
-spec current(place()) ->
    {ok, binary() | absent, binary() | absent, [beamtalk_workspace_changelog:entry()]}
    | {error, #beamtalk_error{}}.
current(#{path := Path, file := File} = Place) ->
    Pending = pending(File),
    case {on_disk(Place), Pending} of
        {{error, _} = Err, _} ->
            Err;
        {{ok, absent}, []} ->
            {error,
                make(
                    file_not_found,
                    [<<"There is no file ">>, Path, <<" in the project">>],
                    <<"Give a path relative to the project, such as docs/guide.md.">>
                )};
        {{ok, Disk}, []} ->
            {ok, Disk, Disk, []};
        {{ok, Disk}, _} ->
            Newest = lists:last(Pending),
            case {?LOG:read_source_body(Newest), before_of(Newest)} of
                %% Somebody wrote the same text: there is nothing older to go by.
                {{ok, Disk}, _} -> {ok, Disk, Disk, Pending};
                %% An edit on top of an unsaved one keeps what the first one found, so that a
                %% change from outside in between is still a conflict for the flush.
                {{ok, Text}, {ok, Before}} -> {ok, Text, Before, Pending};
                _ -> {error, unreadable(Path)}
            end
    end.

-spec before_of(beamtalk_workspace_changelog:entry()) ->
    {ok, binary() | absent} | {error, term()}.
before_of(Entry) ->
    case ?LOG:read_prev_source_body(Entry) of
        {error, no_prev_source} -> {ok, absent};
        Result -> Result
    end.

-doc "The unsaved entries of the file with this absolute name, oldest first.".
-spec pending(binary()) -> [beamtalk_workspace_changelog:entry()].
pending(File) ->
    [
        E
     || E <- ?LOG:flushable_pending(),
        ?LOG:entry_kind(E) =:= file,
        ?LOG:entry_source_file(E) =:= File
    ].

%% The text that the edit with this version was made on, and what the flush has to find.
-spec text_of_version(place(), binary() | any) ->
    {ok, binary() | absent, binary() | absent} | {error, #beamtalk_error{}}.
text_of_version(#{path := Path} = Place, BaseVersion) ->
    case current(Place) of
        {error, #beamtalk_error{kind = file_not_found}} when BaseVersion =:= any ->
            {ok, absent, absent};
        {error, #beamtalk_error{kind = file_not_found}} ->
            {error,
                make(
                    stale_edit,
                    [Path, <<" isn't there any more">>],
                    <<"Nothing was changed. Leave base_version out to make the file.">>
                )};
        {error, _} = Err ->
            Err;
        {ok, _Text, _Before, _Pending} when BaseVersion =:= any ->
            {error,
                make(
                    stale_edit,
                    [Path, <<" exists, and the change doesn't say which text it was made on">>],
                    <<"Nothing was changed. Read the file and pass its version as base_version.">>
                )};
        {ok, Text, Before, _Pending} ->
            case beamtalk_workspace_diff:text_version(Text) of
                BaseVersion ->
                    {ok, Text, Before};
                _ ->
                    {error,
                        make(
                            stale_edit,
                            [Path, <<" has changed since this edit was started">>],
                            <<"Nothing was changed. Read the file again and make the edit on it.">>
                        )}
            end
    end.

-spec changed(place(), binary() | absent, change()) ->
    {ok, binary()} | {error, #beamtalk_error{}}.
changed(_Place, _Old, {text, New}) ->
    {ok, New};
changed(#{path := Path}, absent, {replace, _, _}) ->
    {error, make(file_not_found, [<<"There is no file ">>, Path, <<" to replace text in">>])};
changed(#{path := Path}, Old, {replace, Passage, New}) ->
    case binary:matches(Old, Passage) of
        [{At, Length}] ->
            <<Start:At/binary, _:Length/binary, End/binary>> = Old,
            {ok, <<Start/binary, New/binary, End/binary>>};
        [] ->
            {error,
                make(
                    invalid_argument,
                    [<<"The old text isn't in ">>, Path],
                    <<"Nothing was changed. Give it exactly as the file has it.">>
                )};
        Found ->
            {error,
                make(
                    invalid_argument,
                    [
                        <<"The old text is in ">>,
                        Path,
                        <<" ">>,
                        integer_to_binary(length(Found)),
                        <<" times">>
                    ],
                    <<"Nothing was changed. Give more of the text around it, so that it is there once.">>
                )}
    end.

-spec check_text(place(), binary()) -> ok | {error, #beamtalk_error{}}.
check_text(#{path := Path}, Text) ->
    case byte_size(Text) =< ?MAX_BYTES andalso is_text(Text) of
        true ->
            ok;
        false when byte_size(Text) > ?MAX_BYTES -> {error, too_large(Path)};
        false ->
            {error, not_text(Path)}
    end.

-spec is_text(binary()) -> boolean().
is_text(Bin) ->
    is_binary(unicode:characters_to_binary(Bin)) andalso binary:match(Bin, <<0>>) =:= nomatch.

%% A text that is the same as before is no change. One that goes back to what is on disk is:
%% undoing it brings the unsaved edit before it back.
-spec record(
    place(),
    binary() | absent,
    binary(),
    binary() | absent,
    beamtalk_refactor_support:author()
) -> ok | {error, #beamtalk_error{}}.
record(_Place, Same, Same, _Before, _Author) ->
    ok;
record(#{file := File}, _Old, New, Before, {Author, AuthorKind}) ->
    Entry = #{
        class => <<>>,
        kind => file,
        source => New,
        source_file => File,
        intent => durable,
        flushable => true,
        author => Author,
        author_kind => AuthorKind
    },
    case
        ?LOG:append(
            case Before of
                absent -> Entry;
                _ -> Entry#{prev_source => Before}
            end
        )
    of
        {ok, _Seq} -> ok;
        {error, _} = Err -> Err
    end.

%%% ----------------------------------------------------------------------------
%%% Which files
%%% ----------------------------------------------------------------------------

%% The file `Path` of the project, unless it is closed.
-spec open_place(term()) -> {ok, place()} | {error, #beamtalk_error{}}.
open_place(Path) ->
    maybe
        {ok, RootBin} ?= beamtalk_repl_paths:project_root(),
        true ?= is_binary(Path) andalso is_binary(unicode:characters_to_binary(Path)),
        true ?= is_plain(Path),
        ok ?= beamtalk_repl_paths:check_relative(Path),
        Asked = [P || P <- binary:split(Path, <<"/">>, [global]), P =/= <<>>, P =/= <<".">>],
        {ok, AbsBin} ?=
            beamtalk_repl_paths:resolve(RootBin, iolist_to_binary(lists:join(<<"/">>, Asked))),
        Root = beamtalk_native_text:to_native(RootBin),
        Abs = beamtalk_repl_paths:project_file(beamtalk_native_text:to_native(AbsBin)),
        {ok, Listed} ?= beamtalk_workspace_file:relative_parts(Root, Abs),
        Parts = [to_utf8(P) || P <- Listed],
        Place = #{path => iolist_to_binary(lists:join(<<"/">>, Parts)), file => to_utf8(Abs)},
        ok ?= not_closed(Place, Parts ++ Asked, Abs),
        ok ?= no_link(Place, Root, Listed),
        ok ?= not_ignored(Place),
        {ok, Place}
    else
        {error, #beamtalk_error{}} = Err ->
            Err;
        {error, NoProject} when NoProject =:= no_project; NoProject =:= not_started ->
            {error, make(file_not_found, <<"The workspace has no project folder">>)};
        _ ->
            {error,
                make(
                    invalid_argument,
                    <<"This is not the path of a file in the project">>,
                    <<"Give a path relative to the project with / between the names, such as docs/guide.md.">>
                )}
    end.

%% Names that two systems read in two ways: `\` and `:` separate on Windows, which also drops
%% a dot or a space at the end of a name, and macOS leaves out characters without a width. The
%% last can also make a name look like another one in the question to the person.
-spec is_plain(binary()) -> boolean().
is_plain(Path) ->
    Hidden = lists:any(
        fun(C) ->
            C < 16#20 orelse C =:= 16#7F orelse (C >= 16#80 andalso C =< 16#9F) orelse
                C =:= 16#AD orelse
                (C >= 16#200B andalso C =< 16#200F) orelse (C >= 16#2028 andalso C =< 16#202E) orelse
                (C >= 16#2060 andalso C =< 16#206F) orelse C =:= 16#FEFF
        end,
        unicode:characters_to_list(Path)
    ),
    Trailing = fun(Name) ->
        Name =/= <<".">> andalso Name =/= <<>> andalso
            lists:member(binary:last(Name), [$., $\s])
    end,
    not Hidden andalso binary:match(Path, [<<"\\">>, <<":">>]) =:= nomatch andalso
        not lists:any(Trailing, binary:split(Path, <<"/">>, [global])).

%% `Names` are those of the file and its folders, as written and as the disk has them.
-spec not_closed(place(), [binary()], file:filename()) -> ok | {error, #beamtalk_error{}}.
not_closed(#{path := Path}, Names, Abs) ->
    Folded = [fold(N) || N <- Names],
    Extension = filename:extension(lists:last(Folded)),
    Reasons = [
        {lists:member(<<".git">>, Folded), <<" belongs to Git">>},
        {lists:member(<<"_build">>, Folded), <<" is in _build, which a build writes">>},
        {is_own(Abs), <<" belongs to Beamtalk itself">>},
        {lists:any(fun holds_keys/1, Folded), <<" can hold keys">>},
        {Extension =:= <<".bt">>, <<
            " is Beamtalk code. Change it with the operations for classes and methods, so that "
            "the running program has the change too"
        >>},
        {lists:member(Extension, [<<".erl">>, <<".hrl">>]), <<
            " is Erlang code, which can't be changed here"
        >>}
    ],
    case [Why || {true, Why} <- Reasons] of
        [] -> ok;
        [Why | _] -> {error, closed(Path, Why)}
    end.

%% The settings, the keys of the workspaces and the IDE's own files, also when the project is
%% the home folder.
-spec is_own(file:filename()) -> boolean().
is_own(Abs) ->
    case beamtalk_platform:beamtalk_root_dir() of
        undefined -> false;
        Own -> beamtalk_workspace_file:path_inside(Own, Abs)
    end.

%% Whether a name, in small letters, is one of a file with keys.
-spec holds_keys(binary()) -> boolean().
holds_keys(Name) ->
    lists:foldl(
        fun
            (<<"!", Pattern/binary>>, Closed) -> Closed andalso not matches(Pattern, Name);
            (Pattern, Closed) -> Closed orelse matches(Pattern, Name)
        end,
        false,
        key_patterns()
    ).

-spec matches(binary(), binary()) -> boolean().
matches(Pattern, Name) ->
    [First | Rest] = binary:split(Pattern, <<"*">>, [global]),
    case string:prefix(Name, First) of
        nomatch -> false;
        Left when Rest =:= [] -> Left =:= <<>>;
        Left -> matches_rest(Rest, Left)
    end.

-spec matches_rest([binary()], binary()) -> boolean().
matches_rest([Last], Name) ->
    byte_size(Name) >= byte_size(Last) andalso
        binary:longest_common_suffix([Name, Last]) =:= byte_size(Last);
matches_rest([Part | Rest], Name) ->
    case binary:split(Name, Part) of
        [_, Left] -> matches_rest(Rest, Left);
        [_] -> false
    end.

%% A capital, and another form of the same letter, name the same file on macOS and Windows.
-spec fold(binary()) -> binary().
fold(Name) ->
    unicode:characters_to_nfkc_binary(string:casefold(unicode:characters_to_nfkc_binary(Name))).

%% None of the folders on the way, nor the file, may be a link: what it leads to has another
%% name than the one that was checked and that the person sees.
-spec no_link(place(), file:filename(), [file:filename()]) -> ok | {error, #beamtalk_error{}}.
no_link(_Place, _Dir, []) ->
    ok;
no_link(#{path := Path} = Place, Dir, [Name | Rest]) ->
    Here = filename:join(Dir, Name),
    case file:read_link_info(Here) of
        {error, enoent} ->
            ok;
        {ok, #file_info{type = Type}} ->
            case {Type, Rest} of
                {directory, [_ | _]} -> no_link(Place, Here, Rest);
                {regular, []} -> ok;
                {symlink, _} -> {error, closed(Path, <<" is a link, or in a folder that is one">>)};
                {_, _} -> {error, closed(Path, <<" isn't a file">>)}
            end;
        {error, _} ->
            {error, unreadable(Path)}
    end.

-spec not_ignored(place()) -> ok | {error, #beamtalk_error{}}.
not_ignored(#{path := Path}) ->
    case beamtalk_git:git_ignored(Path) of
        {ok, false} ->
            ok;
        {ok, true} ->
            {error, closed(Path, <<" is one that Git ignores">>)};
        {error, #beamtalk_error{message = Message}} ->
            {error,
                make(permission_denied, [
                    <<"Git can't say whether it ignores ">>, Path, <<": ">>, message_text(Message)
                ])}
    end.

-spec on_disk(place()) -> {ok, binary() | absent} | {error, #beamtalk_error{}}.
on_disk(#{path := Path, file := FileBin} = Place) ->
    File = beamtalk_native_text:to_native(FileBin),
    case filelib:file_size(File) > ?MAX_BYTES orelse file:read_file(File) of
        true ->
            {error, too_large(Path)};
        {ok, Text} ->
            case check_text(Place, Text) of
                ok -> {ok, Text};
                {error, _} = Err -> Err
            end;
        {error, enoent} ->
            {ok, absent};
        {error, _} ->
            {error, unreadable(Path)}
    end.

%%% ----------------------------------------------------------------------------
%%% Errors
%%% ----------------------------------------------------------------------------

-spec closed(binary(), binary()) -> #beamtalk_error{}.
closed(Path, Why) ->
    make(permission_denied, [Path, <<" can't be read or changed here: it">>, Why]).

-spec too_large(binary()) -> #beamtalk_error{}.
too_large(Path) ->
    make(invalid_argument, [Path, <<" is larger than 1 MB, the most that can be read or changed">>]).

-spec not_text(binary()) -> #beamtalk_error{}.
not_text(Path) ->
    make(invalid_argument, [Path, <<" isn't a text in UTF-8">>]).

-spec unreadable(binary()) -> #beamtalk_error{}.
unreadable(Path) ->
    make(io_error, [Path, <<" can't be read">>]).

-spec make(atom(), iodata()) -> #beamtalk_error{}.
make(Kind, Message) ->
    make(Kind, Message, undefined).

-spec make(atom(), iodata(), binary() | undefined) -> #beamtalk_error{}.
make(Kind, Message, Hint) ->
    beamtalk_repl_errors:make(Kind, 'Workspace', iolist_to_binary(Message), Hint).

-spec message_text(term()) -> binary().
message_text({beamtalk_string, Text}) -> Text;
message_text(Text) when is_binary(Text) -> Text.

-spec to_utf8(file:filename()) -> binary().
to_utf8(Name) ->
    unicode:characters_to_binary(Name).
