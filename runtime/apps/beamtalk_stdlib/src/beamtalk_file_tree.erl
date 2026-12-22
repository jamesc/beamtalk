%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_tree).

%%% **DDD Context:** Object System Context

-moduledoc """
Deleting a directory tree, or a link, without following a link (BT-6834).

`file:del_dir_r/1` calls `file:delete/1` on every link. Windows removes a link
to a directory with `file:del_dir/1` only, so the link and the directories
above it stayed there. Used by `File delete:`, `File deleteAll:` and the
workspace's own clean-ups.
""".

-export([delete/1, delete_non_directory/2]).

-include_lib("kernel/include/file.hrl").

-type result() :: ok | {error, file:posix() | badarg}.

-doc """
Delete `Path` and, if it is a directory, everything in it.

Answers what `file:del_dir_r/1` answers. An entry that cannot be deleted is
skipped and the rest still goes; the error is then that of the directory at
`Path`, which is not empty. A link is removed and what it points to is left
alone. A Windows junction is such a link: OTP reports it as a `symlink`.

One exception (BT-6813): a link written with a trailing `/` or `/.` names the
directory it points at. `file:del_dir_r/1` empties that directory and then
fails; this answers `{error, follows_link}` and deletes nothing. Only the end
of the path is checked: a link before it (`link/sub`, `link/sub/..`) is part of
the way to `Path` and is followed.
""".
-spec delete(file:name_all()) -> result() | {error, follows_link}.
delete(Path) ->
    case follows_link(Path) of
        true -> {error, follows_link};
        false -> delete_entry(Path)
    end.

-spec follows_link(file:name_all()) -> boolean().
follows_link(Path) ->
    [Last | Parents] = lists:reverse(split(Path)),
    case lists:member(Last, [<<>>, <<".">>]) of
        true ->
            Named = lists:dropwhile(fun(Seg) -> lists:member(Seg, [<<>>, <<".">>]) end, Parents),
            Named =/= [] andalso is_link(lists:join(<<"/">>, lists:reverse(Named)));
        false ->
            false
    end.

%% The parts between separators; the last is empty after a trailing one, which
%% `filename:split/1` drops.
-spec split(file:name_all()) -> [binary()].
split(Path) ->
    Separators =
        case os:type() of
            {win32, _} -> [<<"/">>, <<"\\">>];
            _ -> [<<"/">>]
        end,
    binary:split(beamtalk_native_text:from_native(filename:flatten(Path)), Separators, [global]).

-spec is_link(iolist()) -> boolean().
is_link(Path) ->
    case file:read_link_info(iolist_to_binary(Path)) of
        {ok, #file_info{type = symlink}} -> true;
        _ -> false
    end.

-spec delete_entry(file:name_all()) -> result().
delete_entry(Path) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} ->
            delete_entries(Path),
            file:del_dir(Path);
        {error, _} = Error ->
            Error;
        Info ->
            delete_non_directory(Path, Info)
    end.

-spec delete_entries(file:name_all()) -> ok.
delete_entries(Dir) ->
    case file:list_dir_all(Dir) of
        {ok, Names} ->
            lists:foreach(fun(Name) -> delete_entry(filename:join(Dir, Name)) end, Names);
        {error, _} ->
            ok
    end.

-doc """
Delete a path that is not a directory; `Info` is its `file:read_link_info/1`.

Windows removes a link to a directory with `del_dir` only (`file:delete/1`
answers `eperm` or `eacces`), and that removes the link, never its target.
Elsewhere `del_dir` refuses every link, so the first error stands. A link
swapped for an empty directory between the two calls would be removed.
""".
-spec delete_non_directory(file:name_all(), {ok, file:file_info()} | {error, term()}) -> result().
delete_non_directory(Path, {ok, #file_info{type = symlink}}) ->
    case file:delete(Path) of
        {error, Reason} = Error when Reason =:= eperm; Reason =:= eacces ->
            case file:del_dir(Path) of
                ok -> ok;
                {error, _} -> Error
            end;
        Result ->
            Result
    end;
delete_non_directory(Path, _Info) ->
    file:delete(Path).
