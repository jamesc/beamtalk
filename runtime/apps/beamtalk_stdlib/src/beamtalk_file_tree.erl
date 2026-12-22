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
alone.
""".
-spec delete(file:name_all()) -> result().
delete(Path) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} -> delete_directory(os:type(), Path);
        {error, _} = Error -> Error;
        Info -> delete_non_directory(Path, Info)
    end.

%% A Windows junction is a link to a directory that OTP reports as a
%% `directory`. `del_dir` removes the junction itself and refuses a real
%% directory that is not empty, so only that answer leads into the directory.
-spec delete_directory({atom(), atom()}, file:name_all()) -> result().
delete_directory({win32, _}, Dir) ->
    case file:del_dir(Dir) of
        {error, Reason} when Reason =:= eexist; Reason =:= enotempty ->
            delete_entries(Dir),
            file:del_dir(Dir);
        Result ->
            Result
    end;
delete_directory(_, Dir) ->
    delete_entries(Dir),
    file:del_dir(Dir).

-spec delete_entries(file:name_all()) -> ok.
delete_entries(Dir) ->
    case file:list_dir_all(Dir) of
        {ok, Names} -> lists:foreach(fun(Name) -> delete(filename:join(Dir, Name)) end, Names);
        {error, _} -> ok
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
