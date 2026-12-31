%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_paths).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The one path policy for ops that take a path inside the project (BT-5205).

A path an op receives from a client names a file under the project root. It
must be relative, must not contain a `..` segment (on `/` or `\`), and must
not be empty or hold a NUL byte. The ops that read or change the working
tree (`git-*`, `reload-file`) all check it here, so no op carries its own
copy of the rule.

`check_relative/1` is a check on the text alone. `resolve/2` adds the file
system: it joins the path to the project root and confirms with the shared
`beamtalk_workspace_file:path_inside/2` that the result is still inside the
root once symlinks are followed (and, on a case-insensitive file system,
ignoring case), so a link inside the project that points outside it is refused
too (BT-5727). Every op that acts on a client-supplied project path resolves it
here against `project_root/0`.
""".

-export([
    check_relative/1, check_relative/2,
    resolve/2,
    resolve_entry/2,
    project_root/0,
    project_file/1,
    project_files/1,
    in_project/1
]).

-define(IS_LETTER(L), ((L >= $a andalso L =< $z) orelse (L >= $A andalso L =< $Z))).

-export_type([refusal/0]).

-type refusal() :: not_a_string | empty | nul | absolute | parent_segment | whole_tree.
-type resolve_refusal() :: refusal() | outside.

-export_type([resolve_refusal/0]).

-doc """
The workspace's project root (`project_path` in `beamtalk_workspace_meta`) as an
absolute path: `{ok, Root}`, `{error, no_project}` when the workspace has no
project path, or `{error, not_started}` when the workspace is not running.
""".
-spec project_root() -> {ok, binary()} | {error, no_project | not_started}.
project_root() ->
    case beamtalk_workspace_meta:get_metadata() of
        {ok, #{project_path := Path}} when is_binary(Path), Path =/= <<>> ->
            case unicode:characters_to_binary(beamtalk_source_path:absname(Path)) of
                Root when is_binary(Root) -> {ok, Root};
                %% Not valid UTF-8: no path can be judged against it.
                _ -> {error, no_project}
            end;
        {ok, _} ->
            {error, no_project};
        {error, not_started} ->
            {error, not_started}
    end.

-doc """
The absolute name of `Path` as the project writes it: it starts with the project root when
the file is in the project, whichever name of the file `Path` is (see
`beamtalk_workspace_file:path_from/2` and `listed_path/2`). Compare two paths by this: the
working directory answers another name of the project than its root when a link leads to it
(BT-7025). Keep a path by this too: which file another spelling of a name means can't be
told once the file is gone.
""".
-spec project_file(file:filename()) -> file:filename().
project_file(Path) ->
    [File] = project_files([Path]),
    File.

-doc """
`project_file/1` of each of `Paths`. Reads each directory of the project once for all of
them, so ask for many files in one call.
""".
-spec project_files([file:filename()]) -> [file:filename()].
project_files([]) ->
    [];
project_files(Paths) ->
    AbsPaths = [beamtalk_source_path:absname(Path) || Path <- Paths],
    case project_root() of
        {ok, RootBin} ->
            Root = beamtalk_native_text:to_native(RootBin),
            %% One that is not in the project stays as it is.
            beamtalk_workspace_file:listed_paths(Root, [from_root(Root, P) || P <- AbsPaths]);
        {error, _} ->
            AbsPaths
    end.

-doc "The absolute name `File` as a path of the project with `/`, or as it is when it isn't in it.".
-spec in_project(binary()) -> binary().
in_project(File) ->
    maybe
        {ok, Root} ?= project_root(),
        {ok, [_ | _] = Parts} ?=
            beamtalk_workspace_file:relative_parts(
                beamtalk_native_text:to_native(Root), beamtalk_native_text:to_native(File)
            ),
        unicode:characters_to_binary(lists:join("/", Parts))
    else
        _ -> File
    end.

-spec from_root(file:filename(), file:filename()) -> file:filename().
from_root(Root, AbsPath) ->
    case beamtalk_workspace_file:relative_parts(Root, AbsPath) of
        %% Most paths start with the root, and links are slow to follow.
        {ok, _} ->
            AbsPath;
        false ->
            case beamtalk_workspace_file:path_from(Root, AbsPath) of
                {ok, File} -> File;
                false -> AbsPath
            end
    end.

-doc """
`Path` (a client-supplied project-relative path) joined to `Root`, or why it is
refused: any `check_relative/1` refusal, or `outside` when the joined path is not
inside `Root` once symlinks are resolved (`beamtalk_workspace_file:path_inside/2`).
`Root` is absolute (as `project_root/0` returns it).
""".
-spec resolve(binary(), term()) -> {ok, binary()} | {error, resolve_refusal()}.
resolve(Root, Path) ->
    resolve(Root, Path, fun(Abs) -> Abs end).

-doc """
`resolve/2` for a path a tool acts on as a directory entry, never through it:
the path's parent must be inside `Root` once symlinks are followed, and the
last component is taken as written. Git stores a symlink as a link, never
following it, so a tracked symlink in the project whose target lies outside
it is still the project's to stage, diff or revert; a link in a parent
directory still cannot carry the path out.
""".
-spec resolve_entry(binary(), term()) -> {ok, binary()} | {error, resolve_refusal()}.
resolve_entry(Root, Path) ->
    resolve(Root, Path, fun filename:dirname/1).

-spec resolve(binary(), term(), fun((binary()) -> binary())) ->
    {ok, binary()} | {error, resolve_refusal()}.
resolve(Root, Path, Checked) ->
    case check_relative(Path) of
        ok ->
            Abs = filename:join(Root, Path),
            case beamtalk_workspace_file:path_inside(Root, Checked(Abs)) of
                true -> {ok, Abs};
                false -> {error, outside}
            end;
        {error, _} = Refusal ->
            Refusal
    end.

-doc """
`ok` for a project-relative path, else why it is refused: `not_a_string`,
`empty`, `nul` (a NUL byte), `absolute` (a root, a UNC path or a drive such as `C:\\`;
a name like `a:b.bt` is an ordinary relative file name on a POSIX node; a Windows
node reads it as drive-relative and refuses it) or `parent_segment` (a `..` segment) or `whole_tree` (a path that names the root itself,
such as `.` or `./`, which a git write would read as "every file").
""".
-spec check_relative(term()) -> ok | {error, refusal()}.
check_relative(Path) ->
    check_relative(Path, os:type()).

-doc """
`check_relative/1` as a node of the given `os:type()` reads the path. Only the
drive rule differs: a `win32` node also refuses a drive-relative name such as
`a:b.bt`. Exported so both readings are tested on any host.
""".
-spec check_relative(term(), {atom(), atom()}) -> ok | {error, refusal()}.
check_relative(Path, _OsType) when not is_binary(Path) ->
    {error, not_a_string};
check_relative(<<>>, _OsType) ->
    {error, empty};
check_relative(Path, OsType) ->
    case binary:match(Path, <<0>>) of
        nomatch -> check_segments(Path, OsType);
        _ -> {error, nul}
    end.

-spec check_segments(binary(), {atom(), atom()}) ->
    ok | {error, absolute | parent_segment | whole_tree}.
check_segments(Path, OsType) ->
    Segments = binary:split(Path, [<<"/">>, <<"\\">>], [global]),
    case lists:member(<<"..">>, Segments) of
        true ->
            {error, parent_segment};
        false ->
            case is_absolute(Path, OsType) of
                true ->
                    {error, absolute};
                false ->
                    case [S || S <- Segments, S =/= <<>>, S =/= <<".">>] of
                        [] -> {error, whole_tree};
                        _ -> ok
                    end
            end
    end.

%% Absolute on any platform: a leading separator (POSIX root, UNC) or a drive
%% (`C:`, `C:\\`), whatever the node's own OS. A Windows node also reads any
%% one byte then `:` as a drive (`a:b` and `1:b` are drive-relative there, as
%% OTP's own win32 `filename:pathtype/1` says), so it refuses that too; a POSIX
%% node reads `a:b` as an ordinary file name. So every path the host's
%% `pathtype` calls non-relative is refused, and on a Windows host the two agree
%% exactly; beamtalk_repl_paths_tests checks both over every first byte.
-spec is_absolute(binary(), {atom(), atom()}) -> boolean().
is_absolute(<<C, _/binary>>, _OsType) when C =:= $/; C =:= $\\ -> true;
is_absolute(<<L, $:>>, _OsType) when ?IS_LETTER(L) -> true;
is_absolute(<<L, $:, Sep, _/binary>>, _OsType) when
    ?IS_LETTER(L), Sep =:= $/ orelse Sep =:= $\\
->
    true;
is_absolute(<<_Drive, $:, _/binary>>, {win32, _}) ->
    true;
is_absolute(_Path, _OsType) ->
    false.
