%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_source_path).

-moduledoc """
Resolves the source path a compiled module embeds (BT-4940).

The compiler embeds a path relative to the package root (the directory
holding `beamtalk.toml`), with `/` separators, so the same project built in
two directories gives byte-identical `.beam` files. That string is exactly
what a stack frame should show. Code that needs the file on disk (reload,
flush, test discovery, the language service) calls `resolve_strict/2` to turn it
back into an absolute path at run time.

The module's own root is decided first, and when it is known it is the only
root tried (a file missing under it is reported there, never silently taken
from another project):

1. the root named by a `.beamtalk-source-root` marker beside the module's
   `.beam` (written for a path dependency, whose beams live under the
   consumer's `_build/deps/` and outside any package). Line 1 is the root
   relative to the marker's directory, so a consumer + dependency tree moved
   together (BT-4957) still resolves; line 2 is the absolute root, preferred
   while it still holds a package (the relative one is used once the old
   location is gone);
2. else the package root above the module's `.beam` (`code:which/1`) — a built
   project, or a git dependency checked out with its manifest.

Only when the module has no root of its own (compiled in memory by the REPL or
`load_project`, or a release layout) are these tried, first existing file wins:

3. the workspace's project root (`workspace_project_root` application env);
4. the package root above the current directory.

A path that exists relative to the current directory is answered as embedded,
before any of these (a REPL `:load tests/x.bt`, as before BT-4940).

An already-absolute path is returned as is (modules built before BT-4940).
With a module root, the result is that root joined with the path (it may not
exist). Without one, a path that exists under no candidate is joined to the
workspace project root when there is one, else returned unchanged, still
relative; callers that open the file treat that as "not found".
""".

-export([find_package_root/1, resolve_strict/2, is_absolute/1]).
-ifdef(TEST).
-export([normalize/1, real_dir/1]).
-endif.

-doc """
Walk up from `Path` (a file or directory) to the first directory holding a
`beamtalk.toml`; `undefined` when there is none.

The walk ends at a directory that is a git repository of its own, a clone or a
worktree: a `beamtalk.toml` above it belongs to another project (BT-7258). A
submodule is part of the repository that holds it, so the walk goes on there.
The compiler has the same walk (`beamtalk_project::package::find_package_root`);
both are pinned to `test/fixtures/package_root_conformance.json`.
""".
-spec find_package_root(file:filename_all()) -> file:filename_all() | undefined.
find_package_root(Path) ->
    walk(filename:dirname(absname(Path))).

%% `filename:absname/1` reads the current directory (a `file_server` round trip)
%% even for a path that is already absolute, and a stack frame resolves a path
%% per frame (BT-5989). An absolute path needs no directory; join/1 is exactly
%% what absname/1 returns for one.
-spec absname(file:filename_all()) -> file:filename_all().
absname(Path) ->
    case filename:pathtype(Path) of
        absolute -> filename:join([Path]);
        _ -> filename:absname(Path)
    end.

%% `filelib:is_file/1` without its local-time conversion of the file's times
%% (`file:read_file_info/1` makes one per call; nothing here reads a time) and, with
%% `raw`, without the `file_server` round trip (the node's own file system either way).
%% Same answer: true for any file, directory or other entry that exists.
-spec exists(file:filename_all()) -> boolean().
exists(Path) ->
    case file:read_file_info(Path, [raw, {time, posix}]) of
        {ok, _} -> true;
        {error, _} -> false
    end.

-doc "True for an absolute path in either Unix or Windows spelling.".
-spec is_absolute(file:filename_all()) -> boolean().
is_absolute(Path) ->
    filename:pathtype(Path) =/= relative.

-doc """
Resolve the embedded `Path` of `Module` to an absolute path (see the module
doc for the search order), or `unresolvable` when the module's root is recorded
and cannot be read as text (a non-UTF-8 dependency path, BT-4957). There is no
lenient variant (BT-4966): a relative fallback opened relative to the node's cwd
could name another project's file.
""".
-spec resolve_strict(module() | undefined, file:filename_all()) ->
    {ok, file:filename_all()} | unresolvable.
resolve_strict(Module, Path) ->
    case is_absolute(Path) of
        true ->
            {ok, Path};
        false ->
            case beam_root(Module) of
                %% The module's own root decides: a file missing under it is
                %% reported there, never taken from another project.
                undefined -> {ok, resolve_without_root(Path)};
                %% A root is recorded but cannot be read as text. Never fall
                %% back to another project's root.
                unreadable -> unresolvable;
                Root -> {ok, join(Root, Path)}
            end
    end.

%% A module with no root of its own (compiled in memory, or outside any
%% package). First existing file wins; a path that exists nowhere is returned
%% unchanged, still relative, so callers see "not found" and a cwd-relative
%% path keeps meaning what it always did.
-spec resolve_without_root(file:filename_all()) -> file:filename_all().
resolve_without_root(Path) ->
    case exists(Path) of
        %% Exists relative to the current directory: answer it as embedded,
        %% exactly as before BT-4940 (a REPL `:load tests/x.bt`).
        true ->
            Path;
        false ->
            Roots = dedupe([R || R <- [workspace_root(), cwd_root()], R =/= undefined]),
            case [J || R <- Roots, J <- [join(R, Path)], exists(J)] of
                [Found | _] ->
                    Found;
                [] ->
                    %% Nothing on disk. In a workspace the embedded path of an
                    %% in-memory module is relative to its project, so a file
                    %% deleted since load is still reported under that project
                    %% (not mistaken for a dependency's). No workspace: as is.
                    case workspace_root() of
                        undefined -> Path;
                        Ws -> join(Ws, Path)
                    end
            end
    end.

%% `filename:join/2` of a root that may be a native string and a `Path` that may
%% be raw bytes: `filename` re-encodes a charlist joined to a binary, which
%% double-encodes it in a `latin1` VM, so convert the root to its bytes first.
join(Root, Path) when is_binary(Path) ->
    filename:join(beamtalk_native_text:from_native(Root), Path);
join(Root, Path) ->
    filename:join(Root, Path).

dedupe(L) -> dedupe(L, []).
dedupe([], Acc) ->
    lists:reverse(Acc);
dedupe([H | T], Acc) ->
    case lists:member(H, Acc) of
        true -> dedupe(T, Acc);
        false -> dedupe(T, [H | Acc])
    end.

-spec beam_root(module() | undefined) -> file:filename_all() | unreadable | undefined.
beam_root(undefined) ->
    undefined;
beam_root(Module) ->
    case code:which(Module) of
        Beam when is_list(Beam), Beam =/= [] ->
            case read_marker(filename:dirname(Beam)) of
                absent -> find_package_root(Beam);
                Found -> Found
            end;
        _ ->
            undefined
    end.

%% `absent`: no marker. `unreadable`: a marker names a root that cannot be
%% decoded as text, so the package walk (which would find the consumer's root
%% for a path dependency) must not run. Otherwise the root as a string: line 2
%% (absolute) when it still holds a package, else line 1 (relative to
%% `EbinDir`) when that holds one, else line 2. A copied (not moved) tree whose
%% original is still on disk therefore resolves into the original until the
%% dependency is rebuilt.
-spec read_marker(file:filename_all()) -> file:filename_all() | unreadable | absent.
read_marker(EbinDir) ->
    case file:read_file(filename:join(EbinDir, ".beamtalk-source-root")) of
        {ok, Bin} ->
            case unicode:characters_to_list(Bin) of
                Decoded when is_list(Decoded) ->
                    marker_root(EbinDir, [
                        beamtalk_native_text:to_native(unicode:characters_to_binary(string:trim(L)))
                     || L <- string:split(Decoded, "\n", all)
                    ]);
                _ ->
                    unreadable
            end;
        {error, _} ->
            absent
    end.

marker_root(EbinDir, Lines) ->
    case [L || L <- Lines, L =/= []] of
        [] ->
            absent;
        [Only] ->
            marker_candidate(EbinDir, Only);
        [Rel, Abs | _] ->
            %% The recorded absolute root wins while it still holds a package:
            %% a consumer moved next to a different same-named package must not
            %% resolve into it. After a move together the old root is gone and
            %% the relative line (from `code:which/1`'s directory) takes over.
            case exists(filename:join(Abs, "beamtalk.toml")) of
                true -> Abs;
                false -> marker_candidate_or(EbinDir, Rel, Abs)
            end
    end.

marker_candidate_or(EbinDir, Rel, Abs) ->
    Cand = marker_candidate(EbinDir, Rel),
    case exists(filename:join(Cand, "beamtalk.toml")) of
        true -> Cand;
        false -> Abs
    end.

%% A relative root is relative to the marker's directory.
marker_candidate(EbinDir, Root) ->
    case is_absolute(Root) of
        true -> Root;
        %% The writer relates canonical paths, so apply the line to the real
        %% ebin dir: through a symlinked `_build/` a lexical join lands elsewhere.
        false -> normalize(filename:absname(Root, real_dir(EbinDir)))
    end.

%% Collapse `.` and `..` segments lexically. The root (first element of the
%% split: `/` or a drive such as `C:/`) is never popped, on any platform.
normalize(Path) ->
    [Root | Segs] = filename:split(Path),
    filename:join([Root | lists:reverse(lists:foldl(fun norm_seg/2, [], Segs))]).

norm_seg(".", Acc) -> Acc;
norm_seg("..", [_ | Rest]) -> Rest;
norm_seg("..", []) -> [];
norm_seg(Seg, Acc) -> [Seg | Acc].

%% `Path` with every symlink resolved (`realpath`), like the canonical path the
%% marker's writer used. A path that does not exist is kept as written (links
%% below a missing segment cannot be read, so none is followed);
%% a symlink loop stops being followed after 40 hops.
-spec real_dir(file:filename_all()) -> file:filename_all().
real_dir(Path) ->
    [Root | Segs] = filename:split(absname(Path)),
    real_walk(Segs, Root, 0).

real_walk([], Acc, _Hops) ->
    Acc;
real_walk(["." | Rest], Acc, Hops) ->
    real_walk(Rest, Acc, Hops);
real_walk([".." | Rest], Acc, Hops) ->
    real_walk(Rest, filename:dirname(Acc), Hops);
real_walk([Seg | Rest], Acc, Hops) ->
    Next = filename:join(Acc, Seg),
    case file:read_link_all(Next) of
        {ok, Target} when Hops < 40 ->
            [R | S] = filename:split(filename:absname(Target, Acc)),
            real_walk(S ++ Rest, R, Hops + 1);
        _ ->
            real_walk(Rest, Next, Hops)
    end.

-spec workspace_root() -> file:filename_all() | undefined.
workspace_root() ->
    case application:get_env(beamtalk_runtime, workspace_project_root) of
        {ok, Root} when is_binary(Root) -> beamtalk_native_text:to_path(Root);
        {ok, Root} when is_list(Root) -> Root;
        _ -> undefined
    end.

-spec cwd_root() -> file:filename_all() | undefined.
cwd_root() ->
    case file:get_cwd() of
        {ok, Cwd} -> walk(Cwd);
        _ -> undefined
    end.

-spec walk(file:filename_all()) -> file:filename_all() | undefined.
walk(Dir) ->
    case exists(filename:join(Dir, "beamtalk.toml")) of
        true ->
            Dir;
        false ->
            Parent = filename:dirname(Dir),
            case Parent =:= Dir orelse is_repository_root(Dir) of
                true -> undefined;
                false -> walk(Parent)
            end
    end.

%% Whether `Dir` is the root of a git repository of its own: `.git` is a directory
%% (a clone), or a file that names a worktree's git directory (directly in a
%% `worktrees/`). A submodule's is below the `modules/` of the outer repository's.
%% A `.git` file that can't be read or understood still marks a repository.
-spec is_repository_root(file:filename_all()) -> boolean().
is_repository_root(Dir) ->
    case file:read_file(filename:join(Dir, ".git"), [raw]) of
        {ok, Content} ->
            case re:run(Content, "^\\s*gitdir:(.*\\S)", [{capture, all_but_first, binary}]) of
                {match, [GitDir]} ->
                    [_ | Outer] = lists:reverse(re:split(GitDir, "[/\\\\]")),
                    case Outer of
                        [<<"worktrees">> | _] -> true;
                        _ -> not lists:member(<<"modules">>, Outer)
                    end;
                nomatch ->
                    true
            end;
        {error, enoent} ->
            false;
        {error, enotdir} ->
            false;
        {error, _} ->
            true
    end.
