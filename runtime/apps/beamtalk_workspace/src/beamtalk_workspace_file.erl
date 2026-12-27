%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_file).

%%% **DDD Context:** Workspace Context

-moduledoc """
Small filesystem helpers shared by the workspace's file writers and path
checks (BT-4683).

  * `path_inside/2` and `relative_parts/2`: component-wise path containment
    (`"/a/bc"` is not inside `"/a/b"`), used wherever the workspace asks
    "is this file under that directory?".
  * `atomic_write/3` and `write_temp/2`: write through a temp file in the
    target's directory, then rename over the target. The temp name is unique
    per call (`erlang:unique_integer/1`), never a fixed `<file>.tmp`, so two
    writers aiming at the same path can never write into one shared temp file
    and rename each other's partial content into place. It also carries a
    `.bt-staging.` marker, so a sweep never mistakes another tool's
    `<file>.<digits>.tmp` in the user's source tree for one of ours.
  * `sweep_stale_temps/2` (one file's) and `sweep_stale_temps_in/2` (a whole
    directory's): delete `temp_path/1` leftovers of a crashed staged write
    once they are old enough that no live writer can own them. A fixed-name
    `<file>.tmp` left by a crash under a build from before BT-4683 is never
    swept: nothing reads it back, so it is harmless, and without the marker
    it cannot be told apart from another tool's file.

Durability (BT-5017): `write_temp/2` `fsync`s the staged bytes before
`atomic_write/3` renames them, so a power loss cannot leave the target
renamed over an empty file. The containing directory is not fsynced: OTP has
no portable directory sync, and the worst outcome of skipping it is that the
rename is lost and the previous, whole file is still there. That is the
intended durability level (BT-5136): every file this helper writes is
re-derivable from the in-memory ChangeLog and the source tree. This helper is
the one place the workspace syncs; its callers (flush, ChangeLog bodies,
`metadata.json`, native saves) add no sync of their own.

A leaf module: it calls only OTP and, on Windows, `beamtalk_file` to read a
broken link and `beamtalk_exec_port` to replace a file.
""".

-include_lib("kernel/include/file.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    path_inside/2,
    path_from/2,
    listed_path/2,
    same_file/2,
    same_dir/2,
    relative_parts/2,
    temp_path/1,
    write_temp/2, write_temp/3,
    write_temp_to/4,
    ensure_private_dir/1,
    staging_dir/1,
    is_staging_dir_name/1,
    atomic_write/3, atomic_write/4,
    sweep_stale_temps/1, sweep_stale_temps/2,
    sweep_stale_temps_in/1, sweep_stale_temps_in/2,
    sweep_stale_temps_tree/2,
    replace_file/2,
    sweep_stale_staging_dirs/1
]).

-ifdef(TEST).
-export([
    case_insensitive_fs/1,
    parts_inside/4,
    root_folds/2,
    replace_existing/2,
    replace_without_helper/3,
    windows_move_args/2,
    is_otp_swap_name/1,
    link_step/3,
    long_name/3,
    listed_name/3,
    same_entry/2
]).
-endif.

%% How old a `temp_path/1` leftover must be before a sweep deletes it. A live
%% writer renames its temp file within moments of writing it, so a file this
%% old can only be a crashed writer's. The one value every workspace sweep uses.
-define(STALE_TEMP_SECONDS, 3600).

%% Marks a `temp_path/1` name as the workspace's own. Sweeps delete only names
%% carrying it, never a bare `<file>.<digits>.tmp` some editor or other tool
%% left beside a source file.
-define(TEMP_MARKER, ".bt-staging.").

-doc """
True iff `Path` is `Root` itself or lies beneath it.

Compares `filename:split/1` components, so a sibling sharing a string prefix
(`"/proj-other"` against `"/proj"`) is not inside, and a trailing or doubled
separator on either side does not matter. Neither path is made absolute;
callers pass paths in the same form (normally both from
`filename:absname/1`).

A path with a `..` component is never inside (BT-5070): `filename:absname/1`
does not collapse it, so `/proj/src/../../x/Foo.bt` would otherwise pass a
component-prefix test. Symlinks are resolved on both sides before comparing
(each existing component is read with `file:read_link_all/1`), so a link
inside the root that points outside it is not inside either. A component that
does not exist yet is taken as written, so a file about to be created is
judged by its real parent.

A link to something that does not exist yet is judged by where it points, since
a write through it creates the file there. OTP cannot read such a link on
Windows (it opens the target), so `beamtalk-exec` reads it. If that fails, the
path is not inside: a link that cannot be read may lead anywhere (BT-6823).

The root's own name and the components below it compare case-insensitively
only when the directory holding the root ignores case (the Windows and macOS
default, or a casefolded Linux directory), which is probed by looking the
root up under a case-swapped name (BT-5727). A Windows directory marked
case-sensitive (`fsutil file setCaseSensitiveInfo`, as WSL does) is probed
the same way, so `proj` does not contain its sibling `PROJ` there (BT-5748).
On Windows a probe that cannot decide (the root does not exist yet, or its
parent cannot be listed) folds, as Windows does by default, and a decided
answer is remembered per root, since the probe lists the root's parent. On
Windows the drive and the components above the root's name always fold: a
link target comes back in the system's own spelling (`c:/Users/...`), which
need not match the case a caller used (BT-5122). Only the root's own
directory is probed: an ancestor of the root that is itself case-sensitive
is not seen, so a case-swapped spelling of it still counts as the same
directory.

A Windows 8.3 short name (`RUNNER~1`, as in the temporary directory of many
accounts) counts as the long name it stands for (BT-7024): Windows reports the
target of a link with long names.
""".
-spec path_inside(file:filename_all(), file:filename_all()) -> boolean().
path_inside(Root, Path) ->
    real_parts_inside(Root, Path) =/= false.

-doc """
`Path` written from `Root`, or `false` when it is not inside `Root` by the rule of
`path_inside/2`.

One file has more than one name when a directory above the project is a link: on macOS
the temporary directory is `/var/...`, and the working directory answers
`/private/var/...` for it. A path that starts with `Root` as written keeps its
components, so a link inside the project keeps its own name. Any other name of a file in
the project is replaced by the one that starts with `Root`.
""".
-spec path_from(file:filename(), file:filename()) -> {ok, file:filename()} | false.
path_from(Root, Path) ->
    case real_parts_inside(Root, Path) of
        false ->
            false;
        {ok, RealParts} ->
            Parts =
                case relative_parts(Root, Path) of
                    {ok, AsWritten} -> AsWritten;
                    false -> RealParts
                end,
            {ok, filename:join([Root | Parts])}
    end.

-doc """
`Path`, which is below `Root`, with each component below `Root` as its directory lists it.
A disk that ignores case has one file for `a.bt` and `A.bt`, and Windows one for a long
name and its short one (BT-7025). A component that isn't there stays as written, so ask
while the file exists.
""".
-spec listed_path(file:filename(), file:filename()) -> file:filename().
listed_path(Root, Path) ->
    case relative_parts(Root, Path) of
        {ok, Parts} ->
            lists:foldl(
                fun(Name, Dir) ->
                    Given = filename:join(Dir, Name),
                    case file:list_dir(Dir) of
                        {ok, Names} ->
                            Exists = fun() -> element(1, file:read_link_info(Given)) =:= ok end,
                            Listed = filename:join(Dir, listed_name(Name, Names, Exists)),
                            expand_short_name(os:type(), Dir, filename:basename(Listed), Listed);
                        {error, _} ->
                            Given
                    end
                end,
                Root,
                Parts
            );
        false ->
            Path
    end.

%% The one of `Names`, what a directory lists, that `Name` stands for. A name that isn't
%% listed but `Exists` is another spelling of one that is.
-spec listed_name(string(), [string()], fun(() -> boolean())) -> string().
listed_name(Name, Names, Exists) ->
    maybe
        false ?= lists:member(Name, Names),
        true ?= Exists(),
        {value, Listed} ?= lists:search(fun(N) -> same_spelling(N, Name) end, Names),
        Listed
    else
        _ -> Name
    end.

%% Whether a disk can take these for one name: macOS also ignores how an accented letter
%% is composed.
-spec same_spelling(string(), string()) -> boolean().
same_spelling(A, B) ->
    string:equal(A, B, true, nfc).

%% The components of `Path` below `Root` with every link followed, or `false` when it is
%% not inside.
-spec real_parts_inside(file:filename_all(), file:filename_all()) ->
    {ok, [file:filename()]} | false.
real_parts_inside(Root, Path) ->
    case {to_list(Root), to_list(Path)} of
        {{ok, R}, {ok, P}} ->
            case has_dotdot(R) orelse has_dotdot(P) of
                true ->
                    false;
                false ->
                    OsType = os:type(),
                    case {real_path(R), real_path(P)} of
                        {{ok, RealRoot}, {ok, RealPath}} ->
                            RootParts = filename:split(RealRoot),
                            PathParts = filename:split(RealPath),
                            Folds = root_folds(RealRoot, OsType),
                            case parts_inside(RootParts, PathParts, OsType, Folds) of
                                true -> {ok, lists:nthtail(length(RootParts), PathParts)};
                                false -> false
                            end;
                        _ ->
                            false
                    end
            end;
        _ ->
            %% Not valid unicode: cannot be judged, so not inside.
            false
    end.

-doc """
Whether `A` and `B` are names of one existing file, or `unknown` when that cannot be
told: a caller that would delete one of them must not then.

The inode and device decide. Windows answers no inode, and one file has many names there
(a link, a junction, another case, an 8.3 short name, a mapped drive). So a marker file
is put beside `A`: if it isn't seen beside `B`, these are two directories and two files.
In one directory, its listing says whether the two names are two entries.
""".
-spec same_file(file:filename_all(), file:filename_all()) -> boolean() | unknown.
same_file(A, B) ->
    case {to_list(A), to_list(B)} of
        {{ok, PathA}, {ok, PathB}} ->
            case {file:read_file_info(PathA), file:read_file_info(PathB)} of
                {{ok, #file_info{inode = 0}}, {ok, _}} -> same_entry(PathA, PathB);
                {{ok, _}, {ok, #file_info{inode = 0}}} -> same_entry(PathA, PathB);
                {{ok, InfoA}, {ok, InfoB}} -> same_inode(InfoA, InfoB);
                {{error, enoent}, _} -> false;
                {_, {error, enoent}} -> false;
                _ -> unknown
            end;
        _ ->
            unknown
    end.

-spec same_inode(file:file_info(), file:file_info()) -> boolean().
same_inode(A, B) ->
    A#file_info.inode =:= B#file_info.inode andalso
        A#file_info.major_device =:= B#file_info.major_device.

%% `same_file/2` of two existing files without inodes.
-spec same_entry(file:filename(), file:filename()) -> boolean() | unknown.
same_entry(A, B) ->
    Marker = temp_path(A),
    case file:write_file(Marker, <<>>, [exclusive]) of
        ok ->
            Seen = file:read_file_info(
                filename:join(filename:dirname(B), filename:basename(Marker))
            ),
            _ = file:delete(Marker),
            case Seen of
                {ok, _} ->
                    same_listed_name(filename:dirname(A), long_basename(A), long_basename(B));
                {error, enoent} ->
                    false;
                {error, _} ->
                    unknown
            end;
        {error, _} ->
            unknown
    end.

-spec long_basename(file:filename()) -> string().
long_basename(Path) ->
    filename:basename(
        expand_short_name(os:type(), filename:dirname(Path), filename:basename(Path), Path)
    ).

%% Two names of existing files in `Dir`: two files when the directory lists both.
-spec same_listed_name(file:filename(), string(), string()) -> boolean() | unknown.
same_listed_name(_Dir, Name, Name) ->
    true;
same_listed_name(Dir, A, B) ->
    case file:list_dir(Dir) of
        {ok, Names} ->
            case lists:member(A, Names) andalso lists:member(B, Names) of
                true -> false;
                false -> same_spelling(A, B) orelse unknown
            end;
        {error, _} ->
            unknown
    end.

-doc "Whether `A` and `B` are names of one directory, by the rule of `path_inside/2`.".
-spec same_dir(file:filename_all(), file:filename_all()) -> boolean().
same_dir(A, B) ->
    path_inside(A, B) andalso path_inside(B, A).

-doc """
`Path`'s components below `Root` (`[]` when `Path` is `Root` itself), or
`false` when `Path` is not inside `Root`. A purely lexical comparison like
`path_inside/2`'s, except that it never resolves symlinks; a `..` component in
either path gives `false`.
""".
-spec relative_parts(file:filename(), file:filename()) -> {ok, [file:filename()]} | false.
relative_parts(Root, Path) ->
    case has_dotdot(Root) orelse has_dotdot(Path) of
        true ->
            false;
        false ->
            RootParts = filename:split(Root),
            PathParts = filename:split(Path),
            case lists:prefix(RootParts, PathParts) of
                true -> {ok, lists:nthtail(length(RootParts), PathParts)};
                false -> false
            end
    end.

-spec has_dotdot(file:filename_all()) -> boolean().
has_dotdot(Path) ->
    Parts = filename:split(Path),
    lists:member("..", Parts) orelse lists:member(<<"..">>, Parts).

-spec to_list(file:filename_all()) -> {ok, string()} | error.
to_list(Path) when is_list(Path) ->
    {ok, Path};
to_list(Path) ->
    case beamtalk_primitive:is_utf8(Path) of
        true -> {ok, beamtalk_native_text:to_native(Path)};
        false -> error
    end.

%% Symlink links followed before giving up and taking the rest as written.
-define(MAX_LINK_HOPS, 40).

%% `Path` with every existing symlink component replaced by its target, or
%% `error` when one of them cannot be read.
-spec real_path(file:filename()) -> {ok, file:filename()} | error.
real_path(Path) ->
    real_path(filename:split(Path), "", 0).

-spec real_path([file:filename()], string(), non_neg_integer()) ->
    {ok, file:filename()} | error.
real_path([], Acc, _Hops) ->
    {ok, Acc};
real_path(Rest, Acc, Hops) when Hops > ?MAX_LINK_HOPS ->
    {ok, filename:join([Acc | Rest])};
real_path(["." | Rest], Acc, Hops) ->
    real_path(Rest, Acc, Hops);
real_path([".." | Rest], Acc, Hops) ->
    %% Only reachable from a link target; Acc is already a real path.
    real_path(Rest, filename:dirname(Acc), Hops);
real_path([C | Rest], Acc, Hops) ->
    Cur =
        case Acc of
            "" -> C;
            _ -> filename:join(Acc, C)
        end,
    case link_step(os:type(), Cur, file:read_link_all(Cur)) of
        {link, Target} ->
            Abs = filename:absname(Target, filename:dirname(Cur)),
            real_path(filename:split(Abs) ++ Rest, "", Hops + 1);
        not_a_link ->
            real_path(Rest, expand_short_name(os:type(), Acc, C, Cur), Hops);
        unreadable ->
            error
    end.

%% `Cur`, which is `Name` in `Dir`, with an 8.3 short name replaced by the long one
%% (BT-7024). `file:altname/1` answers the short name of a file, so the file it belongs
%% to is looked for in the directory.
-spec expand_short_name({atom(), atom()}, string(), file:filename(), file:filename()) ->
    file:filename().
expand_short_name({win32, _}, Dir, Name, Cur) when Dir =/= "" ->
    case lists:member($~, Name) andalso file:list_dir(Dir) of
        {ok, Names} ->
            ShortOf = fun(Entry) -> file:altname(filename:join(Dir, Entry)) end,
            filename:join(Dir, long_name(Name, Names, ShortOf));
        _ ->
            Cur
    end;
expand_short_name(_OsType, _Dir, _Name, Cur) ->
    Cur.

%% The one of `Names` that `Name` stands for: itself, or the one with that short name.
-spec long_name(string(), [string()], fun((string()) -> {ok, file:filename_all()} | {error, term()})) ->
    string().
long_name(Name, Names, ShortOf) ->
    Fold = fun string:casefold/1,
    Wanted = Fold(Name),
    case lists:any(fun(Entry) -> Fold(Entry) =:= Wanted end, Names) of
        true ->
            Name;
        false ->
            Long = lists:search(
                fun(Entry) ->
                    case ShortOf(Entry) of
                        {ok, Short} -> Fold(Short) =:= Wanted;
                        _ -> false
                    end
                end,
                Names
            ),
            case Long of
                {value, Entry} -> Entry;
                false -> Name
            end
    end.

%% What `Path` is, from the answer of `file:read_link_all/1` for it. On Windows
%% that opens what a link points at: `einval` is a path that is no link, and any
%% other error on a path that exists is a link that leads nowhere (BT-6823).
-spec link_step(
    {atom(), atom()}, file:filename(), {ok, file:filename_all()} | {error, file:posix() | badarg}
) -> {link, file:filename_all()} | not_a_link | unreadable.
link_step(_OsType, _Path, {ok, Target}) ->
    {link, Target};
link_step({win32, _}, Path, {error, Reason}) when Reason =/= einval ->
    case file:read_link_info(Path) of
        {ok, _} ->
            case beamtalk_file:stored_link_target(beamtalk_native_text:from_native(Path)) of
                {ok, Target} -> {link, beamtalk_native_text:to_native(Target)};
                {error, _} -> unreadable
            end;
        {error, _} ->
            not_a_link
    end;
link_step(_OsType, _Path, {error, _}) ->
    not_a_link.

%% `Parts` case-folded when `Fold`, else as written (BT-5122, BT-5727).
-spec fold_components([file:filename()], boolean()) -> [file:filename()].
fold_components(Parts, true) ->
    [string:casefold(C) || C <- Parts];
fold_components(Parts, false) ->
    Parts.

%% Whether `PathParts` starts with `RootParts`, as `path_inside/2` compares
%% them on `OsType`. `Insensitive` is the root's probe (`case_insensitive_fs/1`)
%% and decides whether the root's own name and everything below it fold. On
%% Windows the components above the root's name (the drive, `Users`, ...) fold
%% regardless, because `file:read_link_all/1` reports them in the system's own
%% spelling; a drive root alone (`c:/`) is all drive and always folds (BT-5748).
-spec parts_inside([file:filename()], [file:filename()], {atom(), atom()}, boolean()) ->
    boolean().
parts_inside(RootParts, PathParts, OsType, Insensitive) ->
    Always = always_folded(length(RootParts), OsType),
    lists:prefix(
        fold_split(RootParts, Always, Insensitive),
        fold_split(PathParts, Always, Insensitive)
    ).

%% How many leading components fold whatever the probe says.
-spec always_folded(non_neg_integer(), {atom(), atom()}) -> non_neg_integer().
always_folded(N, {win32, _}) -> max(N - 1, 1);
always_folded(_N, _OsType) -> 0.

%% `Parts` with its first `Always` components case-folded and the rest folded
%% only when `Insensitive`.
-spec fold_split([file:filename()], non_neg_integer(), boolean()) -> [file:filename()].
fold_split(Parts, Always, Insensitive) ->
    {Head, Tail} = lists:split(min(Always, length(Parts)), Parts),
    [string:casefold(C) || C <- Head] ++ fold_components(Tail, Insensitive).

%% Whether the root's own name and the components below it fold (BT-5748).
%% Elsewhere a probe that cannot decide reads as case-sensitive, which can
%% only make `path_inside/2` stricter. On Windows it folds, as Windows does by
%% default: refusing a project's own files there is the BT-5122 bug. Windows
%% probes list the root's parent, so a decided answer is kept per root
%% (`persistent_term`, written once per root a workspace checks).
-spec root_folds(file:filename(), {atom(), atom()}) -> boolean().
root_folds(RealRoot, {win32, _}) ->
    CacheKey = {?MODULE, case_probe, RealRoot},
    case persistent_term:get(CacheKey, undefined) of
        undefined ->
            case probe_case(RealRoot) of
                unknown ->
                    true;
                Answer ->
                    persistent_term:put(CacheKey, Answer),
                    Answer =:= insensitive
            end;
        Answer ->
            Answer =:= insensitive
    end;
root_folds(RealRoot, _OsType) ->
    case_insensitive_fs(RealRoot).

%% True when `Dir` (an existing, symlink-free path) is known to sit in a
%% case-insensitive directory (`probe_case/1`); an undecided probe reads as
%% case-sensitive.
-spec case_insensitive_fs(file:filename()) -> boolean().
case_insensitive_fs(Dir) ->
    probe_case(Dir) =:= insensitive.

%% Whether the directory holding `Dir` ignores case: the same directory is
%% found under its last component's case-swapped spelling (`insensitive`), or
%% that spelling is absent or another directory (`sensitive`). `unknown` when
%% it cannot be told: a name with no cased letter, `Dir` itself cannot be
%% read, or the swapped spelling fails other than as absent.
%%
%% "The same directory" is the same inode where the file system has one. Windows
%% reports inode 0 for every file (BT-5746), so there both spellings resolving is
%% the same directory unless the parent lists each spelling as an entry of its
%% own, which only a case-sensitive directory can hold.
-spec probe_case(file:filename()) -> insensitive | sensitive | unknown.
probe_case(Dir) ->
    Base = unicode:characters_to_list(filename:basename(Dir)),
    Swapped = [swap_case(C) || C <- Base],
    case Swapped =:= Base of
        true ->
            unknown;
        false ->
            Parent = filename:dirname(Dir),
            Other = filename:join(Parent, Swapped),
            case {file:read_file_info(Dir), file:read_file_info(Other)} of
                {{ok, #file_info{inode = 0}}, {ok, #file_info{inode = 0}}} ->
                    listed_case(Parent, Base, Swapped);
                {{ok, A}, {ok, B}} ->
                    case same_inode(A, B) of
                        true -> insensitive;
                        false -> sensitive
                    end;
                {{ok, _}, {error, enoent}} ->
                    sensitive;
                _ ->
                    unknown
            end
    end.

%% `sensitive` when `Parent` lists both `Name` and `Swapped` as entries of
%% their own, `insensitive` when it lists only one, `unknown` when it cannot be
%% listed.
-spec listed_case(file:filename(), string(), string()) -> insensitive | sensitive | unknown.
listed_case(Parent, Name, Swapped) ->
    case file:list_dir(Parent) of
        {ok, Names} ->
            case lists:member(Name, Names) andalso lists:member(Swapped, Names) of
                true -> sensitive;
                false -> insensitive
            end;
        {error, _} ->
            unknown
    end.

-spec swap_case(char()) -> char().
swap_case(C) ->
    case string:uppercase([C]) of
        [C] ->
            case string:lowercase([C]) of
                [L] -> L;
                _ -> C
            end;
        [U] ->
            U;
        _ ->
            C
    end.

-doc """
A fresh temp path next to `Path`: `<Path>.bt-staging.<unique>.tmp`. Unique per
call, so concurrent writers to the same `Path` never share a temp file, and
unpredictable (random suffix), so another local user cannot pre-create the
name. `write_temp/2` also creates it exclusively.
""".
-spec temp_path(string()) -> string().
temp_path(Path) ->
    Rand = binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(8), lowercase)),
    Path ++ ?TEMP_MARKER ++ integer_to_list(erlang:unique_integer([positive])) ++ "." ++ Rand ++
        ".tmp".

-doc """
A fresh scratch directory path next to `Path`: `<dirname>/.bt-staging.<unique>`.
For a caller that must hand a tool a file with the real name (`erlc` wants the
module's own `<module>.erl`) without ever putting a second copy where the
build looks for sources. It is not created. `is_staging_dir_name/1` recognises
the name so source scanners can skip a leftover one.
""".
-spec staging_dir(string()) -> string().
staging_dir(Path) ->
    filename:join(
        filename:dirname(Path),
        ?TEMP_MARKER ++ integer_to_list(erlang:unique_integer([positive]))
    ).

-doc "True for a directory name `staging_dir/1` produced.".
-spec is_staging_dir_name(file:filename()) -> boolean().
is_staging_dir_name(Name) ->
    lists:prefix(?TEMP_MARKER, Name).

-doc """
Write `Data` to a fresh `temp_path/1` next to `Path` and return the temp
path, for a caller that renames it into place later (a staged two-phase
commit such as `beamtalk_workspace_flush`). On a write failure the partial
temp file is deleted.
""".
-spec write_temp(string(), iodata()) -> {ok, string()} | {error, {write, term()}}.
write_temp(Path, Data) ->
    write_temp(Path, Data, #{}).

-doc """
`write_temp/2` with options. `#{private => true}` makes the temp file 0600
(workspace state such as the port file and `metadata.json`); otherwise the
temp file takes the mode of an existing `Path`, or the default umask for a new
one, so staging a user's source file never changes its permissions.
""".
-spec write_temp(string(), iodata(), #{private => boolean()}) ->
    {ok, string()} | {error, {write, term()}}.
write_temp(Path, Data, Opts) ->
    write_temp_to(temp_path(Path), Path, Data, Opts).

-doc """
`write_temp/3` into a `temp_path/1` name the caller already chose, for a
caller that must record the name before the file exists
(`beamtalk_workspace_staging:stage/2`).
""".
-spec write_temp_to(string(), string(), iodata(), #{private => boolean()}) ->
    {ok, string()} | {error, {write, term()}}.
write_temp_to(Tmp, Path, Data, Opts) ->
    Private = maps:get(private, Opts, false),
    case write_synced(Tmp, Data, Private) of
        ok ->
            case Private of
                true -> ok;
                false -> keep_mode(Path, Tmp)
            end,
            {ok, Tmp};
        {error, Reason} ->
            _ = file:delete(Tmp),
            {error, {write, Reason}}
    end.

%% Write `Data` to `Tmp` and `fsync` it before closing (BT-5017). A rename is
%% atomic with respect to other processes, but not durable on its own: after a
%% power loss the new name can point at a file whose data never reached disk,
%% i.e. an empty `metadata.json` or source body. Syncing the temp file first
%% closes that. The directory entry itself is not synced; see the moduledoc.
-spec write_synced(string(), iodata(), boolean()) -> ok | {error, term()}.
write_synced(Tmp, Data, Private) ->
    %% `exclusive`: never open (or follow a symlink at) a name someone else
    %% pre-created. The mode is tightened to 0600 before any data is written.
    case file:open(Tmp, [write, binary, raw, exclusive]) of
        {ok, Fd} ->
            Result =
                case private_mode(Tmp, Private) of
                    ok ->
                        case file:write(Fd, Data) of
                            ok -> file:sync(Fd);
                            {error, _} = Err -> Err
                        end;
                    {error, _} = ModeErr ->
                        ModeErr
                end,
            case {Result, file:close(Fd)} of
                {ok, ok} -> ok;
                {ok, {error, _} = CloseErr} -> CloseErr;
                {{error, _} = WriteErr, _} -> WriteErr
            end;
        {error, _} = OpenErr ->
            OpenErr
    end.

-doc """
Atomically replace `Path` with `Data`: write a `write_temp/2` temp file, then
`file:rename/2` it over `Path` (atomic on POSIX), so a reader never sees a
half-written file. The temp file is deleted on any failure.

`ExpectedCurrent`, when not `undefined`, is byte-compared against `Path`'s
current contents just before the rename. A mismatch aborts with
`{error, {recheck, changed_on_disk}}` and writes nothing, which closes the
window between a caller's own earlier read and this rename.

Errors are tagged with the step that failed: `{write, Reason}`,
`{recheck, Reason}` or `{rename, Reason}`.
""".
-spec atomic_write(string(), iodata(), binary() | undefined) ->
    ok | {error, {write | recheck | rename, term()}}.
atomic_write(Path, Data, ExpectedCurrent) ->
    atomic_write(Path, Data, ExpectedCurrent, #{}).

-doc "`atomic_write/3` with `write_temp/3` options (`private => true` for state files).".
-spec atomic_write(string(), iodata(), binary() | undefined, #{private => boolean()}) ->
    ok | {error, {write | recheck | rename, term()}}.
atomic_write(Path, Data, ExpectedCurrent, Opts) ->
    case write_temp(Path, Data, Opts) of
        {ok, Tmp} ->
            case recheck_unchanged(Path, ExpectedCurrent) of
                ok ->
                    %% A rewrite keeps the target's mode, except a private
                    %% write, which always lands 0600: it tightens an existing
                    %% group/world-readable `metadata.json` (BT-5174).
                    case maps:get(private, Opts, false) of
                        true -> ok;
                        false -> keep_mode(Path, Tmp)
                    end,
                    case replace_file(Tmp, Path) of
                        ok ->
                            ok;
                        {error, RenameReason} ->
                            _ = file:delete(Tmp),
                            {error, {rename, RenameReason}}
                    end;
                {error, RecheckReason} ->
                    _ = file:delete(Tmp),
                    {error, {recheck, RecheckReason}}
            end;
        {error, _} = WriteErr ->
            WriteErr
    end.

%% Windows (BT-5258): there are no POSIX mode bits, so `change_mode/2` only
%% toggles the read-only attribute and does NOT make the file private. This
%% module adds no ACL of its own: privacy there ASSUMES the parent directory
%% inherits an owner-only ACL, as the per-user profile location does. A
%% workspace under a shared path (a drive root, a shared folder) is not
%% protected. Exclusive create and atomic rename behave the same on Windows.
-spec private_mode(string(), boolean()) -> ok | {error, term()}.
private_mode(Tmp, true) -> file:change_mode(Tmp, 8#600);
private_mode(_Tmp, false) -> ok.

%% Rewriting an existing file keeps its mode (a 0600 `metadata.json` stays
%% 0600, a file the user made group-readable stays so); a new file keeps the
%% temp file's 0600. Best effort: a failure leaves the private mode.
-spec keep_mode(string(), string()) -> ok.
keep_mode(Path, Tmp) ->
    case file:read_file_info(Path) of
        {ok, #file_info{mode = Mode}} ->
            _ = file:change_mode(Tmp, Mode band 8#7777),
            ok;
        {error, _} ->
            ok
    end.

-doc """
Create `Dir` (and any missing parents) and make `Dir` itself mode 0700, so a
workspace's state files are not listable by other local users even when the
node, not the CLI, creates the directory first (BT-5135).
""".
%% Windows (BT-5258): `change_mode/2` is effectively a no-op for 0700; privacy
%% comes from the inherited per-user ACL of the parent directory (see
%% `private_mode/2`).
-spec ensure_private_dir(string()) -> ok | {error, term()}.
ensure_private_dir(Dir) ->
    case filelib:ensure_dir(filename:join(Dir, "x")) of
        ok ->
            case file:change_mode(Dir, 8#700) of
                ok -> ok;
                {error, _} = Err -> Err
            end;
        {error, _} = Err ->
            Err
    end.

%% `ok` when `ExpectedCurrent` is `undefined` (no recheck requested) or
%% byte-matches `Path`'s current contents; `{error, changed_on_disk}` on a
%% mismatch (a concurrent writer landed since the caller's own read);
%% `{error, Reason}` if `Path` can no longer be read at all.
-spec recheck_unchanged(string(), binary() | undefined) -> ok | {error, term()}.
recheck_unchanged(_Path, undefined) ->
    ok;
recheck_unchanged(Path, ExpectedCurrent) ->
    case file:read_file(Path) of
        {ok, ExpectedCurrent} -> ok;
        {ok, _Other} -> {error, changed_on_disk};
        {error, Reason} -> {error, Reason}
    end.

-doc """
Delete stale `temp_path/1` leftovers next to `Path`: siblings named
`<basename>.bt-staging.<digits>[.<hex>].tmp` whose last modification is more than `MaxAgeSeconds`
ago. Returns the paths it deleted.

A staged writer (flush Phase A then Phase B) that crashes between its two
phases leaves its unique temp file behind, and nothing else ever reads or
overwrites it. Only age tells a crashed writer's file from a live one's: a
live writer renames its temp file within moments, so anything older than
`MaxAgeSeconds` is abandoned. A fresh temp file is never touched, so this is
safe to run while another writer is staging the same `Path`. Best effort:
files that cannot be inspected or deleted are skipped.
""".
-spec sweep_stale_temps(string(), non_neg_integer()) -> [string()].
sweep_stale_temps(Path, MaxAgeSeconds) ->
    Prefix = filename:basename(Path) ++ ?TEMP_MARKER,
    sweep(filename:dirname(Path), fun(Name) -> is_temp_name(Prefix, Name) end, MaxAgeSeconds).

-doc """
Delete every stale `temp_path/1` leftover directly in `Dir`: any
`<name>.bt-staging.<digits>.tmp` whose last modification is more than `MaxAgeSeconds`
ago, whatever file it was staging. Returns the paths it deleted.

For a writer that does not sweep per file, such as the ChangeLog at startup.
The same age rule as `sweep_stale_temps/2` keeps it safe while other writers
are staging files in `Dir`.
""".
-spec sweep_stale_temps_in(file:filename(), non_neg_integer()) -> [string()].
sweep_stale_temps_in(Dir, MaxAgeSeconds) ->
    sweep(Dir, fun is_any_temp_name/1, MaxAgeSeconds).

-doc """
`sweep_stale_temps_in/2` over `Dir` and every directory beneath it (symlinked
directories are not followed). For a workspace that has just started: no flush
of this node can own a file older than `MaxAgeSeconds`, so what is left is a
killed writer's (BT-6379).

It also looks at OTP's Windows rename scratch files (`is_otp_swap_name/1`),
which older versions left in source trees. Such a file is the previous text of
a source file, and its only copy when the writer was killed before the new file
was in place. So it is deleted only when it is empty or a file beside it has the
same bytes. Answers the deleted files and the scratch files that were kept.
""".
-spec sweep_stale_temps_tree(file:filename(), non_neg_integer()) ->
    {Deleted :: [string()], Kept :: [string()]}.
sweep_stale_temps_tree(Dir, MaxAgeSeconds) ->
    Names =
        case file:list_dir(Dir) of
            {ok, Ns} -> Ns;
            {error, _} -> []
        end,
    Temps = sweep(Dir, fun is_any_temp_name/1, MaxAgeSeconds),
    Now = erlang:system_time(second),
    {Spare, Unique} = lists:partition(
        fun(Swap) -> is_spare_copy(Swap, Dir, Names) end,
        [
            Swap
         || Name <- Names,
            is_otp_swap_name(Name),
            Swap <- [filename:join(Dir, Name)],
            older_than(Swap, Now, MaxAgeSeconds)
        ]
    ),
    Deleted = [Swap || Swap <- Spare, file:delete(Swap) =:= ok],
    Below = [
        sweep_stale_temps_tree(Sub, MaxAgeSeconds)
     || Name <- Names,
        Sub <- [filename:join(Dir, Name)],
        {ok, #file_info{type = directory}} <- [file:read_link_info(Sub)]
    ],
    {DeletedBelow, KeptBelow} = lists:unzip(Below),
    {lists:append([Temps, Deleted | DeletedBelow]), lists:append([Unique | KeptBelow])}.

%% Nothing is lost with `Swap`: it is empty, or one of the files `Names` in its
%% directory, not itself a scratch file, has the same bytes. A file that cannot
%% be read is no copy.
-spec is_spare_copy(string(), string(), [string()]) -> boolean().
is_spare_copy(Swap, Dir, Names) ->
    case file:read_file(Swap) of
        {ok, <<>>} ->
            true;
        {ok, Text} ->
            Size = byte_size(Text),
            lists:any(
                fun(Name) ->
                    File = filename:join(Dir, Name),
                    (not is_otp_swap_name(Name)) andalso
                        (not is_any_temp_name(Name)) andalso
                        filelib:is_regular(File) andalso
                        filelib:file_size(File) =:= Size andalso
                        file:read_file(File) =:= {ok, Text}
                end,
                Names
            );
        {error, _} ->
            false
    end.

%% `erl-<hex pid>-<hex counter>.tmp`: exactly what OTP's Windows
%% `efile_rename` names the scratch file it moves a destination to (BT-6379).
-spec is_otp_swap_name(string()) -> boolean().
is_otp_swap_name("erl-" ++ Rest) ->
    case lists:reverse(Rest) of
        "pmt." ++ RevCore ->
            case string:split(lists:reverse(RevCore), "-") of
                [Pid, Counter] -> all_hex(Pid) andalso all_hex(Counter);
                _ -> false
            end;
        _ ->
            false
    end;
is_otp_swap_name(_) ->
    false.

-doc """
Rename `Tmp` over `Path`, so that a hard kill never leaves a scratch file
beside `Path` (BT-6379).

On POSIX and for a `Path` that does not exist yet this is `file:rename/2`. On
Windows, OTP's `file:rename/2` over an existing file does not replace it: its
`efile_rename` (`erts/emulator/nifs/win32/win_prim_file.c`) moves the old file
to `erl-<pid>-<n>.tmp` in the destination's directory, moves the new one in,
then deletes the scratch file. A process killed in between (Windows has no
SIGTERM: the kill is `TerminateProcess`) leaves that file in `src/`, and for a
moment there is no `Path`. So the `beamtalk-exec` helper replaces the file in
one step there (`beamtalk_exec_port:replace_file/2`).

Without that helper, or with one too old to do this, `cmd.exe`'s `move /Y`
replaces the file where it can (`windows_move_args/2`), and `file:rename/2` is
the last way, with a warning in the log. An error of the helper is the answer:
no other way is tried after it.
""".
-spec replace_file(string(), string()) -> ok | {error, term()}.
replace_file(Tmp, Path) ->
    case os:type() of
        {win32, _} ->
            case filelib:is_regular(Path) of
                true -> replace_existing(Tmp, Path);
                false -> file:rename(Tmp, Path)
            end;
        _ ->
            file:rename(Tmp, Path)
    end.

-spec replace_existing(string(), string()) -> ok | {error, term()}.
replace_existing(Tmp, Path) ->
    From = beamtalk_native_text:from_native(Tmp),
    To = beamtalk_native_text:from_native(Path),
    case beamtalk_exec_port:replace_file(From, To) of
        {error, {no_helper, Reason}} ->
            replace_without_helper(Tmp, Path, Reason);
        Result ->
            Result
    end.

-spec replace_without_helper(string(), string(), binary()) -> ok | {error, term()}.
replace_without_helper(Tmp, Path, Reason) ->
    Moved =
        case windows_move_args(Tmp, Path) of
            {ok, Args} -> run_cmd(Args);
            unsafe -> error
        end,
    case Moved of
        ok ->
            ok;
        error ->
            ?LOG_WARNING("Replacing a file with OTP's rename, which is not one step on Windows", #{
                file => beamtalk_native_text:from_native(Path),
                no_helper => Reason,
                domain => [beamtalk, runtime]
            }),
            file:rename(Tmp, Path)
    end.

%% The arguments of `cmd.exe` for `move /Y Tmp Path`, or `unsafe` when a path
%% holds a character `cmd.exe` would expand or treat as syntax, or a non-ASCII
%% one (the code page decides how it reads those), or when the two are on
%% different drives, where `move` copies. The paths need `\\`: `move` does not
%% find a file whose path has `/` (BT-6379).
-spec windows_move_args(string(), string()) -> {ok, [string()]} | unsafe.
windows_move_args(Tmp, Path) ->
    Bad = "%^&|<>!\"",
    Safe = fun(P) ->
        lists:all(fun(C) -> C >= 32 andalso C < 127 andalso not lists:member(C, Bad) end, P)
    end,
    Drive = fun(P) -> string:lowercase(hd(filename:split(filename:absname(P)))) end,
    case Safe(Tmp) andalso Safe(Path) andalso Drive(Tmp) =:= Drive(Path) of
        true -> {ok, ["/D", "/C", "move", "/Y", backslashes(Tmp), backslashes(Path)]};
        false -> unsafe
    end.

%% `filename:nativename/1`, whatever the platform.
-spec backslashes(string()) -> string().
backslashes(Path) ->
    [
        case C of
            $/ -> $\\;
            _ -> C
        end
     || C <- Path
    ].

-spec run_cmd([string()]) -> ok | error.
run_cmd(Args) ->
    case os:getenv("ComSpec") of
        false ->
            error;
        Cmd ->
            try
                Port = erlang:open_port(
                    {spawn_executable, Cmd},
                    [{args, Args}, exit_status, hide, stderr_to_stdout, binary]
                ),
                await_exit(Port)
            catch
                error:_ -> error
            end
    end.

-spec await_exit(port()) -> ok | error.
await_exit(Port) ->
    Result = await_exit_loop(Port),
    drain_port(Port),
    Result.

-spec await_exit_loop(port()) -> ok | error.
await_exit_loop(Port) ->
    receive
        {Port, {exit_status, 0}} -> ok;
        {Port, {exit_status, _}} -> error;
        {Port, {data, _}} -> await_exit_loop(Port)
    after 10000 ->
        close_port(Port),
        error
    end.

%% Best effort: remove what the port already sent from the caller's mailbox, so
%% a caller that traps exits (a gen_server) is unlikely to see a late
%% `{'EXIT', Port, _}` in `handle_info`. A port signal still in flight can land
%% after this; such a caller ignores `'EXIT'` of ports it does not own.
-spec close_port(port()) -> ok.
close_port(Port) ->
    try erlang:port_close(Port) of
        true -> ok
    catch
        error:badarg -> ok
    end.

-spec drain_port(port()) -> ok.
drain_port(Port) ->
    receive
        {Port, _} -> drain_port(Port);
        {'EXIT', Port, _} -> drain_port(Port)
    after 0 -> ok
    end.

-spec sweep(file:filename(), fun((string()) -> boolean()), non_neg_integer()) -> [string()].
sweep(Dir, IsTemp, MaxAgeSeconds) ->
    Now = erlang:system_time(second),
    Names =
        case file:list_dir(Dir) of
            {ok, Ns} -> Ns;
            {error, _} -> []
        end,
    lists:filtermap(
        fun(Name) ->
            Candidate = filename:join(Dir, Name),
            case IsTemp(Name) andalso older_than(Candidate, Now, MaxAgeSeconds) of
                true -> file:delete(Candidate) =:= ok andalso {true, Candidate};
                false -> false
            end
        end,
        Names
    ).

%% `Name` is `<base>.bt-staging.<digits>.tmp` for some non-empty `<base>`.
-spec is_any_temp_name(string()) -> boolean().
is_any_temp_name(Name) ->
    case string:split(Name, ?TEMP_MARKER, trailing) of
        [Base, _Rest] when Base =/= [] -> is_temp_name(Base ++ ?TEMP_MARKER, Name);
        _ -> false
    end.

%% `Name` is `Prefix ++ Digits ++ ".tmp"` with at least one digit: exactly
%% what `temp_path/1` produces for the file `Prefix` was built from.
-spec is_temp_name(string(), string()) -> boolean().
is_temp_name(Prefix, Name) ->
    case lists:prefix(Prefix, Name) of
        true ->
            %% Match ".tmp" on what follows the prefix, so the prefix's own
            %% trailing "." can never double as the start of ".tmp".
            Rest = lists:nthtail(length(Prefix), Name),
            case lists:reverse(Rest) of
                "pmt." ++ RevCore when RevCore =/= [] ->
                    %% `<digits>` (older builds) or `<digits>.<hex>` (random
                    %% suffix, BT-5135).
                    case string:split(lists:reverse(RevCore), ".") of
                        [Digits] -> all_digits(Digits);
                        [Digits, Hex] -> all_digits(Digits) andalso all_hex(Hex);
                        _ -> false
                    end;
                _ ->
                    false
            end;
        false ->
            false
    end.

-spec all_digits(string()) -> boolean().
all_digits(S) -> S =/= [] andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, S).

-spec all_hex(string()) -> boolean().
all_hex(S) ->
    S =/= [] andalso
        lists:all(
            fun(C) -> (C >= $0 andalso C =< $9) orelse (C >= $a andalso C =< $f) end,
            S
        ).

-spec older_than(string(), integer(), non_neg_integer()) -> boolean().
older_than(File, Now, MaxAgeSeconds) ->
    case file:read_file_info(File, [{time, posix}]) of
        {ok, #file_info{type = regular, mtime = MTime}} -> Now - MTime > MaxAgeSeconds;
        _ -> false
    end.

-doc "`sweep_stale_temps/2` with the workspace's one staleness threshold (an hour).".
-spec sweep_stale_temps(string()) -> [string()].
sweep_stale_temps(Path) ->
    sweep_stale_temps(Path, ?STALE_TEMP_SECONDS).

-doc """
Delete every `.bt-staging.<digits>` scratch directory (`staging_dir/1`) directly
in `Dir` whose last modification is more than the workspace's staleness
threshold (an hour) ago, and return the paths it deleted (BT-5084). A writer that
crashed between creating its directory and removing it leaves the directory
behind and nothing else ever reads it; a fresh directory (a live writer's) is
never touched.
""".
-spec sweep_stale_staging_dirs(file:filename()) -> [string()].
sweep_stale_staging_dirs(Dir) ->
    Now = erlang:system_time(second),
    Names =
        case file:list_dir(Dir) of
            {ok, Ns} -> Ns;
            {error, _} -> []
        end,
    lists:filtermap(
        fun(Name) ->
            Candidate = filename:join(Dir, Name),
            case is_staging_dir_name(Name) andalso stale_dir(Candidate, Now) of
                true -> beamtalk_file_tree:delete(Candidate) =:= ok andalso {true, Candidate};
                false -> false
            end
        end,
        Names
    ).

-spec stale_dir(string(), integer()) -> boolean().
stale_dir(Dir, Now) ->
    case file:read_file_info(Dir, [{time, posix}]) of
        {ok, #file_info{type = directory, mtime = MTime}} -> Now - MTime > ?STALE_TEMP_SECONDS;
        _ -> false
    end.

-doc "`sweep_stale_temps_in/2` with the workspace's one staleness threshold (an hour).".
-spec sweep_stale_temps_in(file:filename()) -> [string()].
sweep_stale_temps_in(Dir) ->
    sweep_stale_temps_in(Dir, ?STALE_TEMP_SECONDS).
