%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_project_files).

%%% **DDD Context:** Workspace Context

-moduledoc """
File-level helpers for load-project: finding `.bt`/`.erl` files under a project, scanning a `.bt` file's class declarations and native references with the compiler port, and reading file mtimes.

Split out of `beamtalk_workspace_project_sync` (BT-5048) as the leaf below `beamtalk_workspace_native_build` and `beamtalk_workspace_project_sync`.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    scan/2,
    scan_tests/1,
    erl_modules/3,
    find_bt_files/1,
    find_erl_files/2,
    scan_bt_file/1,
    scan_bt_source/2,
    extract_bt_class_infos/1,
    get_file_mtime/1,
    file_stamp/1,
    read_stamped/2,
    is_current/2,
    is_current/3,
    settled_stamp/1
]).

%% A file can change again within the second that its time tells (BT-6964).
-define(RECENT_SECONDS, 2).

-doc """
Which version of a file was loaded: its modification time, with a hash of the content
while the file can still change without another time.
""".
-type file_stamp() :: calendar:datetime() | {recent, calendar:datetime(), binary()}.
-export_type([file_stamp/0]).

%% A file as `scan/2` finds it: its modification time, and whether its name is a link.
-type found_file() :: #{path := string(), mtime := calendar:datetime(), is_link := boolean()}.
-export_type([found_file/0]).

-doc """
The files below `Dir` whose names end in `Extension`, and the `.bt` and `.erl` files there
that can't be used because their names, or their folders' names, are not valid UTF-8
(BT-6867). Links are followed. A `Dir` that is not there has no files.

Asks the file system once for each folder and each entry, twice for a link, and not through
the node's file server (BT-7291). A caller that needs the time of a file, or whether it is a
link, takes it from here.
""".
-spec scan(string(), string()) -> #{files := [found_file()], left_out := [binary()]}.
scan(Dir, Extension) ->
    DirBin = beamtalk_native_text:from_native(Dir),
    {Files, LeftOut} =
        case beamtalk_primitive:is_utf8(DirBin) of
            true -> scan_dir(Dir, Extension, {[], []});
            false -> {[], left_out(DirBin)}
        end,
    #{files => Files, left_out => LeftOut}.

-doc """
The `.bt` files of the project at `Root` that a load of its tests loads, as `scan/2` answers them:
what is below `test/`, except in a folder that holds another project, as `beamtalk test` has it
(BT-7374).
""".
-spec scan_tests(string()) -> #{files := [found_file()], left_out := [binary()]}.
scan_tests(Root) ->
    Dir = filename:join(Root, "test"),
    #{files := Files} = Found = scan(Dir, ".bt"),
    Folders = lists:usort([filename:dirname(Path) || #{path := Path} <- Files]),
    Theirs = #{Folder => true || Folder <- Folders, is_in_other_project(Folder, Dir)},
    Found#{
        files := [
            File
         || #{path := Path} = File <- Files, not is_map_key(filename:dirname(Path), Theirs)
        ]
    }.

-spec is_in_other_project(string(), string()) -> boolean().
is_in_other_project(Dir, Dir) ->
    false;
is_in_other_project(Folder, Dir) ->
    filelib:is_regular(filename:join(Folder, "beamtalk.toml"), prim_file) orelse
        is_in_other_project(filename:dirname(Folder), Dir).

-spec scan_dir(string(), string(), Found) -> Found when Found :: {[found_file()], [binary()]}.
scan_dir(Dir, Extension, Found) ->
    case prim_file:list_dir_all(Dir) of
        {ok, Names} ->
            lists:foldl(
                fun(Raw, {Files, LeftOut} = Acc) ->
                    Name = beamtalk_native_text:from_native(Raw),
                    case beamtalk_primitive:is_utf8(Name) of
                        true ->
                            scan_entry(filename:join(Dir, Raw), Extension, Acc);
                        false ->
                            Path = filename:join(beamtalk_native_text:from_native(Dir), Name),
                            {Files, left_out(Path, Name) ++ LeftOut}
                    end
                end,
                Found,
                Names
            );
        {error, _} ->
            Found
    end.

-spec scan_entry(string(), string(), Found) -> Found when
    Found :: {[found_file()], [binary()]}.
scan_entry(Path, Extension, Found) ->
    case file:read_link_info(Path, [raw]) of
        {ok, #file_info{type = symlink}} ->
            case file:read_file_info(Path, [raw]) of
                {ok, Info} -> scan_entry(Path, Info, true, Extension, Found);
                {error, _} -> Found
            end;
        {ok, Info} ->
            scan_entry(Path, Info, false, Extension, Found);
        {error, _} ->
            Found
    end.

-spec scan_entry(string(), file:file_info(), boolean(), string(), Found) -> Found when
    Found :: {[found_file()], [binary()]}.
scan_entry(Path, #file_info{type = directory}, _IsLink, Extension, Found) ->
    scan_dir(Path, Extension, Found);
scan_entry(Path, #file_info{type = regular, mtime = Mtime}, IsLink, Extension, Found) ->
    case lists:suffix(Extension, Path) of
        true ->
            {Files, LeftOut} = Found,
            {[#{path => Path, mtime => Mtime, is_link => IsLink} | Files], LeftOut};
        false ->
            Found
    end;
scan_entry(_Path, _Info, _IsLink, _Extension, Found) ->
    Found.

-doc "Recursively find all .bt files in a directory.".
-spec find_bt_files(string()) -> [string()].
find_bt_files(Dir) ->
    #{files := Files} = scan(Dir, ".bt"),
    [Path || #{path := Path} <- Files].

%% The `.bt` and `.erl` files in `Dir`, whose name isn't valid UTF-8, or at `Path`.
-spec left_out(binary()) -> [binary()].
left_out(Dir) ->
    case prim_file:list_dir_all(Dir) of
        {ok, Names} ->
            lists:append([
                left_out(filename:join(Dir, Name), Name)
             || Raw <- Names, Name <- [beamtalk_native_text:from_native(Raw)]
            ]);
        {error, _} ->
            []
    end.

-spec left_out(binary(), binary()) -> [binary()].
left_out(Path, Name) ->
    case lists:member(filename:extension(Name), [<<".bt">>, <<".erl">>]) of
        true -> [Path];
        false -> left_out(Path)
    end.

-doc """
Find all .erl files in a directory recursively.

When `IncludeTests` is false (normal load-project), native/test/ is skipped —
those are EUnit helpers, not runtime modules that should be loaded into the VM.

When `IncludeTests` is true (the test-load path: `load-tests`/`list-tests`),
native/test/ helper modules ARE included so a `.bt` test can drive them via
`(Erlang <helper>) <msg>` — mirroring how the `beamtalk test` CLI compiles
native/test/ into _build/dev/native_test/ebin/.

Returns an empty list if the directory does not exist.
""".
-spec find_erl_files(string(), boolean()) -> [string()].
find_erl_files(Dir, IncludeTests) ->
    #{files := Files} = scan(Dir, ".erl"),
    [Path || #{path := Path} <- erl_modules(Dir, Files, IncludeTests)].

-doc """
Those of `Files`, the `.erl` files that `scan/2` found below `Dir`, that
`find_erl_files/2` answers.
""".
-spec erl_modules(string(), [found_file()], boolean()) -> [found_file()].
erl_modules(Dir, Files, IncludeTests) ->
    TestPrefix = filename:join(Dir, "test") ++ "/",
    [
        File
     || #{path := Path} = File <- Files,
        %% BT-5017: `save-native-source` stages its compile in a
        %% `.bt-staging.*` directory under native/; a crash can leave one
        %% behind and it is never a project module.
        not in_staging_dir(Dir, Path),
        IncludeTests orelse not lists:prefix(TestPrefix, Path)
    ].

%% True iff `File` lies under a `.bt-staging.*` directory below `Dir`
%% (`beamtalk_workspace_file:staging_dir_name/1`'s naming).
-spec in_staging_dir(string(), string()) -> boolean().
in_staging_dir(Dir, File) ->
    case beamtalk_workspace_file:relative_parts(Dir, File) of
        {ok, Parts} ->
            lists:any(fun beamtalk_workspace_file:is_staging_dir_name/1, lists:droplast(Parts));
        false ->
            false
    end.

-doc """
Parse a .bt source file with the compiler port's real grammar and report its
class and protocol declarations and native-module references (BT-4861).

Replaces whole-file regexes that matched inside `///` doc comments and string
literals and saw only one class per file. Best-effort: an unreadable file or a
compiler-port failure is logged (the latter) and yields no information, so
load-project falls back to original file order for that file rather than
failing.
""".
-spec scan_bt_file(string()) -> {ok, beamtalk_compiler_port:source_scan()} | error.
scan_bt_file(Path) ->
    case file:read_file(Path) of
        {ok, Source} -> scan_bt_source(Source, Path);
        {error, _} -> error
    end.

-doc "`scan_bt_file/1` of `Source`, the text of the file at `Path`.".
-spec scan_bt_source(binary(), string()) -> {ok, beamtalk_compiler_port:source_scan()} | error.
scan_bt_source(Source, Path) ->
    case beamtalk_compiler:scan_source_dependencies(Source) of
        {ok, _} = Ok ->
            Ok;
        {error, Reason, Message} ->
            ?LOG_WARNING(
                "scan-source-dependencies: could not scan ~ts (~p): ~ts",
                [Path, Reason, Message],
                #{domain => [beamtalk, runtime]}
            ),
            error
    end.

-doc """
Every class declared in a .bt source file, in source order, as
`{ClassName, SuperClass | undefined}` binaries. `SuperClass` is `undefined`
for a root class or a package-qualified superclass. Returns `[]` for a file
with no class, an unreadable file, or when the compiler port is unavailable.
""".
-spec extract_bt_class_infos(string()) -> [{binary(), binary() | undefined}].
extract_bt_class_infos(Path) ->
    case scan_bt_file(Path) of
        {ok, #{classes := Classes}} ->
            [{maps:get(name, C), maps:get(superclass, C, undefined)} || C <- Classes];
        error ->
            []
    end.

-doc """
Get the mtime of a file.
Returns {{0,0,0},{0,0,0}} if the file doesn't exist or can't be read.
""".
-spec get_file_mtime(string()) -> calendar:datetime().
get_file_mtime(Path) ->
    case file:read_file_info(Path, [raw]) of
        {ok, #file_info{mtime = Mtime}} -> Mtime;
        {error, _} -> {{0, 0, 0}, {0, 0, 0}}
    end.

-doc "The stamp of the file at `Path`, to compare with `is_current/2` later.".
-spec file_stamp(string()) -> file_stamp().
file_stamp(Path) ->
    Mtime = get_file_mtime(Path),
    case is_recent(Mtime) of
        true -> {recent, Mtime, content_hash(Path)};
        false -> Mtime
    end.

-doc "Whether the file at `Path` is still the version that `Stamp` was taken of.".
-spec is_current(string(), file_stamp()) -> boolean().
is_current(Path, Stamp) ->
    is_current(Path, Stamp, get_file_mtime(Path)).

-doc "`is_current/2` of a file whose modification time was just found to be `Mtime`.".
-spec is_current(string(), file_stamp(), calendar:datetime()) -> boolean().
is_current(Path, {recent, Mtime, Hash}, Mtime) ->
    content_hash(Path) =:= Hash;
is_current(_Path, Stamp, Mtime) ->
    Stamp =:= Mtime.

-doc """
The content of the file at `Path`, with the stamp of that version. `Mtime` is the time the
file was just found to have; if it changed since, the stamp isn't current.
""".
-spec read_stamped(string(), calendar:datetime()) ->
    {ok, binary(), file_stamp()} | {error, term()}.
read_stamped(Path, Mtime) ->
    %% Asked before the file is read: what is written later has another time.
    IsRecent = is_recent(Mtime),
    case file:read_file(Path, [raw]) of
        {ok, Content} when IsRecent -> {ok, Content, {recent, Mtime, hash(Content)}};
        {ok, Content} -> {ok, Content, Mtime};
        {error, _} = Error -> Error
    end.

-doc """
What to keep of `Stamp` once the file was found to be current: the time is enough from
the moment that every change gives the file another one. Ask before `is_current/2`.
""".
-spec settled_stamp(file_stamp()) -> file_stamp().
settled_stamp({recent, Mtime, _Hash} = Stamp) ->
    case is_recent(Mtime) of
        true -> Stamp;
        false -> Mtime
    end;
settled_stamp(Mtime) ->
    Mtime.

-spec is_recent(calendar:datetime()) -> boolean().
is_recent(Mtime) ->
    Now = calendar:datetime_to_gregorian_seconds(calendar:local_time()),
    calendar:datetime_to_gregorian_seconds(Mtime) > Now - ?RECENT_SECONDS.

-spec content_hash(string()) -> binary().
content_hash(Path) ->
    case file:read_file(Path, [raw]) of
        {ok, Content} -> hash(Content);
        {error, _} -> <<>>
    end.

-spec hash(binary()) -> binary().
hash(Content) ->
    crypto:hash(sha256, Content).
