%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file).

%%% **DDD Context:** Object System Context

-moduledoc """
File class implementation - file system I/O operations.

File provides basic file I/O operations wrapping Erlang's file module.
All operations are class methods. Error handling uses structured
beamtalk_error records.

## Methods

| Selector                     | Description                            |
|------------------------------|----------------------------------------|
| `cwd`                        | Current working directory (String)     |
| `exists:`                    | Check if file exists (returns Bool)    |
| `readAll:`                   | Read entire file as String             |
| `writeAll:contents:`         | Write string to file                   |
| `appendAll:contents:`        | Append string to file                  |
| `readBinary:`                | Read entire file as raw binary         |
| `writeBinary:contents:`      | Write binary data to file              |
| `appendBinary:contents:`     | Append binary data to file             |
| `writeNew:contents:`         | Create a file, never replace one       |
| `writeNew:contents:mode:`    | The same, with given permissions       |
| `writeNewBinary:contents:`   | `writeNew:contents:` for bytes         |
| `writeNewBinary:contents:mode:` | `writeNew:contents:mode:` for bytes |
| `makeLink:to:`               | Give a file a second name (hard link)  |
| `makeSymlink:to:`            | Create a symbolic link                 |
| `isSymlink:`                 | Is the path a symbolic link            |
| `readLink:`                  | Target of a symbolic link              |
| `entryType:`                 | Type of an entry, links not followed   |
| `info:`                      | Type, size, mode, inode, device        |
| `size:`                      | Size in bytes, links followed          |
| `setMode:mode:`              | Set the permission bits                |
| `syncDirectory:`             | Force a directory's entries to disk    |
| `parentDirectory:`           | The path without its last part         |
| `fileName:`                  | The last part of a path                |
| `extension:`                 | The extension of a path's last part    |
| `lines:`                     | Lazy Stream of lines (constant memory) |
| `open:do:`                   | Block-scoped read handle, auto-closed  |
| `open:mode:`                 | Open a FileHandle the caller closes    |
| `open:mode:do:`              | Block-scoped handle, auto-closed       |

## Usage

```beamtalk
File exists: 'test.txt'
File readAll: 'test.txt'
File writeAll: 'output.txt' contents: 'hello world'
(File lines: 'data.csv') do: [:line | Transcript show: line]
File open: 'data.csv' do: [:handle | handle lines take: 10]
File open: 'log.etf' mode: #append do: [:h | h write: record. h sync]
```

## Paths

A path goes to `file` as the UTF-8 bytes it is, never as a charlist, so it
names the same file whatever the VM's file name encoding (`LANG=C` boots it in
`latin1` mode).

## Security

File operations use OS-level permissions. No path restrictions are
enforced — Beamtalk is a trusted developer tool (ADR 0058, 0063).
""".

-export([
    exists/1,
    readAll/1,
    writeAll/2,
    appendAll/2,
    readBinary/1,
    writeBinary/2,
    appendBinary/2,
    writeNew/2,
    writeNew/3,
    writeNewBinary/2,
    writeNewBinary/3,
    setMode/2,
    syncDirectory/1,
    makeLink/2,
    makeSymlink/2,
    lines/1,
    open/3,
    isDirectory/1,
    isFile/1,
    isSymlink/1,
    readLink/1,
    entryType/1,
    info/1,
    size/1,
    mkdir/1,
    mkdirAll/1,
    listDirectory/1,
    delete/1,
    deleteAll/1,
    rename/2,
    absolutePath/1,
    parentDirectory/1,
    fileName/1,
    extension/1,
    lastModified/1,
    'cwd'/0,
    'tempDirectory'/0,
    'openHandles'/0
]).

%% Shared with beamtalk_file_handle for its error details (BT-4229).
-export([text_detail/1]).
%% Shared with the workspace's project-root check (BT-6823).
-export([stored_link_target/1]).

%% Where a line Stream reads from next: `line_reader/2`.
-type line_reader() ::
    {chunks, file:io_device(), beamtalk_file_cursor:t(), beamtalk_file_cursor:buffer()}
    | {lines, file:io_device()}.

-type file_handle() :: beamtalk_file_handle:t().
-export_type([file_handle/0]).
%% How `do_open/4` performs the underlying `file:open/2` (see `open_for_owner/3`).
-type open_fun() :: fun((binary(), [file:mode()]) -> {ok, pid()} | {error, term()}).

-ifdef(TEST).
%% Expose the posix-failure classifier for EUnit (BT-3970): `eacces` cannot be
%% provoked portably from a test that may run as root.
-export([file_error/5, 'open:do:'/2, 'open:mode:'/2]).
%% The Windows clause, run on every platform (BT-6821).
-export([link_target/2]).
-export([split_path/2]).
%% The Windows answers, on any platform.
-export([create_with_mode/5, set_mode/4, sync_directory/2]).
%% The answers of a file system without modes or hard links.
-export([staging_error/4, set_mode_error/3]).
%% The answers of Windows and of file systems that cannot link.
-export([make_symlink/4, symlink_error/5, hard_link_error/5, windows_path_type/1]).
-endif.

%% Entry points for (Erlang beamtalk_file) dispatch
-export([open/2, handleLines/1]).

-include_lib("kernel/include/logger.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-define(PATH_HINT, <<"Path must be a String">>).
-define(S_IXUSR, 8#100).
-define(S_ISVTX, 8#1000).
-define(S_ISGID, 8#2000).
%% What a mode grants a file's group: rwx, and setgid.
-define(GROUP_BITS, 8#2070).
%% Every bit `chmod` sets: rwx for owner, group and others, setuid, setgid, sticky.
-define(PERMISSION_BITS, 8#7777).
%% How a file system says that it has no such operation.
-define(UNSUPPORTED_REASONS, [enotsup, eopnotsupp, enosys]).

%%% ============================================================================
%%% Public API (called directly by codegen)
%%% ============================================================================

-doc """
Check if a file exists.

Returns true if the file exists, false otherwise.
Does not raise errors (returns false for non-existent paths or non-binary input).
""".
-spec exists(beamtalk_string:t() | binary()) -> boolean().
exists(Path) ->
    isFile(Path).

-doc """
Read entire file contents as a String.

Returns a Result ok map with the file contents as a binary (String), or a
Result error map if the file cannot be read.
""".
-spec readAll(beamtalk_string:t() | binary()) -> beamtalk_result:t().
readAll(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'readAll:', ?PATH_HINT),
    case file:read_file(Path) of
        {ok, Contents} ->
            %% BT-4170: this is File's native text boundary — contents are
            %% only a String when valid UTF-8 (else `Result error:`, like
            %% the Json/Yaml boundaries); `readBinary:` answers raw bytes.
            case beamtalk_binary:check_utf8(Contents) of
                {ok, Valid} ->
                    beamtalk_result:from_tagged_tuple(
                        {ok, beamtalk_primitive:string_from_binary(Valid)}
                    );
                {error, Offset} ->
                    Error0 = beamtalk_error:new(
                        parse_error,
                        'File',
                        'readAll:',
                        <<"File contents are not valid UTF-8; use readBinary: for bytes">>
                    ),
                    Error = beamtalk_error:with_details(
                        Error0, (path_detail(Path))#{offset => Offset}
                    ),
                    beamtalk_result:from_tagged_tuple({error, Error})
            end;
        {error, Reason} ->
            file_error_result(
                'readAll:', path_detail(Path), Reason, read_failures(), undefined
            )
    end.

-doc """
Write string contents to a file.

Creates the file if it doesn't exist, overwrites if it does.
Returns a Result ok map on success, Result error map on failure.
""".
-spec writeAll(
    beamtalk_string:t() | binary(), Contents :: beamtalk_string:t() | binary()
) -> beamtalk_result:t().
writeAll(Path, Contents) ->
    write_all(
        beamtalk_text:unwrap_or_raise(Path, 'File', 'writeAll:contents:', ?PATH_HINT),
        beamtalk_text:unwrap_or_raise(
            Contents, 'File', 'writeAll:contents:', <<"Contents must be a String">>
        )
    ).

-spec write_all(binary(), binary()) -> beamtalk_result:t().
write_all(Path, Contents) ->
    write_with_mode('writeAll:contents:', Path, Contents, []).

-doc """
Append string contents to a file, creating it if it doesn't exist.

Returns a Result ok map on success, Result error map on failure.
""".
-spec appendAll(
    beamtalk_string:t() | binary(), Contents :: beamtalk_string:t() | binary()
) -> beamtalk_result:t().
appendAll(Path, Contents) ->
    write_with_mode(
        'appendAll:contents:',
        beamtalk_text:unwrap_or_raise(Path, 'File', 'appendAll:contents:', ?PATH_HINT),
        beamtalk_text:unwrap_or_raise(
            Contents, 'File', 'appendAll:contents:', <<"Contents must be a String">>
        ),
        [append]
    ).

%%% ============================================================================
%%% Binary I/O
%%% ============================================================================

-doc """
Read entire file contents as raw binary.

Returns a Result ok map with the file contents as a binary, or a
Result error map if the file cannot be read. Unlike readAll:, this
does not assume the contents are a UTF-8 string.
""".
-spec readBinary(beamtalk_string:t() | binary()) -> beamtalk_result:t().
readBinary(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'readBinary:', ?PATH_HINT),
    case file:read_file(Path) of
        {ok, Contents} ->
            beamtalk_result:from_tagged_tuple({ok, Contents});
        {error, Reason} ->
            file_error_result(
                'readBinary:', path_detail(Path), Reason, read_failures(), undefined
            )
    end.

-doc """
Normalize `writeBinary:`/`appendBinary:` contents to raw bytes (BT-4170).

A tagged `String` unwraps (a `String` is writable bytes); a bare binary
passes through; anything else raises naming `Selector`.
""".
-spec binary_contents(atom(), term()) -> binary().
binary_contents(_Selector, {beamtalk_string, Raw}) when is_binary(Raw) ->
    Raw;
binary_contents(_Selector, Raw) when is_binary(Raw) ->
    Raw;
binary_contents(Selector, _) ->
    beamtalk_error:raise_type_error(
        'File', Selector, <<"Contents must be a Binary or String">>
    ).

-doc """
Write binary data to a file, creating or overwriting it.

Creates the file if it doesn't exist, overwrites if it does.
Auto-creates parent directories. Contents must be a binary.
Returns a Result ok map on success, Result error map on failure.
""".
-spec writeBinary(
    beamtalk_string:t() | binary(), Contents :: beamtalk_binary:binary_or_string()
) -> beamtalk_result:t().
writeBinary(Path, Contents) ->
    PathBin = beamtalk_text:unwrap_or_raise(Path, 'File', 'writeBinary:contents:', ?PATH_HINT),
    do_writeBinary(PathBin, Contents).

-spec do_writeBinary(binary(), beamtalk_binary:binary_or_string()) -> beamtalk_result:t().
do_writeBinary(Path, Contents) ->
    %% BT-4170: contents admit a String (subclass) or a Binary; the path is text.
    RawContents = binary_contents('writeBinary:contents:', Contents),
    write_with_mode('writeBinary:contents:', Path, RawContents, [raw]).

-doc """
Append binary data to a file, creating it if it doesn't exist.

Opens the file in append mode and writes the binary contents.
Auto-creates parent directories. Contents must be a binary.
Returns a Result ok map on success, Result error map on failure.
""".
-spec appendBinary(
    beamtalk_string:t() | binary(), Contents :: beamtalk_binary:binary_or_string()
) -> beamtalk_result:t().
appendBinary(Path, Contents) ->
    PathBin = beamtalk_text:unwrap_or_raise(Path, 'File', 'appendBinary:contents:', ?PATH_HINT),
    do_appendBinary(PathBin, Contents).

-spec do_appendBinary(binary(), beamtalk_binary:binary_or_string()) -> beamtalk_result:t().
do_appendBinary(Path, Contents) ->
    %% BT-4170: contents admit a String (subclass) or a Binary; the path is text.
    RawContents = binary_contents('appendBinary:contents:', Contents),
    write_with_mode('appendBinary:contents:', Path, RawContents, [append, raw]).

-doc """
The shared write skeleton: ensure the parent directory exists, write
`Contents` with the given `file:write_file/3` modes, and map either failure to
a File error result for `Selector`.
""".
-spec write_with_mode(atom(), binary(), iodata(), [file:mode()]) -> beamtalk_result:t().
write_with_mode(Selector, Path, Contents, Modes) ->
    case filelib:ensure_dir(Path) of
        ok ->
            case file:write_file(Path, Contents, Modes) of
                ok ->
                    beamtalk_result:from_tagged_tuple({ok, nil});
                {error, Reason} ->
                    file_error_result(
                        Selector, path_detail(Path), Reason, write_failures(), undefined
                    )
            end;
        {error, Reason} ->
            file_error_result(
                Selector, path_detail(Path), Reason, [], <<"Could not create directory">>
            )
    end.

%%% ============================================================================
%%% Creating a file that must not exist
%%% ============================================================================

-doc """
Create a file holding `Contents`, only if nothing is at the path.

The existence test and the creation are one system call (`exclusive`), so of
any number of concurrent callers exactly one creates the file. Anything already
at the path, a dangling symbolic link included, is `already_exists`. Unlike
`writeAll/2`, missing parent directories are not created.
""".
-spec writeNew(
    beamtalk_string:t() | binary(), Contents :: beamtalk_string:t() | binary()
) -> beamtalk_result:t().
writeNew(Path, Contents) ->
    Selector = 'writeNew:contents:',
    create_new(Selector, new_path(Selector, Path), text_contents(Selector, Contents)).

-doc """
`writeNew/2` for a file that has permission bits `Mode` from the moment it is
visible at the path. See `create_with_mode/5`.
""".
-spec writeNew(
    beamtalk_string:t() | binary(),
    Contents :: beamtalk_string:t() | binary(),
    Mode :: integer()
) -> beamtalk_result:t().
writeNew(Path, Contents, Mode) ->
    Selector = 'writeNew:contents:mode:',
    create_with_mode(
        os:type(),
        Selector,
        new_path(Selector, Path),
        text_contents(Selector, Contents),
        mode_argument(Selector, Mode)
    ).

-doc "`writeNew/2` for a Binary or String of bytes.".
-spec writeNewBinary(
    beamtalk_string:t() | binary(), Contents :: beamtalk_binary:binary_or_string()
) -> beamtalk_result:t().
writeNewBinary(Path, Contents) ->
    Selector = 'writeNewBinary:contents:',
    create_new(Selector, new_path(Selector, Path), binary_contents(Selector, Contents)).

-doc "`writeNew/3` for a Binary or String of bytes.".
-spec writeNewBinary(
    beamtalk_string:t() | binary(),
    Contents :: beamtalk_binary:binary_or_string(),
    Mode :: integer()
) -> beamtalk_result:t().
writeNewBinary(Path, Contents, Mode) ->
    Selector = 'writeNewBinary:contents:mode:',
    create_with_mode(
        os:type(),
        Selector,
        new_path(Selector, Path),
        binary_contents(Selector, Contents),
        mode_argument(Selector, Mode)
    ).

-spec new_path(atom(), term()) -> binary().
new_path(Selector, Path) ->
    beamtalk_text:unwrap_or_raise(Path, 'File', Selector, ?PATH_HINT).

-spec text_contents(atom(), term()) -> binary().
text_contents(Selector, Contents) ->
    beamtalk_text:unwrap_or_raise(Contents, 'File', Selector, <<"Contents must be a String">>).

-spec create_new(atom(), binary(), binary()) -> beamtalk_result:t().
create_new(Selector, Path, Contents) ->
    case names_directory(os:type(), Path) of
        true ->
            directory_named_error(Selector, Path);
        false ->
            case write_exclusive(Path, Contents) of
                ok ->
                    beamtalk_result:from_tagged_tuple({ok, nil});
                {error, Reason} ->
                    new_file_error(Selector, Path, Reason)
            end
    end.

-doc """
Whether `Path` ends in a separator, and so cannot name a file. Checked before
anything is created: systems disagree on what `open` answers for it (Linux
`eisdir`, macOS `enoent`).
""".
-spec names_directory({atom(), atom()}, binary()) -> boolean().
names_directory(_Os, <<>>) ->
    false;
names_directory({win32, _}, Path) ->
    Last = binary:last(Path),
    Last =:= $/ orelse Last =:= $\\;
names_directory(_Os, Path) ->
    binary:last(Path) =:= $/.

-doc "The error for creating a file at a path that `names_directory/2`.".
-spec directory_named_error(atom(), binary()) -> beamtalk_result:t().
directory_named_error(Selector, Path) ->
    %% `filename:join/1` drops the trailing separator.
    Classified =
        case filelib:is_dir(filename:join([Path])) of
            true ->
                {eisdir, already_exists, <<"Something is already at this path">>};
            false ->
                {eisdir, io_error, <<"A path that ends in a slash names a directory, not a file">>}
        end,
    file_error_result(Selector, path_detail(Path), eisdir, [Classified], undefined).

-doc """
Create `Path` in one step and write `Contents`. A file this call created but
could not fill is deleted again, so that a retry is not told it exists.
""".
-spec write_exclusive(binary(), binary()) -> ok | {error, term()}.
write_exclusive(Path, Contents) ->
    case file:open(Path, [write, exclusive, raw, binary]) of
        {ok, Fd} ->
            Written = file:write(Fd, Contents),
            Closed = file:close(Fd),
            case {Written, Closed} of
                {ok, ok} ->
                    ok;
                {ok, {error, _} = Error} ->
                    _ = file:delete(Path),
                    Error;
                {{error, _} = Error, _} ->
                    _ = file:delete(Path),
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

-doc """
Create `Path` with permission bits `Mode` and `Contents`, all at once.

`file:open/2` takes no mode: it creates with 0666 less the umask. Setting the
mode on the file just created is not enough, because a process that opened it
in between keeps reading through its descriptor, whatever the mode is later.
So the file is built where nobody else can open it, in a fresh directory of
mode 0700 beside `Path`, and then given its name with `link/2`. That is atomic
and fails with `eexist` when anything is at the path, so it is exclusive too,
and the file appears complete. (`rename/2` would replace an existing file.)

A process that entered the directory before it became 0700 gains nothing:
opening a file in it is checked against the mode at that moment.

A file system without hard links or without modes answers `unsupported`; there
is no fall-back to an order that leaks. The mode is set after the contents,
since a write clears the setuid and setgid bits.
""".
-spec create_with_mode({atom(), atom()}, atom(), binary(), binary(), non_neg_integer()) ->
    beamtalk_result:t().
create_with_mode(Os, Selector, Path, Contents, Mode) ->
    NamesDirectory = names_directory(Os, Path),
    case check_mode(Os, Selector, Path, Mode) of
        ok when NamesDirectory ->
            directory_named_error(Selector, Path);
        ok ->
            Random = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
            Dir = filename:join(filename:dirname(Path), <<".bt-new.", Random/binary>>),
            case file:make_dir(Dir) of
                ok ->
                    Staged = filename:join(Dir, <<"new">>),
                    try
                        link_with_mode(Selector, Path, Contents, Mode, Dir, Staged)
                    after
                        _ = file:delete(Staged),
                        _ = file:del_dir(Dir)
                    end;
                {error, Reason} ->
                    new_file_error(Selector, Path, Reason)
            end;
        {error, Error} ->
            beamtalk_result:from_tagged_tuple({error, Error})
    end.

-spec link_with_mode(atom(), binary(), binary(), non_neg_integer(), binary(), binary()) ->
    beamtalk_result:t().
link_with_mode(Selector, Path, Contents, Mode, Dir, Staged) ->
    maybe
        ok ?= make_private(Dir, Mode),
        ok ?= write_exclusive(Staged, Contents),
        ok ?= apply_mode(Staged, Mode),
        ok ?= link_new(Staged, Path),
        beamtalk_result:from_tagged_tuple({ok, nil})
    else
        {error, Reason} -> staging_error(Selector, Path, Mode, Reason)
    end.

-doc """
The error for a step of `link_with_mode/6`. Its files are the caller's own, so
an `eperm` there is the file system's: it has no modes or no hard links.
""".
-spec staging_error(atom(), binary(), non_neg_integer(), term()) -> beamtalk_result:t().
staging_error(Selector, Path, Mode, {mode_not_applied, Actual}) ->
    mode_not_applied_error(Selector, Path, Mode, Actual);
staging_error(Selector, Path, Mode, group_not_kept) ->
    {error, Error} = mode_refused(
        unsupported,
        Selector,
        Path,
        Mode,
        <<
            "The file cannot be given the directory's group, most likely because you are "
            "not in it"
        >>
    ),
    beamtalk_result:from_tagged_tuple({error, Error});
staging_error(Selector, Path, _Mode, {Step, Reason}) when Step =:= chmod; Step =:= link ->
    case Reason =:= eperm orelse lists:member(Reason, ?UNSUPPORTED_REASONS) of
        true ->
            Hint = <<"A mode needs a file system with permissions and hard links">>,
            file_error_result(
                Selector, path_detail(Path), Reason, [{Reason, unsupported, Hint}], undefined
            );
        false ->
            new_file_error(Selector, Path, Reason)
    end;
staging_error(Selector, Path, _Mode, Reason) ->
    new_file_error(Selector, Path, Reason).

-doc """
Make the staging directory 0700, for a file that will get `Mode`.

Keeps an inherited setgid bit: on Linux it is what gives the new file the group
of the directory it ends up in. Linux clears the bit when the caller is not in
that group, and the file would get the caller's group instead. That matters
only if `Mode` gives the group anything; then it is refused.
""".
-spec make_private(binary(), non_neg_integer()) -> ok | {error, term()}.
make_private(Dir, Mode) ->
    case file:read_file_info(Dir) of
        {ok, #file_info{mode = Inherited}} ->
            case apply_mode(Dir, 8#700 bor (Inherited band ?S_ISGID)) of
                {error, {mode_not_applied, 8#700}} when Mode band ?GROUP_BITS =:= 0 -> ok;
                {error, {mode_not_applied, 8#700}} -> {error, group_not_kept};
                Result -> Result
            end;
        {error, _} = Error ->
            Error
    end.

-spec link_new(binary(), binary()) -> ok | {error, {link, term()}}.
link_new(Staged, Path) ->
    case file:make_link(Staged, Path) of
        ok -> ok;
        {error, Reason} -> {error, {link, Reason}}
    end.

-doc "The error for a file that could not be created.".
-spec new_file_error(atom(), binary(), term()) -> beamtalk_result:t().
new_file_error(Selector, Path, Reason) ->
    file_error_result(
        Selector,
        path_detail(Path),
        Reason,
        taken_failures(Path, Reason) ++
            [
                {enoent, directory_not_found, <<"Parent directory does not exist">>},
                {enotdir, not_a_directory, <<"A parent in the path is not a directory">>},
                {eacces, permission_denied, <<"Check directory permissions">>}
            ],
        undefined
    ).

-doc """
The classification of a `Reason` that means something is already at `Path`, or
none. POSIX answers `eexist` for anything there. Windows may refuse a directory
with another reason, so look at what is there. This only names the failure; it
decides nothing.
""".
-spec taken_failures(binary(), term()) -> [{atom(), atom(), binary()}].
taken_failures(Path, Reason) ->
    Taken =
        Reason =:= eexist orelse
            ((Reason =:= eacces orelse Reason =:= eisdir) andalso
                element(1, file:read_link_info(Path)) =:= ok),
    case Taken of
        true -> [{Reason, already_exists, <<"Something is already at this path">>}];
        false -> []
    end.

%%% ============================================================================
%%% Links
%%% ============================================================================

-doc """
Give the file at `Target` the second name `Path` (a hard link). The arguments
are the reverse of `file:make_link/2`: the new name comes first. Nothing at
`Path` is replaced.
""".
-spec makeLink(beamtalk_string:t() | binary(), Target :: beamtalk_string:t() | binary()) ->
    beamtalk_result:t().
makeLink(Path0, Target0) ->
    Selector = 'makeLink:to:',
    Path = new_path(Selector, Path0),
    Target = new_path(Selector, Target0),
    case file:make_link(Target, Path) of
        ok -> beamtalk_result:from_tagged_tuple({ok, nil});
        {error, Reason} -> hard_link_error(os:type(), Selector, Path, Target, Reason)
    end.

-spec hard_link_error({atom(), atom()}, atom(), binary(), binary(), term()) ->
    beamtalk_result:t().
hard_link_error(Os, Selector, Path, Target, Reason) ->
    OneFileSystem = <<"A hard link needs both paths on one file system">>,
    NoHardLinks = <<"This file system has no hard links">>,
    %% Windows answers `einval` for a file system without them (FAT).
    Unsupported =
        case Os of
            {win32, _} -> [einval | ?UNSUPPORTED_REASONS];
            _ -> ?UNSUPPORTED_REASONS
        end,
    Specific =
        case Reason of
            enoent ->
                %% macOS follows a symbolic link given as the target.
                Looked =
                    case Os of
                        {unix, darwin} -> file:read_file_info(Target);
                        _ -> file:read_link_info(Target)
                    end,
                case Looked of
                    {error, enoent} ->
                        [{enoent, file_not_found, <<"The file to link to does not exist">>}];
                    _ ->
                        []
                end;
            _ when Reason =:= eperm; Reason =:= eacces ->
                case filelib:is_dir(Target) of
                    true ->
                        Hint = <<"A directory cannot have a hard link; use makeSymlink:to:">>,
                        [{Reason, unsupported, Hint}];
                    false ->
                        []
                end;
            _ ->
                []
        end,
    link_error(
        Selector,
        Path,
        Target,
        Reason,
        windows_parent_failures(Os, Path, Reason) ++ Specific ++
            [
                {eperm, permission_denied, <<
                    "The system refused the link: you may not link to that file, "
                    "or the file system has no hard links"
                >>},
                {exdev, unsupported, OneFileSystem}
                | [{R, unsupported, NoHardLinks} || R <- Unsupported]
            ]
    ).

-doc """
Create the symbolic link `Path`, holding `Target` as given. The arguments are
the reverse of `file:make_symlink/2`: the new name comes first.
""".
-spec makeSymlink(beamtalk_string:t() | binary(), Target :: beamtalk_string:t() | binary()) ->
    beamtalk_result:t().
makeSymlink(Path0, Target0) ->
    Selector = 'makeSymlink:to:',
    Path = new_path(Selector, Path0),
    Target = new_path(Selector, Target0),
    make_symlink(os:type(), Selector, Path, Target).

-doc """
`makeSymlink/2` for the given `os:type/0`.

OTP on Windows stores a relative target as an absolute path from the current
directory, which is a link to somewhere else; so it is refused there.
""".
-spec make_symlink({atom(), atom()}, atom(), binary(), binary()) -> beamtalk_result:t().
make_symlink(_Os, Selector, Path, <<>>) ->
    target_refused(argument_error, Selector, Path, <<>>, <<"The target must not be empty">>);
make_symlink(Os, Selector, Path, Target) ->
    case element(1, Os) =:= win32 andalso windows_path_type(Target) =:= relative of
        true ->
            target_refused(
                unsupported,
                Selector,
                Path,
                Target,
                <<
                    "A relative target would be stored as a different path on Windows; give "
                    "an absolute one, such as the link's folder plus the relative path"
                >>
            );
        false ->
            case file:make_symlink(Target, Path) of
                ok -> beamtalk_result:from_tagged_tuple({ok, nil});
                {error, Reason} -> symlink_error(Os, Selector, Path, Target, Reason)
            end
    end.

-doc """
Whether a Windows path names one place whatever the current directory and drive:
a drive with a separator (`C:/x`) or a UNC path. `filename:pathtype/1` answers
for the system it runs on, so it cannot be tested elsewhere.
""".
-spec windows_path_type(binary()) -> absolute | relative.
windows_path_type(<<Drive, $:, Separator, _/binary>>) when
    (Separator =:= $/ orelse Separator =:= $\\),
    ((Drive >= $a andalso Drive =< $z) orelse (Drive >= $A andalso Drive =< $Z))
->
    absolute;
windows_path_type(<<First, Second, _/binary>>) when
    (First =:= $/ orelse First =:= $\\), (Second =:= $/ orelse Second =:= $\\)
->
    absolute;
windows_path_type(_) ->
    relative.

-spec symlink_error({atom(), atom()}, atom(), binary(), binary(), term()) ->
    beamtalk_result:t().
symlink_error(Os, Selector, Path, Target, Reason) ->
    NoLinks = <<"This file system has no symbolic links">>,
    %% Windows answers `eperm` to a user without the right to create links; POSIX
    %% answers it for a file system without them.
    NotPermitted =
        case Os of
            {win32, _} ->
                {eperm, permission_denied, <<
                    "Windows needs the \"Create symbolic links\" right: run as "
                    "administrator, or have it granted to your account"
                >>};
            _ ->
                {eperm, unsupported, NoLinks}
        end,
    link_error(
        Selector,
        Path,
        Target,
        Reason,
        windows_parent_failures(Os, Path, Reason) ++
            [NotPermitted | [{R, unsupported, NoLinks} || R <- ?UNSUPPORTED_REASONS]]
    ).

-doc """
Windows answers the vague `einval` for a new name whose parent is a file; look
at the parent, so that the error names it, as `enoent` does elsewhere there.
""".
-spec windows_parent_failures({atom(), atom()}, binary(), term()) ->
    [{atom(), atom(), binary()}].
windows_parent_failures({win32, _}, Path, einval) ->
    case filelib:is_dir(filename:dirname(Path)) of
        true -> [];
        false -> [{einval, directory_not_found, <<"The parent is not a directory">>}]
    end;
windows_parent_failures(_Os, _Path, _Reason) ->
    [].

-doc "The error for a link that could not be created at `Path`.".
-spec link_error(atom(), binary(), binary(), term(), [{atom(), atom(), binary()}]) ->
    beamtalk_result:t().
link_error(Selector, Path, Target, Reason, Specific) ->
    file_error_result(
        Selector,
        (path_detail(Path))#{target => text_detail(Target)},
        Reason,
        taken_failures(Path, Reason) ++ Specific ++
            [
                {enoent, directory_not_found, <<"Parent directory does not exist">>},
                {enotdir, not_a_directory, <<"A parent in the path is not a directory">>},
                {eacces, permission_denied, <<"Check directory permissions">>}
            ],
        undefined
    ).

-spec target_refused(atom(), atom(), binary(), binary(), binary()) -> beamtalk_result:t().
target_refused(Kind, Selector, Path, Target, Hint) ->
    Error = beamtalk_error:new(Kind, 'File', Selector, Hint),
    Details = (path_detail(Path))#{target => text_detail(Target)},
    beamtalk_result:from_tagged_tuple({error, beamtalk_error:with_details(Error, Details)}).

%%% ============================================================================
%%% Permissions
%%% ============================================================================

-doc """
Set the permission bits of the entry at a path, following a symbolic link.

Never drops a bit silently: the mode is read back, and one the file system did
not take is `unsupported`. See `check_mode/4` for what is refused up front.
""".
-spec setMode(beamtalk_string:t() | binary(), Mode :: integer()) -> beamtalk_result:t().
setMode(Path0, Mode) ->
    Selector = 'setMode:mode:',
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', Selector, ?PATH_HINT),
    set_mode(os:type(), Selector, Path, mode_argument(Selector, Mode)).

-spec set_mode({atom(), atom()}, atom(), binary(), integer()) -> beamtalk_result:t().
set_mode(Os, Selector, Path, Mode) ->
    maybe
        ok ?= check_mode(Os, Selector, Path, Mode),
        ok ?= apply_mode(Path, Mode),
        beamtalk_result:from_tagged_tuple({ok, nil})
    else
        {error, {mode_not_applied, Actual}} ->
            mode_not_applied_error(Selector, Path, Mode, Actual);
        {error, #beamtalk_error{}} = Refused ->
            beamtalk_result:from_tagged_tuple(Refused);
        {error, {chmod, Reason}} ->
            set_mode_error(Selector, Path, Reason);
        {error, ReadBackReason} ->
            set_mode_error(Selector, Path, ReadBackReason)
    end.

-spec set_mode_error(atom(), binary(), term()) -> beamtalk_result:t().
set_mode_error(Selector, Path, Reason) ->
    Unsupported = <<"This file system has no permissions to set">>,
    file_error_result(
        Selector,
        path_detail(Path),
        Reason,
        [
            {eperm, permission_denied,
                <<"Only the owner may change the mode, and some file systems let nobody">>}
            | [{R, unsupported, Unsupported} || R <- ?UNSUPPORTED_REASONS]
        ] ++ entry_failures(),
        undefined
    ).

-spec mode_argument(atom(), term()) -> integer().
mode_argument(_Selector, Mode) when is_integer(Mode) ->
    Mode;
mode_argument(Selector, _Mode) ->
    beamtalk_error:raise_type_error('File', Selector, <<"Mode must be an Integer, like 8r600">>).

-doc """
Refuse a mode that is out of range or that cannot be set.

Windows has access control lists, not permission bits: `file:change_mode/2`
would set the read-only attribute from the owner's write bit and drop the
rest. The sticky bit is refused everywhere, because `file:change_mode/2` masks
it out.
""".
-spec check_mode({atom(), atom()}, atom(), binary(), integer()) ->
    ok | {error, beamtalk_error:error()}.
check_mode(_Os, Selector, Path, Mode) when Mode < 0; Mode > ?PERMISSION_BITS ->
    mode_refused(argument_error, Selector, Path, Mode, <<"Mode must be from 0 to 8r7777">>);
check_mode({win32, _}, Selector, Path, Mode) ->
    mode_refused(
        unsupported, Selector, Path, Mode, <<"Windows has no permission mode; use its ACLs">>
    );
check_mode(_Os, Selector, Path, Mode) when Mode band ?S_ISVTX =/= 0 ->
    mode_refused(unsupported, Selector, Path, Mode, <<"The sticky bit (8r1000) cannot be set">>);
check_mode(_Os, _Selector, _Path, _Mode) ->
    ok.

-spec mode_refused(atom(), atom(), binary(), integer(), binary()) ->
    {error, beamtalk_error:error()}.
mode_refused(Kind, Selector, Path, Mode, Hint) ->
    Error = beamtalk_error:new(Kind, 'File', Selector, Hint),
    {error, beamtalk_error:with_details(Error, (path_detail(Path))#{mode => Mode})}.

-doc """
Set the mode and read it back. A system may drop bits and still answer `ok`: a
FAT mount has no modes, and setgid is cleared for a group the caller is not in.
""".
-spec apply_mode(binary(), non_neg_integer()) ->
    ok | {error, {mode_not_applied, non_neg_integer()} | {chmod, term()} | term()}.
apply_mode(Path, Mode) ->
    case file:change_mode(Path, Mode) of
        ok ->
            case file:read_file_info(Path) of
                {ok, #file_info{mode = Actual}} when Actual band ?PERMISSION_BITS =:= Mode -> ok;
                {ok, #file_info{mode = Actual}} ->
                    {error, {mode_not_applied, Actual band ?PERMISSION_BITS}};
                {error, _} = Error ->
                    Error
            end;
        {error, Reason} ->
            {error, {chmod, Reason}}
    end.

-spec mode_not_applied_error(atom(), binary(), non_neg_integer(), non_neg_integer()) ->
    beamtalk_result:t().
mode_not_applied_error(Selector, Path, Mode, Actual) ->
    Error = beamtalk_error:new(
        unsupported,
        'File',
        Selector,
        <<"The system did not apply every bit of the mode; see the #actualMode detail">>
    ),
    beamtalk_result:from_tagged_tuple(
        {error,
            beamtalk_error:with_details(
                Error, (path_detail(Path))#{mode => Mode, actualMode => Actual}
            )}
    ).

%%% ============================================================================
%%% Durability
%%% ============================================================================

-doc """
Force the entries of a directory to disk, so that a file created in it, renamed
into it or deleted from it stays so after a power cut.

The contents of the files are not included: `FileHandle sync` does those. On
macOS `file:sync/1` is `F_FULLFSYNC`, which also empties the drive's own cache.
Windows has no such call for a directory and answers `unsupported`.
""".
-spec syncDirectory(beamtalk_string:t() | binary()) -> beamtalk_result:t().
syncDirectory(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'syncDirectory:', ?PATH_HINT),
    sync_directory(os:type(), Path).

-spec sync_directory({atom(), atom()}, binary()) -> beamtalk_result:t().
sync_directory({win32, _}, Path) ->
    Error = beamtalk_error:new(
        unsupported, 'File', 'syncDirectory:', <<"Windows cannot sync a directory">>
    ),
    beamtalk_result:from_tagged_tuple(
        {error, beamtalk_error:with_details(Error, path_detail(Path))}
    );
sync_directory(_Os, Path) ->
    case open_and_sync(Path) of
        ok ->
            beamtalk_result:from_tagged_tuple({ok, nil});
        {error, Reason} ->
            file_error_result(
                'syncDirectory:', path_detail(Path), Reason, directory_failures(), undefined
            )
    end.

-spec open_and_sync(binary()) -> ok | {error, term()}.
open_and_sync(Path) ->
    case file:open(Path, [read, raw, directory]) of
        {ok, Fd} ->
            Synced = file:sync(Fd),
            _ = file:close(Fd),
            Synced;
        {error, _} = Error ->
            Error
    end.

%%% ============================================================================
%%% File Streaming
%%% ============================================================================

-doc """
Return a lazy Stream of lines from a file.

Opens the file handle and returns a Result ok map with a Stream whose
generator answers one line at a time, read in large chunks from a regular file
and line by line from a FIFO or a terminal (`line_reader/2`). The handle closes
automatically when the stream is exhausted. If the stream is abandoned, the
BEAM's process-linked file handle ensures cleanup when the owning process exits.

The descriptor is not `raw`, so another process can consume the Stream while the
one that created it is alive. One consumer at a time: see `beamtalk_file_cursor`.
""".
-spec lines(beamtalk_string:t() | binary()) -> beamtalk_result:t().
lines(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'lines:', ?PATH_HINT),
    case open_read(Path) of
        {ok, Fd} ->
            beamtalk_result:from_tagged_tuple({ok, make_line_stream(Fd, Path)});
        {error, Reason} ->
            file_error_result(
                'lines:', path_detail(Path), Reason, read_failures(), undefined
            )
    end.

-doc """
Block-scoped file handle management.

Opens the file, passes a FileHandle to the block, and ensures the handle
is closed when the block exits (whether normally or via exception).
Returns a Result ok map with the result of the block.
""".
-spec 'open:do:'(beamtalk_string:t() | binary(), Do :: fun((map()) -> term())) ->
    beamtalk_result:t().
'open:do:'(Path, Block) ->
    PathBin = beamtalk_text:unwrap_or_raise(Path, 'File', 'open:do:', ?PATH_HINT),
    is_function(Block, 1) orelse
        beamtalk_error:raise_type_error(
            'File', 'open:do:', <<"Expected a Block with 1 argument">>
        ),
    open_do(PathBin, Block).

-spec open_do(binary(), fun((map()) -> term())) -> beamtalk_result:t().
open_do(Path, Block) ->
    case open_read(Path) of
        {ok, Fd} ->
            Handle = beamtalk_file_handle:new(Fd, read, Path),
            try
                BlockResult = Block(Handle),
                beamtalk_result:from_tagged_tuple({ok, BlockResult})
            after
                beamtalk_file_handle:close_handle(Handle)
            end;
        {error, Reason} ->
            file_error_result(
                'open:do:', path_detail(Path), Reason, read_failures(), undefined
            )
    end.

-doc """
Open a path for reading in the calling process, for `lines:` and `open:do:`.

On Linux, a FIFO or a terminal (`/dev/stdin` under a pipe or at a prompt) goes
through `beamtalk_file_stream_reader`, which answers each line as it arrives. A plain
`file:open/2` descriptor would answer nothing until the writer closed the pipe
or filled a whole read-ahead chunk, because the `prim_file` read fills its
request before returning (BT-6643). Everything else is a binary
`file:open/2` descriptor. Both are processes that close when the caller
exits, and both speak the I/O protocol `file:read_line/1` uses.
""".
-spec open_read(binary()) -> {ok, pid()} | {error, term()}.
open_read(Path) ->
    case beamtalk_file_stream_reader:wants_stream_reader(Path) of
        true -> beamtalk_file_stream_reader:open(Path);
        false -> file:open(Path, [read, binary])
    end.

%%% ============================================================================
%%% Incremental handle I/O
%%% ============================================================================

-doc """
Open a file in the given mode and return a FileHandle the caller owns.

Modes map onto binary `file:open/2` option sets:

| Mode         | Options                 | Behaviour                       |
|--------------|-------------------------|---------------------------------|
| `#read`      | `[read, binary]`        | Read only; file must exist      |
| `#write`     | `[write, binary]`       | Truncate or create, write only  |
| `#append`    | `[append, binary]`      | Create if absent, writes append |
| `#readWrite` | `[read, write, binary]` | Create if absent, keeps content |

Write-capable modes auto-create parent directories, matching
`writeBinary:contents:`.

The caller is responsible for `close`, but is not the sole backstop:
the handle is registered against a resolved *owner* — the REPL/workspace
session if there is one, else the calling process — and
`beamtalk_file_handle_registry` closes it when that owner dies. The descriptor
itself lives exactly as long as the owner too (see `open_for_owner/3`), so the
handle's lifetime does not depend on the process this runs in. `File openHandles`
lists every outstanding handle for diagnostics. Prefer `open:mode:do:`
whenever a block scope will do.

Returns a Result ok map holding the handle, or a Result error map.
""".
-spec 'open:mode:'(beamtalk_string:t() | binary(), atom()) -> beamtalk_result:t().
'open:mode:'(Path, Mode) ->
    PathBin = beamtalk_text:unwrap_or_raise(Path, 'File', 'open:mode:', ?PATH_HINT),
    is_atom(Mode) orelse
        beamtalk_error:raise_type_error('File', 'open:mode:', <<"Mode must be a Symbol">>),
    open_mode(PathBin, Mode).

-spec open_mode(binary(), atom()) -> beamtalk_result:t().
open_mode(Path, Mode) ->
    Owner = resolve_owner(),
    Open = fun(P, Options) -> open_for_owner(P, Options, Owner) end,
    case do_open(Path, Mode, 'open:mode:', Open) of
        {ok, Handle} ->
            beamtalk_file_handle_registry:register(Handle, Owner),
            beamtalk_result:from_tagged_tuple({ok, Handle});
        {error, Error} ->
            beamtalk_result:from_tagged_tuple({error, Error})
    end.

-doc """
Resolve the owner `open:mode:` registers its handle against.

One rule, whatever the boot context (REPL, `beamtalk run`, `beamtalk test`, a
release) and whatever the dispatch path (a direct call in the caller's
process, or a constructor in its class's constructor owner):

1. `beamtalk_session_pid`, if set — the long-lived REPL/workspace session
   shell pid. It is `put/2` into each REPL eval worker's own process
   dictionary at spawn (`beamtalk_repl_shell:seed_session_context/3`) and
   mirrored into a constructor owner for the duration of a constructor
   (`beamtalk_class_session:with_caller/3`, ADR 0081), so `get/1` answers correctly on either
   path. It outlives the per-statement eval worker, which is what lets a handle
   survive across REPL turns.
2. Otherwise the caller. In a constructor owner (ADR 0167 §4) that is
   `beamtalk_class_session:dispatch_caller_pid/0`, mirrored by
   `beamtalk_class_session:with_caller/3` from the `From` of the `handle_call`. With no
   mirror the key is unset, and `self()` *is* the caller: a direct call, and
   (ADR 0142, BT-4300) a dynamic send, since `File` declares no class variables
   and so runs its class methods in the calling process. Any process can own a handle:
   an actor, a supervisor worker, or the plain process a `beamtalk test` method
   or `beamtalk run` script executes in. The registry monitors pids
   generically; nothing about reclamation is actor-specific.

So this always returns a pid. `beamtalk_file_handle_registry:owner()` keeps
`undefined` in its type for defensiveness only.

Tier 2 reaches back one gen_server hop at most. A `File open:mode:`, static or
dynamic, runs in whatever process issued it and reads *that* process's
mirrored caller. Say an actor with no session uses `Logger`, which opens a file:
if a class method of `Logger` opens it, that method runs in the actor and
`self()` is the actor; if a constructor of `Logger` opens it and runs in the
class's constructor owner, the File call runs there with the actor mirrored in,
and the actor owns the handle as well.
""".
-spec resolve_owner() -> pid().
resolve_owner() ->
    case get(beamtalk_session_pid) of
        SessionPid when is_pid(SessionPid) ->
            SessionPid;
        _ ->
            case beamtalk_class_session:dispatch_caller_pid() of
                CallerPid when is_pid(CallerPid) -> CallerPid;
                undefined -> self()
            end
    end.

-doc """
List every outstanding `open:mode:` handle for diagnostics.

Returns an Array of 3-element Arrays `#(path mode owner)`. `owner` is the
session or caller pid (see `resolve_owner/0`); `nil` only for a handle
registered without an owner, which `open:mode:` no longer does. Handles
from `open:do:` / `open:mode:do:` never appear — they are block-scoped and
always closed before the call returns, so there is nothing to enumerate.
""".
-spec 'openHandles'() -> map().
'openHandles'() ->
    %% BT-4173: registry paths are raw bytes — answer them as Strings so
    %% `.bt` path comparisons (`=:=`) match.
    Entries = [
        beamtalk_array:from_list([
            beamtalk_primitive:string_from_binary(Path), Mode, owner_to_beamtalk(Owner)
        ])
     || {Path, Mode, Owner} <- beamtalk_file_handle_registry:open_handles()
    ],
    beamtalk_array:from_list(Entries).

-spec owner_to_beamtalk(pid() | undefined) -> pid() | nil.
owner_to_beamtalk(undefined) -> nil;
owner_to_beamtalk(Pid) when is_pid(Pid) -> Pid.

-doc """
Block-scoped handle in the given mode, closed however the block exits.

Opens the file, passes the FileHandle to the block, and closes the handle on
the way out — normal return, raised error, or non-local return alike (the same
guarantee `ensure:` gives at the Beamtalk level). A block that closes the
handle itself is fine: closing is idempotent.

The block normally runs in the *caller's* process: ADR 0109 lowers
`File open:…do:` at the call site to a direct call on the `open/3` shim below,
and a dynamic send (`perform:`) runs it there too (ADR 0142). Nothing here bounds what the block
may do — it can message `File` again, it holds nothing else up, and there is
no time limit.

Returns a Result ok map holding the block's value, or a Result error map if the
file could not be opened.
""".
-spec open(beamtalk_string:t() | binary(), atom(), Do :: fun((map()) -> term())) ->
    beamtalk_result:t().
open(Path, Mode, Block) ->
    PathBin = beamtalk_text:unwrap_or_raise(Path, 'File', 'open:mode:do:', ?PATH_HINT),
    is_atom(Mode) orelse
        beamtalk_error:raise_type_error('File', 'open:mode:do:', <<"Mode must be a Symbol">>),
    is_function(Block, 1) orelse
        beamtalk_error:raise_type_error(
            'File', 'open:mode:do:', <<"Expected a Block with 1 argument">>
        ),
    open_mode_do(PathBin, Mode, Block).

-spec open_mode_do(binary(), atom(), fun((map()) -> term())) -> beamtalk_result:t().
open_mode_do(Path, Mode, Block) ->
    case do_open(Path, Mode, 'open:mode:do:', fun file:open/2) of
        {ok, Handle} ->
            try
                beamtalk_result:from_tagged_tuple({ok, Block(Handle)})
            after
                beamtalk_file_handle:close_handle(Handle)
            end;
        {error, Error} ->
            beamtalk_result:from_tagged_tuple({error, Error})
    end.

-doc """
Shared open path for open:mode: and open:mode:do:. `Open` performs the actual
`file:open/2` — in the running process for `open:mode:do:`, via
`open_for_owner/3` for `open:mode:`.

`open:mode:` (unlike the `do:` variants) is deliberately **not** call-site
lowered to the caller's process, and must stay that way: OTP already
auto-closes a handle when the process that opened it dies (a
non-`raw` descriptor is a `file_io_server` process that monitors its opener),
so lowering `open:mode:` would seem to make that auto-close "free". But the
REPL spawns a fresh worker per evaluated statement (`spawn_monitor` in
`beamtalk_repl_shell:handle_call({eval, ...})`), so a handle opened on one
turn would die the instant that turn's statement finished — breaking the
documented multi-turn `file.bt` workflow (`handle := (File open: … mode: …)
unwrap` on one line, `handle writeLine: …` on the next). `File` is sealed, so a
static send *does* run `open:mode:` in the caller's process as a direct call;
`open_for_owner/3` is what ties the descriptor to the resolved owner's
lifetime rather than the running process's.
""".
-spec do_open(binary(), atom(), atom(), open_fun()) ->
    {ok, beamtalk_file_handle:t()} | {error, beamtalk_error:error()}.
do_open(Path, Mode, Selector, Open) ->
    case mode_options(Mode) of
        {ok, Options} ->
            case ensure_parent_dir(Mode, Path) of
                ok ->
                    case check_regular(Selector, Path) of
                        ok ->
                            %% Do NOT add `raw` to Options. A raw descriptor may
                            %% only be used by the process that opened it, and
                            %% `open:mode:` may open in a holder process —
                            %% every handle it hands back would fail with not_on_controlling_process.
                            %% See mode_options/1.
                            case Open(Path, Options) of
                                {ok, Fd} ->
                                    {ok, beamtalk_file_handle:new(Fd, Mode, Path)};
                                {error, Reason} ->
                                    {error,
                                        file_error(
                                            Selector,
                                            path_detail(Path),
                                            Reason,
                                            read_failures(),
                                            undefined
                                        )}
                            end;
                        {error, _} = NotRegular ->
                            NotRegular
                    end;
                {error, Reason} ->
                    {error,
                        file_error(
                            Selector,
                            path_detail(Path),
                            Reason,
                            [],
                            <<"Could not create directory">>
                        )}
            end;
        error ->
            Error = beamtalk_error:new(
                type_error,
                'File',
                Selector,
                <<"Mode must be #read, #write, #append, or #readWrite">>
            ),
            {error, beamtalk_error:with_details(Error, (path_detail(Path))#{mode => Mode})}
    end.

-doc """
Open a descriptor that lives exactly as long as `Owner`.

A non-`raw` descriptor is a `file_io_server` that monitors the process that
opened it and closes when that process dies. When `Owner` is the running
process, opening here gives that for free. Otherwise the running process is
not the owner — a per-statement REPL eval worker under a session owner — so a holder process
opens the descriptor and stays alive until either `Owner` or the descriptor
goes down. Its exit closes the descriptor if it is still open.

`beamtalk_file_handle_registry` still reclaims the handle on the owner's
`'DOWN'` and lists it for `openHandles`; the holder only guarantees the
descriptor never dies *earlier* than its owner, nor outlives it if the
registry has restarted and lost track of it.
""".
-spec open_for_owner(binary(), [file:mode()], pid()) -> {ok, pid()} | {error, term()}.
open_for_owner(Path, Options, Owner) when Owner =:= self() ->
    file:open(Path, Options);
open_for_owner(Path, Options, Owner) ->
    Caller = self(),
    Ref = make_ref(),
    {Holder, HolderMon} = spawn_monitor(fun() ->
        hold_descriptor(Caller, Ref, Path, Options, Owner)
    end),
    receive
        {Ref, Result} ->
            erlang:demonitor(HolderMon, [flush]),
            Result;
        {'DOWN', HolderMon, process, Holder, Reason} ->
            {error, Reason}
    end.

-doc "Body of the `open_for_owner/3` holder process.".
-spec hold_descriptor(pid(), reference(), binary(), [file:mode()], pid()) -> ok.
hold_descriptor(Caller, Ref, Path, Options, Owner) ->
    OwnerMon = erlang:monitor(process, Owner),
    case file:open(Path, Options) of
        {ok, Fd} ->
            FdMon = erlang:monitor(process, Fd),
            Caller ! {Ref, {ok, Fd}},
            receive
                {'DOWN', OwnerMon, process, _, _} -> ok;
                {'DOWN', FdMon, process, _, _} -> ok
            end;
        {error, _} = Error ->
            Caller ! {Ref, Error},
            ok
    end.

-doc """
Binary `file:open/2` options for each Beamtalk mode Symbol.

Deliberately **not** `raw`: a raw descriptor may only be used by the process
that opened it, and `open:mode:` may open in a holder process
(`open_for_owner/3`) rather than the caller's. The
handle it returns would be dead on arrival.
Non-raw descriptors are BEAM processes, so a handle stays usable wherever it is
held — the same property that lets `File lines:` streams outlive the open call.
""".
-spec mode_options(atom()) -> {ok, [file:mode()]} | error.
mode_options(read) -> {ok, [read, binary]};
mode_options(write) -> {ok, [write, binary]};
mode_options(append) -> {ok, [append, binary]};
mode_options(readWrite) -> {ok, [read, write, binary]};
mode_options(_) -> error.

-doc """
Refuse to open something that exists but is not a regular file.

A FIFO or character device never reports end-of-file, so `readAll` on one loops
forever. A directory
is rejected here too, turning a bare `eisdir` into a message that says what was
wrong.

A path that does not exist yet is fine: the write-capable modes create it.
""".
-spec check_regular(atom(), binary()) -> ok | {error, beamtalk_error:error()}.
check_regular(Selector, Path) ->
    %% read_file_info/1 follows symlinks, so a link to a regular file still opens
    %% and a link to a FIFO or device is refused. Not filelib:is_file/1: that is
    %% false for a FIFO or device, so it would let them through.
    case file:read_file_info(Path) of
        {ok, #file_info{type = regular}} ->
            ok;
        {error, _} ->
            %% Missing (the write modes create it) or unreadable: let the
            %% open itself report it.
            ok;
        {ok, #file_info{}} ->
            Error0 = beamtalk_error:new(
                io_error,
                'File',
                Selector,
                <<
                    "File handles are for regular files; a directory, FIFO or device "
                    "cannot be read to end-of-file"
                >>
            ),
            Error1 = beamtalk_error:with_message(
                Error0, <<"FileHandle path is not a regular file">>
            ),
            {error, beamtalk_error:with_details(Error1, path_detail(Path))}
    end.

-doc "Create missing parent directories for write-capable modes only.".
-spec ensure_parent_dir(atom(), binary()) -> ok | {error, term()}.
ensure_parent_dir(read, _Path) ->
    ok;
ensure_parent_dir(_Mode, Path) ->
    %% ensure_dir/1 creates the directories the *named file* sits in, and does
    %% not create the file itself — no need to join a placeholder onto dirname.
    filelib:ensure_dir(Path).

-doc """
Build the structured error for a failed OTP file operation (BT-3970).

The one place `File` turns a posix failure into a `#beamtalk_error{}`.
`Classified` maps the reasons a call site distinguishes to `{Reason, Kind,
Hint}`; any other reason is an `io_error` with `DefaultHint` (`undefined` for
none), and a read-only file system is named as such. The posix term is always kept as `details.reason`, so
`Exception>>reason` answers it (`#enoent`) whatever kind it was classified as.
""".
-spec file_error(atom(), map(), term(), [{atom(), atom(), binary()}], binary() | undefined) ->
    beamtalk_error:error().
file_error(Selector, Details, Reason, Classified, DefaultHint) ->
    {Kind, Hint} =
        case lists:keyfind(Reason, 1, Classified) of
            {_, ClassifiedKind, ClassifiedHint} -> {ClassifiedKind, ClassifiedHint};
            %% Of any operation. Not `permission_denied`: nobody may write there (the macOS system
            %% volume is one).
            false when Reason =:= erofs -> {io_error, <<"The file system is read-only">>};
            false -> {io_error, DefaultHint}
        end,
    Error = beamtalk_error:new(Kind, 'File', Selector, Hint),
    beamtalk_error:with_details(Error, Details#{reason => Reason}).

-doc "`file_error/5` as a `Result error:`.".
-spec file_error_result(
    atom(), map(), term(), [{atom(), atom(), binary()}], binary() | undefined
) -> beamtalk_result:t().
file_error_result(Selector, Details, Reason, Classified, DefaultHint) ->
    beamtalk_result:from_tagged_tuple(
        {error, file_error(Selector, Details, Reason, Classified, DefaultHint)}
    ).

-doc """
The `path` detail of a File error (BT-4229), via `text_detail/1`.

Recording it as a `String` makes `e details at: #path` equal the path the
caller passed.
""".
-spec path_detail(binary()) -> #{path := beamtalk_string:t() | binary()}.
path_detail(Path) ->
    #{path => text_detail(Path)}.

-doc """
A text error detail: a `String` when the bytes are valid UTF-8, else the raw
`Binary` (BT-4229).

Usually the bytes are the text of the caller's `String` argument, but every
File entry point also accepts a bare `Binary` path, which carries no UTF-8
guarantee; tagging it unchecked would forge an invalid `String` (BT-4170).
Shared with `beamtalk_file_handle:path_of/1`.
""".
-spec text_detail(binary()) -> beamtalk_string:t() | binary().
text_detail(Text) ->
    case beamtalk_primitive:is_utf8(Text) of
        true -> beamtalk_primitive:string_from_binary(Text);
        false -> Text
    end.

-doc "Classification for operations that read an existing file.".
-spec read_failures() -> [{atom(), atom(), binary()}].
read_failures() ->
    [
        {enoent, file_not_found, <<"Check that the file exists">>},
        {eacces, permission_denied, <<"Check file permissions">>}
    ].

-doc "Classification for operations that write a file whose directory exists.".
-spec write_failures() -> [{atom(), atom(), binary()}].
write_failures() ->
    [{eacces, permission_denied, <<"Check file permissions">>}].

%%% ============================================================================
%%% Directory Operations
%%% ============================================================================

-doc """
Test if a path refers to a directory.

Returns true if path exists and is a directory, false otherwise.
Does not raise errors (returns false for non-existent paths or non-binary input).
""".
-spec isDirectory(beamtalk_string:t() | binary()) -> boolean().
isDirectory({beamtalk_string, Path}) when is_binary(Path) ->
    filelib:is_dir(Path);
isDirectory(Path) when is_binary(Path) -> isDirectory({beamtalk_string, Path});
isDirectory(_) ->
    false.

-doc """
Test if a path refers to a regular file.

Returns true if path exists and is a regular file, false otherwise.
Does not raise errors (returns false for non-existent paths or non-binary input).
""".
-spec isFile(beamtalk_string:t() | binary()) -> boolean().
isFile({beamtalk_string, Path}) when is_binary(Path) ->
    filelib:is_regular(Path);
isFile(Path) when is_binary(Path) -> isFile({beamtalk_string, Path});
isFile(_) ->
    false.

-doc """
Test if a path is itself a symbolic link, without following it.

Returns false for anything else, including a missing path and a platform or
file system with no symbolic links.

A path that is not a String raises `type_error`. That differs on purpose from
`isFile/1` and `isDirectory/1`, which answer false.
""".
-spec isSymlink(beamtalk_string:t() | binary()) -> boolean().
isSymlink(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'isSymlink:', ?PATH_HINT),
    case file:read_link_info(Path) of
        {ok, #file_info{type = symlink}} -> true;
        _ -> false
    end.

-doc """
The type of the entry at a path, without following a symbolic link.

Returns a Result ok map holding `file`, `directory`, `symlink` or `other`.
""".
-spec entryType(beamtalk_string:t() | binary()) -> beamtalk_result:t().
entryType(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'entryType:', ?PATH_HINT),
    case file:read_link_info(Path) of
        {ok, #file_info{type = Type}} ->
            beamtalk_result:from_tagged_tuple({ok, entry_type(Type)});
        {error, Reason} ->
            file_error_result(
                'entryType:', path_detail(Path), Reason, entry_failures(), undefined
            )
    end.

-spec entry_type(device | directory | other | regular | symlink | undefined) ->
    file | directory | symlink | other.
entry_type(regular) -> file;
entry_type(directory) -> directory;
entry_type(symlink) -> symlink;
entry_type(_) -> other.

-doc """
The type, size, owner-execute bit, permission bits, inode and device of the
entry at a path, without following a symbolic link. `inode` and `device` are nil
on Windows, where Erlang answers 0 for the inode and the drive's number for the
device.

Returns a Result ok map holding a `FileInfo`. A symbolic link answers for the
link itself: `size` is that of the link, and it is never executable (the
permission bits of a link mean nothing). For the same reason `mode` is nil for
a link. It is nil on Windows too, where Erlang makes one up from the read-only
attribute.
""".
-spec info(beamtalk_string:t() | binary()) -> beamtalk_result:t().
info(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'info:', ?PATH_HINT),
    case file:read_link_info(Path) of
        {ok, #file_info{type = Type, size = Size, mode = Mode} = Info} ->
            {Inode, Device} = identity(os:type(), Info),
            beamtalk_result:from_tagged_tuple(
                {ok, #{
                    ?BT_CLASS_TAG_KEY => 'FileInfo',
                    type => entry_type(Type),
                    size => Size,
                    isExecutable => Type =:= regular andalso Mode band ?S_IXUSR =/= 0,
                    mode => permission_bits(os:type(), Type, Mode),
                    inode => Inode,
                    device => Device
                }}
            );
        {error, Reason} ->
            file_error_result('info:', path_detail(Path), Reason, entry_failures(), undefined)
    end.

-doc """
The size in bytes of the file at a path, following symbolic links.

Returns a Result ok map holding an Integer. A directory is an `io_error`
(`eisdir`): the number the system has for one is not the size of its contents,
and differs from system to system.
""".
-spec size(beamtalk_string:t() | binary()) -> beamtalk_result:t().
size(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'size:', ?PATH_HINT),
    case file:read_file_info(Path) of
        {ok, #file_info{type = directory}} ->
            Classified = [{eisdir, io_error, <<"Path is a directory, not a file">>}],
            file_error_result('size:', path_detail(Path), eisdir, Classified, undefined);
        {ok, #file_info{size = Size}} ->
            beamtalk_result:from_tagged_tuple({ok, Size});
        {error, Reason} ->
            file_error_result('size:', path_detail(Path), Reason, entry_failures(), undefined)
    end.

-spec identity({atom(), atom()}, #file_info{}) ->
    {non_neg_integer() | nil, non_neg_integer() | nil}.
identity({win32, _}, _Info) -> {nil, nil};
identity(_Os, #file_info{inode = Inode, major_device = Device}) -> {Inode, Device}.

-spec permission_bits({atom(), atom()}, atom(), non_neg_integer()) -> non_neg_integer() | nil.
permission_bits({win32, _}, _Type, _Mode) -> nil;
permission_bits(_Os, symlink, _Mode) -> nil;
permission_bits(_Os, _Type, Mode) -> Mode band ?PERMISSION_BITS.

-doc """
The target of a symbolic link, as stored in the link (not resolved).

Returns a Result ok map holding the target String. A target that is not valid
UTF-8 is a `parse_error` whose `target` detail holds its bytes.
""".
-spec readLink(beamtalk_string:t() | binary()) -> beamtalk_result:t().
readLink(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'readLink:', ?PATH_HINT),
    case link_target(os:type(), Path) of
        {ok, Target0} ->
            Target = beamtalk_native_text:from_native(Target0),
            case beamtalk_primitive:is_utf8(Target) of
                true ->
                    beamtalk_result:from_tagged_tuple(
                        {ok, beamtalk_primitive:string_from_binary(Target)}
                    );
                false ->
                    encoding_error_result(
                        'readLink:',
                        <<"Link target is not valid UTF-8; its bytes are in the #target detail">>,
                        (path_detail(Path))#{target => Target}
                    )
            end;
        {error, Reason} ->
            file_error_result(
                'readLink:',
                path_detail(Path),
                Reason,
                [
                    {einval, io_error, <<"Path is not a symbolic link">>},
                    {enotsup, io_error, <<
                        "The beamtalk-exec helper, which reads links on Windows, was not found; "
                        "put it on PATH or set BEAMTALK_EXEC_PORT_BIN"
                    >>},
                    {eio, io_error, <<"The link could not be read">>}
                    | entry_failures()
                ],
                undefined
            )
    end.

-doc """
The target stored in the link at `Path`, for the given `os:type/0`.

On Windows `file:read_link_all/1` does not read the link: it opens what the
link points at and answers that file's final path, so a broken link is
`enoent` and a relative target comes back absolute (BT-6821). The
`beamtalk-exec` helper reads it instead, and `\\` becomes `/`, as in every
other path OTP answers there.
""".
-spec link_target({atom(), atom()}, binary()) -> {ok, file:filename_all()} | {error, term()}.
link_target({win32, _}, Path) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = symlink}} ->
            stored_link_target(Path);
        {ok, _} ->
            {error, einval};
        {error, _} = Error ->
            Error
    end;
link_target(_, Path) ->
    %% `read_link_all`, not `read_link`: the latter fails on a target that is
    %% not valid in the file name encoding.
    file:read_link_all(Path).

-doc """
The target stored in the Windows link `Path`, read by the `beamtalk-exec`
helper, whether or not the target exists. Any error means that it could not be
read; `Path` may then not be a link at all.
""".
-spec stored_link_target(binary()) -> {ok, binary()} | {error, enotsup | eio}.
stored_link_target(Path) ->
    case beamtalk_exec_port:read_link(Path) of
        {ok, Target} -> {ok, windows_target(Target)};
        {error, _} = Error -> Error
    end.

-doc """
A target as Windows stores it, in the form OTP answers a path there: `/`
between names, and no `\\\\?\\` in front of a drive or a network share, which
the helper answers for every absolute target. The prefix stays where the path
means nothing without it (`\\\\?\\Volume{…}`).
""".
-spec windows_target(binary()) -> binary().
windows_target(Target) ->
    Plain =
        case Target of
            <<"\\\\?\\UNC\\", Share/binary>> -> <<"\\\\", Share/binary>>;
            <<"\\\\?\\", Drive, ":", Rest/binary>> -> <<Drive, ":", Rest/binary>>;
            _ -> Target
        end,
    binary:replace(Plain, <<"\\">>, <<"/">>, [global]).

-doc "Classification for operations that look at a directory entry itself.".
-spec entry_failures() -> [{atom(), atom(), binary()}].
entry_failures() ->
    [
        {enoent, file_not_found, <<"Check that the path exists">>},
        {enotdir, not_a_directory, <<"A parent in the path is not a directory">>},
        {eacces, permission_denied, <<"Check directory permissions">>}
    ].

-doc "Classification for operations on an existing directory.".
-spec directory_failures() -> [{atom(), atom(), binary()}].
directory_failures() ->
    [
        {enoent, directory_not_found, <<"Check that the directory exists">>},
        {enotdir, not_a_directory, <<"Path is not a directory">>},
        {eacces, permission_denied, <<"Check directory permissions">>}
    ].

-doc "A `parse_error` Result for file system text that is not valid UTF-8.".
-spec encoding_error_result(atom(), binary(), map()) -> beamtalk_result:t().
encoding_error_result(Selector, Hint, Details) ->
    Error0 = beamtalk_error:new(parse_error, 'File', Selector, Hint),
    Error = beamtalk_error:with_details(Error0, Details),
    beamtalk_result:from_tagged_tuple({error, Error}).

-doc """
Create a directory. Returns a Result error if the parent does not exist.

Returns a Result ok map on success, Result error map on failure.
""".
-spec mkdir(beamtalk_string:t() | binary()) -> beamtalk_result:t().
mkdir(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'mkdir:', ?PATH_HINT),
    case file:make_dir(Path) of
        ok ->
            beamtalk_result:from_tagged_tuple({ok, nil});
        {error, Reason} ->
            file_error_result(
                'mkdir:',
                path_detail(Path),
                Reason,
                [
                    {enoent, directory_not_found, <<"Parent directory does not exist">>},
                    {eexist, already_exists, <<"Directory already exists">>},
                    {eacces, permission_denied, <<"Check directory permissions">>}
                ],
                undefined
            )
    end.

-doc """
Create a directory and all missing parent directories.

Returns a Result ok map on success, Result error map on failure.
""".
-spec mkdirAll(beamtalk_string:t() | binary()) -> beamtalk_result:t().
mkdirAll(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'mkdirAll:', ?PATH_HINT),
    %% filelib:ensure_path/1 creates the full path including the final component
    case filelib:ensure_path(Path) of
        ok ->
            beamtalk_result:from_tagged_tuple({ok, nil});
        {error, Reason} ->
            file_error_result(
                'mkdirAll:',
                path_detail(Path),
                Reason,
                [{eacces, permission_denied, <<"Check directory permissions">>}],
                undefined
            )
    end.

-doc """
List entries in a directory as a List (Beamtalk array) of Strings.

Returns only entry names (not full paths). Returns a Result error map
if the directory does not exist or cannot be read.

An entry name that is not valid UTF-8 cannot be a String, so it makes the
whole call a `parse_error` rather than being left out: `invalidNames` holds
those names as Binaries and `entries` the other names.
""".
-spec listDirectory(beamtalk_string:t() | binary()) -> beamtalk_result:t().
listDirectory(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'listDirectory:', ?PATH_HINT),
    %% Check for regular file first: file:list_dir/1 returns different
    %% error codes on different OSes when given a file path. By checking
    %% filelib:is_regular/1 upfront we get a consistent not_a_directory
    %% error on all platforms.
    case filelib:is_regular(Path) of
        true ->
            list_error_result(Path, enotdir);
        false ->
            %% `list_dir_all`, not `list_dir`: the latter skips names that are
            %% not valid in the file name encoding.
            case file:list_dir_all(Path) of
                {ok, Entries} ->
                    list_result(Path, [beamtalk_native_text:from_native(E) || E <- Entries]);
                {error, Reason} ->
                    list_error_result(Path, Reason)
            end
    end.

-spec list_error_result(binary(), term()) -> beamtalk_result:t().
list_error_result(Path, Reason) ->
    file_error_result(
        'listDirectory:', path_detail(Path), Reason, directory_failures(), undefined
    ).

-spec list_result(binary(), [binary()]) -> beamtalk_result:t().
list_result(Path, Names) ->
    {Valid, Invalid} = lists:partition(fun beamtalk_primitive:is_utf8/1, Names),
    Strings = [beamtalk_primitive:string_from_binary(N) || N <- Valid],
    case Invalid of
        [] ->
            beamtalk_result:from_tagged_tuple({ok, Strings});
        _ ->
            encoding_error_result(
                'listDirectory:',
                <<
                    "Directory holds names that are not valid UTF-8; "
                    "see the #invalidNames and #entries details"
                >>,
                (path_detail(Path))#{invalidNames => Invalid, entries => Strings}
            )
    end.

-doc """
Delete a file or empty directory. A symbolic link is removed itself, whatever
it points at, and its target is left alone.

Returns a Result ok map on success, Result error map on failure.
The entry type comes from `file:read_link_info/1`, which does not follow a
link (BT-6783), because file:delete/1 returns {error, eperm} for directories
on Linux (not {error, eisdir} as documented in some OTP versions).
""".
-spec delete(beamtalk_string:t() | binary()) -> beamtalk_result:t().
delete(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'delete:', ?PATH_HINT),
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} ->
            %% It's a directory — del_dir only succeeds if empty
            case file:del_dir(Path) of
                ok ->
                    beamtalk_result:from_tagged_tuple({ok, nil});
                {error, DirReason} ->
                    %% enotempty on POSIX, eexist on some OTP/Linux versions
                    NotEmptyHint = <<"Directory is not empty; use deleteAll:">>,
                    file_error_result(
                        'delete:',
                        path_detail(Path),
                        DirReason,
                        [
                            {enotempty, not_empty, NotEmptyHint},
                            {eexist, not_empty, NotEmptyHint},
                            {eacces, permission_denied, <<"Check permissions">>}
                        ],
                        undefined
                    )
            end;
        Info ->
            %% A file, a link, or a non-existent path
            case beamtalk_file_tree:delete_non_directory(Path, Info) of
                ok ->
                    beamtalk_result:from_tagged_tuple({ok, nil});
                {error, Reason} ->
                    file_error_result(
                        'delete:',
                        path_detail(Path),
                        Reason,
                        [
                            {enoent, file_not_found, <<"File or directory does not exist">>},
                            {eacces, permission_denied, <<"Check file permissions">>}
                        ],
                        undefined
                    )
            end
    end.

-doc """
Recursively delete a directory tree.

Returns a Result ok map on success, Result error map on failure.
""".
-spec deleteAll(beamtalk_string:t() | binary()) -> beamtalk_result:t().
deleteAll(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'deleteAll:', ?PATH_HINT),
    case beamtalk_file_tree:delete(Path) of
        ok ->
            beamtalk_result:from_tagged_tuple({ok, nil});
        {error, Reason} ->
            file_error_result(
                'deleteAll:',
                path_detail(Path),
                Reason,
                [
                    {follows_link, io_error, <<
                        "A link with a trailing / names the directory it points at; nothing was "
                        "deleted. Write it without the / to delete the link"
                    >>},
                    {enoent, file_not_found, <<"Path does not exist">>},
                    {eacces, permission_denied, <<"Check permissions">>}
                ],
                undefined
            )
    end.

-doc """
Rename or move a file or directory.

Returns a Result ok map on success, Result error map on failure.
""".
-spec rename(beamtalk_string:t() | binary(), To :: beamtalk_string:t() | binary()) ->
    beamtalk_result:t().
rename(From, To) ->
    do_rename(
        beamtalk_text:unwrap_or_raise(From, 'File', 'rename:to:', ?PATH_HINT),
        beamtalk_text:unwrap_or_raise(
            To, 'File', 'rename:to:', <<"Destination must be a String">>
        )
    ).

-spec do_rename(binary(), binary()) -> beamtalk_result:t().
do_rename(From, To) ->
    case beamtalk_file_replace:rename(From, To) of
        ok ->
            beamtalk_result:from_tagged_tuple({ok, nil});
        {error, Reason} ->
            file_error_result(
                'rename:to:',
                #{from => text_detail(From), to => text_detail(To)},
                Reason,
                [
                    {enoent, file_not_found, <<"Source path does not exist">>},
                    {eacces, permission_denied, <<"Check permissions">>}
                ],
                undefined
            )
    end.

-doc """
Resolve a relative path to its absolute path.

Returns a Result ok map with the absolute path as a String.
""".
-spec absolutePath(beamtalk_string:t() | binary()) -> beamtalk_result:t().
absolutePath(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'absolutePath:', ?PATH_HINT),
    case filename:pathtype(Path) of
        absolute ->
            absolute_path_result(Path, Path);
        _ ->
            %% Join as bytes: `filename` would re-encode a charlist cwd, which
            %% double-encodes it in a `latin1` VM.
            absolute_path_result(Path, filename:absname(Path, cwd_bytes('absolutePath:')))
    end.

-spec absolute_path_result(binary(), binary()) -> beamtalk_result:t().
absolute_path_result(Path, AbsPath) ->
    case beamtalk_primitive:is_utf8(AbsPath) of
        true ->
            beamtalk_result:from_tagged_tuple(
                {ok, beamtalk_primitive:string_from_binary(AbsPath)}
            );
        false ->
            encoding_error_result(
                'absolutePath:',
                <<"Absolute path is not valid UTF-8; its bytes are in the #absolute detail">>,
                (path_detail(Path))#{absolute => AbsPath}
            )
    end.

-doc """
The path without its last part: `<<".">>` for a bare name, the root for the root.
Works on the text alone, as `fileName/1` and `extension/1` do.
""".
-spec parentDirectory(beamtalk_string:t() | binary()) -> beamtalk_string:t().
parentDirectory(Path) ->
    {Root, Directory, _Name} = path_parts(Path, 'parentDirectory:'),
    beamtalk_primitive:string_from_binary(
        case <<Root/binary, Directory/binary>> of
            <<>> -> <<".">>;
            Parent -> Parent
        end
    ).

-doc "The last part of a path, empty for the root.".
-spec fileName(beamtalk_string:t() | binary()) -> beamtalk_string:t().
fileName(Path) ->
    {_Root, _Directory, Name} = path_parts(Path, 'fileName:'),
    beamtalk_primitive:string_from_binary(Name).

-doc """
The last part of a path from its last dot on, or empty without one. Dots at the start
of the name (`.bashrc`, `..`) begin no extension.
""".
-spec extension(beamtalk_string:t() | binary()) -> beamtalk_string:t().
extension(Path) ->
    {_Root, _Directory, Name} = path_parts(Path, 'extension:'),
    Stem = string:trim(Name, leading, "."),
    beamtalk_primitive:string_from_binary(
        case binary:matches(Stem, <<".">>) of
            [] ->
                <<>>;
            Dots ->
                {Last, 1} = lists:last(Dots),
                binary:part(Stem, Last, byte_size(Stem) - Last)
        end
    ).

-spec path_parts(beamtalk_string:t() | binary(), atom()) -> {binary(), binary(), binary()}.
path_parts(Path, Selector) ->
    {Family, _} = os:type(),
    split_path(beamtalk_text:unwrap_or_raise(Path, 'File', Selector, ?PATH_HINT), Family).

%% The root of a path, the directory below it and the name, without the separators
%% around them. Not `filename:split/1`: that rewrites a Windows path (`\` to `/`, the
%% drive in lower case), and `filename:dirname/1` takes a trailing separator for a part.
-spec split_path(binary(), unix | win32) -> {binary(), binary(), binary()}.
split_path(Path, Family) ->
    {Root, Rest0} = split_root(Path, Family),
    Rest = without_trailing_separators(Rest0, Family),
    case binary:matches(Rest, separators(Family)) of
        [] ->
            {Root, <<>>, Rest};
        Found ->
            {Last, 1} = lists:last(Found),
            <<Directory:Last/binary, _, Name/binary>> = Rest,
            {Root, without_trailing_separators(Directory, Family), Name}
    end.

%% `/`; on Windows also a drive (`C:`, `C:\`) and a network share (`\\host\share\`).
-spec split_root(binary(), unix | win32) -> {binary(), binary()}.
split_root(Path, Family) ->
    Pattern =
        case Family of
            unix ->
                "^(/)/*";
            win32 ->
                "^([a-zA-Z]:[/\\\\]?|[/\\\\]{2}[^/\\\\]+[/\\\\]+[^/\\\\]+[/\\\\]?|[/\\\\])[/\\\\]*"
        end,
    case re:run(Path, Pattern) of
        {match, [{0, Skip}, {0, Length}]} ->
            <<_:Skip/binary, Rest/binary>> = Path,
            {binary:part(Path, 0, Length), Rest};
        nomatch ->
            {<<>>, Path}
    end.

-spec separators(unix | win32) -> [binary(), ...].
separators(unix) -> [<<"/">>];
separators(win32) -> [<<"/">>, <<"\\">>].

-spec without_trailing_separators(binary(), unix | win32) -> binary().
without_trailing_separators(<<>>, _Family) ->
    <<>>;
without_trailing_separators(Path, Family) ->
    Size = byte_size(Path) - 1,
    <<Shorter:Size/binary, Last/binary>> = Path,
    case lists:member(Last, separators(Family)) of
        true -> without_trailing_separators(Shorter, Family);
        false -> Path
    end.

-doc """
Get the last modification time of a file.

Returns a Result ok map with a DateTime on success, or a Result error map
if the file does not exist.
""".
-spec lastModified(beamtalk_string:t() | binary()) -> beamtalk_result:t().
lastModified(Path0) ->
    Path = beamtalk_text:unwrap_or_raise(Path0, 'File', 'lastModified:', ?PATH_HINT),
    case filelib:last_modified(Path) of
        0 ->
            Error0 = beamtalk_error:new(
                file_not_found, 'File', 'lastModified:', <<"Check that the file exists">>
            ),
            Error = beamtalk_error:with_details(Error0, path_detail(Path)),
            beamtalk_result:from_tagged_tuple({error, Error});
        LocalTime ->
            %% filelib:last_modified/1 returns local time; convert to UTC
            %% for consistency with DateTime now (which uses calendar:universal_time).
            {{Y, Mo, D}, {H, Mi, S}} =
                case calendar:local_time_to_universal_time_dst(LocalTime) of
                    [UtcTime] -> UtcTime;
                    [_DstTime, StdTime] -> StdTime;
                    %% fallback: keep local time if conversion fails
                    [] -> LocalTime
                end,
            DT = beamtalk_datetime:year(Y, Mo, D, H, Mi, S),
            beamtalk_result:from_tagged_tuple({ok, DT})
    end.

-doc """
Return the current working directory.

Returns the current working directory as a String (absolute path).
""".
-spec 'cwd'() -> beamtalk_string:t().
'cwd'() ->
    directory_string(
        cwd_bytes('cwd'), 'cwd', <<"Current working directory is not valid UTF-8">>
    ).

-doc "`Dir` as a String, raising `parse_error` when its bytes are not UTF-8.".
-spec directory_string(binary(), atom(), binary()) -> beamtalk_string:t().
directory_string(Dir, Selector, Hint) ->
    case beamtalk_primitive:is_utf8(Dir) of
        true ->
            beamtalk_primitive:string_from_binary(Dir);
        false ->
            Error0 = beamtalk_error:new(parse_error, 'File', Selector, Hint),
            beamtalk_error:raise(beamtalk_error:with_details(Error0, #{path => Dir}))
    end.

-doc "The current working directory, as the bytes on disk.".
-spec cwd_bytes(atom()) -> binary().
cwd_bytes(Selector) ->
    case file:get_cwd() of
        {ok, Dir} ->
            beamtalk_native_text:from_native(Dir);
        {error, Reason} ->
            Error0 = beamtalk_error:new(
                io_error, 'File', Selector, <<"Could not determine current working directory">>
            ),
            beamtalk_error:raise(beamtalk_error:with_details(Error0, #{reason => Reason}))
    end.

-doc """
Return the OS temporary directory path.

Returns the system temp directory as a String, with any trailing path
separator stripped — macOS's `$TMPDIR` is conventionally set WITH a
trailing `/` (e.g. `/var/folders/xx/yyyyyyyy/T/`) while Linux/Windows
temp-dir sources typically are not, and a caller comparing this value
against another path (rather than only concatenating onto it) needs one
consistent contract across platforms.
""".
-spec 'tempDirectory'() -> beamtalk_string:t().
'tempDirectory'() ->
    %% Check standard environment variables, fall back to platform-appropriate temp dir
    Dir =
        case [V || Var <- ["TMPDIR", "TMP", "TEMP"], V <- [os:getenv(Var)], V =/= false] of
            [First | _] -> First;
            [] -> default_temp_dir(os:type())
        end,
    directory_string(
        beamtalk_native_text:from_native(strip_trailing_separator(Dir)),
        'tempDirectory',
        <<"Temporary directory path is not valid UTF-8">>
    ).

default_temp_dir({win32, _}) -> "C:\\Windows\\Temp";
default_temp_dir(_) -> "/tmp".

%% Strips a single trailing `/` or `\` from Dir, leaving a root untouched:
%% either a lone Unix root separator (e.g. `"/"`) or a Windows drive root
%% (e.g. `"C:\"`) — stripping the latter's separator would leave `"C:"`,
%% which names the current directory on that drive, not its root, so it is
%% not an equivalent path.
-spec strip_trailing_separator(string()) -> string().
strip_trailing_separator(Dir) ->
    case lists:reverse(Dir) of
        [Sep | Rest] when Rest =/= [], Sep =:= $/ orelse Sep =:= $\\ ->
            case is_drive_root(Rest) of
                true -> Dir;
                false -> lists:reverse(Rest)
            end;
        _ ->
            Dir
    end.

%% `Rest` is Dir reversed with its trailing separator already dropped —
%% true when what remains is exactly a drive letter followed by `:`
%% (reversed: `:` then the letter), i.e. Dir was a Windows drive root.
-spec is_drive_root(string()) -> boolean().
is_drive_root([$:, Letter]) when
    (Letter >= $A andalso Letter =< $Z) orelse (Letter >= $a andalso Letter =< $z)
->
    true;
is_drive_root(_) ->
    false.

%%% ============================================================================
%%% FFI Shims
%%%
%%% The (Erlang beamtalk_file) FFI and `self delegate` resolve through
%%% beamtalk_erlang_proxy:native_call, which names the function with
%%% selector_to_function/1 (first keyword, trailing colon stripped). These
%%% colon-free functions are the implementations, not forwarders:
%%%
%%%   (Erlang beamtalk_file) exists: path          → exists/1
%%%   (Erlang beamtalk_file) readAll: path         → readAll/1
%%%   (Erlang beamtalk_file) writeAll: p contents: t → writeAll/2
%%%   (Erlang beamtalk_file) appendAll: p contents: t → appendAll/2
%%%   (Erlang beamtalk_file) readBinary: path      → readBinary/1
%%%   (Erlang beamtalk_file) writeBinary: p contents: b → writeBinary/2
%%%   (Erlang beamtalk_file) appendBinary: p contents: b → appendBinary/2
%%%   (Erlang beamtalk_file) writeNew: p contents: t → writeNew/2
%%%   (Erlang beamtalk_file) writeNew: p contents: t mode: m → writeNew/3
%%%   (Erlang beamtalk_file) writeNewBinary: p contents: b → writeNewBinary/2
%%%   (Erlang beamtalk_file) writeNewBinary: p contents: b mode: m → writeNewBinary/3
%%%   (Erlang beamtalk_file) setMode: path mode: m → setMode/2
%%%   (Erlang beamtalk_file) syncDirectory: path   → syncDirectory/1
%%%   (Erlang beamtalk_file) lines: path           → lines/1
%%%   (Erlang beamtalk_file) open: path do: block  → open/2
%%%   (Erlang beamtalk_file) open: path mode: m    → open/2
%%%   (Erlang beamtalk_file) open: p mode: m do: b → open/3
%%%   (Erlang beamtalk_file) isDirectory: path     → isDirectory/1
%%%   (Erlang beamtalk_file) isFile: path          → isFile/1
%%%   (Erlang beamtalk_file) info: path            → info/1
%%%   (Erlang beamtalk_file) size: path            → size/1
%%%   (Erlang beamtalk_file) mkdir: path           → mkdir/1
%%%   (Erlang beamtalk_file) mkdirAll: path        → mkdirAll/1
%%%   (Erlang beamtalk_file) listDirectory: path   → listDirectory/1
%%%   (Erlang beamtalk_file) delete: path          → delete/1
%%%   (Erlang beamtalk_file) deleteAll: path       → deleteAll/1
%%%   (Erlang beamtalk_file) rename: from to: to   → rename/2
%%%   (Erlang beamtalk_file) absolutePath: path     → absolutePath/1
%%%   (Erlang beamtalk_file) parentDirectory: path → parentDirectory/1
%%%   (Erlang beamtalk_file) fileName: path        → fileName/1
%%%   (Erlang beamtalk_file) extension: path       → extension/1
%%%   (Erlang beamtalk_file) lastModified: path    → lastModified/1
%%%   (Erlang beamtalk_file) handleLines: handle   → handleLines/1
%%%   (Erlang beamtalk_file) cwd                   → 'cwd'/0 (direct)
%%%   (Erlang beamtalk_file) tempDirectory         → 'tempDirectory'/0 (direct)
%%%   (Erlang beamtalk_file) openHandles           → 'openHandles'/0 (direct)
%%% ============================================================================

%% `open:do:` and `open:mode:` both lower to the arity-2 shim (the shim name is
%% the first keyword), so they are told apart by their second argument: a Block
%% is a fun, a mode is a Symbol.
%%
%% These two shims have a second caller beyond the inline FFI: ADR
%% 0109 compiles `File open:…do:` straight to `native_call(beamtalk_file, open,
%% …)` so the user's block runs in the caller rather than the File class
%% process. Removing the fun clause below would send those call sites to
%% `open:mode:` with a fun as the mode.
%%
%% Every atom goes to `open:mode:`, not just the four valid modes. A misspelled
%% mode is the common mistake, and `open:mode:` answers it with a `Result
%% error:` naming all four — far better than a raise claiming the Symbol you
%% passed is not a Symbol. The cost is that `File open: p do: nil` (nil and the
%% booleans are atoms too) is reported against `open:mode:`, but passing a
%% non-Block as a block is the rarer and more obviously broken call, and the
%% message still names what a valid mode looks like.
-spec open(beamtalk_string:t() | binary(), Do :: fun((map()) -> term()) | atom()) ->
    beamtalk_result:t().
open(Path, Block) when is_function(Block, 1) ->
    'open:do:'(Path, Block);
open(Path, Mode) when is_atom(Mode) ->
    'open:mode:'(Path, Mode);
open(_Path, _Other) ->
    %% Deliberately no selector on the error: we cannot tell which of
    %% `open:do:` / `open:mode:` was meant, and a made-up `open:` would mislead
    %% anyone reading the record's selector field. The message names both.
    Error0 = beamtalk_error:new(type_error, 'File'),
    Error1 = beamtalk_error:with_message(
        Error0, <<"File 'open:': second argument is neither a Block nor a mode Symbol">>
    ),
    beamtalk_error:raise(
        beamtalk_error:with_hint(
            Error1,
            <<
                "Pass a 1-argument Block for 'open:do:', or one of #read, #write, "
                "#append, #readWrite for 'open:mode:'"
            >>
        )
    ).

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc """
Return a lazy Stream of lines from a FileHandle.

The Stream reads lines from the already-open file handle, so it is bounded by
that handle's lifetime — the enclosing block for `open:do:` / `open:mode:do:`,
or the caller's `close` for a handle from `open:mode:`.
""".
-spec handleLines(file_handle()) -> beamtalk_stream:t().
handleLines(#{?BT_CLASS_TAG_KEY := 'FileHandle'} = Handle) ->
    %% `lines` returns a Stream, not a Result, so a closed or
    %% write-only handle has to raise. Reading a write-only descriptor crashes
    %% the file_io_server, silently breaking every later write on the handle —
    %% and a closed one would surface only as a mysteriously empty stream.
    ok = beamtalk_file_handle:ensure_readable(Handle, 'lines'),
    make_line_stream_from_handle(Handle).

%%% ============================================================================
%%% Stream Generator Helpers
%%% ============================================================================

-doc "Create a Stream of lines from a file path, with finalizer-based cleanup.".
-spec make_line_stream(pid(), binary()) -> beamtalk_stream:t().
make_line_stream(Fd, Path) ->
    Gen = make_line_gen_no_close(line_reader(Fd, beamtalk_file_cursor:new())),
    Desc = iolist_to_binary([<<"File.lines('">>, Path, <<"')">>]),
    Finalizer = fun() -> file:close(Fd) end,
    beamtalk_stream:make_stream(Gen, Desc, Finalizer).

-doc """
Create a Stream of lines from an already-open file handle.
Used by handle lines within open:do: blocks.
""".
-spec make_line_stream_from_handle(file_handle()) -> beamtalk_stream:t().
make_line_stream_from_handle(#{fd := Fd} = Handle) ->
    %% A handle opened before a code upgrade has no cursor.
    Gen = make_line_gen_no_close(line_reader(Fd, maps:get(cursor, Handle, undefined))),
    beamtalk_stream:make_stream(Gen, <<"FileHandle.lines">>).

-doc """
How to read the next line of a descriptor: answers it and the next reader.

A regular file is read a chunk at a time (`beamtalk_file_cursor`), which is
several times faster than one request per line (BT-6631). A FIFO or a device is
read with `file:read_line/1`: a chunk would hold its lines back until the writer
has sent a whole one (BT-6643), and it has no position to go back to.
""".
-spec line_reader(file:io_device(), beamtalk_file_cursor:t() | undefined) -> line_reader().
line_reader(Fd, Cursor) ->
    case Cursor =/= undefined andalso file:read_file_info(Fd) of
        {ok, #file_info{type = regular}} -> {chunks, Fd, Cursor, none};
        _ -> {lines, Fd}
    end.

-spec read_line(line_reader()) -> {ok, binary(), line_reader()} | eof | {error, term()}.
read_line({chunks, Fd, Cursor, Buffer}) ->
    case beamtalk_file_cursor:next_line(Fd, Cursor, Buffer) of
        {ok, Line, Buffer1} -> {ok, Line, {chunks, Fd, Cursor, Buffer1}};
        Other -> Other
    end;
read_line({lines, Fd} = Reader) ->
    case file:read_line(Fd) of
        {ok, Line} -> {ok, Line, Reader};
        Other -> Other
    end.

-doc """
Generator that reads lines without closing (handle managed by finalizer or open:do:).
""".
-spec make_line_gen_no_close(line_reader()) ->
    fun(() -> {beamtalk_string:t(), fun()} | done).
make_line_gen_no_close(Reader) ->
    fun() ->
        case read_line(Reader) of
            {ok, Line, Reader1} ->
                %% BT-4170: `File lines:` answers `Stream(String)` — each line
                %% is only text when valid UTF-8. A stream has no per-element
                %% error channel, so an invalid line raises `parse_error`
                %% (naming `lines:`) at consumption time.
                Stripped = beamtalk_console:strip_eol(Line),
                Tagged =
                    case beamtalk_binary:check_utf8(Stripped) of
                        {ok, Valid} ->
                            beamtalk_primitive:string_from_binary(Valid);
                        {error, Offset} ->
                            Error0 = beamtalk_error:new(
                                parse_error,
                                'File',
                                'lines:',
                                <<"File contains a line that is not valid UTF-8">>
                            ),
                            beamtalk_error:raise(
                                beamtalk_error:with_details(Error0, #{offset => Offset})
                            )
                    end,
                {Tagged, make_line_gen_no_close(Reader1)};
            eof ->
                done;
            {error, Reason} ->
                ?LOG_WARNING("File stream read error", #{
                    reason => Reason, domain => [beamtalk, stdlib]
                }),
                done
        end
    end.
