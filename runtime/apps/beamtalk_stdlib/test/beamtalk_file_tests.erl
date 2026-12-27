%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_tests).
-beamtalk_path_sensitive(true).

-moduledoc """
EUnit tests for beamtalk_file module.

Tests cover:
- File existence checks (exists:/1)
- File read/write operations and error paths
- Binary I/O (readBinary:/writeBinary:/appendBinary:)
- Stream creation (lines:/1) including large files
- Block-scoped handles (open:do:/2)
- Directory operations (mkdir:/mkdirAll:/listDirectory:/delete:/deleteAll:)
- File rename and overwrite (rename:to:/2)
- Permission denied error paths (Unix)
- FFI shims (exists/1, readAll/1, handleLines/1, etc.)
- strip_newline/1 edge cases
- Type error guards
- Absolute path operations and normalization (ADR 0063)
- Unicode roundtrip and large file handling
- tempDirectory/0 validation
""".

-export([non_ascii_scenario/1, ok_or_kind_and_hint_text/1]).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% Test Helpers
%%% ============================================================================

-doc """
Path for scratch entry `Name` under the OS temp dir, unique to this VM
(BT-5035). Never a relative name in the working directory: that collided
with a concurrent `rebar3 eunit` in the same checkout and leaked into the tree
when the VM was killed.
""".
bt_path(Name) ->
    filename:join(beamtalk_test_fs:base_dir(), "bt_file_" ++ os:getpid() ++ "_" ++ Name).

-doc "Create a temporary file with given contents, run Fun, then clean up.".
with_temp_file(Name, Contents, Fun) ->
    ok = file:write_file(Name, Contents),
    try
        Fun()
    after
        file:delete(Name)
    end.

%% Returns true when the EUnit process is running as the Unix root user.
%% Root bypasses POSIX permission bits, so tests that chmod a file to 0o000
%% (or a directory to 0o555) and expect `permission_denied` would otherwise
%% spuriously fail. Used by the *_permission_denied_test cases below to
%% short-circuit when running inside a sandbox / container that runs as root.
running_as_root() ->
    case os:type() of
        {unix, _} ->
            string:trim(os:cmd("id -u")) =:= "0";
        _ ->
            false
    end.

%%% ============================================================================
%%% FFI shims
%%% ============================================================================

ffi_shim_exists_nonexistent_test() ->
    ?assertNot(beamtalk_file:exists(list_to_binary(bt_path("shim_no_such_file.txt")))).

ffi_shim_exists_real_file_test() ->
    with_temp_file(bt_path("shim_exists.txt"), <<"x">>, fun() ->
        ?assert(beamtalk_file:exists(list_to_binary(bt_path("shim_exists.txt"))))
    end).

ffi_shim_readAll_not_found_test() ->
    R = beamtalk_file:readAll(list_to_binary(bt_path("shim_no_such_file.txt"))),
    ?assertBtResultObjError(file_not_found, R).

ffi_shim_writeAll_success_test() ->
    FileName = bt_path("shim_write.txt"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeAll(list_to_binary(FileName), <<"hi">>)
        ),
        ?assertEqual({ok, <<"hi">>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

ffi_shim_lines_not_found_test() ->
    R = beamtalk_file:lines(list_to_binary(bt_path("shim_no_such_file.txt"))),
    ?assertBtResultObjError(file_not_found, R).

ffi_shim_open_not_found_test() ->
    R = beamtalk_file:open(list_to_binary(bt_path("shim_no_such.txt")), fun(_) ->
        error(callback_should_not_run)
    end),
    ?assertBtResultObjError(file_not_found, R).

ffi_shim_isDirectory_false_test() ->
    ?assertNot(beamtalk_file:isDirectory(list_to_binary(bt_path("shim_no_such_dir")))).

ffi_shim_isFile_false_test() ->
    ?assertNot(beamtalk_file:isFile(list_to_binary(bt_path("shim_no_such_file.txt")))).

ffi_shim_mkdir_and_delete_test() ->
    Dir = bt_path("shim_mkdir_dir"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:mkdir(list_to_binary(Dir))
        ),
        ?assert(filelib:is_dir(Dir)),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:delete(list_to_binary(Dir))
        )
    after
        file:del_dir(Dir)
    end.

ffi_shim_mkdirAll_and_deleteAll_test() ->
    Dir = bt_path("shim_mkdirall/a/b"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:mkdirAll(list_to_binary(Dir))
        ),
        ?assert(filelib:is_dir(Dir)),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:deleteAll(list_to_binary(bt_path("shim_mkdirall")))
        )
    after
        file:del_dir_r(bt_path("shim_mkdirall"))
    end.

ffi_shim_listDirectory_test() ->
    with_temp_dir(bt_path("shim_listdir"), fun() ->
        ok = file:write_file(bt_path("shim_listdir/x.txt"), <<"x">>),
        R = beamtalk_file:listDirectory(list_to_binary(bt_path("shim_listdir"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Entries} = R,
        ?assertEqual([{beamtalk_string, <<"x.txt">>}], Entries)
    end).

ffi_shim_rename_test() ->
    Src = bt_path("shim_rename_src.txt"),
    Dst = bt_path("shim_rename_dst.txt"),
    ok = file:write_file(Src, <<"data">>),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:rename(list_to_binary(Src), list_to_binary(Dst))
        ),
        ?assert(filelib:is_regular(Dst))
    after
        file:delete(Src),
        file:delete(Dst)
    end.

ffi_shim_absolutePath_test() ->
    R = beamtalk_file:absolutePath(<<"some/path">>),
    ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
    #{'okValue' := AbsPath} = R,
    ?assertMatch({beamtalk_string, _}, AbsPath).

%%% ============================================================================
%%% exists:/1
%%% ============================================================================

exists_nonexistent_test() ->
    ?assertNot(beamtalk_file:exists(list_to_binary(bt_path("test_no_such_file.txt")))).

exists_real_file_test() ->
    with_temp_file(bt_path("test_exists.txt"), <<"test">>, fun() ->
        ?assert(beamtalk_file:exists(list_to_binary(bt_path("test_exists.txt"))))
    end).

exists_non_string_returns_false_test() ->
    ?assertNot(beamtalk_file:exists(42)).

exists_atom_returns_false_test() ->
    ?assertNot(beamtalk_file:exists(foo)).

exists_tmp_directory_via_tempDirectory_test() ->
    {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
    %% tempDirectory returns a real directory, but exists: checks regular files
    ?assertNot(beamtalk_file:exists(TmpDir)).

%%% ============================================================================
%%% readAll:/1
%%% ============================================================================

readAll_success_test() ->
    with_temp_file(bt_path("test_read.txt"), <<"hello">>, fun() ->
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := {beamtalk_string, <<"hello">>}
            },
            beamtalk_file:readAll(list_to_binary(bt_path("test_read.txt")))
        )
    end).

readAll_file_not_found_test() ->
    R = beamtalk_file:readAll(list_to_binary(bt_path("test_no_such_file.txt"))),
    ?assertBtResultObjError(file_not_found, 'File', 'readAll:', R).

readAll_type_error_integer_test() ->
    ?assertBtError(type_error, 'File', 'readAll:', beamtalk_file:readAll(42)).

readAll_type_error_atom_test() ->
    ?assertBtError(type_error, 'File', 'readAll:', beamtalk_file:readAll(foo)).

readAll_absolute_path_test() ->
    %% Absolute paths now work — read a known file
    case os:type() of
        {unix, _} ->
            R = beamtalk_file:readAll(<<"/etc/hostname">>),
            %% May succeed or fail (file_not_found) depending on OS, but never invalid_path
            case R of
                #{'isOk' := true, 'okValue' := V} -> ?assertMatch({beamtalk_string, _}, V);
                #{'isOk' := false} -> ok
            end;
        _ ->
            ok
    end.

readAll_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{win32, _}, _} ->
            %% Windows: Use icacls to deny read permissions via ACL
            FileName = bt_path("test_noperm_read.txt"),
            ok = file:write_file(FileName, <<"secret">>),
            %% Get current username
            UserName = string:trim(os:cmd("echo %USERNAME%")),
            %% Deny read access using icacls
            DenyCmd = "icacls \"" ++ FileName ++ "\" /deny " ++ UserName ++ ":R >nul 2>&1",
            _ = os:cmd(DenyCmd),
            try
                R = beamtalk_file:readAll(list_to_binary(FileName)),
                ?assertBtResultObjError(permission_denied, 'File', 'readAll:', R)
            after
                %% Reset ACL to allow access before deleting
                ResetCmd = "icacls \"" ++ FileName ++ "\" /grant " ++ UserName ++ ":F >nul 2>&1",
                _ = os:cmd(ResetCmd),
                file:delete(FileName)
            end;
        {{unix, _}, false} ->
            %% Unix: Use chmod to remove read permissions
            FileName = bt_path("test_noperm_read.txt"),
            ok = file:write_file(FileName, <<"secret">>),
            ok = file:change_mode(FileName, 8#000),
            try
                R = beamtalk_file:readAll(list_to_binary(FileName)),
                ?assertBtResultObjError(permission_denied, 'File', 'readAll:', R)
            after
                file:change_mode(FileName, 8#644),
                file:delete(FileName)
            end;
        _ ->
            %% Running as root: skip (root bypasses POSIX permission bits).
            ok
    end.

%%% ============================================================================
%%% writeAll:contents:/2
%%% ============================================================================

writeAll_success_test() ->
    FileName = bt_path("test_write.txt"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeAll(
                list_to_binary(FileName), <<"content">>
            )
        ),
        ?assertEqual({ok, <<"content">>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

writeAll_type_error_non_string_path_test() ->
    ?assertBtError(
        type_error,
        'File',
        'writeAll:contents:',
        beamtalk_file:writeAll(42, <<"content">>)
    ).

writeAll_type_error_non_string_contents_test() ->
    ?assertBtError(
        type_error,
        'File',
        'writeAll:contents:',
        beamtalk_file:writeAll(<<"file.txt">>, 42)
    ).

writeAll_absolute_path_via_temp_test() ->
    %% Write and read back a file using an absolute path in the temp directory
    {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
    TmpFile = <<TmpDir/binary, "/_bt_eunit_abs_write.txt">>,
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeAll(TmpFile, <<"abs-path-data">>)
        ),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := {beamtalk_string, <<"abs-path-data">>}
            },
            beamtalk_file:readAll(TmpFile)
        )
    after
        file:delete(binary_to_list(TmpFile))
    end.

writeAll_creates_subdirectory_test() ->
    %% writeAll should auto-create parent directories
    FileName = bt_path("test_subdir/nested.txt"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeAll(
                list_to_binary(FileName), <<"nested content">>
            )
        ),
        ?assertEqual({ok, <<"nested content">>}, file:read_file(FileName))
    after
        file:delete(FileName),
        file:del_dir(bt_path("test_subdir"))
    end.

writeAll_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{win32, _}, _} ->
            %% Windows: Create a file first, then deny write access to it
            FileName = bt_path("test_readonly_file.txt"),
            ok = file:write_file(FileName, <<"initial">>),
            %% Get current username
            UserName = string:trim(os:cmd("echo %USERNAME%")),
            %% Deny write access to the file using icacls
            DenyCmd = "icacls \"" ++ FileName ++ "\" /deny " ++ UserName ++ ":W >nul 2>&1",
            _ = os:cmd(DenyCmd),
            try
                R = beamtalk_file:writeAll(list_to_binary(FileName), <<"data">>),
                ?assertBtResultObjError(permission_denied, 'File', 'writeAll:contents:', R)
            after
                %% Reset ACL to allow access before cleanup
                ResetCmd = "icacls \"" ++ FileName ++ "\" /grant " ++ UserName ++ ":F >nul 2>&1",
                _ = os:cmd(ResetCmd),
                file:delete(FileName)
            end;
        {{unix, _}, false} ->
            %% Unix: Use chmod to make directory read-only
            Dir = bt_path("test_readonly_dir"),
            FileName = Dir ++ "/test.txt",
            ok = filelib:ensure_dir(FileName),
            ok = file:change_mode(Dir, 8#555),
            try
                R = beamtalk_file:writeAll(list_to_binary(FileName), <<"data">>),
                ?assertBtResultObjError(permission_denied, 'File', 'writeAll:contents:', R)
            after
                file:change_mode(Dir, 8#755),
                file:delete(FileName),
                file:del_dir(Dir)
            end;
        _ ->
            %% Running as root: skip (root bypasses POSIX permission bits).
            ok
    end.

%%% ============================================================================
%%% readBinary:/1
%%% ============================================================================

readBinary_success_test() ->
    with_temp_file(bt_path("test_read_bin.dat"), <<1, 2, 3, 0, 255>>, fun() ->
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := <<1, 2, 3, 0, 255>>},
            beamtalk_file:readBinary(list_to_binary(bt_path("test_read_bin.dat")))
        )
    end).

readBinary_file_not_found_test() ->
    R = beamtalk_file:readBinary(list_to_binary(bt_path("test_no_such_file.bin"))),
    ?assertBtResultObjError(file_not_found, 'File', 'readBinary:', R).

readBinary_type_error_test() ->
    ?assertBtError(type_error, 'File', 'readBinary:', beamtalk_file:readBinary(42)).

readBinary_empty_file_test() ->
    with_temp_file(bt_path("test_read_bin_empty.dat"), <<>>, fun() ->
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := <<>>},
            beamtalk_file:readBinary(list_to_binary(bt_path("test_read_bin_empty.dat")))
        )
    end).

ffi_shim_readBinary_not_found_test() ->
    R = beamtalk_file:readBinary(list_to_binary(bt_path("shim_no_such_file.bin"))),
    ?assertBtResultObjError(file_not_found, R).

%%% ============================================================================
%%% writeBinary:contents:/2
%%% ============================================================================

writeBinary_success_test() ->
    FileName = bt_path("test_write_bin.dat"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeBinary(
                list_to_binary(FileName), <<1, 2, 3, 0, 255>>
            )
        ),
        ?assertEqual({ok, <<1, 2, 3, 0, 255>>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

writeBinary_creates_subdirectory_test() ->
    FileName = bt_path("test_bin_subdir/nested.dat"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeBinary(
                list_to_binary(FileName), <<42>>
            )
        ),
        ?assertEqual({ok, <<42>>}, file:read_file(FileName))
    after
        file:delete(FileName),
        file:del_dir(bt_path("test_bin_subdir"))
    end.

writeBinary_type_error_non_string_path_test() ->
    ?assertBtError(
        type_error,
        'File',
        'writeBinary:contents:',
        beamtalk_file:writeBinary(42, <<1, 2, 3>>)
    ).

writeBinary_type_error_non_binary_contents_test() ->
    ?assertBtError(
        type_error,
        'File',
        'writeBinary:contents:',
        beamtalk_file:writeBinary(<<"file.dat">>, 42)
    ).

ffi_shim_writeBinary_success_test() ->
    FileName = bt_path("shim_write_bin.dat"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeBinary(list_to_binary(FileName), <<7, 8, 9>>)
        ),
        ?assertEqual({ok, <<7, 8, 9>>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

%%% ============================================================================
%%% appendBinary:contents:/2
%%% ============================================================================

appendBinary_creates_file_test() ->
    FileName = bt_path("test_append_bin_new.dat"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:appendBinary(
                list_to_binary(FileName), <<1, 2, 3>>
            )
        ),
        ?assertEqual({ok, <<1, 2, 3>>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

appendBinary_appends_to_existing_test() ->
    FileName = bt_path("test_append_bin_exist.dat"),
    try
        ok = file:write_file(FileName, <<1, 2, 3>>),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:appendBinary(
                list_to_binary(FileName), <<4, 5, 6>>
            )
        ),
        ?assertEqual({ok, <<1, 2, 3, 4, 5, 6>>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

appendBinary_creates_subdirectory_test() ->
    FileName = bt_path("test_append_bin_subdir/nested.dat"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:appendBinary(
                list_to_binary(FileName), <<10, 20>>
            )
        ),
        ?assertEqual({ok, <<10, 20>>}, file:read_file(FileName))
    after
        file:delete(FileName),
        file:del_dir(bt_path("test_append_bin_subdir"))
    end.

appendBinary_type_error_non_string_path_test() ->
    ?assertBtError(
        type_error,
        'File',
        'appendBinary:contents:',
        beamtalk_file:appendBinary(42, <<1, 2, 3>>)
    ).

appendBinary_type_error_non_binary_contents_test() ->
    ?assertBtError(
        type_error,
        'File',
        'appendBinary:contents:',
        beamtalk_file:appendBinary(<<"file.dat">>, 42)
    ).

ffi_shim_appendBinary_success_test() ->
    FileName = bt_path("shim_append_bin.dat"),
    try
        ok = file:write_file(FileName, <<10>>),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:appendBinary(list_to_binary(FileName), <<20>>)
        ),
        ?assertEqual({ok, <<10, 20>>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

%%% ============================================================================
%%% lines:/1
%%% ============================================================================

lines_success_test() ->
    with_temp_file(bt_path("test_lines.txt"), <<"a\nb\nc\n">>, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("test_lines.txt"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Stream} = R,
        Result = beamtalk_stream:asList(Stream),
        ?assertEqual(
            [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}, {beamtalk_string, <<"c">>}],
            Result
        )
    end).

lines_file_not_found_test() ->
    R = beamtalk_file:lines(list_to_binary(bt_path("test_no_such_file.txt"))),
    ?assertBtResultObjError(file_not_found, 'File', 'lines:', R).

lines_type_error_test() ->
    ?assertBtError(type_error, 'File', 'lines:', beamtalk_file:lines(42)).

lines_empty_file_test() ->
    with_temp_file(bt_path("test_empty_lines.txt"), <<>>, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("test_empty_lines.txt"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Stream} = R,
        Result = beamtalk_stream:asList(Stream),
        ?assertEqual([], Result)
    end).

lines_no_trailing_newline_test() ->
    with_temp_file(bt_path("test_notrail.txt"), <<"first\nsecond">>, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("test_notrail.txt"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Stream} = R,
        Result = beamtalk_stream:asList(Stream),
        ?assertEqual([{beamtalk_string, <<"first">>}, {beamtalk_string, <<"second">>}], Result)
    end).

lines_windows_crlf_test() ->
    with_temp_file(bt_path("test_crlf.txt"), <<"a\r\nb\r\nc\r\n">>, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("test_crlf.txt"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Stream} = R,
        Result = beamtalk_stream:asList(Stream),
        ?assertEqual(
            [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}, {beamtalk_string, <<"c">>}],
            Result
        )
    end).

lines_single_line_test() ->
    with_temp_file(bt_path("test_single.txt"), <<"only">>, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("test_single.txt"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Stream} = R,
        Result = beamtalk_stream:asList(Stream),
        ?assertEqual([{beamtalk_string, <<"only">>}], Result)
    end).

%%% ============================================================================
%%% open:do:/2
%%% ============================================================================

open_do_success_test() ->
    with_temp_file(bt_path("test_open.txt"), <<"line1\nline2\n">>, fun() ->
        R = beamtalk_file:'open:do:'(
            list_to_binary(bt_path("test_open.txt")),
            fun(Handle) -> beamtalk_stream:asList(beamtalk_file:handleLines(Handle)) end
        ),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := [{beamtalk_string, <<"line1">>}, {beamtalk_string, <<"line2">>}]
            },
            R
        )
    end).

open_do_file_not_found_test() ->
    R = beamtalk_file:'open:do:'(
        list_to_binary(bt_path("test_no_such_file.txt")),
        fun(_) -> error(callback_should_not_run) end
    ),
    ?assertBtResultObjError(file_not_found, 'File', 'open:do:', R).

open_do_type_error_non_string_path_test() ->
    ?assertBtError(type_error, 'File', 'open:do:', beamtalk_file:'open:do:'(42, fun(_) -> ok end)).

open_do_type_error_non_block_test() ->
    ?assertBtError(
        type_error, 'File', 'open:do:', beamtalk_file:'open:do:'(<<"file.txt">>, not_a_function)
    ).

open_do_closes_on_exception_test() ->
    %% The handle is closed even if the block raises. The raise has to escape
    %% the handle by message first — a raising block has no return value to
    %% carry it out — otherwise this would only assert that the error
    %% propagates, which is not the same claim. Mirrors
    %% open_mode_do_closes_handle_on_exception_test/0.
    Self = self(),
    with_temp_file(bt_path("test_open_exc.txt"), <<"data\n">>, fun() ->
        ?assertError(
            test_exception,
            beamtalk_file:'open:do:'(
                list_to_binary(bt_path("test_open_exc.txt")),
                fun(Handle) ->
                    Self ! {handle, Handle},
                    error(test_exception)
                end
            )
        ),
        Handle =
            begin
                ?awaitMessage({handle, H}),
                H
            end,
        ?assertNot(beamtalk_file_handle:isOpen(Handle))
    end).

open_do_block_return_value_test() ->
    with_temp_file(bt_path("test_open_ret.txt"), <<"data\n">>, fun() ->
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := 42},
            beamtalk_file:'open:do:'(
                list_to_binary(bt_path("test_open_ret.txt")),
                fun(_Handle) -> 42 end
            )
        )
    end).

%%% ============================================================================
%%% Test Helpers (Directory)
%%% ============================================================================

-doc "Create a temporary directory tree, run Fun, then recursively delete it.".
with_temp_dir(Name, Fun) ->
    ok = filelib:ensure_path(Name),
    try
        Fun()
    after
        file:del_dir_r(Name)
    end.

%%% ============================================================================
%%% isDirectory:/1
%%% ============================================================================

isDirectory_on_directory_test() ->
    with_temp_dir(bt_path("eunit_isdir"), fun() ->
        ?assert(beamtalk_file:isDirectory(list_to_binary(bt_path("eunit_isdir"))))
    end).

isDirectory_on_file_test() ->
    with_temp_file(bt_path("eunit_isdir_file.txt"), <<"x">>, fun() ->
        ?assertNot(beamtalk_file:isDirectory(list_to_binary(bt_path("eunit_isdir_file.txt"))))
    end).

isDirectory_on_missing_path_test() ->
    ?assertNot(beamtalk_file:isDirectory(list_to_binary(bt_path("eunit_no_such_dir_xyz")))).

isDirectory_absolute_path_test() ->
    {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
    ?assert(beamtalk_file:isDirectory(TmpDir)).

isDirectory_type_error_returns_false_test() ->
    ?assertNot(beamtalk_file:isDirectory(42)).

%%% ============================================================================
%%% isFile:/1
%%% ============================================================================

isFile_on_file_test() ->
    with_temp_file(bt_path("eunit_isfile.txt"), <<"x">>, fun() ->
        ?assert(beamtalk_file:isFile(list_to_binary(bt_path("eunit_isfile.txt"))))
    end).

isFile_on_directory_test() ->
    with_temp_dir(bt_path("eunit_isfile_dir"), fun() ->
        ?assertNot(beamtalk_file:isFile(list_to_binary(bt_path("eunit_isfile_dir"))))
    end).

isFile_on_missing_path_test() ->
    ?assertNot(beamtalk_file:isFile(list_to_binary(bt_path("eunit_no_such_file_xyz.txt")))).

isFile_absolute_path_test() ->
    {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
    ?assertNot(beamtalk_file:isFile(TmpDir)).

isFile_type_error_returns_false_test() ->
    ?assertNot(beamtalk_file:isFile(42)).

%%% ============================================================================
%%% mkdir:/1
%%% ============================================================================

mkdir_success_test() ->
    Dir = bt_path("eunit_mkdir"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:mkdir(list_to_binary(Dir))
        ),
        ?assert(filelib:is_dir(Dir))
    after
        file:del_dir(Dir)
    end.

mkdir_already_exists_test() ->
    with_temp_dir(bt_path("eunit_mkdir_exists"), fun() ->
        R = beamtalk_file:mkdir(list_to_binary(bt_path("eunit_mkdir_exists"))),
        ?assertBtResultObjError(already_exists, 'File', 'mkdir:', R)
    end).

mkdir_missing_parent_test() ->
    R = beamtalk_file:mkdir(list_to_binary(bt_path("eunit_no_parent_xyz/child"))),
    ?assertBtResultObjError(directory_not_found, 'File', 'mkdir:', R).

mkdir_type_error_test() ->
    ?assertBtError(type_error, 'File', 'mkdir:', beamtalk_file:mkdir(42)).

%%% ============================================================================
%%% mkdirAll:/1
%%% ============================================================================

mkdirAll_success_test() ->
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:mkdirAll(list_to_binary(bt_path("eunit_mkdirall/a/b/c")))
        ),
        ?assert(filelib:is_dir(bt_path("eunit_mkdirall/a/b/c")))
    after
        file:del_dir_r(bt_path("eunit_mkdirall"))
    end.

mkdirAll_idempotent_test() ->
    Dir = bt_path("eunit_mkdirall_idem"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:mkdirAll(list_to_binary(Dir))
        ),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:mkdirAll(list_to_binary(Dir))
        ),
        ?assert(filelib:is_dir(Dir))
    after
        file:del_dir_r(Dir)
    end.

mkdirAll_type_error_test() ->
    ?assertBtError(type_error, 'File', 'mkdirAll:', beamtalk_file:mkdirAll(42)).

%%% ============================================================================
%%% listDirectory:/1
%%% ============================================================================

listDirectory_success_test() ->
    with_temp_dir(bt_path("eunit_listdir"), fun() ->
        ok = file:write_file(bt_path("eunit_listdir/a.txt"), <<"a">>),
        ok = file:write_file(bt_path("eunit_listdir/b.txt"), <<"b">>),
        R = beamtalk_file:listDirectory(list_to_binary(bt_path("eunit_listdir"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Entries} = R,
        ?assertEqual(
            [{beamtalk_string, <<"a.txt">>}, {beamtalk_string, <<"b.txt">>}], lists:sort(Entries)
        )
    end).

listDirectory_empty_dir_test() ->
    with_temp_dir(bt_path("eunit_listdir_empty"), fun() ->
        R = beamtalk_file:listDirectory(list_to_binary(bt_path("eunit_listdir_empty"))),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := []},
            R
        )
    end).

listDirectory_not_a_directory_test() ->
    %% filelib:is_regular/1 check ensures consistent error on all OSes
    with_temp_file(bt_path("eunit_listdir_file.txt"), <<"x">>, fun() ->
        R = beamtalk_file:listDirectory(list_to_binary(bt_path("eunit_listdir_file.txt"))),
        ?assertBtResultObjError(not_a_directory, 'File', 'listDirectory:', R)
    end).

listDirectory_directory_not_found_test() ->
    R = beamtalk_file:listDirectory(list_to_binary(bt_path("eunit_no_such_dir_xyz"))),
    ?assertBtResultObjError(directory_not_found, 'File', 'listDirectory:', R).

listDirectory_type_error_test() ->
    ?assertBtError(type_error, 'File', 'listDirectory:', beamtalk_file:listDirectory(42)).

%%% ============================================================================
%%% delete:/1
%%% ============================================================================

delete_file_test() ->
    FileName = bt_path("eunit_delete_file.txt"),
    ok = file:write_file(FileName, <<"x">>),
    ?assertMatch(
        #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
        beamtalk_file:delete(list_to_binary(FileName))
    ),
    ?assertNot(filelib:is_regular(FileName)).

delete_empty_dir_test() ->
    Dir = bt_path("eunit_delete_emptydir"),
    ok = file:make_dir(Dir),
    ?assertMatch(
        #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
        beamtalk_file:delete(list_to_binary(Dir))
    ),
    ?assertNot(filelib:is_dir(Dir)).

delete_not_empty_test() ->
    with_temp_dir(bt_path("eunit_delete_nonempty"), fun() ->
        ok = file:write_file(bt_path("eunit_delete_nonempty/child.txt"), <<"x">>),
        R = beamtalk_file:delete(list_to_binary(bt_path("eunit_delete_nonempty"))),
        ?assertBtResultObjError(not_empty, 'File', 'delete:', R)
    end).

delete_file_not_found_test() ->
    R = beamtalk_file:delete(list_to_binary(bt_path("eunit_no_such_file_xyz.txt"))),
    ?assertBtResultObjError(file_not_found, 'File', 'delete:', R).

delete_type_error_test() ->
    ?assertBtError(type_error, 'File', 'delete:', beamtalk_file:delete(42)).

%%% ============================================================================
%%% deleteAll:/1
%%% ============================================================================

deleteAll_success_test() ->
    try
        ok = filelib:ensure_path(bt_path("eunit_deleteall/a/b")),
        ok = file:write_file(bt_path("eunit_deleteall/a/b/file.txt"), <<"x">>),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:deleteAll(list_to_binary(bt_path("eunit_deleteall")))
        ),
        ?assertNot(filelib:is_dir(bt_path("eunit_deleteall")))
    after
        file:del_dir_r(bt_path("eunit_deleteall"))
    end.

deleteAll_file_not_found_test() ->
    R = beamtalk_file:deleteAll(list_to_binary(bt_path("eunit_no_such_dir_xyz"))),
    ?assertBtResultObjError(file_not_found, 'File', 'deleteAll:', R).

deleteAll_type_error_test() ->
    ?assertBtError(type_error, 'File', 'deleteAll:', beamtalk_file:deleteAll(42)).

%%% ============================================================================
%%% rename:to:/2
%%% ============================================================================

rename_to_file_test() ->
    Src = bt_path("eunit_rename_src.txt"),
    Dst = bt_path("eunit_rename_dst.txt"),
    ok = file:write_file(Src, <<"content">>),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:rename(list_to_binary(Src), list_to_binary(Dst))
        ),
        ?assertNot(filelib:is_regular(Src)),
        ?assert(filelib:is_regular(Dst)),
        ?assertEqual({ok, <<"content">>}, file:read_file(Dst))
    after
        file:delete(Src),
        file:delete(Dst)
    end.

%% BT-6379: over an existing file it leaves that one file, and on Windows it does
%% not call `file:rename/2`, whose third file stays behind when the node is killed.
rename_over_existing_file_test() ->
    Dir = beamtalk_test_fs:tmp_dir("bt6379_rename"),
    Src = filename:join(Dir, "new.txt"),
    Dst = filename:join(Dir, "caf\x{E9} 100%PATH%&b.txt"),
    ok = file:write_file(Src, <<"new">>),
    ok = file:write_file(Dst, <<"old">>),
    try
        {Result, Renames} = beamtalk_test_trace:calls_during(
            fun() ->
                beamtalk_file:rename(
                    beamtalk_native_text:from_native(Src), beamtalk_native_text:from_native(Dst)
                )
            end,
            [{file, rename, 2}]
        ),
        ?assertMatch(#{'isOk' := true}, Result),
        ?assertEqual({ok, <<"new">>}, file:read_file(Dst)),
        ?assertEqual({ok, [filename:basename(Dst)]}, file:list_dir(Dir)),
        ?assertEqual(
            case os:type() of
                {win32, _} -> 0;
                _ -> 1
            end,
            length(Renames)
        )
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%% What `rename:to:` does on Windows for a file on another volume, on every
%% platform: it is copied beside the destination, which is then replaced.
rename_over_a_file_on_another_volume_test() ->
    Dir = beamtalk_test_fs:tmp_dir("bt6379_volumes"),
    Src = filename:join(Dir, "new.txt"),
    Dst = filename:join(Dir, "old.txt"),
    Old = {{2020, 1, 2}, {3, 4, 6}},
    ok = file:write_file(Src, <<"new">>),
    %% Windows does not delete a read-only file as it is. The mode comes first,
    %% since setting it changes the time.
    ok = file:change_mode(Src, 8#444),
    ok = file:change_time(Src, Old),
    ok = file:write_file(Dst, <<"old">>),
    try
        ?assertEqual(ok, beamtalk_file_replace:replace_from_other_volume(Src, Dst)),
        ?assertEqual({ok, <<"new">>}, file:read_file(Dst)),
        ?assertEqual(Old, filelib:last_modified(Dst)),
        ?assertEqual({ok, ["old.txt"]}, file:list_dir(Dir)),
        ?assertEqual(
            {error, enoent}, beamtalk_file_replace:replace_from_other_volume(Src, Dst)
        ),
        %% The replace fails after the copy: `Src` stays and the copy goes.
        ok = file:write_file(Src, <<"newer">>),
        ok = file:change_mode(Src, 8#444),
        NoFile = filename:join(Dir, "dir"),
        ok = file:make_dir(NoFile),
        ?assertMatch(
            {error, _}, beamtalk_file_replace:replace_from_other_volume(Src, NoFile)
        ),
        ?assertEqual({ok, <<"newer">>}, file:read_file(Src)),
        {ok, Names} = file:list_dir(Dir),
        ?assertEqual(["dir", "new.txt", "old.txt"], lists:sort(Names))
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

rename_to_directory_test() ->
    Src = bt_path("eunit_rename_dir_src"),
    Dst = bt_path("eunit_rename_dir_dst"),
    ok = file:make_dir(Src),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:rename(list_to_binary(Src), list_to_binary(Dst))
        ),
        ?assertNot(filelib:is_dir(Src)),
        ?assert(filelib:is_dir(Dst))
    after
        file:del_dir(Src),
        file:del_dir(Dst)
    end.

rename_to_file_not_found_test() ->
    R = beamtalk_file:rename(
        list_to_binary(bt_path("eunit_no_such_xyz.txt")), list_to_binary(bt_path("eunit_dst.txt"))
    ),
    ?assertBtResultObjError(file_not_found, 'File', 'rename:to:', R).

rename_to_type_error_from_test() ->
    ?assertBtError(type_error, 'File', 'rename:to:', beamtalk_file:rename(42, <<"dst.txt">>)).

rename_to_type_error_to_test() ->
    ?assertBtError(type_error, 'File', 'rename:to:', beamtalk_file:rename(<<"src.txt">>, 42)).

%%% ============================================================================
%%% absolutePath:/1
%%% ============================================================================

absolutePath_success_test() ->
    Input = <<"some/relative/path">>,
    R = beamtalk_file:absolutePath(Input),
    ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
    #{'okValue' := Result} = R,
    ?assertMatch({beamtalk_string, _}, Result),
    %% Absolute path is strictly longer than the relative input
    ?assert(byte_size(element(2, Result)) > byte_size(Input)),
    %% Must contain the original relative component
    ?assertNotEqual(nomatch, binary:match(element(2, Result), Input)).

absolutePath_absolute_input_test() ->
    %% absolutePath: on an already-absolute path returns it unchanged
    {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
    R = beamtalk_file:absolutePath(TmpDir),
    ?assertMatch(
        #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := {beamtalk_string, TmpDir}}, R
    ).

absolutePath_type_error_test() ->
    ?assertBtError(type_error, 'File', 'absolutePath:', beamtalk_file:absolutePath(42)).

%%% ============================================================================
%%% parentDirectory:, fileName: and extension: (BT-7005)
%%% ============================================================================

split_path_test_() ->
    [
        {
            unicode:characters_to_list([atom_to_list(Family), " ", Path]),
            ?_assertEqual(Parts, beamtalk_file:split_path(Path, Family))
        }
     || {Family, Path, Parts} <- [
            {unix, <<"/a/b.txt">>, {<<"/">>, <<"a">>, <<"b.txt">>}},
            {unix, <<"a//b//">>, {<<>>, <<"a">>, <<"b">>}},
            {unix, <<"//a">>, {<<"/">>, <<>>, <<"a">>}},
            {unix, <<"/">>, {<<"/">>, <<>>, <<>>}},
            {unix, <<>>, {<<>>, <<>>, <<>>}},
            %% A name like any other on Unix.
            {unix, <<"C:\\a">>, {<<>>, <<>>, <<"C:\\a">>}},
            {win32, <<"C:\\a\\b.txt">>, {<<"C:\\">>, <<"a">>, <<"b.txt">>}},
            {win32, <<"C:/a\\b/c\\">>, {<<"C:/">>, <<"a\\b">>, <<"c">>}},
            {win32, <<"C:\\">>, {<<"C:\\">>, <<>>, <<>>}},
            {win32, <<"C:a">>, {<<"C:">>, <<>>, <<"a">>}},
            {win32, <<"\\a">>, {<<"\\">>, <<>>, <<"a">>}},
            {win32, <<"a\\b">>, {<<>>, <<"a">>, <<"b">>}},
            {win32, <<"\\\\host\\share">>, {<<"\\\\host\\share">>, <<>>, <<>>}},
            {win32, <<"\\\\host\\share\\a\\b">>, {<<"\\\\host\\share\\">>, <<"a">>, <<"b">>}}
        ]
    ].

path_parts_type_error_test_() ->
    [
        ?_test(
            ?assertBtError(
                type_error, 'File', 'parentDirectory:', beamtalk_file:parentDirectory(42)
            )
        ),
        ?_test(?assertBtError(type_error, 'File', 'fileName:', beamtalk_file:fileName(42))),
        ?_test(?assertBtError(type_error, 'File', 'extension:', beamtalk_file:extension(42)))
    ].

%%% ============================================================================
%%% lastModified:/1
%%% ============================================================================

lastModified_success_test() ->
    with_temp_file(bt_path("eunit_lastmod.txt"), <<"data">>, fun() ->
        R = beamtalk_file:lastModified(list_to_binary(bt_path("eunit_lastmod.txt"))),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := #{'$beamtalk_class' := 'DateTime'}
            },
            R
        ),
        #{'okValue' := DT} = R,
        %% Year should be reasonable (2020+)
        ?assert(maps:get(year, DT) >= 2020)
    end).

lastModified_file_not_found_test() ->
    R = beamtalk_file:lastModified(list_to_binary(bt_path("eunit_no_such_lastmod.txt"))),
    ?assertBtResultObjError(file_not_found, 'File', 'lastModified:', R).

lastModified_type_error_test() ->
    ?assertBtError(type_error, 'File', 'lastModified:', beamtalk_file:lastModified(42)).

ffi_shim_lastModified_test() ->
    with_temp_file(bt_path("shim_lastmod.txt"), <<"x">>, fun() ->
        R = beamtalk_file:lastModified(list_to_binary(bt_path("shim_lastmod.txt"))),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := #{'$beamtalk_class' := 'DateTime'}
            },
            R
        )
    end).

%%% ============================================================================
%%% cwd/0
%%% ============================================================================

cwd_returns_binary_test() ->
    ?assertMatch({beamtalk_string, _}, beamtalk_file:'cwd'()).

cwd_non_empty_test() ->
    ?assert(byte_size(element(2, beamtalk_file:'cwd'())) > 0).

cwd_is_absolute_test() ->
    {beamtalk_string, Cwd} = beamtalk_file:'cwd'(),
    %% On Unix the cwd starts with /; on Windows it starts with a drive letter
    IsAbsolute =
        case Cwd of
            <<$/, _/binary>> -> true;
            <<Drive, $:, _/binary>> when Drive >= $A, Drive =< $Z -> true;
            <<Drive, $:, _/binary>> when Drive >= $a, Drive =< $z -> true;
            _ -> false
        end,
    ?assert(IsAbsolute).

cwd_matches_erlang_get_cwd_test() ->
    %% Verify beamtalk_file:'cwd'() returns the same value as file:get_cwd/0
    {ok, CwdList} = file:get_cwd(),
    CwdBin = unicode:characters_to_binary(CwdList),
    ?assertEqual({beamtalk_string, CwdBin}, beamtalk_file:'cwd'()).

%%% ============================================================================
%%% tempDirectory/0
%%% ============================================================================

tempDirectory_returns_binary_test() ->
    ?assertMatch({beamtalk_string, _}, beamtalk_file:'tempDirectory'()).

tempDirectory_non_empty_test() ->
    ?assert(byte_size(element(2, beamtalk_file:'tempDirectory'())) > 0).

%%% ============================================================================
%%% readAll: — additional error paths
%%% ============================================================================

readAll_empty_file_test() ->
    with_temp_file(bt_path("test_read_empty.txt"), <<>>, fun() ->
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := {beamtalk_string, <<>>}},
            beamtalk_file:readAll(list_to_binary(bt_path("test_read_empty.txt")))
        )
    end).

%%% ============================================================================
%%% writeAll:contents: — overwrite existing file
%%% ============================================================================

writeAll_overwrite_existing_test() ->
    FileName = bt_path("test_overwrite.txt"),
    try
        ok = file:write_file(FileName, <<"original">>),
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeAll(
                list_to_binary(FileName), <<"replaced">>
            )
        ),
        ?assertEqual({ok, <<"replaced">>}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

%%% ============================================================================
%%% readBinary: — permission denied
%%% ============================================================================

readBinary_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            FileName = bt_path("test_noperm_readbin.dat"),
            ok = file:write_file(FileName, <<1, 2, 3>>),
            ok = file:change_mode(FileName, 8#000),
            try
                R = beamtalk_file:readBinary(list_to_binary(FileName)),
                ?assertBtResultObjError(permission_denied, 'File', 'readBinary:', R)
            after
                file:change_mode(FileName, 8#644),
                file:delete(FileName)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% writeBinary:contents: — permission denied
%%% ============================================================================

writeBinary_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            Dir = bt_path("test_readonly_bindir"),
            FileName = Dir ++ "/test.dat",
            ok = filelib:ensure_dir(FileName),
            ok = file:change_mode(Dir, 8#555),
            try
                R = beamtalk_file:writeBinary(list_to_binary(FileName), <<1, 2, 3>>),
                ?assertBtResultObjError(permission_denied, 'File', 'writeBinary:contents:', R)
            after
                file:change_mode(Dir, 8#755),
                file:delete(FileName),
                file:del_dir(Dir)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% appendBinary:contents: — permission denied
%%% ============================================================================

appendBinary_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            Dir = bt_path("test_readonly_appenddir"),
            FileName = Dir ++ "/test.dat",
            ok = filelib:ensure_dir(FileName),
            ok = file:change_mode(Dir, 8#555),
            try
                R = beamtalk_file:appendBinary(
                    list_to_binary(FileName), <<1, 2, 3>>
                ),
                ?assertBtResultObjError(permission_denied, 'File', 'appendBinary:contents:', R)
            after
                file:change_mode(Dir, 8#755),
                file:delete(FileName),
                file:del_dir(Dir)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% lines: — permission denied
%%% ============================================================================

lines_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            FileName = bt_path("test_noperm_lines.txt"),
            ok = file:write_file(FileName, <<"line1\nline2\n">>),
            ok = file:change_mode(FileName, 8#000),
            try
                R = beamtalk_file:lines(list_to_binary(FileName)),
                ?assertBtResultObjError(permission_denied, 'File', 'lines:', R)
            after
                file:change_mode(FileName, 8#644),
                file:delete(FileName)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% open:do: — permission denied
%%% ============================================================================

open_do_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            FileName = bt_path("test_noperm_open.txt"),
            ok = file:write_file(FileName, <<"data\n">>),
            ok = file:change_mode(FileName, 8#000),
            try
                R = beamtalk_file:'open:do:'(
                    list_to_binary(FileName),
                    fun(_) -> ok end
                ),
                ?assertBtResultObjError(permission_denied, 'File', 'open:do:', R)
            after
                file:change_mode(FileName, 8#644),
                file:delete(FileName)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% listDirectory: — permission denied & mixed entries
%%% ============================================================================

listDirectory_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            Dir = bt_path("eunit_listdir_noperm"),
            ok = filelib:ensure_path(Dir),
            ok = file:write_file(Dir ++ "/a.txt", <<"a">>),
            ok = file:change_mode(Dir, 8#000),
            try
                R = beamtalk_file:listDirectory(list_to_binary(Dir)),
                ?assertBtResultObjError(permission_denied, 'File', 'listDirectory:', R)
            after
                file:change_mode(Dir, 8#755),
                file:del_dir_r(Dir)
            end;
        _ ->
            ok
    end.

listDirectory_includes_subdirectories_test() ->
    with_temp_dir(bt_path("eunit_listdir_mixed"), fun() ->
        ok = file:write_file(bt_path("eunit_listdir_mixed/file.txt"), <<"x">>),
        ok = file:make_dir(bt_path("eunit_listdir_mixed/subdir")),
        R = beamtalk_file:listDirectory(list_to_binary(bt_path("eunit_listdir_mixed"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Entries} = R,
        Sorted = lists:sort(Entries),
        ?assertEqual([{beamtalk_string, <<"file.txt">>}, {beamtalk_string, <<"subdir">>}], Sorted)
    end).

%%% ============================================================================
%%% mkdir: — permission denied
%%% ============================================================================

mkdir_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            Dir = bt_path("eunit_mkdir_noperm"),
            ok = file:make_dir(Dir),
            ok = file:change_mode(Dir, 8#555),
            try
                R = beamtalk_file:mkdir(list_to_binary(Dir ++ "/child")),
                ?assertBtResultObjError(permission_denied, 'File', 'mkdir:', R)
            after
                file:change_mode(Dir, 8#755),
                file:del_dir(Dir)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% rename:to: — permission denied & overwrite destination
%%% ============================================================================

rename_to_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            Dir = bt_path("eunit_rename_noperm"),
            Src = Dir ++ "/src.txt",
            Dst = Dir ++ "/dst.txt",
            ok = filelib:ensure_path(Dir),
            ok = file:write_file(Src, <<"data">>),
            ok = file:change_mode(Dir, 8#555),
            try
                R = beamtalk_file:rename(list_to_binary(Src), list_to_binary(Dst)),
                ?assertBtResultObjError(permission_denied, 'File', 'rename:to:', R)
            after
                file:change_mode(Dir, 8#755),
                file:del_dir_r(Dir)
            end;
        _ ->
            ok
    end.

rename_to_overwrites_destination_test() ->
    Src = bt_path("eunit_rename_overwrite_src.txt"),
    Dst = bt_path("eunit_rename_overwrite_dst.txt"),
    ok = file:write_file(Src, <<"new">>),
    ok = file:write_file(Dst, <<"old">>),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:rename(list_to_binary(Src), list_to_binary(Dst))
        ),
        ?assertNot(filelib:is_regular(Src)),
        ?assertEqual({ok, <<"new">>}, file:read_file(Dst))
    after
        file:delete(Src),
        file:delete(Dst)
    end.

%%% ============================================================================
%%% delete: — permission denied
%%% ============================================================================

delete_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            Dir = bt_path("eunit_delete_noperm"),
            FileName = Dir ++ "/protected.txt",
            ok = filelib:ensure_path(Dir),
            ok = file:write_file(FileName, <<"x">>),
            ok = file:change_mode(Dir, 8#555),
            try
                R = beamtalk_file:delete(list_to_binary(FileName)),
                ?assertBtResultObjError(permission_denied, 'File', 'delete:', R)
            after
                file:change_mode(Dir, 8#755),
                file:del_dir_r(Dir)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% deleteAll: on a single file
%%% ============================================================================

deleteAll_single_file_test() ->
    FileName = bt_path("eunit_deleteall_single.txt"),
    ok = file:write_file(FileName, <<"x">>),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:deleteAll(list_to_binary(FileName))
        ),
        ?assertNot(filelib:is_regular(FileName))
    after
        file:delete(FileName)
    end.

%%% ============================================================================
%%% lines: — large file handling
%%% ============================================================================

lines_large_file_test() ->
    %% Generate a file with 1000 lines
    Lines = [integer_to_binary(N) || N <- lists:seq(1, 1000)],
    Content = iolist_to_binary(lists:join(<<"\n">>, Lines)),
    with_temp_file(bt_path("test_large_lines.txt"), Content, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("test_large_lines.txt"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Stream} = R,
        Result = beamtalk_stream:asList(Stream),
        ?assertEqual(1000, length(Result)),
        ?assertEqual({beamtalk_string, <<"1">>}, hd(Result)),
        ?assertEqual({beamtalk_string, <<"1000">>}, lists:last(Result))
    end).

%%% ============================================================================
%%% absolutePath: — path normalization
%%% ============================================================================

absolutePath_dot_relative_test() ->
    %% ./foo should resolve to cwd/foo
    R = beamtalk_file:absolutePath(<<"./foo">>),
    ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
    #{'okValue' := AbsPath} = R,
    Cwd = beamtalk_file:'cwd'(),
    ?assertNotEqual(nomatch, binary:match(element(2, AbsPath), element(2, Cwd))).

absolutePath_empty_string_test() ->
    %% Empty string should resolve to cwd
    R = beamtalk_file:absolutePath(<<>>),
    ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
    #{'okValue' := AbsPath} = R,
    ?assert(byte_size(element(2, AbsPath)) > 0).

%%% ============================================================================
%%% FFI shim: handleLines
%%% ============================================================================

ffi_shim_handleLines_test() ->
    with_temp_file(bt_path("test_handlelines.txt"), <<"a\nb\n">>, fun() ->
        R = beamtalk_file:'open:do:'(
            list_to_binary(bt_path("test_handlelines.txt")),
            fun(Handle) -> beamtalk_stream:asList(beamtalk_file:handleLines(Handle)) end
        ),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}]
            },
            R
        )
    end).

%%% ============================================================================
%%% FFI shims: additional coverage
%%% ============================================================================

ffi_shim_isDirectory_true_test() ->
    with_temp_dir(bt_path("shim_isdir_true"), fun() ->
        ?assert(beamtalk_file:isDirectory(list_to_binary(bt_path("shim_isdir_true"))))
    end).

ffi_shim_isFile_true_test() ->
    with_temp_file(bt_path("shim_isfile_true.txt"), <<"x">>, fun() ->
        ?assert(beamtalk_file:isFile(list_to_binary(bt_path("shim_isfile_true.txt"))))
    end).

ffi_shim_listDirectory_not_found_test() ->
    R = beamtalk_file:listDirectory(list_to_binary(bt_path("shim_no_such_dir_xyz"))),
    ?assertBtResultObjError(directory_not_found, R).

ffi_shim_delete_not_found_test() ->
    R = beamtalk_file:delete(list_to_binary(bt_path("shim_no_such_file_xyz.txt"))),
    ?assertBtResultObjError(file_not_found, R).

ffi_shim_deleteAll_not_found_test() ->
    R = beamtalk_file:deleteAll(list_to_binary(bt_path("shim_no_such_dir_xyz"))),
    ?assertBtResultObjError(file_not_found, R).

ffi_shim_absolutePath_relative_test() ->
    R = beamtalk_file:absolutePath(<<"relative/path">>),
    ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R).

%%% ============================================================================
%%% writeAll:contents: — large file handling
%%% ============================================================================

writeAll_large_file_test() ->
    FileName = bt_path("test_write_large.txt"),
    %% 100KB of data
    Content = binary:copy(<<"abcdefghij">>, 10000),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeAll(
                list_to_binary(FileName), Content
            )
        ),
        ?assertEqual({ok, Content}, file:read_file(FileName))
    after
        file:delete(FileName)
    end.

%%% ============================================================================
%%% readAll:/writeAll: roundtrip with unicode
%%% ============================================================================

readAll_writeAll_unicode_roundtrip_test() ->
    FileName = bt_path("test_unicode_roundtrip.txt"),
    Content = unicode:characters_to_binary("hello 世界 🌍"),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := nil},
            beamtalk_file:writeAll(list_to_binary(FileName), Content)
        ),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := {beamtalk_string, Content}
            },
            beamtalk_file:readAll(list_to_binary(FileName))
        )
    after
        file:delete(FileName)
    end.

%%% ============================================================================
%%% open:do: with handle_lines — multiple reads
%%% ============================================================================

open_do_handle_lines_success_test() ->
    with_temp_file(bt_path("test_open_handle_lines.txt"), <<"x\ny\nz\n">>, fun() ->
        R = beamtalk_file:'open:do:'(
            list_to_binary(bt_path("test_open_handle_lines.txt")),
            fun(Handle) ->
                Stream = beamtalk_file:handleLines(Handle),
                beamtalk_stream:asList(Stream)
            end
        ),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := true,
                'okValue' := [
                    {beamtalk_string, <<"x">>},
                    {beamtalk_string, <<"y">>},
                    {beamtalk_string, <<"z">>}
                ]
            },
            R
        )
    end).

%%% ============================================================================
%%% Additional error path coverage
%%% ============================================================================

%% Attempting to read/write a directory (as if it were a file) exercises
%% the catch-all io_error branches: file:read_file/write_file/open on a
%% directory returns {error, eisdir} (not enoent, not eacces).

readAll_eisdir_test() ->
    Dir = bt_path("eunit_readAll_eisdir"),
    try
        ok = filelib:ensure_path(Dir),
        R = beamtalk_file:readAll(list_to_binary(Dir)),
        ?assertBtResultObjError(io_error, R)
    after
        file:del_dir_r(Dir)
    end.

readBinary_eisdir_test() ->
    Dir = bt_path("eunit_readBinary_eisdir"),
    try
        ok = filelib:ensure_path(Dir),
        R = beamtalk_file:readBinary(list_to_binary(Dir)),
        ?assertBtResultObjError(io_error, R)
    after
        file:del_dir_r(Dir)
    end.

writeAll_eisdir_test() ->
    Dir = bt_path("eunit_writeAll_eisdir"),
    try
        ok = filelib:ensure_path(Dir),
        R = beamtalk_file:writeAll(list_to_binary(Dir), <<"x">>),
        ?assertBtResultObjError(io_error, R)
    after
        file:del_dir_r(Dir)
    end.

writeBinary_eisdir_test() ->
    Dir = bt_path("eunit_writeBinary_eisdir"),
    try
        ok = filelib:ensure_path(Dir),
        R = beamtalk_file:writeBinary(list_to_binary(Dir), <<"x">>),
        ?assertBtResultObjError(io_error, R)
    after
        file:del_dir_r(Dir)
    end.

appendBinary_eisdir_test() ->
    Dir = bt_path("eunit_appendBinary_eisdir"),
    try
        ok = filelib:ensure_path(Dir),
        R = beamtalk_file:appendBinary(list_to_binary(Dir), <<"x">>),
        ?assertBtResultObjError(io_error, R)
    after
        file:del_dir_r(Dir)
    end.

lines_eisdir_test() ->
    Dir = bt_path("eunit_lines_eisdir"),
    try
        ok = filelib:ensure_path(Dir),
        R = beamtalk_file:lines(list_to_binary(Dir)),
        ?assertBtResultObjError(io_error, R)
    after
        file:del_dir_r(Dir)
    end.

open_do_eisdir_test() ->
    Dir = bt_path("eunit_open_eisdir"),
    try
        ok = filelib:ensure_path(Dir),
        R = beamtalk_file:'open:do:'(
            list_to_binary(Dir), fun(_) -> error(callback_should_not_run) end
        ),
        ?assertBtResultObjError(io_error, R)
    after
        file:del_dir_r(Dir)
    end.

%%% ----------------------------------------------------------------------------
%%% mkdir / mkdirAll / listDirectory / delete / deleteAll / rename catch-alls
%%% ----------------------------------------------------------------------------

mkdir_already_exists_as_file_test() ->
    %% mkdir on a path that exists as a regular file → {error, eexist}
    %% (covers the eexist branch, which is distinct from directory_not_found)
    FileName = bt_path("eunit_mkdir_eexist.txt"),
    try
        ok = file:write_file(FileName, <<"x">>),
        R = beamtalk_file:mkdir(list_to_binary(FileName)),
        ?assertBtResultObjError(already_exists, R)
    after
        file:delete(FileName)
    end.

mkdirAll_parent_is_file_test() ->
    %% mkdirAll when a path component is a regular file → io_error
    Parent = bt_path("eunit_mkdirAll_parent_file.txt"),
    try
        ok = file:write_file(Parent, <<"x">>),
        R = beamtalk_file:mkdirAll(list_to_binary(Parent ++ "/child")),
        ?assertBtResultObjError(_, R)
    after
        file:delete(Parent)
    end.

listDirectory_missing_dir_test() ->
    R = beamtalk_file:listDirectory(list_to_binary(bt_path("eunit_listdir_missing"))),
    ?assertBtResultObjError(directory_not_found, R).

listDirectory_upfront_file_check_test() ->
    %% listDirectory on a regular file → not_a_directory (upfront check)
    FileName = bt_path("eunit_listdir_file.txt"),
    try
        ok = file:write_file(FileName, <<"x">>),
        R = beamtalk_file:listDirectory(list_to_binary(FileName)),
        ?assertBtResultObjError(not_a_directory, R)
    after
        file:delete(FileName)
    end.

rename_to_destination_is_directory_test() ->
    %% rename a file to a target that is an existing, non-empty directory
    Src = bt_path("eunit_rename_src_file.txt"),
    Dst = bt_path("eunit_rename_dst_dir"),
    DstChild = Dst ++ "/child.txt",
    try
        ok = file:write_file(Src, <<"x">>),
        ok = filelib:ensure_path(Dst),
        ok = file:write_file(DstChild, <<"y">>),
        R = beamtalk_file:rename(list_to_binary(Src), list_to_binary(Dst)),
        ?assertBtResultObjError(_, R)
    after
        file:delete(Src),
        file:del_dir_r(Dst)
    end.

%%% ----------------------------------------------------------------------------
%%% strip_newline edge cases — exercised through lines:/1
%%% ----------------------------------------------------------------------------

lines_empty_trailing_newline_only_test() ->
    with_temp_file(bt_path("eunit_lines_empty_newline.txt"), <<"\n">>, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("eunit_lines_empty_newline.txt"))),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{okValue := Stream} = R,
        Lines = beamtalk_stream:asList(Stream),
        %% Expect a single empty line
        ?assertEqual([{beamtalk_string, <<>>}], Lines)
    end).

lines_bare_cr_in_middle_test() ->
    %% A bare \r inside a line is preserved (only trailing \r\n is stripped)
    with_temp_file(bt_path("eunit_lines_bare_cr.txt"), <<"ab\rcd\nef\n">>, fun() ->
        R = beamtalk_file:lines(list_to_binary(bt_path("eunit_lines_bare_cr.txt"))),
        #{okValue := Stream} = R,
        Lines = beamtalk_stream:asList(Stream),
        ?assertEqual([{beamtalk_string, <<"ab\rcd">>}, {beamtalk_string, <<"ef">>}], Lines)
    end).

%%% ----------------------------------------------------------------------------
%%% tempDirectory: exercise the os:getenv fallback branches
%%% ----------------------------------------------------------------------------

temp_directory_respects_TMPDIR_test() ->
    %% Set TMPDIR to a known value and verify it is returned.
    OrigTmpdir = os:getenv("TMPDIR"),
    try
        os:putenv("TMPDIR", "/custom/tmp/path"),
        ?assertEqual({beamtalk_string, <<"/custom/tmp/path">>}, beamtalk_file:'tempDirectory'())
    after
        case OrigTmpdir of
            false -> os:unsetenv("TMPDIR");
            V -> os:putenv("TMPDIR", V)
        end
    end.

%% Nightly macOS regression: `$TMPDIR` is conventionally set WITH a trailing
%% `/` on macOS (e.g. `/var/folders/xx/yyyyyyyy/T/`), unlike Linux/Windows
%% temp-dir sources — a caller comparing this value against another path
%% (e.g. `SubprocessTest>>testOpenWithDir`, which spawns a shell `cd`'d into
%% this directory and checks its `pwd` output for this value as a
%% substring) needs one consistent contract, not a platform-dependent
%% trailing separator.
temp_directory_strips_trailing_slash_test() ->
    OrigTmpdir = os:getenv("TMPDIR"),
    try
        os:putenv("TMPDIR", "/custom/tmp/path/"),
        ?assertEqual({beamtalk_string, <<"/custom/tmp/path">>}, beamtalk_file:'tempDirectory'())
    after
        case OrigTmpdir of
            false -> os:unsetenv("TMPDIR");
            V -> os:putenv("TMPDIR", V)
        end
    end.

%% PR #3786 review: a bare Unix root (`"/"`) is correctly left untouched by
%% `strip_trailing_separator/1`, since stripping it would leave `""`, not an
%% equivalent path.
temp_directory_preserves_unix_root_test() ->
    OrigTmpdir = os:getenv("TMPDIR"),
    try
        os:putenv("TMPDIR", "/"),
        ?assertEqual({beamtalk_string, <<"/">>}, beamtalk_file:'tempDirectory'())
    after
        case OrigTmpdir of
            false -> os:unsetenv("TMPDIR");
            V -> os:putenv("TMPDIR", V)
        end
    end.

%% PR #3786 review: a Windows drive root (`"C:\"`) must also be left
%% untouched — stripping its trailing separator would leave `"C:"`, which
%% names the current directory on that drive, not the drive's root, i.e. a
%% different path, not merely a differently-formatted equivalent one.
temp_directory_preserves_windows_drive_root_test() ->
    OrigTmpdir = os:getenv("TMPDIR"),
    try
        os:putenv("TMPDIR", "C:\\"),
        ?assertEqual({beamtalk_string, <<"C:\\">>}, beamtalk_file:'tempDirectory'())
    after
        case OrigTmpdir of
            false -> os:unsetenv("TMPDIR");
            V -> os:putenv("TMPDIR", V)
        end
    end.

temp_directory_falls_back_to_TMP_test() ->
    %% Unset TMPDIR, set TMP, expect TMP's value.
    OrigTmpdir = os:getenv("TMPDIR"),
    OrigTmp = os:getenv("TMP"),
    try
        os:unsetenv("TMPDIR"),
        os:putenv("TMP", "/tmp-fallback"),
        ?assertEqual({beamtalk_string, <<"/tmp-fallback">>}, beamtalk_file:'tempDirectory'())
    after
        case OrigTmp of
            false -> os:unsetenv("TMP");
            V -> os:putenv("TMP", V)
        end,
        case OrigTmpdir of
            false -> ok;
            V2 -> os:putenv("TMPDIR", V2)
        end
    end.

temp_directory_falls_back_to_TEMP_test() ->
    %% Unset TMPDIR and TMP, set TEMP.
    OrigTmpdir = os:getenv("TMPDIR"),
    OrigTmp = os:getenv("TMP"),
    OrigTemp = os:getenv("TEMP"),
    try
        os:unsetenv("TMPDIR"),
        os:unsetenv("TMP"),
        os:putenv("TEMP", "/temp-fallback"),
        ?assertEqual({beamtalk_string, <<"/temp-fallback">>}, beamtalk_file:'tempDirectory'())
    after
        case OrigTemp of
            false -> os:unsetenv("TEMP");
            V -> os:putenv("TEMP", V)
        end,
        case OrigTmp of
            false -> ok;
            V2 -> os:putenv("TMP", V2)
        end,
        case OrigTmpdir of
            false -> ok;
            V3 -> os:putenv("TMPDIR", V3)
        end
    end.

temp_directory_platform_default_test() ->
    %% Unset all three env vars; the function must still return a platform-
    %% appropriate default ("/tmp" on Unix, "C:\\Windows\\Temp" on Windows).
    OrigTmpdir = os:getenv("TMPDIR"),
    OrigTmp = os:getenv("TMP"),
    OrigTemp = os:getenv("TEMP"),
    try
        os:unsetenv("TMPDIR"),
        os:unsetenv("TMP"),
        os:unsetenv("TEMP"),
        {beamtalk_string, Result} = beamtalk_file:'tempDirectory'(),
        ?assert(is_binary(Result)),
        ?assert(byte_size(Result) > 0)
    after
        case OrigTmpdir of
            false -> ok;
            V1 -> os:putenv("TMPDIR", V1)
        end,
        case OrigTmp of
            false -> ok;
            V2 -> os:putenv("TMP", V2)
        end,
        case OrigTemp of
            false -> ok;
            V3 -> os:putenv("TEMP", V3)
        end
    end.

%%% ============================================================================
%%% open:mode: / open:mode:do:
%%%
%%% These exercise do_open/3, mode_options/1, ensure_parent_dir/2 and
%%% file_error/5 — the open path the FileHandle tests skip by constructing
%%% handles with beamtalk_file_handle:new/3 directly.
%%% ============================================================================

open_mode_read_returns_handle_test() ->
    with_temp_file(bt_path("test_open_mode_read.txt"), <<"contents">>, fun() ->
        R = beamtalk_file:'open:mode:'(list_to_binary(bt_path("test_open_mode_read.txt")), read),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Handle} = R,
        ?assertMatch(#{'$beamtalk_class' := 'FileHandle', mode := read}, Handle),
        beamtalk_file_handle:close_handle(Handle)
    end).

open_mode_read_missing_file_test() ->
    R = beamtalk_file:'open:mode:'(list_to_binary(bt_path("test_open_mode_absent.txt")), read),
    ?assertBtResultObjError(file_not_found, 'File', 'open:mode:', R).

%% BT-4229: a bare-`Binary` path that is not valid UTF-8 stays a `Binary` in
%% the `path` detail; tagging it would forge an invalid `String` (BT-4170).
invalid_utf8_binary_path_detail_stays_binary_test() ->
    #{'errReason' := #{error := #beamtalk_error{details = Details}}} =
        beamtalk_file:readAll(<<255, 254>>),
    ?assertEqual(<<255, 254>>, maps:get(path, Details)).

text_detail_tags_valid_utf8_test() ->
    ?assertEqual(
        {beamtalk_string, <<"caf\x{e9}.txt"/utf8>>},
        beamtalk_file:text_detail(<<"caf\x{e9}.txt"/utf8>>)
    ).

%% BT-3970: classifying a posix failure never drops the term.
open_mode_read_missing_file_keeps_reason_test() ->
    Path = list_to_binary(bt_path("test_open_mode_absent.txt")),
    #{'errReason' := #{error := #beamtalk_error{details = Details}}} =
        beamtalk_file:'open:mode:'(Path, read),
    %% BT-4229: the path detail is the caller's text, as a String.
    ?assertMatch(
        #{reason := enoent, path := {beamtalk_string, Path}},
        Details
    ).

file_error_classified_keeps_reason_test() ->
    Classified = [{eacces, permission_denied, <<"Check file permissions">>}],
    ?assertMatch(
        #beamtalk_error{
            kind = permission_denied,
            selector = 'readAll:',
            details = #{path := <<"p">>, reason := eacces}
        },
        beamtalk_file:file_error('readAll:', #{path => <<"p">>}, eacces, Classified, undefined)
    ).

file_error_unclassified_is_io_error_with_default_hint_test() ->
    E = beamtalk_file:file_error(
        'mkdirAll:', #{path => <<"p">>}, enospc, [], <<"Could not create directory">>
    ),
    ?assertMatch(
        #beamtalk_error{kind = io_error, details = #{path := <<"p">>, reason := enospc}}, E
    ),
    ?assertEqual(
        beamtalk_primitive:string_from_binary(<<"Could not create directory">>),
        E#beamtalk_error.hint
    ).

file_error_no_default_hint_test() ->
    E = beamtalk_file:file_error('lines:', #{path => <<"p">>}, eio, [], undefined),
    ?assertEqual(undefined, E#beamtalk_error.hint).

open_mode_write_truncates_test() ->
    with_temp_file(bt_path("test_open_mode_write.txt"), <<"0123456789">>, fun() ->
        #{'okValue' := Handle} = beamtalk_file:'open:mode:'(
            list_to_binary(bt_path("test_open_mode_write.txt")), write
        ),
        beamtalk_file_handle:write(Handle, <<"ab">>),
        beamtalk_file_handle:close_handle(Handle),
        ?assertEqual({ok, <<"ab">>}, file:read_file(bt_path("test_open_mode_write.txt")))
    end).

open_mode_read_write_creates_missing_file_test() ->
    Name = bt_path("test_open_mode_rw_new.txt"),
    file:delete(Name),
    try
        #{'okValue' := Handle} = beamtalk_file:'open:mode:'(list_to_binary(Name), readWrite),
        beamtalk_file_handle:write(Handle, <<"fresh">>),
        beamtalk_file_handle:close_handle(Handle),
        ?assertEqual({ok, <<"fresh">>}, file:read_file(Name))
    after
        file:delete(Name)
    end.

open_mode_append_creates_parent_directories_test() ->
    Dir = bt_path("test_open_mode_dir/nested"),
    Name = Dir ++ "/log.txt",
    file:del_dir_r(bt_path("test_open_mode_dir")),
    try
        #{'okValue' := Handle} = beamtalk_file:'open:mode:'(list_to_binary(Name), append),
        beamtalk_file_handle:write(Handle, <<"entry">>),
        beamtalk_file_handle:close_handle(Handle),
        ?assertEqual({ok, <<"entry">>}, file:read_file(Name))
    after
        file:del_dir_r(bt_path("test_open_mode_dir"))
    end.

open_mode_unknown_mode_returns_type_error_test() ->
    R = beamtalk_file:'open:mode:'(list_to_binary(bt_path("test_open_mode_read.txt")), sideways),
    ?assertBtResultObjError(type_error, 'File', 'open:mode:', R).

open_mode_non_atom_mode_raises_test() ->
    ?assertBtError(type_error, beamtalk_file:'open:mode:'(<<"x.txt">>, <<"read">>)).

open_mode_non_binary_path_raises_test() ->
    ?assertBtError(type_error, beamtalk_file:'open:mode:'(42, read)).

open_mode_permission_denied_test() ->
    case {os:type(), running_as_root()} of
        {{unix, _}, false} ->
            FileName = bt_path("test_noperm_open_mode.txt"),
            ok = file:write_file(FileName, <<"data\n">>),
            ok = file:change_mode(FileName, 8#000),
            try
                R = beamtalk_file:'open:mode:'(list_to_binary(FileName), read),
                ?assertBtResultObjError(permission_denied, 'File', 'open:mode:', R)
            after
                file:change_mode(FileName, 8#644),
                file:delete(FileName)
            end;
        _ ->
            ok
    end.

open_mode_do_closes_handle_on_exception_test() ->
    with_temp_file(bt_path("test_open_mode_do_raise.txt"), <<"data">>, fun() ->
        Ref = make_ref(),
        Self = self(),
        ?assertThrow(
            Ref,
            beamtalk_file:open(
                list_to_binary(bt_path("test_open_mode_do_raise.txt")),
                read,
                fun(Handle) ->
                    Self ! {handle, Handle},
                    throw(Ref)
                end
            )
        ),
        Handle =
            begin
                ?awaitMessage({handle, H}),
                H
            end,
        ?assertNot(beamtalk_file_handle:isOpen(Handle))
    end).

open_mode_do_block_closing_handle_is_fine_test() ->
    with_temp_file(bt_path("test_open_mode_do_close.txt"), <<"data">>, fun() ->
        R = beamtalk_file:open(
            list_to_binary(bt_path("test_open_mode_do_close.txt")),
            read,
            fun(Handle) -> beamtalk_file_handle:close(Handle) end
        ),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R)
    end).

open_mode_do_non_block_raises_test() ->
    ?assertBtError(type_error, beamtalk_file:open(<<"x.txt">>, read, not_a_block)).

open_shim_rejects_ambiguous_second_argument_test() ->
    %% open/2 backs both open:do: and open:mode:; a non-atom, non-Block second
    %% argument fits neither, and guessing would report the wrong selector's
    %% error. The error carries no selector at all — naming a made-up 'open:'
    %% would mislead anyone reading the record — and names both candidates.
    ?assertBtError(type_error, _, undefined, beamtalk_file:open(<<"x.txt">>, 42)).

open_shim_routes_unknown_mode_symbol_to_open_mode_test() ->
    %% A misspelled mode is the common mistake: it must reach 'open:mode:' and
    %% come back as a Result naming the four valid modes, not a raise claiming
    %% the Symbol you passed is not a Symbol.
    R = beamtalk_file:open(<<"x.txt">>, notAMode),
    ?assertBtResultObjError(type_error, 'File', 'open:mode:', R).

open_shim_routes_mode_atoms_test() ->
    with_temp_file(bt_path("test_open_shim.txt"), <<"data">>, fun() ->
        R = beamtalk_file:open(list_to_binary(bt_path("test_open_shim.txt")), read),
        ?assertMatch(#{'$beamtalk_class' := 'Result', 'isOk' := true}, R),
        #{'okValue' := Handle} = R,
        beamtalk_file_handle:close_handle(Handle)
    end).

%%% ============================================================================
%%% open:mode: rejects non-regular paths
%%% ============================================================================

open_mode_rejects_directory_test() ->
    Dir = bt_path("test_open_mode_isdir"),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    try
        R = beamtalk_file:'open:mode:'(list_to_binary(Dir), read),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'Result',
                'isOk' := false,
                'errReason' := #{
                    error := #beamtalk_error{
                        kind = io_error,
                        class = 'File',
                        selector = 'open:mode:',
                        message = {beamtalk_string, <<"FileHandle path is not a regular file">>}
                    }
                }
            },
            R
        )
    after
        file:del_dir_r(Dir)
    end.

open_mode_rejects_fifo_test() ->
    %% The reason the guard exists: readAll on a FIFO never reaches eof, so
    %% the reader would wait for ever.
    case os:type() of
        {unix, _} ->
            Fifo = bt_path("test_open_mode_fifo"),
            file:delete(Fifo),
            %% No silent skip: mkfifo must work on Linux and macOS.
            ?assertEqual("", os:cmd("mkfifo " ++ Fifo ++ " 2>&1")),
            try
                ?assertMatch({ok, #file_info{type = other}}, file:read_file_info(Fifo)),
                assert_not_regular_error(beamtalk_file:'open:mode:'(list_to_binary(Fifo), read))
            after
                file:delete(Fifo)
            end;
        _ ->
            %% mkfifo does not exist on Windows, so there is no FIFO to open.
            ?debugMsg("open_mode_rejects_fifo_test skipped: no mkfifo on Windows"),
            ok
    end.

open_mode_rejects_device_test() ->
    case os:type() of
        {unix, _} ->
            ?assertMatch({ok, #file_info{type = device}}, file:read_file_info("/dev/null")),
            assert_not_regular_error(beamtalk_file:'open:mode:'(<<"/dev/null">>, read));
        _ ->
            ?debugMsg("open_mode_rejects_device_test skipped: no /dev/null on Windows"),
            ok
    end.

assert_not_regular_error(R) ->
    ?assertMatch(
        #{
            '$beamtalk_class' := 'Result',
            'isOk' := false,
            'errReason' := #{
                error := #beamtalk_error{
                    kind = io_error,
                    class = 'File',
                    selector = 'open:mode:',
                    message = {beamtalk_string, <<"FileHandle path is not a regular file">>}
                }
            }
        },
        R
    ).

open_mode_still_creates_missing_regular_file_test() ->
    %% The guard must not block the write modes' create-if-absent behaviour.
    Name = bt_path("test_open_mode_absent_ok.txt"),
    file:delete(Name),
    try
        #{'okValue' := Handle} = beamtalk_file:'open:mode:'(list_to_binary(Name), append),
        beamtalk_file_handle:write(Handle, <<"created">>),
        beamtalk_file_handle:close_handle(Handle),
        ?assertEqual({ok, <<"created">>}, file:read_file(Name))
    after
        file:delete(Name)
    end.

ffi_boundary_preserves_wrapped_error_test() ->
    %% An error raised *inside* an FFI call — here by the user block
    %% `open:do:` invokes — must cross the boundary with its kind and selector
    %% intact rather than being reclassified. classify_ffi_exception/9 already
    %% handles this via its wrapped-map clause; this pins the behaviour, which
    %% callers depend on to diagnose the error at all.
    Raiser = fun(_H) ->
        beamtalk_error:raise(beamtalk_error:new(dispatch_error, 'File', 'exists:'))
    end,
    with_temp_file(bt_path("test_ffi_raise.txt"), <<"x">>, fun() ->
        ?assertBtError(
            dispatch_error,
            _,
            'exists:',
            beamtalk_erlang_proxy:native_call(
                beamtalk_file,
                open,
                [list_to_binary(bt_path("test_ffi_raise.txt")), Raiser],
                {'File', 'open:do:'}
            )
        )
    end).

%%% ============================================================================
%%% open:mode:do: type guard arms — path and mode type checks
%%%
%%% open_mode_non_atom_mode_raises_test and open_mode_non_binary_path_raises_test
%%% cover the 2-arg open:mode: guards. The 3-arg open:mode:do: has
%%% its own separate function clauses (source lines 570-573) that are exercised
%%% here for the first time.
%%% ============================================================================

open_mode_do_non_atom_mode_raises_test() ->
    %% Binary path + binary mode (not atom) + valid block → raises type_error.
    ?assertBtError(
        type_error, beamtalk_file:open(<<"x.txt">>, <<"read">>, fun(_H) -> ok end)
    ).

open_mode_do_non_binary_path_raises_test() ->
    %% Non-binary path → raises type_error regardless of mode or block.
    ?assertBtError(type_error, beamtalk_file:open(42, read, fun(_H) -> ok end)).

%%% ============================================================================
%%% do_open: ensure_parent_dir failure path
%%%
%%% When a write/append-mode open cannot create the parent directory — because
%%% a path component is a regular file that blocks directory creation —
%%% do_open returns {error, io_error} via source lines 615-621. Both
%%% open:mode: and open:mode:do: share this path through do_open/3; we test
%%% via open:mode: to keep the setup straightforward.
%%% ============================================================================

open_mode_ensure_parent_dir_failure_test() ->
    BlockingFile = bt_path("eunit_open_parent_blocked"),
    try
        ok = file:write_file(BlockingFile, <<"blocker">>),
        %% Treat BlockingFile as if it were a directory: ensure_parent_dir will
        %% call filelib:ensure_dir/1 which tries to create BlockingFile as a
        %% directory — and fails because it already exists as a regular file.
        NestedPath = list_to_binary(BlockingFile ++ "/cannot_create.txt"),
        R = beamtalk_file:'open:mode:'(NestedPath, write),
        ?assertBtResultObjError(io_error, R)
    after
        file:delete(BlockingFile)
    end.

%%% ============================================================================
%%% writeAll:/writeBinary:/appendBinary: — filelib:ensure_dir failure path
%%%
%%% Exercises source lines 182-187 (writeAll:), 261-266 (writeBinary:),
%%% 305-310 (appendBinary:): the {error, Reason} arm of the ensure_dir case
%%% when a path component is a regular file that blocks directory creation.
%%% The open:mode: analogue is open_mode_ensure_parent_dir_failure_test above;
%%% these three use the same blocking-file pattern for the write family.
%%% ============================================================================

writeAll_ensure_dir_failure_test() ->
    BlockingFile = bt_path("eunit_writeAll_ensure_dir_fail.txt"),
    try
        ok = file:write_file(BlockingFile, <<"blocker">>),
        %% BlockingFile is a regular file; using it as a directory component
        %% causes filelib:ensure_dir to return {error, _} (typically eexist
        %% on OTP, enotdir on some OSes) — neither of which is eacces.
        NestedPath = list_to_binary(BlockingFile ++ "/sub/target.txt"),
        R = beamtalk_file:writeAll(NestedPath, <<"data">>),
        ?assertBtResultObjError(io_error, 'File', 'writeAll:contents:', R)
    after
        file:delete(BlockingFile)
    end.

writeBinary_ensure_dir_failure_test() ->
    BlockingFile = bt_path("eunit_writeBinary_ensure_dir_fail.dat"),
    try
        ok = file:write_file(BlockingFile, <<"blocker">>),
        NestedPath = list_to_binary(BlockingFile ++ "/sub/target.dat"),
        R = beamtalk_file:writeBinary(NestedPath, <<1, 2, 3>>),
        ?assertBtResultObjError(io_error, 'File', 'writeBinary:contents:', R)
    after
        file:delete(BlockingFile)
    end.

appendBinary_ensure_dir_failure_test() ->
    BlockingFile = bt_path("eunit_appendBinary_ensure_dir_fail.dat"),
    try
        ok = file:write_file(BlockingFile, <<"blocker">>),
        NestedPath = list_to_binary(BlockingFile ++ "/sub/target.dat"),
        R = beamtalk_file:appendBinary(NestedPath, <<1, 2, 3>>),
        ?assertBtResultObjError(io_error, 'File', 'appendBinary:contents:', R)
    after
        file:delete(BlockingFile)
    end.

%%% ============================================================================
%%% BT-3635: open:mode: ownership is independent of boot context and dispatch
%%% path. Each case runs `open:mode:` in a spawned process that stands in for
%%% one dispatch shape — a direct call runs in the caller itself; the class
%%% gen_server path runs in a long-lived process with the caller mirrored into
%%% `beamtalk_dispatch_caller_pid` — and checks both the registered owner and
%%% that the descriptor lives exactly as long as that owner.
%%% ============================================================================

-doc "Run `Fun` in a fresh process with `Dict` seeded; return `{Pid, Result}`.".
run_in(Dict, Fun) ->
    Parent = self(),
    Ref = make_ref(),
    Pid = spawn(fun() ->
        [put(K, V) || {K, V} <- Dict],
        Parent ! {Ref, Fun()},
        receive
            stop -> ok
        end
    end),
    ?awaitMessage({Ref, Result}),
    {Pid, Result}.

-doc "A process that just waits to be told to stop — a session or caller stand-in.".
spawn_idle() ->
    spawn(fun() ->
        receive
            stop -> ok
        end
    end).

open_mode_owner_of(Path) ->
    [Owner] = [O || {P, _, O} <- beamtalk_file_handle_registry:open_handles(), P =:= Path],
    Owner.

open_mode_listed(Path) ->
    lists:any(fun({P, _, _}) -> P =:= Path end, beamtalk_file_handle_registry:open_handles()).

stop_and_wait(Pid) ->
    Mon = monitor(process, Pid),
    Pid ! stop,
    ?awaitMessage({'DOWN', Mon, process, Pid, _}).

%% The registry reclaims asynchronously on 'DOWN'; poll briefly for the entry.
wait_unlisted(Path) ->
    try
        beamtalk_test_wait:until(fun() -> not open_mode_listed(Path) end, 1000, 10)
    catch
        error:{wait_timeout, _} -> ?assertNot(open_mode_listed(Path))
    end.

with_registry(Fun) ->
    case beamtalk_test_boot:ensure_server(beamtalk_file_handle_registry, [], #{unlink => true}) of
        {started, Pid} ->
            try
                Fun()
            after
                exit(Pid, shutdown)
            end;
        {running, _} ->
            Fun()
    end.

open_mode_path(Tag) ->
    list_to_binary(
        bt_path("test_bt3635_") ++ Tag ++ "_" ++
            beamtalk_test_unique:id() ++ ".txt"
    ).

open_in(Dict, Path) ->
    run_in(Dict, fun() ->
        #{'okValue' := #{fd := Fd}} = beamtalk_file:'open:mode:'(Path, write),
        Fd
    end).

%% Direct call from a plain process — no session, no dispatch mirroring, and
%% not a Beamtalk actor. It owns the handle (no longer unowned), and the
%% descriptor dies with it.
open_mode_direct_call_plain_process_owns_handle_test() ->
    with_registry(fun() ->
        Path = open_mode_path("direct_plain"),
        try
            {Caller, Fd} = open_in([], Path),
            ?assertEqual(Caller, open_mode_owner_of(Path)),
            ?assert(is_process_alive(Fd)),
            stop_and_wait(Caller),
            beamtalk_test_wait:dead(Fd),
            wait_unlisted(Path)
        after
            file:delete(Path)
        end
    end).

%% Class gen_server shape: the running process is long-lived and the caller is
%% mirrored in. Same owner as the direct call for the same caller, and the
%% descriptor dies with the caller, not with another process.
open_mode_dispatched_call_caller_owns_handle_test() ->
    with_registry(fun() ->
        Path = open_mode_path("dispatched"),
        Caller = spawn_idle(),
        try
            {ClassProc, Fd} = open_in([{beamtalk_dispatch_caller_pid, Caller}], Path),
            ?assertEqual(Caller, open_mode_owner_of(Path)),
            stop_and_wait(Caller),
            beamtalk_test_wait:dead(Fd),
            wait_unlisted(Path),
            ?assert(is_process_alive(ClassProc)),
            stop_and_wait(ClassProc)
        after
            file:delete(Path)
        end
    end).

%% REPL shape under a direct call: `open:mode:` runs in a per-statement eval
%% worker seeded with the session pid. The session owns the handle, and the
%% descriptor must outlive the worker — the multi-turn REPL workflow.
open_mode_direct_call_session_outlives_worker_test() ->
    with_registry(fun() ->
        Path = open_mode_path("session_direct"),
        Session = spawn_idle(),
        try
            {Worker, Fd} = open_in([{beamtalk_session_pid, Session}], Path),
            ?assertEqual(Session, open_mode_owner_of(Path)),
            stop_and_wait(Worker),
            ?assert(is_process_alive(Fd)),
            ?assertEqual(Session, open_mode_owner_of(Path)),
            stop_and_wait(Session),
            beamtalk_test_wait:dead(Fd),
            wait_unlisted(Path)
        after
            file:delete(Path)
        end
    end).

%% REPL shape through a class send: session and caller both mirrored.
%% The session wins, exactly as on the direct path.
open_mode_dispatched_call_session_wins_test() ->
    with_registry(fun() ->
        Path = open_mode_path("session_dispatched"),
        Session = spawn_idle(),
        Worker = spawn_idle(),
        try
            {ClassProc, Fd} = open_in(
                [{beamtalk_session_pid, Session}, {beamtalk_dispatch_caller_pid, Worker}], Path
            ),
            ?assertEqual(Session, open_mode_owner_of(Path)),
            stop_and_wait(Worker),
            stop_and_wait(ClassProc),
            ?assert(is_process_alive(Fd)),
            stop_and_wait(Session),
            beamtalk_test_wait:dead(Fd),
            wait_unlisted(Path)
        after
            file:delete(Path)
        end
    end).

%% An explicit close of a holder-backed handle also ends the holder, so a
%% long-lived owner (a REPL session) does not accumulate idle holders.
open_mode_close_releases_holder_test() ->
    with_registry(fun() ->
        Path = open_mode_path("holder_close"),
        Session = spawn_idle(),
        try
            {Worker, Handle} = run_in([{beamtalk_session_pid, Session}], fun() ->
                #{'okValue' := H} = beamtalk_file:'open:mode:'(Path, write),
                H
            end),
            #{fd := Fd} = Handle,
            %% The holder monitors the descriptor (it is linked only to
            %% OTP's file_server), so find it via monitored_by.
            {monitored_by, MonitoredBy} = process_info(Fd, monitored_by),
            [Holder] = [P || P <- MonitoredBy, is_pid(P)],
            ?assertNotEqual(Worker, Holder),
            beamtalk_file_handle:close_handle(Handle),
            beamtalk_test_wait:dead(Holder),
            stop_and_wait(Worker),
            stop_and_wait(Session)
        after
            file:delete(Path)
        end
    end).

%%% ============================================================================
%%% Non-ASCII paths under `LANG=C` (BT-6752)
%%%
%%% `+fnl` is the file name encoding the VM picks under `LANG=C`: a charlist
%%% holds one byte per character, so a path converted to code points fails above
%%% U+00FF. `File` hands `file` the bytes, so the scenario runs in both modes.
%%% ============================================================================

%% 日本, as UTF-8 bytes.
-define(NIHON, 16#E6, 16#97, 16#A5, 16#E6, 16#9C, 16#AC).

non_ascii_paths_test_() ->
    Modes =
        case os:type() of
            {win32, _} -> [];
            _ -> [{"latin1 VM (+fnl)", "+fnl"}, {"unicode VM (+fnu)", "+fnu"}]
        end,
    [
        {Title, {timeout, 60, fun() -> with_name_node(Flag, fun non_ascii_on/1) end}}
     || {Title, Flag} <- Modes
    ].

with_name_node(Flag, Fun) ->
    {ok, Peer, _Node} = peer:start_link(#{
        name => peer:random_name("bt6752"),
        connection => standard_io,
        args => [Flag | lists:append([["-pa", P] || P <- code:get_path()])],
        wait_boot => 60000
    }),
    try
        Fun(Peer)
    after
        peer:stop(Peer)
    end.

non_ascii_on(Peer) ->
    Root = beamtalk_test_fs:tmp_dir("bt6752"),
    try
        ok = peer:call(Peer, ?MODULE, non_ascii_scenario, [unicode:characters_to_binary(Root)])
    after
        beamtalk_test_fs:rm_rf(Root)
    end.

%% Runs in the peer node.
non_ascii_scenario(Root) ->
    %% The file at the top, then the same inside a directory with such a name.
    Dir = <<Root/binary, "/", ?NIHON>>,
    Nested = <<Dir/binary, "/sub">>,
    #{'isOk' := true} = beamtalk_file:mkdirAll(Nested),
    #{'isOk' := true} = beamtalk_file:mkdir(<<Nested/binary, "/", ?NIHON>>),
    true = beamtalk_file:isDirectory(Dir),
    lists:foreach(fun file_round_trip/1, [Root, Dir]),
    %% The working directory and relative paths.
    {ok, Before} = file:get_cwd(),
    ok = file:set_cwd(Dir),
    try
        {beamtalk_string, Cwd} = beamtalk_file:'cwd'(),
        ?assertEqual(<<?NIHON>>, filename:basename(Cwd)),
        #{'okValue' := {beamtalk_string, Abs}} = beamtalk_file:absolutePath(<<"x", ?NIHON>>),
        ?assertEqual(<<Cwd/binary, "/x", ?NIHON>>, Abs)
    after
        ok = file:set_cwd(Before)
    end,
    #{'isOk' := true} = beamtalk_file:deleteAll(Dir),
    false = beamtalk_file:isDirectory(Dir),
    ok.

file_round_trip(Dir) ->
    Path = <<Dir/binary, "/", ?NIHON, ".txt">>,
    Renamed = <<Dir/binary, "/", ?NIHON, "2.txt">>,
    #{'isOk' := true} = beamtalk_file:writeAll(Path, <<"one\n">>),
    true = beamtalk_file:exists(Path),
    true = beamtalk_file:isFile({beamtalk_string, Path}),
    #{'okValue' := {beamtalk_string, <<"one\n">>}} = beamtalk_file:readAll(Path),
    #{'isOk' := true} = beamtalk_file:appendBinary(Path, <<"two\n">>),
    #{'okValue' := <<"one\ntwo\n">>} = beamtalk_file:readBinary(Path),
    #{'isOk' := true} = beamtalk_file:writeBinary(Path, <<"three\n">>),
    #{'okValue' := Stream} = beamtalk_file:lines(Path),
    [{beamtalk_string, <<"three">>}] = beamtalk_stream:asList(Stream),
    #{'isOk' := true} = beamtalk_file:open(Path, read, fun(_) -> ok end),
    #{'isOk' := true} = beamtalk_file:'open:do:'(Path, fun(_) -> ok end),
    #{'isOk' := true} = beamtalk_file:lastModified(Path),
    #{'okValue' := #{size := 6, type := file}} = beamtalk_file:info(Path),
    #{'okValue' := Names} = beamtalk_file:listDirectory(Dir),
    true = lists:member({beamtalk_string, <<?NIHON, ".txt">>}, Names),
    #{'isOk' := true} = beamtalk_file:rename(Path, Renamed),
    false = beamtalk_file:exists(Path),
    true = beamtalk_file:exists(Renamed),
    #{'isOk' := true} = beamtalk_file:delete(Renamed),
    false = beamtalk_file:exists(Renamed),
    ok.

%% A Binary path that is not valid UTF-8 names those bytes. Linux only: other
%% file systems refuse such a name.
non_utf8_binary_path_test() ->
    case os:type() of
        {unix, linux} ->
            Root = beamtalk_test_fs:tmp_dir("bt6752_raw"),
            try
                Path = <<(unicode:characters_to_binary(Root))/binary, "/bad", 255>>,
                #{'isOk' := true} = beamtalk_file:writeAll(Path, <<"x">>),
                ?assert(beamtalk_file:exists(Path)),
                ?assertMatch(#{'okValue' := <<"x">>}, beamtalk_file:readBinary(Path)),
                ?assertMatch(#{'isOk' := true}, beamtalk_file:delete(Path)),
                ?assertNot(beamtalk_file:exists(Path))
            after
                beamtalk_test_fs:rm_rf(Root)
            end;
        _ ->
            ok
    end.

%%% ============================================================================
%%% info: (BT-6752)
%%% ============================================================================

info_answers_type_size_and_executable_bit_test() ->
    Root = beamtalk_test_fs:tmp_dir("bt6752_info"),
    try
        File = filename:join(Root, "f"),
        ok = file:write_file(File, <<"12345">>),
        ok = file:change_mode(File, 8#644),
        Info = info_of(File),
        ?assertMatch(
            #{'$beamtalk_class' := 'FileInfo', type := file, size := 5, isExecutable := false},
            Info
        ),
        ?assertMatch(#{type := directory, isExecutable := false}, info_of(Root))
    after
        beamtalk_test_fs:rm_rf(Root)
    end.

info_reports_the_owner_execute_bit_test() ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            Root = beamtalk_test_fs:tmp_dir("bt6752_exec"),
            try
                File = filename:join(Root, "f"),
                ok = file:write_file(File, <<>>),
                ok = file:change_mode(File, 8#700),
                ?assertMatch(#{isExecutable := true}, info_of(File)),
                %% Executable by group and others only: not by its owner.
                ok = file:change_mode(File, 8#655),
                ?assertMatch(#{isExecutable := false}, info_of(File))
            after
                beamtalk_test_fs:rm_rf(Root)
            end
    end.

info_does_not_follow_a_symlink_test() ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            Root = beamtalk_test_fs:tmp_dir("bt6752_link"),
            try
                Target = filename:join(Root, "target"),
                Link = filename:join(Root, "link"),
                ok = file:write_file(Target, <<"0123456789">>),
                ok = file:change_mode(Target, 8#700),
                ok = file:make_symlink("target", Link),
                ?assertMatch(
                    #{type := symlink, size := 6, isExecutable := false}, info_of(Link)
                )
            after
                beamtalk_test_fs:rm_rf(Root)
            end
    end.

info_of_a_missing_path_is_file_not_found_test() ->
    #{'isOk' := false, 'errReason' := Error} = beamtalk_file:info(<<"no/such/bt6752">>),
    ?assertMatch(
        #{error := #beamtalk_error{kind = file_not_found, selector = 'info:'}}, Error
    ).

info_of(Path) ->
    #{'okValue' := Info} = beamtalk_file:info(unicode:characters_to_binary(Path)),
    Info.

%%% ============================================================================
%%% readLink: on Windows (BT-6821)
%%% ============================================================================

%% `file:read_link_all/1` cannot read a link on Windows, so `link_target/2`
%% asks the `beamtalk-exec` helper there. The clause does not depend on the
%% system it runs on, so it is tested on every one that can create a link.
%% Windows is left out: `file:make_symlink/2` stores an absolute target there;
%% `stdlib/test/file_symlink_test.bt` makes its links with `mklink`.
windows_link_target_is_the_stored_text_test() ->
    with_link_dir(fun(Dir) ->
        [
            begin
                Link = <<Dir/binary, "/the link ", ?NIHON, (integer_to_binary(N))/binary>>,
                ok = file:make_symlink(Target, Link),
                ?assertEqual({ok, Expected}, beamtalk_file:link_target({win32, nt}, Link))
            end
         || {N, {Target, Expected}} <- lists:enumerate([
                {<<"file.txt">>, <<"file.txt">>},
                {<<"dir">>, <<"dir">>},
                {<<"no_such_target">>, <<"no_such_target">>},
                {<<"..\\up\\", ?NIHON>>, <<"../up/", ?NIHON>>},
                {<<"\\\\?\\C:\\dir\\", ?NIHON>>, <<"C:/dir/", ?NIHON>>},
                {<<"\\\\?\\UNC\\server\\share">>, <<"//server/share">>},
                {<<"\\\\?\\Volume{1-2}\\x">>, <<"//?/Volume{1-2}/x">>},
                {<<"a \"quoted\" name/", ?NIHON, " x">>, <<"a \"quoted\" name/", ?NIHON, " x">>}
            ])
        ]
    end).

windows_link_target_of_a_non_link_or_missing_path_test() ->
    with_link_dir(fun(Dir) ->
        File = <<Dir/binary, "/file.txt">>,
        Missing = <<Dir/binary, "/missing">>,
        ?assertEqual({error, einval}, beamtalk_file:link_target({win32, nt}, File)),
        ?assertEqual({error, enoent}, beamtalk_file:link_target({win32, nt}, Missing))
    end).

%% A helper that cannot run or fails is an error, never a target.
windows_link_target_when_the_helper_fails_test() ->
    with_link_dir(fun(Dir) ->
        Link = <<Dir/binary, "/link">>,
        ok = file:make_symlink(<<"file.txt">>, Link),
        %% Like an older helper, which does not know the mode.
        Helper = beamtalk_subprocess_test_helpers:script("echo wrong\nexit 2"),
        beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
            ?assertEqual({error, eio}, beamtalk_file:link_target({win32, nt}, Link)),
            ok = file:change_mode(Helper, 8#644),
            ?assertEqual({error, eio}, beamtalk_file:link_target({win32, nt}, Link))
        end)
    end).

with_link_dir(Fun) ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            Dir = list_to_binary(bt_path("links")),
            with_temp_dir(Dir, fun() ->
                ok = file:make_dir(<<Dir/binary, "/dir">>),
                ok = file:write_file(<<Dir/binary, "/file.txt">>, <<"data">>),
                Fun(Dir)
            end)
    end.

%%% ============================================================================
%%% writeNew:, setMode: and syncDirectory: (BT-6824)
%%% ============================================================================

with_root(Name, Fun) ->
    Root = beamtalk_test_fs:tmp_dir(Name),
    try
        Fun(unicode:characters_to_binary(Root))
    after
        beamtalk_test_fs:rm_rf(Root)
    end.

is_windows() ->
    element(1, os:type()) =:= win32.

ok_or_kind(#{'isOk' := true}) -> ok;
ok_or_kind(#{'errReason' := #{error := #beamtalk_error{kind = Kind}}}) -> Kind.

error_of(#{'isOk' := false, 'errReason' := #{error := Error}}) -> Error.

mode_of(Path) ->
    {ok, #file_info{mode = Mode}} = file:read_file_info(Path),
    Mode band 8#7777.

%% 50 processes, released together, each trying to create `Path`.
race(Create) ->
    Self = self(),
    Pids = [
        spawn_link(fun() ->
            receive
                go -> ok
            end,
            Text = integer_to_binary(N),
            Self ! {self(), Text, ok_or_kind(Create(Text))}
        end)
     || N <- lists:seq(1, 50)
    ],
    [Pid ! go || Pid <- Pids],
    [
        receive
            {Pid, Text, Outcome} -> {Outcome, Text}
        end
     || Pid <- Pids
    ].

assert_one_winner(Path, Outcomes) ->
    ?assertMatch([_], [Text || {ok, Text} <- Outcomes]),
    [Winner] = [Text || {ok, Text} <- Outcomes],
    ?assertEqual(49, length([x || {already_exists, _} <- Outcomes])),
    ?assertEqual({ok, Winner}, file:read_file(Path)).

write_new_has_one_winner_among_50_processes_test() ->
    with_root("bt6824_race", fun(Root) ->
        Path = <<Root/binary, "/claim">>,
        assert_one_winner(Path, race(fun(Text) -> beamtalk_file:writeNew(Path, Text) end))
    end).

write_new_with_a_mode_has_one_winner_among_50_processes_test() ->
    is_windows() orelse
        with_root("bt6824_race_mode", fun(Root) ->
            Path = <<Root/binary, "/claim">>,
            assert_one_winner(
                Path, race(fun(Text) -> beamtalk_file:writeNew(Path, Text, 8#600) end)
            ),
            ?assertEqual(8#600, mode_of(Path)),
            ?assertEqual({ok, ["claim"]}, file:list_dir(Root))
        end).

%% Poll for the file while it is created over and over: whenever it is there, it
%% has the mode and all of its contents. `chmod` after creating it fails this.
write_new_never_shows_another_mode_or_partial_contents_test() ->
    is_windows() orelse
        with_root("bt6824_visible", fun(Root) ->
            Path = <<Root/binary, "/secret">>,
            Size = 50000,
            Contents = binary:copy(<<"x">>, Size),
            Self = self(),
            Watcher = spawn_link(fun() -> watch(Path, Self, #{}) end),
            [
                begin
                    ok = ok_or_kind(beamtalk_file:writeNewBinary(Path, Contents, 8#600)),
                    ok = file:delete(Path)
                end
             || _ <- lists:seq(1, 100)
            ],
            Watcher ! stop,
            Seen =
                receive
                    {Watcher, S} -> S
                end,
            ?assertEqual([], maps:keys(Seen) -- [{8#600, Size}])
        end).

watch(Path, Parent, Seen) ->
    receive
        stop -> Parent ! {self(), Seen}
    after 0 ->
        case file:read_file_info(Path, [raw]) of
            {ok, #file_info{mode = Mode, size = Size}} ->
                watch(Path, Parent, Seen#{{Mode band 8#7777, Size} => true});
            {error, enoent} ->
                watch(Path, Parent, Seen)
        end
    end.

%% Each way to create a file, as `fun(Path) -> Result`.
creators() ->
    [
        fun(P) -> beamtalk_file:writeNew(P, <<"new">>) end,
        fun(P) -> beamtalk_file:writeNewBinary(P, <<"new">>) end
        | case is_windows() of
            true ->
                [];
            false ->
                [
                    fun(P) -> beamtalk_file:writeNew(P, <<"new">>, 8#600) end,
                    fun(P) -> beamtalk_file:writeNewBinary(P, <<"new">>, 8#600) end
                ]
        end
    ].

write_new_failures_are_structured_test() ->
    with_root("bt6824_fail", fun(Root) ->
        File = <<Root/binary, "/file">>,
        Dir = <<Root/binary, "/dir">>,
        ok = file:write_file(File, <<"old">>),
        ok = file:make_dir(Dir),
        [
            begin
                ?assertEqual(already_exists, ok_or_kind(Create(File))),
                ?assertEqual(already_exists, ok_or_kind(Create(Dir))),
                ?assertEqual(
                    directory_not_found, ok_or_kind(Create(<<Root/binary, "/no/file">>))
                ),
                ?assertEqual(io_error, ok_or_kind(Create(<<Root/binary, "/a", 0, "b">>)))
            end
         || Create <- creators()
        ],
        ?assertEqual({ok, <<"old">>}, file:read_file(File)),
        {ok, Names} = file:list_dir(Root),
        ?assertEqual(["dir", "file"], lists:sort(Names))
    end).

write_new_below_a_file_or_on_a_dangling_link_test() ->
    is_windows() orelse
        with_root("bt6824_link", fun(Root) ->
            File = <<Root/binary, "/file">>,
            Link = <<Root/binary, "/link">>,
            ok = file:write_file(File, <<"old">>),
            ok = file:make_symlink(<<"nowhere">>, Link),
            [
                begin
                    ?assertEqual(not_a_directory, ok_or_kind(Create(<<File/binary, "/x">>))),
                    ?assertEqual(already_exists, ok_or_kind(Create(Link))),
                    %% The link is dangling, so there is no directory there.
                    ?assertEqual(io_error, ok_or_kind(Create(<<Link/binary, "/">>)))
                end
             || Create <- creators()
            ],
            ?assertEqual({error, enoent}, file:read_file(<<Root/binary, "/nowhere">>))
        end).

%% A path that ends in a slash names a directory, so no platform may create a
%% file there. They disagree on what `open` answers, so it is not asked.
write_new_on_a_path_ending_in_a_slash_test() ->
    with_root("bt6852_slash", fun(Root) ->
        File = <<Root/binary, "/file">>,
        ok = file:write_file(File, <<"old">>),
        [
            begin
                [
                    ?assertMatch(
                        #beamtalk_error{
                            kind = io_error,
                            hint = {beamtalk_string, <<"A path that ends in a slash", _/binary>>},
                            details = #{reason := eisdir}
                        },
                        error_of(Create(<<Root/binary, Path/binary>>))
                    )
                 || Path <- [<<"/slash/">>, <<"/no/slash/">>, <<"/file/">>]
                ],
                ?assertEqual(already_exists, ok_or_kind(Create(<<Root/binary, "/">>)))
            end
         || Create <- creators()
        ],
        ?assertEqual({ok, <<"old">>}, file:read_file(File)),
        ?assertEqual({ok, ["file"]}, file:list_dir(Root))
    end).

write_new_and_set_mode_permission_denied_test() ->
    (is_windows() orelse running_as_root()) orelse
        with_root("bt6824_denied", fun(Root) ->
            Locked = <<Root/binary, "/locked">>,
            ok = file:make_dir(Locked),
            ok = file:change_mode(Locked, 8#500),
            [
                ?assertEqual(permission_denied, ok_or_kind(Create(<<Locked/binary, "/x">>)))
             || Create <- creators()
            ],
            Inside = <<Locked/binary, "/inside">>,
            ok = file:change_mode(Locked, 8#700),
            ok = file:write_file(Inside, <<"x">>),
            ok = file:change_mode(Locked, 8#000),
            %% A file of another user answers `eperm`: `set_mode_error/3` below.
            ?assertEqual(permission_denied, ok_or_kind(beamtalk_file:setMode(Inside, 8#600))),
            ?assertEqual(permission_denied, ok_or_kind(beamtalk_file:syncDirectory(Locked))),
            ok = file:change_mode(Locked, 8#700)
        end).

%% The umask takes no bits away from an explicit mode, and one that locks the
%% owner out, or that a write would clear, works too.
write_new_applies_every_permission_bit_test() ->
    is_windows() orelse
        with_root("bt6824_bits", fun(Root) ->
            [
                begin
                    Path = <<Root/binary, "/", (integer_to_binary(Mode, 8))/binary>>,
                    ?assertEqual(ok, ok_or_kind(beamtalk_file:writeNew(Path, <<"x">>, Mode))),
                    ?assertEqual(Mode, mode_of(Path))
                end
             || Mode <- [8#000, 8#400, 8#600, 8#666, 8#777, 8#4755]
            ]
        end).

%% In a setgid directory, a new file gets the group of the directory.
write_new_with_a_mode_keeps_the_group_of_a_setgid_directory_test() ->
    (is_windows() orelse not running_as_root()) orelse
        with_root("bt6824_setgid", fun(Root) ->
            ok = file:change_group(Root, 12345),
            ok = file:change_mode(Root, 8#2755),
            Path = <<Root/binary, "/f">>,
            ?assertEqual(ok, ok_or_kind(beamtalk_file:writeNew(Path, <<"x">>, 8#640))),
            {ok, #file_info{gid = Gid}} = file:read_file_info(Path),
            ?assertEqual(12345, Gid),
            ?assertEqual(8#640, mode_of(Path))
        end).

set_mode_round_trips_through_info_test() ->
    is_windows() orelse
        with_root("bt6824_mode", fun(Root) ->
            File = <<Root/binary, "/f">>,
            Link = <<Root/binary, "/l">>,
            ok = file:write_file(File, <<"x">>),
            ok = file:make_symlink(<<"f">>, Link),
            ?assertEqual(ok, ok_or_kind(beamtalk_file:setMode(File, 8#640))),
            ?assertMatch(#{mode := 8#640, isExecutable := false}, info_of(File)),
            %% A link is followed; its own mode is not reported.
            ?assertEqual(ok, ok_or_kind(beamtalk_file:setMode(Link, 8#750))),
            ?assertMatch(#{mode := 8#750, isExecutable := true}, info_of(File)),
            ?assertMatch(#{mode := nil}, info_of(Link)),
            ?assertEqual(
                file_not_found, ok_or_kind(beamtalk_file:setMode(<<Root/binary, "/no">>, 8#600))
            )
        end).

a_mode_that_cannot_be_set_is_refused_test() ->
    with_root("bt6824_refused", fun(Root) ->
        File = <<Root/binary, "/f">>,
        New = <<Root/binary, "/new">>,
        ok = file:write_file(File, <<"x">>),
        Before = mode_of(File),
        Linux = {unix, linux},
        Windows = {win32, nt},
        [
            begin
                Set = beamtalk_file:set_mode(Os, 'setMode:mode:', File, Mode),
                ?assertMatch(
                    #beamtalk_error{
                        kind = Kind, selector = 'setMode:mode:', details = #{mode := Mode}
                    },
                    error_of(Set)
                ),
                Create = beamtalk_file:create_with_mode(
                    Os, 'writeNew:contents:mode:', New, <<"x">>, Mode
                ),
                ?assertEqual(Kind, ok_or_kind(Create))
            end
         || {Os, Mode, Kind} <- [
                {Linux, -1, argument_error},
                {Linux, 8#10000, argument_error},
                {Linux, 8#1777, unsupported},
                {Windows, 8#600, unsupported},
                {Windows, 8#644, unsupported}
            ]
        ],
        ?assertEqual(Before, mode_of(File)),
        ?assertEqual({ok, ["f"]}, file:list_dir(Root))
    end).

%% No such file system is at hand in a test, so its answers are passed in.
a_file_system_without_modes_or_links_is_unsupported_test() ->
    Create = fun(Reason) ->
        ok_or_kind(
            beamtalk_file:staging_error('writeNew:contents:mode:', <<"p">>, 8#600, Reason)
        )
    end,
    [
        ?assertEqual(unsupported, Create({Step, Reason}))
     || Step <- [chmod, link], Reason <- [eperm, enotsup, eopnotsupp, enosys]
    ],
    ?assertEqual(unsupported, Create({mode_not_applied, 8#755})),
    ?assertEqual(unsupported, Create(group_not_kept)),
    ?assertEqual(already_exists, Create({link, eexist})),
    ?assertEqual(io_error, Create({chmod, eio})),
    ?assertEqual(io_error, Create(enospc)),
    Set = fun(Reason) ->
        ok_or_kind(beamtalk_file:set_mode_error('setMode:mode:', <<"p">>, Reason))
    end,
    ?assertEqual(unsupported, Set(enotsup)),
    ?assertEqual(permission_denied, Set(eperm)).

a_read_only_file_system_is_named_in_the_error_test() ->
    [
        ?assertMatch(
            #beamtalk_error{
                kind = io_error,
                hint = {beamtalk_string, <<"The file system is read-only">>},
                details = #{reason := erofs}
            },
            error_of(Result)
        )
     || Result <- [
            beamtalk_result:from_tagged_tuple(
                {error, beamtalk_file:file_error('mkdirAll:', #{}, erofs, [], <<"A default">>)}
            ),
            beamtalk_file:hard_link_error({unix, linux}, 'makeLink:to:', <<"p">>, <<"t">>, erofs),
            beamtalk_file:set_mode_error('setMode:mode:', <<"p">>, erofs),
            beamtalk_file:staging_error('writeNew:contents:mode:', <<"p">>, 8#600, erofs),
            beamtalk_file:staging_error('writeNew:contents:mode:', <<"p">>, 8#600, {chmod, erofs})
        ]
    ].

sync_directory_test() ->
    with_root("bt6824_sync", fun(Root) ->
        File = <<Root/binary, "/f">>,
        ok = file:write_file(File, <<"x">>),
        ?assertMatch(
            #beamtalk_error{kind = unsupported, selector = 'syncDirectory:'},
            error_of(beamtalk_file:sync_directory({win32, nt}, Root))
        ),
        case is_windows() of
            true ->
                ?assertEqual(unsupported, ok_or_kind(beamtalk_file:syncDirectory(Root)));
            false ->
                ?assertEqual(ok, ok_or_kind(beamtalk_file:syncDirectory(Root))),
                ?assertEqual(not_a_directory, ok_or_kind(beamtalk_file:syncDirectory(File))),
                ?assertEqual(
                    directory_not_found,
                    ok_or_kind(beamtalk_file:syncDirectory(<<Root/binary, "/no">>))
                )
        end
    end).

%%% ============================================================================
%%% The refusal in a setgid directory of a group the caller is not in (BT-6825)
%%% ============================================================================

%% Linux clears setgid on a `chmod` by someone outside the file's group who lacks
%% CAP_FSETID, so the file cannot get the directory's group. Only a mode that
%% gives the group something minds. Setting that up takes root: as root, the
%% calls run in a node without CAP_FSETID; otherwise `sudo` gives the directory
%% to another group. Skipped where neither is possible.
a_mode_for_a_group_the_caller_is_not_in_is_refused_test() ->
    case os:type() of
        {unix, linux} ->
            with_root("bt6825_setgid", fun(Root) ->
                case outside_group_runner(Root) of
                    skip ->
                        ok;
                    Run ->
                        Private = <<Root/binary, "/private">>,
                        Shared = <<Root/binary, "/shared">>,
                        {unsupported, Hint} = Run(Shared, 8#640),
                        ?assertNotEqual(nomatch, binary:match(Hint, <<"most likely">>)),
                        ?assertEqual({error, enoent}, file:read_link_info(Shared)),
                        ?assertEqual(ok, Run(Private, 8#600)),
                        ?assertEqual(8#600, mode_of(Private))
                end
            end);
        _ ->
            ok
    end.

%% `skip`, or a fun that runs `writeNew:contents:mode:` in `Root`, made a setgid
%% directory of a group we are not in, and answers `ok` or `{Kind, Hint}`.
outside_group_runner(Root) ->
    Group = 12345,
    case running_as_root() of
        true ->
            Setpriv = os:find_executable("setpriv"),
            Drop = ["--bounding-set=-fsetid", "--inh-caps=-fsetid", "--"],
            case
                Setpriv =/= false andalso
                    file:change_group(Root, Group) =:= ok andalso
                    file:change_mode(Root, 8#2755) =:= ok andalso
                    run_program(Setpriv, Drop ++ ["true"]) =:= {0, <<>>}
            of
                true -> fun(Path, Mode) -> write_new_without_fsetid(Setpriv, Drop, Path, Mode) end;
                false -> skip
            end;
        false ->
            Sudo = os:find_executable("sudo"),
            Dir = unicode:characters_to_list(Root),
            case
                Sudo =/= false andalso
                    run_program(Sudo, ["-n", "chgrp", integer_to_list(Group), Dir]) =:=
                        {0, <<>>} andalso
                    run_program(Sudo, ["-n", "chmod", "2755", Dir]) =:= {0, <<>>}
            of
                true ->
                    fun(Path, Mode) ->
                        ok_or_kind_and_hint(beamtalk_file:writeNew(Path, <<"x">>, Mode))
                    end;
                false ->
                    skip
            end
    end.

ok_or_kind_and_hint(#{'isOk' := true}) ->
    ok;
ok_or_kind_and_hint(#{'errReason' := #{error := #beamtalk_error{kind = Kind, hint = Hint}}}) ->
    {beamtalk_string, Text} = Hint,
    {Kind, Text}.

write_new_without_fsetid(Setpriv, Drop, Path, Mode) ->
    Eval =
        "[P, M] = init:get_plain_arguments(), "
        "R = beamtalk_file:writeNew(unicode:characters_to_binary(P), <<\"x\">>, "
        "list_to_integer(M)), "
        "T = beamtalk_file_tests:ok_or_kind_and_hint_text(R), "
        "io:put_chars(T), halt().",
    Paths = lists:append([["-pa", Dir] || Dir <- code:get_path(), filelib:is_dir(Dir)]),
    Args =
        Drop ++ [os:find_executable("erl"), "-noshell"] ++ Paths ++
            ["-eval", Eval, "-extra", unicode:characters_to_list(Path), integer_to_list(Mode)],
    case run_program(Setpriv, Args) of
        {0, <<"ok">>} ->
            ok;
        {0, Output} ->
            [Kind, Hint] = binary:split(Output, <<"\n">>),
            {binary_to_existing_atom(Kind), Hint}
    end.

%% For the child node of `write_new_without_fsetid/4`.
ok_or_kind_and_hint_text(Result) ->
    case ok_or_kind_and_hint(Result) of
        ok -> <<"ok">>;
        {Kind, Hint} -> [atom_to_binary(Kind), $\n, Hint]
    end.

%% Answers stdout only, so that a warning on stderr is not parsed as output.
run_program(Program, Args) ->
    Port = open_port({spawn_executable, Program}, [{args, Args}, binary, exit_status]),
    collect_program(Port, <<>>).

collect_program(Port, Acc) ->
    receive
        {Port, {data, Data}} -> collect_program(Port, <<Acc/binary, Data/binary>>);
        {Port, {exit_status, Status}} -> {Status, Acc}
    end.

%%% ============================================================================
%%% makeLink:to:, makeSymlink:to:, inode, device, listDirectory: (BT-6825)
%%% ============================================================================

make_link_gives_a_file_a_second_name_test() ->
    with_root("bt6825_link", fun(Root) ->
        Old = <<Root/binary, "/old">>,
        New = <<Root/binary, "/new">>,
        ok = file:write_file(Old, <<"x">>),
        ?assertEqual(ok, ok_or_kind(beamtalk_file:makeLink(New, Old))),
        ok = file:write_file(Old, <<"changed">>),
        ?assertEqual({ok, <<"changed">>}, file:read_file(New))
    end).

make_link_errors_test() ->
    with_root("bt6825_link_errors", fun(Root) ->
        File = <<Root/binary, "/f">>,
        New = <<Root/binary, "/new">>,
        Dir = <<Root/binary, "/d">>,
        ok = file:write_file(File, <<"x">>),
        ok = file:make_dir(Dir),
        Link = fun(To, Target) -> ok_or_kind(beamtalk_file:makeLink(To, Target)) end,
        ?assertEqual(already_exists, Link(File, File)),
        ?assertEqual(already_exists, Link(Dir, File)),
        ?assertEqual(file_not_found, Link(New, <<Root/binary, "/no">>)),
        ?assertEqual(directory_not_found, Link(<<Root/binary, "/no/new">>, File)),
        %% Windows has no error of its own for a parent that is a file.
        ?assertEqual(
            case is_windows() of
                true -> directory_not_found;
                false -> not_a_directory
            end,
            Link(<<File/binary, "/new">>, File)
        ),
        ?assertEqual(unsupported, Link(New, Dir)),
        ?assertMatch(
            #beamtalk_error{
                selector = 'makeLink:to:', details = #{reason := eexist, target := _}
            },
            error_of(beamtalk_file:makeLink(File, File))
        ),
        ?assertEqual({error, enoent}, file:read_link_info(New))
    end).

make_symlink_stores_the_target_as_given_test() ->
    is_windows() orelse
        with_root("bt6825_symlink", fun(Root) ->
            ok = file:make_dir(<<Root/binary, "/d">>),
            [
                begin
                    Path = <<Root/binary, "/", Name/binary>>,
                    ?assertEqual(ok, ok_or_kind(beamtalk_file:makeSymlink(Path, Target))),
                    ?assertEqual({ok, binary_to_list(Target)}, file:read_link(Path))
                end
             || {Name, Target} <- [{<<"to_dir">>, <<"d">>}, {<<"broken">>, <<"no_such">>}]
            ],
            ?assertEqual(
                already_exists,
                ok_or_kind(beamtalk_file:makeSymlink(<<Root/binary, "/broken">>, <<"d">>))
            ),
            ?assertEqual(
                already_exists,
                ok_or_kind(beamtalk_file:makeSymlink(<<Root/binary, "/d">>, <<"d">>))
            ),
            ?assertEqual(
                directory_not_found,
                ok_or_kind(beamtalk_file:makeSymlink(<<Root/binary, "/no/l">>, <<"d">>))
            ),
            ?assertEqual(
                argument_error,
                ok_or_kind(beamtalk_file:makeSymlink(<<Root/binary, "/l">>, <<>>))
            )
        end).

%% Windows answers, passed in on any platform.
make_symlink_on_windows_test() ->
    with_root("bt6825_windows", fun(Root) ->
        Path = <<Root/binary, "/l">>,
        Make = fun(Target) ->
            ok_or_kind(
                beamtalk_file:make_symlink({win32, nt}, 'makeSymlink:to:', Path, Target)
            )
        end,
        [
            ?assertEqual(unsupported, Make(Target))
         || Target <- [<<"f">>, <<"..\\f">>, <<"C:f">>, <<"\\f">>, <<"/f">>]
        ],
        ?assertEqual({error, enoent}, file:read_link_info(Path)),
        [
            ?assertEqual(absolute, beamtalk_file:windows_path_type(Target))
         || Target <- [<<"C:\\f">>, <<"c:/f">>, <<"\\\\server\\share">>, <<"//?/C:/f">>]
        ]
    end),
    Error = error_of(
        beamtalk_file:symlink_error({win32, nt}, 'makeSymlink:to:', <<"p">>, <<"t">>, eperm)
    ),
    ?assertMatch(#beamtalk_error{kind = permission_denied}, Error),
    {beamtalk_string, Hint} = Error#beamtalk_error.hint,
    ?assertNotEqual(nomatch, binary:match(Hint, <<"Create symbolic links">>)),
    ?assertEqual(
        unsupported,
        ok_or_kind(
            beamtalk_file:symlink_error({unix, linux}, 'makeSymlink:to:', <<"p">>, <<"t">>, eperm)
        )
    ).

%% The real calls, on every platform; an absolute target, as Windows needs.
make_symlink_below_a_file_test() ->
    with_root("bt6825_symlink_parent", fun(Root) ->
        File = <<Root/binary, "/f">>,
        ok = file:write_file(File, <<"x">>),
        Result = beamtalk_file:makeSymlink(<<File/binary, "/new">>, File),
        case is_windows() andalso ok_or_kind(Result) =:= permission_denied of
            %% An account without the right to create links.
            true ->
                ok;
            false ->
                ?assertEqual(
                    case is_windows() of
                        true -> directory_not_found;
                        false -> not_a_directory
                    end,
                    ok_or_kind(Result)
                )
        end
    end).

%% The Windows answer `einval`, passed in on any platform.
windows_link_errors_look_at_the_parent_test() ->
    with_root("bt6825_windows_parent", fun(Root) ->
        File = <<Root/binary, "/f">>,
        ok = file:write_file(File, <<"x">>),
        Hard = fun(Os, Path) ->
            ok_or_kind(beamtalk_file:hard_link_error(Os, 'makeLink:to:', Path, File, einval))
        end,
        Soft = fun(Os, Path) ->
            ok_or_kind(beamtalk_file:symlink_error(Os, 'makeSymlink:to:', Path, File, einval))
        end,
        Windows = {win32, nt},
        BelowFile = <<File/binary, "/new">>,
        BelowDir = <<Root/binary, "/new">>,
        ?assertEqual(directory_not_found, Hard(Windows, BelowFile)),
        ?assertEqual(directory_not_found, Soft(Windows, BelowFile)),
        ?assertEqual(unsupported, Hard(Windows, BelowDir)),
        ?assertEqual(io_error, Soft(Windows, BelowDir)),
        ?assertEqual(io_error, Hard({unix, linux}, BelowFile))
    end).

%% No second file system is at hand, so the answers are passed in.
a_hard_link_the_system_cannot_make_is_unsupported_test() ->
    Kind = fun(Os, Reason) ->
        ok_or_kind(
            beamtalk_file:hard_link_error(Os, 'makeLink:to:', <<"p">>, <<"t">>, Reason)
        )
    end,
    ?assertEqual(unsupported, Kind({unix, linux}, exdev)),
    ?assertEqual(unsupported, Kind({unix, linux}, enotsup)),
    ?assertEqual(unsupported, Kind({win32, nt}, einval)),
    ?assertEqual(io_error, Kind({unix, linux}, einval)),
    ?assertEqual(permission_denied, Kind({unix, linux}, eperm)).

%% macOS links what a symbolic link points at, so there a broken one is a missing
%% target; Linux links the link, so there `enoent` is about the new name.
a_hard_link_to_a_broken_symlink_names_the_missing_end_test() ->
    is_windows() orelse
        with_root("bt6825_broken", fun(Root) ->
            Broken = <<Root/binary, "/broken">>,
            ok = file:make_symlink(<<"no_such">>, Broken),
            Kind = fun(Os) ->
                ok_or_kind(
                    beamtalk_file:hard_link_error(
                        Os, 'makeLink:to:', <<Root/binary, "/new">>, Broken, enoent
                    )
                )
            end,
            ?assertEqual(file_not_found, Kind({unix, darwin})),
            ?assertEqual(directory_not_found, Kind({unix, linux}))
        end).

info_answers_inode_and_device_test() ->
    with_root("bt6825_inode", fun(Root) ->
        File = <<Root/binary, "/f">>,
        Hard = <<Root/binary, "/h">>,
        ok = file:write_file(File, <<"x">>),
        #{inode := Inode, device := Device} = info_of(File),
        case is_windows() of
            true ->
                ?assertEqual({nil, nil}, {Inode, Device});
            false ->
                ok = file:make_link(File, Hard),
                {ok, #file_info{inode = Expected, major_device = ExpectedDevice}} =
                    file:read_link_info(File),
                ?assertEqual({Expected, ExpectedDevice}, {Inode, Device}),
                ?assertMatch(#{inode := Inode, device := Device}, info_of(Hard)),
                ?assertNotMatch(#{inode := Inode}, info_of(Root))
        end
    end).

list_directory_errors_carry_the_reason_test() ->
    with_root("bt6825_listdir", fun(Root) ->
        File = <<Root/binary, "/f">>,
        ok = file:write_file(File, <<"x">>),
        Reason = fun(Path) ->
            #beamtalk_error{details = #{reason := R}} =
                error_of(beamtalk_file:listDirectory(Path)),
            R
        end,
        ?assertEqual(enotdir, Reason(File)),
        ?assertEqual(enoent, Reason(<<Root/binary, "/no">>))
    end).
