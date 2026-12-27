%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_replace).

%%% **DDD Context:** runtime

-moduledoc """
`file:rename/2` that replaces an existing file in one step on every platform
(BT-6379).

On Windows, OTP's `file:rename/2` over an existing file does not replace it: its
`efile_rename` (`erts/emulator/nifs/win32/win_prim_file.c`) moves the old file
to `erl-<pid>-<n>.tmp` in the destination's directory, moves the new one in,
then deletes the scratch file. A process killed in between (Windows has no
SIGTERM: the kill is `TerminateProcess`) leaves that file behind, and for a
moment there is no destination. So the `beamtalk-exec` helper replaces the file
there (`beamtalk_exec_port:replace_file/3`).

Without that helper, or with one too old to do this, it is `file:rename/2`, with
a warning in the log. An error of the helper is the answer: no other way is tried
after it.

Everywhere else, for a destination that does not exist yet and for a directory,
this is `file:rename/2`.
""".

-include_lib("kernel/include/file.hrl").
-include_lib("kernel/include/logger.hrl").

-export([rename/2, rename/3, with_replacer/1]).
-export_type([replacer/0]).

-ifdef(TEST).
-export([replace_existing/3, replace_without_helper/3, replace_from_other_volume/2]).
-endif.

%% The helper of `with_replacer/1`, or `own`: one for this file alone.
-type replacer() :: own | beamtalk_exec_port:replacer().

-doc "Rename the file or directory `From` to `To`, and replace `To` if it is a file.".
-spec rename(file:name_all(), file:name_all()) -> ok | {error, term()}.
rename(From, To) ->
    case replaces_on_windows(From, To) of
        true ->
            case replace_existing(own, From, To) of
                {error, exdev} -> replace_from_other_volume(From, To);
                Result -> Result
            end;
        false ->
            file:rename(From, To)
    end.

-doc """
Rename `From` to `To` on the same volume, with the helper of `with_replacer/1`.
An existing `To` on another volume is `{error, exdev}` on every platform, and
the caller stages its text again.
""".
-spec rename(replacer(), file:name_all(), file:name_all()) -> ok | {error, term()}.
rename(Replacer, From, To) ->
    case replaces_on_windows(From, To) of
        true -> replace_existing(Replacer, From, To);
        false -> file:rename(From, To)
    end.

-spec replaces_on_windows(file:name_all(), file:name_all()) -> boolean().
replaces_on_windows(From, To) ->
    case os:type() of
        {win32, _} -> filelib:is_regular(To) andalso not filelib:is_dir(From);
        _ -> false
    end.

-doc """
Run `Fun`, which replaces several files with `rename/3`. On Windows they share
one helper process, since starting it takes most of the time of a replace.
""".
-spec with_replacer(fun((replacer()) -> Result)) -> Result when Result :: term().
with_replacer(Fun) ->
    case os:type() of
        {win32, _} -> beamtalk_exec_port:with_replacer(Fun);
        _ -> Fun(own)
    end.

-spec replace_existing(replacer(), file:name_all(), file:name_all()) -> ok | {error, term()}.
replace_existing(own, From, To) ->
    beamtalk_exec_port:with_replacer(fun(Replacer) -> replace_existing(Replacer, From, To) end);
replace_existing(Replacer, From, To) ->
    Answer = beamtalk_exec_port:replace_file(
        Replacer, beamtalk_native_text:from_native(From), beamtalk_native_text:from_native(To)
    ),
    case Answer of
        {error, {no_helper, Reason}} ->
            replace_without_helper(From, To, Reason);
        Result ->
            Result
    end.

%% Windows moves a file between volumes by copying it, and so does OTP's rename
%% there. The copy is made beside `To`, which is then replaced in one step. A node
%% killed before the end leaves `From`, and at worst the copy beside `To`. As
%% `MoveFileEx` does, this succeeds when only `From` cannot be deleted.
-spec replace_from_other_volume(file:name_all(), file:name_all()) -> ok | {error, term()}.
replace_from_other_volume(From, To) ->
    Random = binary:encode_hex(crypto:strong_rand_bytes(8), lowercase),
    Copy = <<(beamtalk_native_text:from_native(To))/binary, ".bt-new.", Random/binary>>,
    maybe
        {ok, #file_info{type = regular, mode = Mode, mtime = MTime}} ?=
            file:read_link_info(From, [{time, universal}]),
        {ok, _} ?= file:copy(From, Copy),
        ok ?=
            file:write_file_info(Copy, #file_info{mode = Mode, mtime = MTime}, [
                {time, universal}
            ]),
        ok ?= replace_existing(own, Copy, To),
        delete_source(From)
    else
        {ok, #file_info{}} ->
            {error, exdev};
        {error, _} = Error ->
            _ = delete_read_only(Copy),
            Error
    end.

-spec delete_source(file:name_all()) -> ok.
delete_source(From) ->
    case delete_read_only(From) of
        ok ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING("A file was moved to another volume, but its source cannot be deleted", #{
                file => beamtalk_native_text:from_native(From),
                reason => Reason,
                domain => [beamtalk, stdlib]
            })
    end.

%% Windows does not delete a file that has the read-only attribute.
-spec delete_read_only(file:name_all()) -> ok | {error, term()}.
delete_read_only(File) ->
    case file:delete(File) of
        {error, eacces} ->
            _ = file:change_mode(File, 8#600),
            file:delete(File);
        Result ->
            Result
    end.

%% OTP's rename, for when the helper did not run.
-spec replace_without_helper(file:name_all(), file:name_all(), binary()) -> ok | {error, term()}.
replace_without_helper(From, To, Reason) ->
    ?LOG_WARNING("Replacing a file with OTP's rename, which is not one step on Windows", #{
        file => beamtalk_native_text:from_native(To),
        no_helper => Reason,
        domain => [beamtalk, stdlib]
    }),
    file:rename(From, To).
