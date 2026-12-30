%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_logger_files).

%%% **DDD Context:** Object System Context

-moduledoc """
`Logger addFile:path:`, `removeFile:` and `logFiles` (BT-7481): checks the
arguments and answers in Beamtalk's terms. `beamtalk_log_files` does the work.

A wrong argument raises. A file that can't be written is a `Result error:`.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([addFile/2, addFile/3, removeFile/1, logFiles/0]).

-define(CLASS, 'Logger').
-define(ADD, 'addFile:path:options:').

-define(LEVELS, [emergency, alert, critical, error, warning, notice, info, debug]).

-doc "`addFile/3` with the default options.".
-spec addFile(Name :: atom(), Path :: beamtalk_string:t()) -> beamtalk_result:t().
addFile(Name, Path) ->
    add('addFile:path:', Name, Path, #{}).

-doc """
Open a log file under a name. The options are `maxBytes`, `olderFiles`, `level`,
`format` and `lines`, as `Logger addFile:path:options:` describes them.
""".
-spec addFile(Name :: atom(), Path :: beamtalk_string:t(), Options :: map()) ->
    beamtalk_result:t().
addFile(Name, Path, Options) when is_map(Options) ->
    add(?ADD, Name, Path, Options);
addFile(_Name, _Path, Options) ->
    beamtalk_error:raise_type_error(
        ?CLASS, ?ADD, <<"Options must be a Dictionary">>, #{got => Options}
    ).

-doc "Close a log file. Nothing happens if there is none of that name.".
-spec removeFile(Name :: atom()) -> nil.
removeFile(Name) ->
    ok = check_name('removeFile:', Name),
    ok = beamtalk_log_files:remove(Name),
    nil.

-doc "The open log files: a Dictionary from the name to the absolute path.".
-spec logFiles() -> #{atom() => beamtalk_string:t()}.
logFiles() ->
    maps:from_list([{Name, text(Path)} || {Name, Path} <- beamtalk_log_files:files()]).

%%% Internal

-spec add(atom(), term(), term(), map()) -> beamtalk_result:t().
add(Selector, Name, Path0, Options) ->
    ok = check_name(Selector, Name),
    Path = beamtalk_text:unwrap_or_raise(
        Path0, ?CLASS, Selector, <<"Path must be a String">>
    ),
    nil = beamtalk_option_keys:check(
        ?CLASS, Selector, [maxBytes, olderFiles, level, format, lines], Options
    ),
    Checked = #{
        max_bytes => option(
            maxBytes,
            10485760,
            fun(N) -> is_integer(N) andalso N > 0 end,
            <<"#maxBytes must be an Integer above 0">>,
            Options
        ),
        older_files => option(
            olderFiles,
            5,
            %% Each is renamed when a new file is begun.
            fun(N) -> is_integer(N) andalso N >= 0 andalso N =< 1000 end,
            <<"#olderFiles must be an Integer from 0 to 1000">>,
            Options
        ),
        level => option(
            level,
            info,
            fun(Level) -> lists:member(Level, ?LEVELS) end,
            <<
                "#level must be #emergency, #alert, #critical, #error, #warning, "
                "#notice, #info or #debug"
            >>,
            Options
        ),
        format => option(
            format,
            json,
            fun(Format) -> Format =:= json orelse Format =:= text end,
            <<"#format must be #json or #text">>,
            Options
        ),
        lines => option(
            lines,
            named,
            fun(Lines) -> Lines =:= named orelse Lines =:= all end,
            <<"#lines must be #named or #all">>,
            Options
        )
    },
    case open(Name, Path, Checked) of
        ok ->
            beamtalk_result:from_tagged_tuple({ok, nil});
        {error, Reason} ->
            {Kind, Hint} = failure(Reason),
            Error = beamtalk_error:with_details(
                beamtalk_error:new(Kind, ?CLASS, Selector, Hint),
                #{path => beamtalk_file:text_detail(Path), reason => reason_name(Reason)}
            ),
            beamtalk_result:from_tagged_tuple({error, Error})
    end.

-spec open(atom(), binary(), beamtalk_log_files:options()) ->
    ok | {error, beamtalk_log_files:reason()}.
open(_Name, <<>>, _Options) ->
    {error, enoent};
open(Name, Path, Options) ->
    case unicode:characters_to_list(Path) of
        Chars when is_list(Chars) -> beamtalk_log_files:add(Name, Chars, Options);
        _ -> {error, badarg}
    end.

-spec check_name(atom(), term()) -> ok | no_return().
check_name(_Selector, Name) when is_atom(Name), Name =/= nil, not is_boolean(Name) ->
    ok;
check_name(Selector, Name) ->
    beamtalk_error:raise_type_error(
        ?CLASS, Selector, <<"The name of a log file must be a Symbol">>, #{got => Name}
    ).

-spec option(atom(), term(), fun((term()) -> boolean()), binary(), map()) -> term().
option(Key, Default, IsValid, Hint, Options) ->
    Value = maps:get(Key, Options, Default),
    case IsValid(Value) of
        true ->
            Value;
        false ->
            Error = beamtalk_error:new(argument_error, ?CLASS, ?ADD, Hint),
            beamtalk_error:raise(beamtalk_error:with_details(Error, #{option => Key}))
    end.

-spec failure(beamtalk_log_files:reason()) -> {atom(), binary()}.
failure(invalid_name) ->
    {argument_error, <<"The name is too long">>};
failure({same_file, node_log}) ->
    {argument_error, <<"The node's own log uses that path, or its older files do">>};
failure({same_file, Name}) ->
    {argument_error,
        beamtalk_error:format_text("The log file #~ts uses that path, or its older files do", [Name])};
failure(not_a_file) ->
    {io_error, <<"That path is not a regular file">>};
failure(badarg) ->
    {argument_error, <<"That is not a path">>};
failure(enoent) ->
    {file_not_found, <<"There is no such directory, and it can't be made">>};
failure(Reason) when Reason =:= enotdir; Reason =:= eexist ->
    {not_a_directory, <<"A parent in the path is not a directory">>};
failure(Reason) when Reason =:= eacces; Reason =:= eperm ->
    {permission_denied, <<"Check the permissions of the file and its directory">>};
failure(erofs) ->
    {io_error, <<"The file system is read-only">>};
failure(enospc) ->
    {io_error, <<"The disk is full">>};
failure(_) ->
    {io_error, <<"The file could not be opened">>}.

-spec reason_name(beamtalk_log_files:reason()) -> atom().
reason_name(Reason) when is_atom(Reason) -> Reason;
reason_name({same_file, _}) -> same_file;
reason_name(_) -> open_failed.

-spec text(string()) -> beamtalk_string:t().
text(Chars) ->
    beamtalk_primitive:string_from_binary(beamtalk_native_text:from_native(Chars)).
