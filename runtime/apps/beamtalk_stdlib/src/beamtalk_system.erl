%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_system).

%%% **DDD Context:** Object System Context

-moduledoc """
System class implementation — OS environment, platform, and process info.

System provides class-side methods for accessing environment variables,
detecting the operating system and architecture, and querying process info.

## Methods

| Selector            | Description                              |
|---------------------|------------------------------------------|
| `getEnv:`           | Read environment variable (nil if unset) |
| `getEnv:default:`   | Read env var with fallback               |
| `setEnv:value:`     | Set environment variable                 |
| `unsetEnv:`         | Remove environment variable              |
| `osPlatform`        | OS name: linux, darwin, win32            |
| `osFamily`          | OS family: unix or win32                 |
| `architecture`      | System architecture string               |
| `hostname`          | Machine hostname                         |
| `erlangVersion`     | OTP version string                       |
| `pid`               | OS process ID                            |
| `uniqueId`          | Unique positive monotonic integer         |
| `uptime`            | How long the node has been up             |
| `maxOpenFiles`      | How many files the node may have open     |
| `processorCount`    | How many processors Beamtalk can use      |
| `processCount`      | How many processes the node runs          |
| `memory`            | Bytes the node uses                       |
| `findExecutable:`   | Path of a program in `PATH` (nil if none) |
| `originalPath`      | `PATH` from before a release was started  |
""".

%% `halt/0,1` shadow the auto-imported `erlang:halt/0,1` BIFs; we always call the
%% BIF qualified (`erlang:halt/1`).
-compile({no_auto_import, [halt/0, halt/1]}).

-export([getEnv/1, getEnv/2]).
-export([setEnv/2, unsetEnv/1]).
-export([osPlatform/0, osFamily/0, architecture/0, hostname/0]).
-export([erlangVersion/0, pid/0, uniqueId/0, uptime/0, maxOpenFiles/0]).
-export([processorCount/0, processCount/0, memory/0, findExecutable/1]).
-export([originalPath/0]).
-export([halt/0, halt/1]).
%% Shared with beamtalk_program (`Program exit:` has the same range check).
-export([raise_exit_status_range/3]).

-ifdef(TEST).
-export([platform_name/1, max_open_files/2, executable_dirs/2, path_dirs/2]).
-endif.

-include_lib("kernel/include/logger.hrl").

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc "How long the node has been up, from the monotonic clock.".
-spec uptime() -> beamtalk_duration:t().
uptime() ->
    Native = erlang:monotonic_time() - erlang:system_info(start_time),
    beamtalk_duration:milliseconds(erlang:convert_time_unit(Native, native, millisecond)).

-doc """
How many files, sockets and other descriptors the node's OS process may have
open, or nil where the platform has no such limit to tell (Windows).
""".
-spec maxOpenFiles() -> pos_integer() | nil.
maxOpenFiles() ->
    max_open_files(os:type(), erlang:system_info(check_io)).

%% `check_io` is a list of properties for each poll set, and OTP doesn't promise its
%% shape. On Unix each has the limit the node read when it started; on Windows the
%% number is one of the poll implementation, not a limit of open files.
-spec max_open_files({atom(), atom()}, term()) -> pos_integer() | nil.
max_open_files({unix, _}, [Properties | _]) when is_list(Properties) ->
    case lists:keyfind(max_fds, 1, Properties) of
        {max_fds, Limit} when is_integer(Limit), Limit > 0 -> Limit;
        _ -> nil
    end;
max_open_files(_OsType, _CheckIo) ->
    nil.

-doc """
How many processors the node can use: the scheduler threads that are online.

OTP sets that number when the node starts, from the processors the process may
run on. On Linux a CPU quota of the container (cgroup) lowers it: rounded down,
at least 1. `+S` overrides it.
""".
-spec processorCount() -> pos_integer().
processorCount() ->
    erlang:system_info(schedulers_online).

-doc "How many processes the node runs, those that are just ending included.".
-spec processCount() -> pos_integer().
processCount() ->
    erlang:system_info(process_count).

-doc "How many bytes the node's processes, code, tables and the rest of the VM use.".
-spec memory() -> pos_integer().
memory() ->
    erlang:memory(total).

-doc """
The absolute path of the program `Name`, or nil if there is none.

A bare name is looked up in the directories of `PATH`, in order. A name with a
directory in it is a path already, so `PATH` is not used, as in a shell.

`os:find_executable/1` judges each candidate (a regular file, executable, with
the extensions of `PATHEXT` on Windows), but does not choose the directories: on
Windows it looks in the current directory first, so a program in an unknown
directory could take the place of the one in `PATH`; and it looks up
`dir/name` below each directory of `PATH`.
""".
-spec findExecutable(beamtalk_string:t() | binary()) -> beamtalk_string:t() | nil.
findExecutable(Arg) ->
    NameBin = beamtalk_text:unwrap_or_raise(
        Arg, 'System', 'findExecutable:', <<"Argument must be a String">>
    ),
    Name = beamtalk_native_text:to_native(NameBin),
    first_executable([filename:join(Dir, Name) || Dir <- executable_dirs(os:type(), Name)]).

-spec first_executable([string()]) -> beamtalk_string:t() | nil.
first_executable([]) ->
    nil;
first_executable([Candidate | Rest]) ->
    case executable_at(Candidate) of
        false -> first_executable(Rest);
        Path -> beamtalk_primitive:string_from_binary(env_from_os(Path))
    end.

%% `os:find_executable/1` never looks up an absolute name in `PATH`, so a relative
%% one is made absolute first. That needs the current directory: if it was
%% deleted, nothing is in it.
-spec executable_at(string()) -> string() | false.
executable_at(Candidate) ->
    case filename:pathtype(Candidate) of
        absolute ->
            os:find_executable(Candidate);
        _ ->
            case file:get_cwd() of
                {ok, _} -> os:find_executable(filename:absname(Candidate));
                {error, _} -> false
            end
    end.

%% The directories to look for `Name` in.
-spec executable_dirs({atom(), atom()}, string()) -> [string()].
executable_dirs(_OsType, "") ->
    [];
executable_dirs({win32, _} = OsType, Name) ->
    %% `c:name` has a directory too: the current one of drive `c:`.
    case lists:any(fun(C) -> lists:member(C, "/\\:") end, Name) of
        true -> ["."];
        false -> path_dirs(OsType, os:getenv("PATH", ""))
    end;
executable_dirs(OsType, Name) ->
    case lists:member($/, Name) of
        true -> ["."];
        false -> path_dirs(OsType, os:getenv("PATH", ""))
    end.

%% An empty entry of `PATH` is the current directory on Unix (POSIX) and nothing
%% on Windows, where an entry may be in quotes.
-spec path_dirs({atom(), atom()}, string()) -> [string()].
path_dirs(_OsType, "") ->
    [];
path_dirs({win32, _}, Path) ->
    Dirs = [string:trim(Entry, both, "\"") || Entry <- string:split(Path, ";", all)],
    [Dir || Dir <- Dirs, Dir =/= ""];
path_dirs(_OsType, Path) ->
    [
        case Entry of
            "" -> ".";
            _ -> Entry
        end
     || Entry <- string:split(Path, ":", all)
    ].

-doc "Read an environment variable. Returns nil if not set.".
-spec getEnv(beamtalk_string:t() | binary()) -> beamtalk_string:t() | 'nil'.
getEnv(Arg) ->
    Name = beamtalk_text:unwrap_or_raise(Arg, 'System', 'getEnv:', <<"Argument must be a String">>),
    env_value(os:getenv(env_to_os(Name))).

-doc """
The `PATH` a release was started with, before Erlang put its own directories in
front; elsewhere the node's own `PATH`. Returns nil if there was none.
""".
-spec originalPath() -> beamtalk_string:t() | 'nil'.
originalPath() ->
    env_value(beamtalk_original_path:get()).

-spec env_value(string() | false) -> beamtalk_string:t() | 'nil'.
env_value(false) -> nil;
env_value(Value) -> beamtalk_primitive:string_from_binary(env_from_os(Value)).

-doc "Read an environment variable with a default fallback.".
-spec getEnv(beamtalk_string:t() | binary(), Default :: beamtalk_string:t() | binary()) ->
    beamtalk_string:t() | binary().
getEnv(NameArg, DefaultArg) ->
    Name = beamtalk_text:unwrap_or_raise(
        NameArg, 'System', 'getEnv:default:', <<"Name argument must be a String">>
    ),
    Default = beamtalk_text:unwrap_or_raise(
        DefaultArg, 'System', 'getEnv:default:', <<"Default argument must be a String">>
    ),
    case os:getenv(env_to_os(Name)) of
        %% BT-4173: the default was a String at the boundary — re-tag it.
        false -> beamtalk_primitive:string_from_binary(Default);
        Value -> beamtalk_primitive:string_from_binary(env_from_os(Value))
    end.

-doc "Set an environment variable. Returns true.".
-spec setEnv(beamtalk_string:t() | binary(), Value :: beamtalk_string:t() | binary()) ->
    'true'.
setEnv(NameArg, ValueArg) ->
    Name = beamtalk_text:unwrap_or_raise(
        NameArg, 'System', 'setEnv:value:', <<"Name argument must be a String">>
    ),
    Value = beamtalk_text:unwrap_or_raise(
        ValueArg, 'System', 'setEnv:value:', <<"Value argument must be a String">>
    ),
    os:putenv(env_to_os(Name), env_to_os(Value)),
    true.

%% BT-5737: see `beamtalk_native_text:to_native/1` for the encoding rules.
-spec env_to_os(binary()) -> string().
env_to_os(Bin) -> beamtalk_native_text:to_native(Bin).

-spec env_from_os(string()) -> binary().
env_from_os(Str) ->
    case file:native_name_encoding() of
        utf8 ->
            case unicode:characters_to_binary(Str) of
                Bin when is_binary(Bin) ->
                    Bin;
                %% A value the OS holds that is not a Unicode scalar (a lone
                %% surrogate): replace those code points with U+FFFD.
                _ ->
                    unicode:characters_to_binary([
                        case C of
                            _ when C >= 16#D800, C =< 16#DFFF -> 16#FFFD;
                            _ when C > 16#10FFFF -> 16#FFFD;
                            _ -> C
                        end
                     || C <- Str
                    ])
            end;
        latin1 ->
            Bytes = list_to_binary(Str),
            %% A byte-oriented environment is normally UTF-8; if these bytes
            %% are not (a Latin-1 locale), read them as Latin-1 instead. This is a
            %% heuristic: Latin-1 text that is also valid UTF-8 reads as UTF-8.
            case unicode:characters_to_binary(Bytes, utf8, utf8) of
                Utf8 when is_binary(Utf8) -> Utf8;
                _ -> unicode:characters_to_binary(Bytes, latin1, utf8)
            end
    end.

-doc "Remove an environment variable. Returns true.".
-spec unsetEnv(beamtalk_string:t() | binary()) -> 'true'.
unsetEnv(Arg) ->
    Name = beamtalk_text:unwrap_or_raise(
        Arg, 'System', 'unsetEnv:', <<"Argument must be a String">>
    ),
    os:unsetenv(env_to_os(Name)),
    true.

-doc """
Return the OS platform name.
Maps Erlang os:type() to familiar platform strings.
""".
-spec osPlatform() -> beamtalk_string:t().
osPlatform() ->
    {_Family, Name} = os:type(),
    beamtalk_primitive:string_from_binary(platform_name(Name)).

-doc "Return the OS family: unix or win32.".
-spec osFamily() -> beamtalk_string:t().
osFamily() ->
    {Family, _Name} = os:type(),
    beamtalk_primitive:string_from_binary(atom_to_binary(Family, utf8)).

-doc "Return the system architecture string.".
-spec architecture() -> beamtalk_string:t().
architecture() ->
    beamtalk_primitive:string_from_binary(
        list_to_binary(erlang:system_info(system_architecture))
    ).

-doc "Return the machine hostname.".
-spec hostname() -> beamtalk_string:t().
hostname() ->
    %% inet:gethostname/0 spec says it always returns {ok, Hostname},
    %% but we wrap in try for defensive safety.
    try
        {ok, Hostname} = inet:gethostname(),
        beamtalk_primitive:string_from_binary(list_to_binary(Hostname))
    catch
        Class:Reason ->
            ?LOG_ERROR("Hostname lookup failed", #{
                domain => [beamtalk, stdlib],
                module => ?MODULE,
                function => hostname,
                class => Class,
                reason => Reason
            }),
            Error = beamtalk_error:new(
                runtime_error, 'System', hostname, <<"Could not resolve hostname from OS">>
            ),
            beamtalk_error:raise(
                beamtalk_error:with_details(Error, #{class => Class, reason => Reason})
            )
    end.

-doc "Return the OTP version string.".
-spec erlangVersion() -> beamtalk_string:t().
erlangVersion() ->
    beamtalk_primitive:string_from_binary(
        list_to_binary(erlang:system_info(otp_release))
    ).

-doc "Return the OS process ID as an integer.".
-spec pid() -> integer().
pid() ->
    list_to_integer(os:getpid()).

-doc """
Return a unique positive monotonic integer.
Each call returns a value strictly greater than any previous call.
""".
-spec uniqueId() -> pos_integer().
uniqueId() ->
    erlang:unique_integer([positive, monotonic]).

-doc "Halt the whole VM with status 0 (the nuclear, whole-node option). Does not return.".
-spec halt() -> no_return().
halt() ->
    do_halt(0, halt).

-doc """
Halt the whole VM with status `Code` (ADR 0099 §3) — the nuclear option.

`erlang:halt/1` is an *immediate* halt: it does **not** run OTP shutdown or
`terminate/2` callbacks (it does flush the `io` layer, so no explicit `Console`
pre-flush is needed). Correct for a standalone app that owns the node and wants
to stop *now*.

`Code` must be an `Integer` (non-Integer → `#type_error`, consistent with
`setEnv:`) in the POSIX range 0–255 (out-of-range → `#beamtalk_error`, a wrong
*value* not a wrong *type*).

**Refused outside a node-owning context.** Halting the node inside a live,
shared workspace would kill the service and every other connected session, so
`System halt:` raises a `#beamtalk_error` (pointing at `Program exit:`) unless
the node is program-owned (`beamtalk_capability:exit_policy/0` is `node`) —
run-mode, escript, and release `eval`/`foreground`.
""".
-spec halt(integer()) -> no_return().
halt(Code) when is_integer(Code), Code >= 0, Code =< 255 ->
    do_halt(Code, 'halt:');
halt(Code) when is_integer(Code) ->
    raise_exit_status_range('System', 'halt:', Code);
halt(Code) ->
    beamtalk_error:raise_type_error('System', 'halt:', <<"Exit status must be an Integer">>, #{
        got => Code
    }).

%%% ============================================================================
%%% Internal Functions
%%% ============================================================================

-doc """
Raise the `invalid_argument` for an exit status outside the POSIX range 0..255.

The one range error `System halt:` and `Program exit:` share: a wrong *value*,
not a wrong *type*, validated up front (not deferred to `erlang:halt/1`, which
would silently truncate to the low byte).
""".
-spec raise_exit_status_range(atom(), atom(), integer()) -> no_return().
raise_exit_status_range(Class, Selector, Code) ->
    Error = beamtalk_error:new(
        invalid_argument, Class, Selector, <<"Exit status must be in the POSIX range 0..255">>
    ),
    beamtalk_error:raise(beamtalk_error:with_details(Error, #{got => Code})).

-doc """
Halt the node with `Code` if the program owns it (`beamtalk_capability:
exit_policy/0` is `node`: run-mode, escript, release `eval`/`foreground`);
otherwise refuse with a `#beamtalk_error{}` directing the caller to
`Program exit:`.
""".
-spec do_halt(integer(), atom()) -> no_return().
do_halt(Code, Selector) ->
    case beamtalk_capability:exit_policy() of
        node ->
            beamtalk_script_harness:halt_node(Code);
        Policy ->
            Hint =
                case Policy of
                    none ->
                        <<
                            "This node has no workspace (for example under beamtalk test), so "
                            "nothing may halt it. Program exit: raises #program_exit here, "
                            "which a test can assert on with should:raise:."
                        >>;
                    shared ->
                        <<
                            "System halt: halts the whole node, which would kill a shared "
                            "workspace and every other connected session. Use Program exit: "
                            "to end just this program/session."
                        >>
                end,
            beamtalk_error:raise(beamtalk_error:new(unsupported, 'System', Selector, Hint))
    end.

-doc "Map os:type() Name atom to platform string.".
-spec platform_name(atom()) -> binary().
platform_name(darwin) -> <<"darwin">>;
platform_name(linux) -> <<"linux">>;
platform_name(nt) -> <<"win32">>;
platform_name(Other) -> atom_to_binary(Other, utf8).
