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
""".

%% `halt/0,1` shadow the auto-imported `erlang:halt/0,1` BIFs; we always call the
%% BIF qualified (`erlang:halt/1`).
-compile({no_auto_import, [halt/0, halt/1]}).

-export([getEnv/1, getEnv/2]).
-export([setEnv/2, unsetEnv/1]).
-export([osPlatform/0, osFamily/0, architecture/0, hostname/0]).
-export([erlangVersion/0, pid/0, uniqueId/0]).
-export([halt/0, halt/1]).

-ifdef(TEST).
-export([platform_name/1]).
-endif.

-include_lib("kernel/include/logger.hrl").

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc "Read an environment variable. Returns nil if not set.".
-spec getEnv(beamtalk_string:t() | binary()) -> beamtalk_string:t() | 'nil'.
getEnv(Arg) ->
    Name = beamtalk_text:unwrap_or_raise(Arg, 'System', 'getEnv:', <<"Argument must be a String">>),
    case os:getenv(env_to_os(Name)) of
        false -> nil;
        Value -> beamtalk_primitive:string_from_binary(env_from_os(Value))
    end.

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

%% BT-5737: `os:getenv/1`, `os:putenv/2` and `os:unsetenv/1` take and return
%% strings in the VM's native name encoding (the `+fnu` / `+fnl` flag; always
%% Unicode on Windows). In a Unicode VM that is a list of code points, so a
%% Beamtalk String (UTF-8) converts with `unicode:characters_to_list/1` and
%% back with `unicode:characters_to_binary/1`; `list_to_binary/1` raises
%% `badarg` above U+00FF and `binary_to_list/1` hands the OS the UTF-8 bytes as
%% Latin-1 code points. In a Latin-1 VM (no UTF-8 locale) the list holds the
%% raw bytes of the OS environment instead, so the UTF-8 bytes go in and come
%% out unchanged.
-spec env_to_os(binary()) -> string().
env_to_os(Bin) ->
    case file:native_name_encoding() of
        utf8 ->
            case unicode:characters_to_list(Bin) of
                Str when is_list(Str) -> Str;
                %% Not valid UTF-8: hand the OS the raw bytes, as before.
                _ -> binary_to_list(Bin)
            end;
        latin1 ->
            binary_to_list(Bin)
    end.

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
            Error0 = beamtalk_error:new(runtime_error, 'System'),
            Error1 = beamtalk_error:with_selector(Error0, hostname),
            Error2 = beamtalk_error:with_details(Error1, #{class => Class, reason => Reason}),
            Error3 = beamtalk_error:with_hint(Error2, <<"Could not resolve hostname from OS">>),
            beamtalk_error:raise(Error3)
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
    Error0 = beamtalk_error:new(invalid_argument, 'System'),
    Error1 = beamtalk_error:with_selector(Error0, 'halt:'),
    Error2 = beamtalk_error:with_details(Error1, #{got => Code}),
    Error3 = beamtalk_error:with_hint(
        Error2, <<"Exit status must be in the POSIX range 0..255">>
    ),
    beamtalk_error:raise(Error3);
halt(_Code) ->
    beamtalk_error:raise_type_error('System', 'halt:', <<"Exit status must be an Integer">>).

%%% ============================================================================
%%% Internal Functions
%%% ============================================================================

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
