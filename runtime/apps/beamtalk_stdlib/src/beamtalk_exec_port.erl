%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_exec_port).

%%% **DDD Context:** runtime

-moduledoc """
OTP Port interface to the beamtalk-exec Rust binary (ADR 0051, Phase 1).

Spawns `beamtalk-exec` as an OTP port with `{packet, 4}` framing and
ETF-encoded commands. The binary manages OS subprocesses and sends
events back as ETF tuples: `{stdout, ChildId, Data}`,
`{stderr, ChildId, Data}`, `{exit, ChildId, ExitCode}` and
`{error, ChildId, Command, Reason}`.

The caller is responsible for receiving port messages and dispatching
events. This module only handles port open/close/command mechanics.

== Ownership ==

`open/0` answers a port *connected* to the caller and not linked to it: its
data and `exit_status` come to the caller, and it closes when the caller dies,
but the caller never gets an exit signal from it. A small guard process holds
the link (BT-6883). Without that, a command written to a binary that has just
died would end the caller with `epipe`. So a binary that goes away without the
caller closing the port is always the message `{Port, {exit_status, Status}}`,
where `Status` is its exit status or the posix reason (`epipe`), and a command
to it either is sent or finds the port already closed. `spawn_child/5`,
`start_child/5` and `kill_child/2` then answer as usual, since the owner is
told by the `exit_status`; `write_stdin/3` raises `badarg`.

== Protocol ==

Commands (BEAM → binary) — ETF maps:
```
#{command => spawn,       child_id => N, executable => Bin, args => [Bin],
                          env => #{Bin => Bin | nil}, dir => Bin}
                                            %% nil removes an inherited variable
#{command => spawn_clean, ...}              %% as spawn, but env is the whole
                                            %% environment (nothing inherited)
#{command => start,       child_id => N, executable => Bin, args => [Bin],
                          env => #{Bin => Bin | nil}, clean_env => boolean(), dir => Bin}
#{command => kill,        child_id => N}
#{command => write_stdin, child_id => N, data => Bin}
#{command => close_stdin, child_id => N}   %% accepted by the binary; no Erlang caller
#{command => replace,     child_id => N, from => Bin, to => Bin}   %% N names the request
```

Events (binary → BEAM) — ETF tuples on the port:
```
{Port, {data, Bin}}  where binary_to_term(Bin) is one of:
  {spawn_accepted, ChildId}          %% spawn_clean only, sent first
  {started, ChildId}                 %% start only, sent first
  {start_failed, ChildId, Why, Reason}  %% start only, and nothing follows
  {stdout, ChildId, Data}
  {stderr, ChildId, Data}
  {exit,   ChildId, ExitCode}
  {stdin_queued, ChildId}
  {stdin_written, ChildId}
  {stdin_failed, ChildId, Reason}
  {replaced, ChildId}                %% replace only: its one answer
  {replace_failed, ChildId, Posix}   %% replace only: exdev, enoent, eacces or eio
  {error,  ChildId, Command, Reason}
```

`exit` is the last event for a child. It is sent once the child has exited
and its output pipes have closed. If a grandchild still holds them, it is
sent once they have been quiet for 2 s (at most 30 s after the exit, plus
up to 2 s waiting for stdin reports, below), and later output is dropped.
A failed `spawn` is answered with `{exit, ChildId, -1}`. A `start` is answered
with `started`, or with `start_failed` and no `exit`; `Why` is `not_found`,
`not_executable`, `bad_directory` or `failed`, and `Reason` is a binary that
holds no argument and no environment value. `spawn_clean` is no longer sent by
this module; the binary keeps it for older BEAM code. `exit` is the last
event the child itself produces; a command for the id sent after it is still
answered (`stdin_queued` or `error`), and callers ignore it.

`stdin_queued` answers a `write_stdin` the binary accepted. Every
well-formed `write_stdin` (one naming a `child_id`) gets exactly one answer,
`stdin_queued` or `error`, in command order, so the caller can tell which
write was dropped.

Each queued write is then reported at most once more, in queue order and
after its `stdin_queued`: `stdin_written` when it is in the child's stdin
pipe, or `stdin_failed` when the child exited or closed its stdin first. One
`stdin_failed` covers that write and every write queued behind it, and later
writes get an `error`. Neither is sent after `exit`; the binary waits up to
2 s before `exit` for outstanding reports, so a write gets none only if its
pipe is full and held open by a process that does not read it. `exit` ends
any write still unreported. "Written" means the bytes reached the pipe, not
that the child read them.

`error` reports that `Command` (`spawn`, `write_stdin`, …) for `ChildId`
failed: malformed `args` or
`env` (nothing is spawned), an unknown child, or a full stdin queue (8 MiB
waiting for a child that does not read its input; that write is dropped).
`Reason` is a binary.

Children die with the port: on `close/1`, and also when the binary is
killed (Unix: a SIGTERM handler, a watchdog process and, on Linux, a
parent-death signal; Windows: a kill-on-close Job Object). On Unix this
covers everything left in the child's process group, including background
grandchildren, but not a process that started its own session (`setsid`).

== Why not a plain port with `exit_status` ==

On Windows a port opened with `exit_status` loses output (BT-7118). The spawn
driver reports the exit when the process handle is signalled, whether or not
the pipe has been read to its end, and then ends the port, which drops the rest.
Adding `eof` does not help: that `eof` is sent at the exit too, and the end of
the pipe is then not reported at all (`ready_input` in
`erts/emulator/sys/win32/sys.c`). On Unix the driver reports the exit only at
the end of the pipe. So to read a program's output on Windows, open the port
with `eof` and without `exit_status`, as `OS run:` does, or, when the exit
status matters too, use `run/3`: `exit` above is part of the helper's output, so
it cannot overtake a child's.
""".

-export([
    open/0,
    open/1,
    spawn_child/4,
    spawn_child/5,
    start_child/5,
    kill_child/2,
    write_stdin/3,
    close/1,
    run/3,
    read_link/1,
    replace_file/3,
    with_replacer/1,
    other_platform/0
]).

-export_type([run_options/0, replacer/0, replace_error/0]).

%% The guard process's own functions, spawned and woken by name.
-export([guard_init/2, guard_loop/2]).

-ifdef(TEST).
-export([
    find_exec_binary/0,
    find_project_root/0,
    find_in_project/1,
    bundled_exec/2,
    platform/2,
    runs_on/2,
    read_link/2,
    await_replaced/3
]).
-endif.

-include_lib("kernel/include/logger.hrl").

-type run_options() :: #{
    env => #{binary() => binary() | nil},
    dir => binary(),
    input => binary(),
    timeout => timeout(),
    max_output => pos_integer() | infinity,
    on_output => on_output()
}.

-type on_output() :: fun((stdout | stderr, binary()) -> term()).

-doc "A running helper, or why there is none (`with_replacer/1`).".
-type replacer() :: port() | {no_helper, binary()}.
-type replace_error() :: exdev | enoent | eacces | eio | etimedout | {no_helper, binary()}.

-doc "Open a port to the exec binary, finding it automatically.".
-spec open() -> port().
open() ->
    open(find_exec_binary()).

-doc """
Open a port to the exec binary at the given path, connected to the caller (see
"Ownership" above). Raises what `open_port/2` raises.
""".
-spec open(file:filename_all()) -> port().
open(BinaryPath) ->
    ?LOG_INFO("Opening exec port", #{binary => BinaryPath, domain => [beamtalk, stdlib]}),
    {Guard, MRef} = spawn_monitor(?MODULE, guard_init, [self(), BinaryPath]),
    receive
        {Guard, {opened, Port}} ->
            erlang:demonitor(MRef, [flush]),
            %% `port_connect/2` linked the caller too. No command has been
            %% written, so the port cannot have ended abnormally; a normal
            %% exit a caller that traps exits already holds is dropped.
            true = unlink(Port),
            receive
                {'EXIT', Port, _} -> Port
            after 0 -> Port
            end;
        {Guard, {open_failed, Reason, Stack}} ->
            erlang:demonitor(MRef, [flush]),
            erlang:raise(error, Reason, Stack);
        {'DOWN', MRef, process, Guard, Reason} ->
            error(Reason)
    end.

-doc false.
%% The guard opens the port, so that the link is the guard's, and connects the
%% port to the owner.
-spec guard_init(pid(), file:filename_all()) -> ok.
guard_init(Owner, BinaryPath) ->
    process_flag(trap_exit, true),
    OwnerMRef = erlang:monitor(process, Owner),
    try
        %% No `hide`: without it OTP starts the helper on Windows with
        %% `DETACHED_PROCESS`, so it has no console and opens no window. With it
        %% the helper would share the node's console, and a Ctrl-C there would
        %% end it and every child it holds.
        open_port({spawn_executable, BinaryPath}, [
            {packet, 4},
            binary,
            exit_status,
            use_stdio
        ])
    of
        Port ->
            %% `badarg`: the binary has exited and the port closed already. The
            %% loop then passes on what the port sent here.
            try
                true = port_connect(Port, Owner)
            catch
                error:badarg -> false
            end,
            Owner ! {self(), {opened, Port}},
            guard_loop(Port, {Owner, OwnerMRef})
    catch
        error:Reason:Stack ->
            Owner ! {self(), {open_failed, Reason, Stack}},
            ok
    end.

-doc false.
%% Hibernates between messages and resumes through a fully qualified call, so a
%% reload of this module never purges a guard (which would close its port).
-spec guard_loop(port(), {pid(), reference()}) -> ok.
guard_loop(Port, {Owner, OwnerMRef} = Watched) ->
    receive
        {'DOWN', OwnerMRef, process, Owner, _} ->
            try
                true = port_close(Port),
                ok
            catch
                error:badarg -> ok
            end;
        {Port, _} = SentBeforeConnect ->
            Owner ! SentBeforeConnect,
            guard_loop(Port, Watched);
        {'EXIT', Port, normal} ->
            %% Closed by the owner, or the binary exited and its status is sent.
            ok;
        {'EXIT', Port, Reason} ->
            Owner ! {Port, {exit_status, Reason}},
            ok;
        _Stray ->
            %% Left in the mailbox it would wake every hibernate at once.
            guard_loop(Port, Watched)
    after 0 ->
        erlang:hibernate(?MODULE, guard_loop, [Port, Watched])
    end.

-doc """
Spawn a subprocess through the exec port (no custom env or dir).

`ChildId` is a caller-chosen non-negative integer used to correlate events.
`Executable` is an absolute path or a name resolvable via PATH.
`Args` is a list of binary strings.
""".
-spec spawn_child(port(), non_neg_integer(), binary(), [binary()]) -> ok.
spawn_child(Port, ChildId, Executable, Args) ->
    spawn_child(Port, ChildId, Executable, Args, #{}).

-doc """
Spawn a subprocess through the exec port with optional env/dir. The binary
does not say whether the program started: a failure shows as an `error` event
and `{exit, ChildId, -1}`. Use `start_child/5` to be told.

`Options` may contain:
  `env => #{binary() => binary() | nil}` — variables to add, or with `nil`
                                      to remove from the inherited ones
  `dir => binary()`                — working directory
""".
-spec spawn_child(port(), non_neg_integer(), binary(), [binary()], map()) -> ok.
spawn_child(Port, ChildId, Executable, Args, Options) ->
    Cmd = child_command(spawn, ChildId, Executable, Args, maps:get(env, Options, #{}), Options),
    send_unless_closed(Port, Cmd).

-doc """
Ask the binary to start a subprocess and to answer `{started, ChildId}` or
`{start_failed, ChildId, Why, Reason}`.

`Options` are those of `spawn_child/5`, or `clean_env => #{binary() =>
binary()}` in place of `env`: the whole environment of a child that inherits
nothing. A binary that has already exited is not an error here: the owner
receives its `exit_status`, as when it exits later.
""".
-spec start_child(port(), non_neg_integer(), binary(), [binary()], map()) -> ok.
start_child(Port, ChildId, Executable, Args, Options) ->
    {Clean, Env} =
        case Options of
            #{clean_env := CleanEnv} -> {true, CleanEnv};
            _ -> {false, maps:get(env, Options, #{})}
        end,
    Cmd = child_command(start, ChildId, Executable, Args, Env, Options),
    send_unless_closed(Port, Cmd#{clean_env => Clean}).

%% For a command whose loss the owner learns from the `exit_status`.
send_unless_closed(Port, Cmd) ->
    try port_command(Port, term_to_binary(Cmd)) of
        true -> ok
    catch
        error:badarg -> ok
    end.

child_command(Command, ChildId, Executable, Args, Env, Options) ->
    Base = #{
        command => Command,
        child_id => ChildId,
        executable => Executable,
        args => Args,
        env => Env
    },
    %% Only include dir when explicitly provided — empty string causes
    %% Command::current_dir("") to fail with ENOENT on the Rust side.
    case Options of
        #{dir := Dir} when byte_size(Dir) > 0 -> Base#{dir => Dir};
        _ -> Base
    end.

-doc "Send a graceful kill to a subprocess (SIGTERM, then SIGKILL after 2s).".
-spec kill_child(port(), non_neg_integer()) -> ok.
kill_child(Port, ChildId) ->
    Cmd = #{command => kill, child_id => ChildId},
    send_unless_closed(Port, Cmd).

-doc "Write data to a subprocess's stdin.".
-spec write_stdin(port(), non_neg_integer(), binary()) -> true.
write_stdin(Port, ChildId, Data) ->
    Cmd = #{command => write_stdin, child_id => ChildId, data => Data},
    port_command(Port, term_to_binary(Cmd)).

-doc "Close the exec port (terminates all managed subprocesses).".
-spec close(port()) -> true.
close(Port) ->
    port_close(Port).

-doc """
Run `Executable` with `Args` to its end and answer
`{ok, ExitStatus, Stdout, Stderr}`, with all it wrote on every platform. No
port and no message is left.

`Options` may contain `env` and `dir` (see `spawn_child/5`) and:
  `input => binary()`       — written to the program's stdin, which stays open
  `timeout => timeout()`    — for the whole run, in milliseconds; the default is
                              `infinity`. A program that takes longer is killed.
  `max_output => Bytes`     — keep only the last `Bytes` of stdout and of stderr;
                              the default is `infinity`
  `on_output => Fun`        — called in this process with `stdout` or `stderr` and
                              each piece of output, as it comes

Answers `{error, timeout}`, or `{error, Reason}` with a binary when the program
could not be started or the helper ended early. `{error, {no_helper, Reason}}`
means that `beamtalk-exec` is missing or cannot be run: the program was not
started.
""".
-spec run(binary(), [binary()], run_options()) ->
    {ok, integer(), binary(), binary()}
    | {error, timeout | binary() | {no_helper, binary()}}.
run(Executable, Args, Options) ->
    Deadline = deadline(maps:get(timeout, Options, infinity)),
    Max = maps:get(max_output, Options, infinity),
    OnOutput = maps:get(on_output, Options, fun(_Stream, _Data) -> ok end),
    ChildId = 0,
    case open_helper() of
        {ok, Port} ->
            try
                ok = start_child(Port, ChildId, Executable, Args, maps:with([env, dir], Options)),
                ok = write_input(Port, ChildId, Options),
                collect_run(Port, ChildId, Deadline, {Max, OnOutput}, <<>>, <<>>)
            after
                close_and_flush(Port)
            end;
        {error, _} = NoHelper ->
            NoHelper
    end.

%% `open/0`, or why the helper is missing or cannot be run.
-spec open_helper() -> {ok, port()} | {error, {no_helper, binary()}}.
open_helper() ->
    try
        {ok, open()}
    catch
        error:{exec_not_found, Text} ->
            {error, {no_helper, unicode:characters_to_binary(Text)}};
        %% `open_port/2` raises the posix reason, e.g. `eacces`.
        error:Reason when is_atom(Reason) ->
            Text = beamtalk_error:format_text("beamtalk-exec cannot be run: ~tp", [Reason]),
            {error, {no_helper, Text}}
    end.

-spec write_input(port(), non_neg_integer(), run_options()) -> ok.
write_input(Port, ChildId, #{input := Input}) ->
    %% Closed already: `collect_run/6` finds the `exit_status`.
    send_unless_closed(Port, #{command => write_stdin, child_id => ChildId, data => Input});
write_input(_Port, _ChildId, _Options) ->
    ok.

-spec collect_run(
    port(),
    non_neg_integer(),
    integer() | infinity,
    {pos_integer() | infinity, on_output()},
    binary(),
    binary()
) ->
    {ok, integer(), binary(), binary()} | {error, timeout | binary()}.
collect_run(Port, ChildId, Deadline, Output, Stdout, Stderr) ->
    case remaining(Deadline) of
        %% Checked here too: `after 0` never fires for a program that keeps writing.
        0 -> {error, timeout};
        Remaining -> collect_run(Port, ChildId, Deadline, Output, Stdout, Stderr, Remaining)
    end.

collect_run(Port, ChildId, Deadline, Output, Stdout, Stderr, Remaining) ->
    receive
        {Port, {data, Packet}} ->
            case binary_to_term(Packet, [safe]) of
                {stdout, ChildId, Data} ->
                    All = heard(stdout, Data, Stdout, Output),
                    collect_run(Port, ChildId, Deadline, Output, All, Stderr);
                {stderr, ChildId, Data} ->
                    All = heard(stderr, Data, Stderr, Output),
                    collect_run(Port, ChildId, Deadline, Output, Stdout, All);
                {exit, ChildId, Status} ->
                    {ok, Status, Stdout, Stderr};
                {start_failed, ChildId, Why, Reason} when
                    Why =:= not_found;
                    Why =:= not_executable;
                    Why =:= bad_directory;
                    Why =:= failed
                ->
                    {error, Reason};
                %% Every event is named here: `[safe]` refuses an atom that no
                %% loaded module holds.
                {Event, ChildId} when
                    Event =:= started; Event =:= stdin_queued; Event =:= stdin_written
                ->
                    collect_run(Port, ChildId, Deadline, Output, Stdout, Stderr);
                {stdin_failed, ChildId, _Reason} ->
                    collect_run(Port, ChildId, Deadline, Output, Stdout, Stderr);
                {error, ChildId, start, Reason} ->
                    {error, Reason};
                {error, ChildId, write_stdin, _Reason} ->
                    collect_run(Port, ChildId, Deadline, Output, Stdout, Stderr)
            end;
        {Port, {exit_status, _}} ->
            {error, <<"beamtalk-exec ended before the program did">>}
    after Remaining -> {error, timeout}
    end.

-spec heard(stdout | stderr, binary(), binary(), {pos_integer() | infinity, on_output()}) ->
    binary().
heard(Stream, Data, Before, {Max, OnOutput}) ->
    _ = OnOutput(Stream, Data),
    keep_end(<<Before/binary, Data/binary>>, Max).

-spec keep_end(binary(), pos_integer() | infinity) -> binary().
keep_end(Output, Max) when is_integer(Max), byte_size(Output) > Max ->
    binary:part(Output, byte_size(Output), -Max);
keep_end(Output, _Max) ->
    Output.

-spec deadline(timeout()) -> integer() | infinity.
deadline(infinity) -> infinity;
deadline(Timeout) -> erlang:monotonic_time(millisecond) + Timeout.

-spec remaining(integer() | infinity) -> timeout().
remaining(infinity) -> infinity;
remaining(Deadline) -> max(0, Deadline - erlang:monotonic_time(millisecond)).

-doc """
The target stored in the symbolic link `Path`, not followed: the bytes the
helper's `--read-link` mode writes (UTF-8 on Windows). No port stays open.

Answers `{error, enotsup}` when the helper is not installed, and
`{error, eio}` when it cannot be started, cannot read the link, is too old to
know the mode, or has not answered after 5 s.

The mode runs as a child of a second helper (`run/3`): on Windows no port of its
own answers both all of the output and the exit status.
""".
-spec read_link(binary()) -> {ok, binary()} | {error, enotsup | eio}.
read_link(Path) ->
    read_link(Path, 5000).

-doc "`read_link/1` that waits up to `Timeout` milliseconds for the answer.".
-spec read_link(binary(), timeout()) -> {ok, binary()} | {error, enotsup | eio}.
read_link(Path, Timeout) ->
    try find_exec_binary() of
        Helper ->
            %% `=`: a path that starts with `-` is not an option.
            Args = [<<"--read-link=", Path/binary>>],
            case run(beamtalk_native_text:from_native(Helper), Args, #{timeout => Timeout}) of
                %% No link has an empty target.
                {ok, 0, Target, _} when Target =/= <<>> -> {ok, Target};
                _ -> {error, eio}
            end
    catch
        error:{exec_not_found, _} -> {error, enotsup}
    end.

-doc """
Run `Fun` with a helper for `replace_file/3`, which starts once for all the
files that `Fun` replaces. No port and no message is left.
""".
-spec with_replacer(fun((replacer()) -> Result)) -> Result when Result :: term().
with_replacer(Fun) ->
    case open_helper() of
        {ok, Port} ->
            try
                Fun(Port)
            after
                close_and_flush(Port)
            end;
        {error, NoHelper} ->
            Fun(NoHelper)
    end.

-doc """
Move the file `From` over the file `To`, which may exist, in one step: the
helper's `replace` command. On Windows `file:rename/2` moves the old file
aside first, to a third file that stays behind when this node is killed
(BT-6379).

Answers the errors of `file:rename/2` that the helper tells apart (`exdev`,
`enoent`, `eacces`, else `eio`), and `etimedout` when it has not answered after
10 s. After `etimedout` or `eio` the file may have been replaced, and `Replacer`
may be of no more use. `{error, {no_helper, Reason}}` means that nothing was
tried, since the helper is missing, cannot be started or is too old to know the
command.
""".
-spec replace_file(replacer(), binary(), binary()) -> ok | {error, replace_error()}.
replace_file({no_helper, _} = NoHelper, _From, _To) ->
    {error, NoHelper};
replace_file(Port, From, To) ->
    %% Its own name, so that a late answer is never taken for another file's.
    Id = erlang:phash2(make_ref()),
    send_unless_closed(Port, #{command => replace, child_id => Id, from => From, to => To}),
    await_replaced(Port, Id, deadline(10000)).

-spec await_replaced(port(), non_neg_integer(), integer()) -> ok | {error, replace_error()}.
await_replaced(Port, Id, Deadline) ->
    receive
        {Port, {data, Packet}} ->
            case binary_to_term(Packet, [safe]) of
                {replaced, Id} ->
                    ok;
                {replace_failed, Id, Posix} when
                    Posix =:= exdev; Posix =:= enoent; Posix =:= eacces; Posix =:= eio
                ->
                    {error, Posix};
                %% An older helper, which does not know the command.
                {error, Id, replace, Text} ->
                    {error, {no_helper, Text}};
                _Late ->
                    await_replaced(Port, Id, Deadline)
            end;
        {Port, {exit_status, Status}} ->
            ?LOG_WARNING("beamtalk-exec ended while it replaced a file", #{
                status => Status, domain => [beamtalk, stdlib]
            }),
            {error, eio}
    after remaining(Deadline) -> {error, etimedout}
    end.

%%% Internal helpers

%% Close a port and drop what it sent.
-spec close_and_flush(port()) -> ok.
close_and_flush(Port) ->
    try
        port_close(Port)
    catch
        %% It closed by itself just now.
        error:badarg -> true
    end,
    flush_port(Port).

-spec flush_port(port()) -> ok.
flush_port(Port) ->
    receive
        {Port, _} -> flush_port(Port)
    after 0 -> ok
    end.

-doc """
Find the exec binary: the one an OTP release holds (`bundled_exec/2`), then the
BEAMTALK_EXEC_PORT_BIN env var, then dev/release build dirs, then PATH.

A release's own helper comes before the variable, since the helper and this
module speak one protocol: a release started by a node of `beamtalk run`
inherits the variable, which names the helper of that Beamtalk (BT-7278).
""".
find_exec_binary() ->
    case bundled_exec() of
        {ok, Path} -> Path;
        _ -> find_exec_binary_env()
    end.

find_exec_binary_env() ->
    case os:getenv("BEAMTALK_EXEC_PORT_BIN") of
        false ->
            find_exec_binary_dev();
        "" ->
            find_exec_binary_dev();
        EnvPath ->
            case filelib:is_regular(EnvPath) of
                true -> EnvPath;
                false -> find_exec_binary_dev()
            end
    end.

-spec exe_name() -> string().
exe_name() ->
    case os:type() of
        {win32, _} -> "beamtalk-exec.exe";
        _ -> "beamtalk-exec"
    end.

-doc """
Why the helper of this release cannot be used here: it is only there for another
platform. `none` when there is one for this machine, or none at all.
""".
-spec other_platform() -> none | binary().
other_platform() ->
    case bundled_exec() of
        {other_platform, Theirs} ->
            beamtalk_error:format_text(
                "the 'beamtalk-exec' in this release is for ~ts, and this machine is ~ts",
                [lists:join(", ", Theirs), host_platform()]
            );
        _ ->
            none
    end.

-spec bundled_exec() -> {ok, file:filename()} | {other_platform, [string(), ...]} | none.
bundled_exec() ->
    case code:priv_dir(beamtalk_stdlib) of
        {error, bad_name} -> none;
        Priv -> bundled_exec(Priv, host_platform())
    end.

-doc """
The helper that `beamtalk release` put into this application's `priv` directory
(BT-7278): `<Priv>/exec/<platform>/beamtalk-exec`, with one directory for each
platform (`platform/2`).

It is in the versioned directory of the application, so an upgrade of a running
node (`release_handler`) brings its own beside it. A helper that runs at that
moment keeps its file, and the next start finds the new one, because
`code:priv_dir/1` then answers the new directory.
""".
-spec bundled_exec(file:filename(), string()) ->
    {ok, file:filename()} | {other_platform, [string(), ...]} | none.
bundled_exec(Priv, Host) ->
    ExecDir = filename:join(Priv, "exec"),
    case file:list_dir(ExecDir) of
        {ok, [_ | _] = Platforms} ->
            Sorted = lists:sort(Platforms),
            %% The exact one before one that also runs here.
            Usable = [Host | [P || P <- Sorted, P =/= Host, runs_on(P, Host)]],
            Files = [filename:join([ExecDir, P, exe_name()]) || P <- Usable],
            case lists:filter(fun filelib:is_regular/1, Files) of
                [File | _] -> {ok, File};
                [] -> {other_platform, Sorted}
            end;
        %% No release: a source tree, an installed toolchain or an escript.
        _ ->
            none
    end.

-spec host_platform() -> string().
host_platform() ->
    platform(os:type(), erlang:system_info(system_architecture)).

-doc """
The name of a platform: `linux-x86_64`, `macos-aarch64`, and `linux-x86_64-musl`
where the C library is musl (Alpine), since a helper built for glibc does not
start there. `beamtalk release` makes
the same names (`provenance::platform_dir`); the fixture
`exec_platform_conformance.json` holds both to it. Erlang does not tell the
processor on Windows, so the name is `windows` there.
""".
-spec platform({unix | win32, atom()}, string()) -> string().
platform({win32, _}, _Architecture) ->
    "windows";
%% What `config.guess` answers on a Mac with Apple's processor.
platform({unix, darwin}, "arm-" ++ _) ->
    "macos-aarch64";
platform({unix, Name}, Architecture) ->
    Os =
        case Name of
            darwin -> "macos";
            _ -> atom_to_list(Name)
        end,
    [Processor | Rest] = string:split(Architecture, "-", all),
    Musl =
        case lists:any(fun(Part) -> lists:prefix("musl", Part) end, Rest) of
            true -> "-musl";
            false -> ""
        end,
    Os ++ "-" ++ processor(Processor) ++ Musl.

%% Rust's names.
processor("amd64") -> "x86_64";
processor("arm64") -> "aarch64";
processor("armv" ++ _) -> "arm";
processor([$i, _, $8, $6]) -> "x86";
processor(Processor) -> Processor.

-doc """
Whether a helper for `Platform` runs on `Host`, as far as the names tell. macOS
(Rosetta) and Windows also run `x86_64` programs on an ARM processor, and a
`beamtalk` for `x86_64` beside an Erlang for ARM is a set-up people have. A
helper for musl does not count as one for glibc: it runs there only when it was
linked statically, which its name does not tell, and one that cannot run would
keep `BEAMTALK_EXEC_PORT_BIN` and `PATH` from being tried.
""".
-spec runs_on(string(), string()) -> boolean().
runs_on(Platform, Platform) -> true;
runs_on("windows-" ++ _, "windows") -> true;
runs_on("macos-x86_64", "macos-aarch64") -> true;
runs_on(_Platform, _Host) -> false.

find_exec_binary_dev() ->
    ExeName = exe_name(),
    case find_in_project(ExeName) of
        {ok, Path} ->
            Path;
        error ->
            %% Use ExeName (includes ".exe" on Windows) when searching PATH.
            case os:find_executable(ExeName) of
                false ->
                    case other_platform() of
                        none -> error({exec_not_found, "beamtalk-exec binary not found"});
                        Text -> error({exec_not_found, Text})
                    end;
                Path ->
                    Path
            end
    end.

-doc """
Try to find the exec binary relative to the Beamtalk project root.

Returns `{ok, Path}` if a dev or release build is found under the project
root, or `error` if no Cargo.toml ancestor exists or neither build exists.
Catching the project-root error lets `find_exec_binary_dev/0` fall through
to a PATH lookup, enabling Beamtalk programs to run arbitrary OS executables
outside the dev tree.
""".
-spec find_in_project(string()) -> {ok, string()} | error.
find_in_project(ExeName) ->
    try find_project_root() of
        ProjectRoot ->
            DevPath = filename:join([ProjectRoot, "target", "debug", ExeName]),
            case filelib:is_regular(DevPath) of
                true ->
                    {ok, DevPath};
                false ->
                    ReleasePath = filename:join([ProjectRoot, "target", "release", ExeName]),
                    case filelib:is_regular(ReleasePath) of
                        true -> {ok, ReleasePath};
                        false -> error
                    end
            end
    catch
        error:{exec_not_found, _} -> error
    end.

-doc "Find the project root by walking up until Cargo.toml is found.".
find_project_root() ->
    Cwd = filename:absname(""),
    find_project_root(Cwd).

find_project_root(Dir) ->
    case filename:dirname(Dir) of
        Dir ->
            %% Reached filesystem root without finding Cargo.toml.
            error({exec_not_found, "could not locate project root (Cargo.toml not found)"});
        Parent ->
            case filelib:is_regular(filename:join(Dir, "Cargo.toml")) of
                true -> Dir;
                false -> find_project_root(Parent)
            end
    end.
