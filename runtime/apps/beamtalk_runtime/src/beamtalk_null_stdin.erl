%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_null_stdin).

%%% **DDD Context:** Runtime Context — Program Execution

-moduledoc """
End of input for a program that Windows started without an input.

A service, a scheduled task, a CI step or `prog < NUL` gives a program the
null device, or no handle at all, as stdin. Erlang/OTP (28 and 29) takes every
character device for a console and reads it with `ReadConsoleW`, which fails
for the null device. That failure ends `user_drv`, and with it the node's
stdout: the first `Console readLine` answers `nil`, and everything the program
prints after it is lost (BT-7004). On Unix the same read answers end of input.

`end_input_if_null/0` makes it so on Windows. The runtime calls it when it
starts, and a program's launcher before the program runs; a second call does
nothing. It takes two answers to know the null device:

* `prim_tty:isatty(stdin)` is `false` for a pipe and a file, but `true` for a
  console and for the null device alike;
* what starts the node (`beamtalk run`, `beamtalk test`, a release's `.cmd`,
  an escript's `.cmd`) can tell a console from the rest, and sets
  `BEAMTALK_STDIN_REDIRECTED=1` when stdin is not one. A release's `foreground`
  and the start of a workspace always do: they give the node the null device.

`-noinput` is no way out, on any OS: a node with that flag has no reader, and
the first read ends `user_drv` in `prim_tty:read/1,2`, which has no clause for
that (OTP 28.5, `maint-28`, `maint-29`, `master`; BT-7008). `-detached` implies it,
unless `-noshell` comes after it.

`escript name < NUL` without the generated `.cmd` has nothing to set the
variable, so it still loses its output after a read (BT-7009).

The defect is OTP's, in `prim_tty`: it is in 28.5, and was still in the
`maint-28`, `maint` and `master` branches in December 2026. Once the oldest
supported OTP reads the null device as end of input, this module, its callers
and the variable can go; `cli_null_stdin` then has to pass on Windows without
them.
""".

-export([end_input_if_null/0, is_null/0]).
-ifdef(TEST).
-export([is_null/3, end_input/0]).
-endif.

%% The name is `beamtalk_process::erl::STDIN_REDIRECTED_ENV` in the launchers.
-define(REDIRECTED_ENV, "BEAMTALK_STDIN_REDIRECTED").

%% How long the idle reader may take to stop.
-define(STOP_TIMEOUT_MS, 5000).

-doc "Make every read of stdin answer end of input when stdin is Windows' null device.".
-spec end_input_if_null() -> ok.
end_input_if_null() ->
    case is_null() of
        true -> end_input();
        false -> ok
    end.

-doc "Whether stdin is Windows' null device, as far as what started the node said.".
-spec is_null() -> boolean().
is_null() ->
    is_null(os:type(), os:getenv(?REDIRECTED_ENV), prim_tty:isatty(stdin)).

%% No handle at all is `ebadf`; the terminal driver opens the null device then.
-spec is_null({atom(), atom()}, string() | false, boolean() | ebadf) -> boolean().
is_null({win32, _}, "1", IsTty) -> IsTty =/= false;
is_null(_OsType, _Redirected, _IsTty) -> false.

%% Stop the process that would read the device, then tell the `user` io server
%% what the terminal driver tells it at the end of any other input. `user`
%% remembers it, so every later read ends too. Both messages are OTP's own
%% protocol between `prim_tty`, `user_drv` and `group`: there is no public call
%% for it, and `beamtalk_null_stdin_tests` runs it on every supported OTP.
-spec end_input() -> ok.
end_input() ->
    case {whereis(user), whereis(user_drv), whereis(user_drv_reader)} of
        {User, Driver, Reader} when is_pid(User), is_pid(Driver), is_pid(Reader) ->
            Ref = erlang:monitor(process, Reader),
            Reader ! {self(), stop},
            receive
                {'DOWN', Ref, process, Reader, _} ->
                    User ! {Driver, eof},
                    ok
            after ?STOP_TIMEOUT_MS ->
                erlang:demonitor(Ref, [flush]),
                ok
            end;
        _ ->
            %% No terminal driver, or one started with `-noinput`.
            ok
    end.
