%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_class_lock_tests).

%%% **DDD Context:** Workspace Context

-moduledoc "BT-5415: the per-class edit lock.".

-include_lib("eunit/include/eunit.hrl").

no_server_runs_the_fun_test() ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock),
    ?assertEqual(undefined, whereis(beamtalk_workspace_class_lock)),
    ?assertEqual(42, beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() -> 42 end)).

lock_test_() ->
    {foreach, fun start/0, fun stop/1, [
        fun serialises_one_class/1,
        fun waiters_are_served_in_order/1,
        fun other_classes_do_not_wait/1,
        fun is_reentrant/1,
        fun dead_holder_releases/1,
        fun raising_fun_releases/1,
        fun nested_out_of_order_raises/1,
        fun available_takes_only_in_order_keys/1,
        fun free_never_waits_and_rolls_back/1,
        fun free_releases_when_fun_raises/1,
        fun free_keeps_a_key_already_held/1,
        fun shared_holders_share_a_key/1,
        fun shared_excludes_exclusive_both_ways/1,
        fun exclusive_waits_for_shared_holders/1,
        fun shared_holder_death_releases/1,
        fun shared_rolls_back_and_is_not_held/1,
        fun reader_down_before_holder_down_keeps_server_alive/1,
        fun queued_exclusive_is_not_starved_by_new_readers/1,
        fun reader_may_reenter_while_exclusive_waits/1,
        fun dead_waiter_does_not_refuse_new_readers/1,
        fun shared_holder_cannot_take_further_locks/1,
        fun shared_holder_may_reenter_its_shared_key/1,
        fun queued_without_server_is_empty/1,
        fun queued_survives_server_stopping/1,
        fun discovered_widens_until_stable/1,
        fun discovered_payload_is_from_under_the_lock/1,
        fun held_is_cleared_after/1
    ]}.

start() ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock),
    {ok, Pid} = beamtalk_workspace_class_lock:start_link(),
    unlink(Pid),
    Pid.

stop(Pid) ->
    beamtalk_test_proc:stop(Pid).

%% Many concurrent holders of one class never overlap.
serialises_one_class(_) ->
    fun() ->
        Counter = atomics:new(2, []),
        Self = self(),
        Pids = [
            spawn(fun() ->
                beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() ->
                    In = atomics:add_get(Counter, 1, 1),
                    atomics:put(Counter, 2, max(In, atomics:get(Counter, 2))),
                    erlang:yield(),
                    atomics:sub(Counter, 1, 1)
                end),
                Self ! {done, self()}
            end)
         || _ <- lists:seq(1, 20)
        ],
        [
            receive
                {done, P} -> ok
            after 5000 -> error(timeout)
            end
         || P <- Pids
        ],
        ?assertEqual(1, atomics:get(Counter, 2))
    end.

waiters_are_served_in_order(_) ->
    fun() ->
        Self = self(),
        Holder = hold(<<"Foo">>),
        Waiters = [
            begin
                W = spawn(fun() ->
                    beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() -> Self ! {got, N} end)
                end),
                wait_queued(W),
                W
            end
         || N <- lists:seq(1, 5)
        ],
        ?assertEqual(5, length(Waiters)),
        Holder ! release,
        Order = [
            receive
                {got, N} -> N
            after 5000 -> error(timeout)
            end
         || _ <- lists:seq(1, 5)
        ],
        ?assertEqual([1, 2, 3, 4, 5], Order)
    end.

other_classes_do_not_wait(_) ->
    fun() ->
        Holder = hold(<<"Foo">>),
        ?assertEqual(ok, beamtalk_workspace_class_lock:with_class(<<"Bar">>, fun() -> ok end)),
        Holder ! release
    end.

is_reentrant(_) ->
    fun() ->
        ?assertEqual(
            inner,
            beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() ->
                %% `Foo` is held already; `Zed` sorts after it (BT-5724 order).
                beamtalk_workspace_class_lock:with_classes(['Foo', <<"Zed">>], fun() -> inner end)
            end)
        ),
        %% Fully released: another process gets it at once.
        ?assertEqual(ok, in_other_process(<<"Foo">>)),
        ?assertEqual(ok, in_other_process(<<"Zed">>))
    end.

dead_holder_releases(_) ->
    fun() ->
        Holder = hold(<<"Foo">>),
        exit(Holder, kill),
        ?assertEqual(ok, in_other_process(<<"Foo">>))
    end.

raising_fun_releases(_) ->
    fun() ->
        ?assertError(
            boom,
            beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() -> error(boom) end)
        ),
        ?assertEqual(ok, in_other_process(<<"Foo">>))
    end.

%%% Helpers

%% A process holding `Class` until it is sent `release`.
hold_shared(Class) ->
    Self = self(),
    Pid = spawn(fun() ->
        beamtalk_workspace_class_lock:with_free([], [Class], fun() ->
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {holding, Pid} -> Pid
    after 5000 -> error(holder_timeout)
    end.

hold(Class) ->
    Self = self(),
    Pid = spawn(fun() ->
        beamtalk_workspace_class_lock:with_class(Class, fun() ->
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {holding, Pid} -> Pid
    after 5000 -> error(holder_timeout)
    end.

%% Wait until the lock server has `Pid` in `Key`'s waiter queue (not merely
%% until `Pid` is inside a call, which is also true before the server has seen it).
wait_waiting(Key, _Pid, 0) ->
    error({not_queued, Key});
wait_waiting(Key, Pid, N) ->
    case lists:member(Pid, beamtalk_workspace_class_lock:queued(Key)) of
        true ->
            ok;
        false ->
            %% sleep: polling until the server has queued the waiter
            timer:sleep(5),
            wait_waiting(Key, Pid, N - 1)
    end.

%% Wait until `Pid` is blocked in its acquire call (queued behind the holder).
wait_queued(Pid) ->
    wait_queued(Pid, 200).

wait_queued(_Pid, 0) ->
    error(not_queued);
wait_queued(Pid, N) ->
    case erlang:process_info(Pid, current_function) of
        {current_function, {gen, do_call, 4}} ->
            ok;
        _ ->
            erlang:yield(),
            %% sleep: polling until the waiter's acquire call is in flight
            timer:sleep(5),
            wait_queued(Pid, N - 1)
    end.

in_other_process(Class) ->
    Self = self(),
    _ = spawn(fun() ->
        Self ! {other, beamtalk_workspace_class_lock:with_class(Class, fun() -> ok end)}
    end),
    receive
        {other, R} -> R
    after 5000 -> timeout
    end.

%%% BT-5724: canonical lock order, chokepoint locks, keys found under the lock.

%% A holder may take more keys only if they all sort after what it holds:
%% anything else could deadlock against another holder, so it raises.
nested_out_of_order_raises(_) ->
    fun() ->
        beamtalk_workspace_class_lock:with_class(<<"M">>, fun() ->
            ?assertEqual(
                ok,
                beamtalk_workspace_class_lock:with_classes([<<"M">>, <<"Z">>], fun() -> ok end)
            ),
            ?assertError(
                {class_lock_order, [<<"A">>], [<<"M">>]},
                beamtalk_workspace_class_lock:with_classes([<<"A">>], fun() -> ok end)
            )
        end)
    end.

%% `with_available/2` never runs a key unlocked: an in-order key is waited for,
%% an out-of-order one is taken if free, and raises if another holder has it
%% (waiting could deadlock).
available_takes_only_in_order_keys(_) ->
    fun() ->
        beamtalk_workspace_class_lock:with_available([<<"B">>, <<"A">>], fun() ->
            ?assertEqual([<<"A">>, <<"B">>], beamtalk_workspace_class_lock:held())
        end),
        beamtalk_workspace_class_lock:with_class(<<"M">>, fun() ->
            beamtalk_workspace_class_lock:with_available([<<"A">>, <<"Z">>], fun() ->
                ?assertEqual(
                    [<<"A">>, <<"M">>, <<"Z">>], beamtalk_workspace_class_lock:held()
                )
            end),
            ?assertEqual([<<"M">>], beamtalk_workspace_class_lock:held())
        end),
        Holder = hold(<<"A">>),
        beamtalk_workspace_class_lock:with_class(<<"M">>, fun() ->
            ?assertError(
                {class_lock_busy, <<"A">>},
                beamtalk_workspace_class_lock:with_available([<<"A">>], fun() -> ran end)
            )
        end),
        exit(Holder, kill)
    end.

%% BT-5844: `with_free/2` takes free keys and runs `Fun`. When a key is held by
%% another process it raises `{class_lock_busy, Key}` at once, without
%% waiting and without running `Fun`, and releases the keys it already took.
free_never_waits_and_rolls_back(_) ->
    fun() ->
        beamtalk_workspace_class_lock:with_free([<<"B">>, <<"A">>], fun() ->
            ?assertEqual([<<"A">>, <<"B">>], beamtalk_workspace_class_lock:held())
        end),
        Holder = hold(<<"B">>),
        ?assertError(
            {class_lock_busy, <<"B">>},
            beamtalk_workspace_class_lock:with_free([<<"A">>, <<"B">>], fun() ->
                error(should_not_run)
            end)
        ),
        ?assertEqual([], beamtalk_workspace_class_lock:held()),
        %% `A`, taken before `B` was found busy, was released: another process
        %% takes it at once.
        exit(hold(<<"A">>), kill),
        exit(Holder, kill)
    end.

%% A raising `Fun` releases every key `with_free/2` took.
free_releases_when_fun_raises(_) ->
    fun() ->
        ?assertError(
            boom,
            beamtalk_workspace_class_lock:with_free([<<"A">>], fun() -> error(boom) end)
        ),
        ?assertEqual([], beamtalk_workspace_class_lock:held()),
        exit(hold(<<"A">>), kill)
    end.

%% A key the caller already holds is kept, not taken again, and is still held
%% after `with_free/2` returns.
free_keeps_a_key_already_held(_) ->
    fun() ->
        beamtalk_workspace_class_lock:with_class(<<"M">>, fun() ->
            beamtalk_workspace_class_lock:with_free([<<"M">>, <<"A">>], fun() ->
                ?assertEqual([<<"A">>, <<"M">>], beamtalk_workspace_class_lock:held())
            end),
            ?assertEqual([<<"M">>], beamtalk_workspace_class_lock:held())
        end)
    end.

%% BT-5858: any number of processes hold one key shared at once.
shared_holders_share_a_key(_) ->
    fun() ->
        H1 = hold_shared(<<"S">>),
        H2 = hold_shared(<<"S">>),
        ?assertEqual(
            ran,
            beamtalk_workspace_class_lock:with_free([<<"A">>], [<<"S">>], fun() -> ran end)
        ),
        exit(H1, kill),
        exit(H2, kill)
    end.

%% A shared hold refuses an exclusive take (and `with_free/2`) at once, and an
%% exclusive hold refuses a shared take.
shared_excludes_exclusive_both_ways(_) ->
    fun() ->
        H = hold_shared(<<"S">>),
        ?assertError(
            {class_lock_busy, <<"S">>},
            beamtalk_workspace_class_lock:with_free([<<"S">>], fun() -> error(should_not_run) end)
        ),
        exit(H, kill),
        X = hold(<<"S">>),
        ?assertError(
            {class_lock_busy, <<"S">>},
            beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() ->
                error(should_not_run)
            end)
        ),
        exit(X, kill)
    end.

%% A blocking exclusive take waits for the shared holders to leave, and is
%% then granted.
exclusive_waits_for_shared_holders(_) ->
    fun() ->
        H = hold_shared(<<"S">>),
        Self = self(),
        Taker = spawn(fun() ->
            beamtalk_workspace_class_lock:with_class(<<"S">>, fun() -> Self ! {took, self()} end)
        end),
        wait_waiting(<<"S">>, Taker, 200),
        receive
            {took, Taker} -> error(took_while_shared)
        after 50 -> ok
        end,
        H ! release,
        receive
            {took, Taker} -> ok
        after 5000 -> error(never_granted)
        end
    end.

%% A shared holder that dies releases its hold.
shared_holder_death_releases(_) ->
    fun() ->
        H = hold_shared(<<"S">>),
        exit(H, kill),
        wait_free(<<"S">>, 200)
    end.

%% A busy key rolls back the shared keys already taken, and shared keys are not
%% reported as held exclusively.
shared_rolls_back_and_is_not_held(_) ->
    fun() ->
        Holder = hold(<<"B">>),
        ?assertError(
            {class_lock_busy, <<"B">>},
            beamtalk_workspace_class_lock:with_free([<<"B">>], [<<"A">>], fun() ->
                error(should_not_run)
            end)
        ),
        %% `A` was released: an exclusive holder takes it at once.
        exit(hold(<<"A">>), kill),
        wait_free(<<"A">>, 200),
        beamtalk_workspace_class_lock:with_free([], [<<"A">>], fun() ->
            ?assertEqual([], beamtalk_workspace_class_lock:held())
        end),
        exit(Holder, kill)
    end.

%% The key set is re-discovered under the lock and widened until stable; the
%% final set is what `Fun` sees and holds.
discovered_widens_until_stable(_) ->
    fun() ->
        Calls = counters:new(1, []),
        Discover = fun() ->
            counters:add(Calls, 1, 1),
            case counters:get(Calls, 1) of
                1 -> [<<"P">>];
                _ -> [<<"P">>, <<"U1">>]
            end
        end,
        Result = beamtalk_workspace_class_lock:with_discovered(Discover, fun(Keys) ->
            {Keys, beamtalk_workspace_class_lock:held()}
        end),
        ?assertEqual({[<<"P">>, <<"U1">>], [<<"P">>, <<"U1">>]}, Result)
    end.

%% BT-5824: `with_discovered_payload/2` hands `Fun` the payload of the
%% discovery that ran under the final lock set, with no further discovery.
discovered_payload_is_from_under_the_lock(_) ->
    fun() ->
        Calls = counters:new(1, []),
        Discover = fun() ->
            counters:add(Calls, 1, 1),
            N = counters:get(Calls, 1),
            Held = beamtalk_workspace_class_lock:held(),
            case N of
                1 -> {[<<"P">>], {N, Held}};
                _ -> {[<<"P">>, <<"U1">>], {N, Held}}
            end
        end,
        Result = beamtalk_workspace_class_lock:with_discovered_payload(
            Discover, fun(Keys, Payload) -> {Keys, Payload} end
        ),
        %% Before the locks, under `P`, then under the widened set.
        ?assertEqual({[<<"P">>, <<"U1">>], {3, [<<"P">>, <<"U1">>]}}, Result),
        ?assertEqual(3, counters:get(Calls, 1))
    end.

held_is_cleared_after(_) ->
    fun() ->
        beamtalk_workspace_class_lock:with_classes([<<"A">>, <<"B">>], fun() -> ok end),
        ?assertEqual([], beamtalk_workspace_class_lock:held()),
        ?assertError(
            boom, beamtalk_workspace_class_lock:with_class(<<"A">>, fun() -> error(boom) end)
        ),
        ?assertEqual([], beamtalk_workspace_class_lock:held())
    end.

%% BT-5724: a class's module is installed, and its stored source written, only
%% through the two chokepoints that take its edit lock
%% (`beamtalk_repl_loader_support:load_binary_scoped/4` and
%% `store_class_source/2`). A loader that called `code:load_binary/3` or
%% `beamtalk_workspace_meta:set_class_source/2` itself would bypass the lock.
install_goes_through_the_locked_chokepoints_test() ->
    Src = filename:join(code:lib_dir(beamtalk_workspace), "src"),
    Files = filelib:wildcard(filename:join(Src, "*.erl")),
    ?assert(length(Files) > 50),
    SourceWriters = [
        {filename:basename(F), N}
     || F <- Files,
        not lists:member(filename:basename(F), [
            "beamtalk_repl_loader_support.erl", "beamtalk_workspace_meta.erl"
        ]),
        {N, Line} <- code_lines(F),
        binary:match(Line, <<"beamtalk_workspace_meta:set_class_source(">>) =/= nomatch
    ],
    ?assertEqual([], SourceWriters),
    Loaders = [
        {filename:basename(F), N}
     || F <- filelib:wildcard(filename:join(Src, "beamtalk_repl_loader*.erl")),
        filename:basename(F) =/= "beamtalk_repl_loader_support.erl",
        {N, Line} <- code_lines(F),
        binary:match(Line, <<"code:load_binary(">>) =/= nomatch
    ],
    ?assertEqual([], Loaders).

%% `{LineNumber, Line}` for every line of `File` that is not a comment.
code_lines(File) ->
    {ok, Bin} = file:read_file(File),
    Lines = binary:split(Bin, <<"\n">>, [global]),
    [
        {N, L}
     || {N, L} <- lists:zip(lists:seq(1, length(Lines)), Lines),
        not is_comment(string:trim(L, leading))
    ].

is_comment(<<"%", _/binary>>) -> true;
is_comment(_) -> false.

%% A process holding a key shared and exclusively (an upgrade) has two monitors.
%% Deliver the reader monitor's DOWN first: the server must survive and the key
%% must be freed once the holder's DOWN follows.
reader_down_before_holder_down_keeps_server_alive(Server) ->
    fun() ->
        Self = self(),
        %% The public API refuses this nesting (BT-5896), so reach the state
        %% with raw server calls: the server must still survive it.
        Pid = spawn(fun() ->
            ok = gen_server:call(beamtalk_workspace_class_lock, {try_acquire_shared, <<"S">>}),
            ok = gen_server:call(beamtalk_workspace_class_lock, {acquire, <<"S">>}),
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end),
        receive
            {holding, Pid} -> ok
        after 5000 -> error(holder_timeout)
        end,
        #{<<"S">> := {lock, Pid, HolderMon, _, #{Pid := {ReaderMon, _}}, _}} =
            sys:get_state(Server),
        Server ! {'DOWN', ReaderMon, process, Pid, killed},
        %% A synchronous call orders the DOWN before the assertion.
        _ = sys:get_state(Server),
        ?assert(is_process_alive(Server)),
        Server ! {'DOWN', HolderMon, process, Pid, killed},
        exit(Pid, kill),
        wait_free(<<"S">>, 200),
        ?assert(is_process_alive(Server))
    end.

%% A queued exclusive request is not starved: new shared takes are refused while
%% it waits, and it is granted once the current readers leave.
queued_exclusive_is_not_starved_by_new_readers(_) ->
    fun() ->
        H = hold_shared(<<"S">>),
        Self = self(),
        Taker = spawn(fun() ->
            beamtalk_workspace_class_lock:with_class(<<"S">>, fun() -> Self ! {took, self()} end)
        end),
        wait_waiting(<<"S">>, Taker, 200),
        ?assertError(
            {class_lock_busy, <<"S">>},
            beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() ->
                error(should_not_run)
            end)
        ),
        H ! release,
        receive
            {took, Taker} -> ok
        after 5000 -> error(never_granted)
        end
    end.

%% A process already reading a key may take it shared again while an exclusive
%% request is queued behind it (the waiter waits on that reader anyway).
reader_may_reenter_while_exclusive_waits(_) ->
    fun() ->
        Self = self(),
        Reader = spawn(fun() ->
            beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() ->
                Self ! {holding, self()},
                receive
                    again -> ok
                end,
                Self !
                    {reentered,
                        beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() -> ran end)},
                receive
                    release -> ok
                end
            end)
        end),
        receive
            {holding, Reader} -> ok
        after 5000 -> error(holder_timeout)
        end,
        Taker = spawn(fun() ->
            beamtalk_workspace_class_lock:with_class(<<"S">>, fun() -> ok end)
        end),
        wait_waiting(<<"S">>, Taker, 200),
        Reader ! again,
        receive
            {reentered, ran} -> ok
        after 5000 -> error(reentry_refused)
        end,
        Reader ! release
    end.

%% An exclusive waiter killed while queued no longer refuses new readers.
dead_waiter_does_not_refuse_new_readers(_) ->
    fun() ->
        H = hold_shared(<<"S">>),
        Taker = spawn(fun() ->
            beamtalk_workspace_class_lock:with_class(<<"S">>, fun() -> ok end)
        end),
        wait_waiting(<<"S">>, Taker, 200),
        TakerMon = erlang:monitor(process, Taker),
        exit(Taker, kill),
        receive
            {'DOWN', TakerMon, process, Taker, _} -> ok
        after 5000 -> error(taker_not_killed)
        end,
        ?assertEqual(
            ran,
            beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() -> ran end)
        ),
        exit(H, kill)
    end.

%% BT-5896: a shared holder that takes another lock gets a structured error
%% (not a possible deadlock) from every entry point, and its holds are released.
shared_holder_cannot_take_further_locks(_) ->
    fun() ->
        beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() ->
            Err = fun(Fun) ->
                try
                    Fun(),
                    none
                catch
                    error:E -> E
                end
            end,
            ?assertEqual(
                {class_lock_shared_holder, [<<"X">>], [<<"S">>]},
                Err(fun() -> beamtalk_workspace_class_lock:with_class(<<"X">>, fun() -> ok end) end)
            ),
            ?assertEqual(
                {class_lock_shared_holder, [<<"X">>], [<<"S">>]},
                Err(fun() ->
                    beamtalk_workspace_class_lock:with_available([<<"X">>], fun() -> ok end)
                end)
            ),
            ?assertEqual(
                {class_lock_shared_holder, [<<"X">>], [<<"S">>]},
                Err(fun() -> beamtalk_workspace_class_lock:with_free([<<"X">>], fun() -> ok end) end)
            ),
            ?assertEqual(
                {class_lock_shared_holder, [<<"T">>], [<<"S">>]},
                Err(fun() ->
                    beamtalk_workspace_class_lock:with_free([], [<<"T">>], fun() -> ok end)
                end)
            )
        end),
        %% Nothing leaked: the process may take locks again and the key is free.
        ?assertEqual(ok, beamtalk_workspace_class_lock:with_class(<<"X">>, fun() -> ok end)),
        ?assertEqual(ok, beamtalk_workspace_class_lock:with_free([<<"S">>], fun() -> ok end))
    end.

%% Re-entering a key already held shared is still allowed, and the outer hold
%% stays registered afterwards.
shared_holder_may_reenter_its_shared_key(_) ->
    fun() ->
        beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() ->
            ?assertEqual(
                ran,
                beamtalk_workspace_class_lock:with_free([], [<<"S">>], fun() -> ran end)
            ),
            ?assertError(
                {class_lock_shared_holder, [<<"X">>], [<<"S">>]},
                beamtalk_workspace_class_lock:with_class(<<"X">>, fun() -> ok end)
            )
        end)
    end.

%% BT-5896: `queued/1` answers `[]` with no server, and when the server stops
%% during the call (it used to exit `noproc`).
queued_without_server_is_empty(Pid) ->
    fun() ->
        beamtalk_test_proc:stop(Pid),
        ?assertEqual([], beamtalk_workspace_class_lock:queued(<<"S">>))
    end.

queued_survives_server_stopping(Pid) ->
    fun() ->
        Self = self(),
        Poller = spawn(fun() ->
            Loop = fun Loop(N) ->
                _ = beamtalk_workspace_class_lock:queued(<<"S">>),
                case N of
                    0 -> Self ! {polled, self()};
                    _ -> Loop(N - 1)
                end
            end,
            try
                Loop(20000)
            catch
                Class:Reason -> Self ! {poll_crashed, Class, Reason}
            end
        end),
        beamtalk_test_proc:stop(Pid),
        receive
            {polled, Poller} -> ok;
            {poll_crashed, C, R} -> error({queued_crashed, C, R})
        after 20000 -> error(poller_timeout)
        end
    end.

%% The server learns of a killed holder from its monitor, asynchronously: poll.
wait_free(Key, 0) ->
    error({still_held, Key});
wait_free(Key, N) ->
    try beamtalk_workspace_class_lock:with_free([Key], fun() -> ok end) of
        ok -> ok
    catch
        error:{class_lock_busy, Key} ->
            %% sleep: wait for the server to see the holder's DOWN
            timer:sleep(10),
            wait_free(Key, N - 1)
    end.
