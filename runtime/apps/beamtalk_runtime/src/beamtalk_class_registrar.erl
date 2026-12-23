%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_registrar).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
The one writer of class metadata (ADR 0167 §1).

Every change of a class (a registration, a redefinition, a crash restart, a rename, a
documentation edit, a removed class-side method, a removal) is one request to this
process, and the caller waits for the answer. The requests run one at a time, so a class is
never seen half way between two of them by a third, and register-or-update is one
operation: there is no "already started" answer to act on.

Reads do not come here. They read the class's row (`beamtalk_class_metadata`).

## What the caller does, and what the registrar does

The caller builds the class's facts (`beamtalk_class_facts:new/2`), which reads the
class's module. The registrar only ever sees the result. It must not call into a module
of a class: a module's `-on_load` registers its class and waits here, and the code server
holds every other caller of that module back until the `-on_load` has returned, so the
two would wait for each other.

For the same reason the registrar never waits for a class process (it can be running a
class method that is itself waiting here), for `beamtalk_class_monitor` (its eager restart
is a request to the registrar) or for a workspace edit. It tells the first two with casts,
and `beamtalk_ets_heir` too when a class that is gone has left a table there, which can take
long to delete.
It does wait for `beamtalk_class_sup`, whose class processes start without calling
anybody, and for `beamtalk_xref`, which calls nobody.

## Lock order

From the outside in:

1. the workspace's edit executor (ADR 0157). An edit calls the registrar; the registrar
   never submits an edit;
2. the registrar;
3. the per-tag lock of `beamtalk_class_shadow_flags`. Its holders only read and write ETS
   and `persistent_term`; they never call the registrar.

A process takes them only in this order.

## A class process, and its row

A class exists for a reader once its row is there, in one `ets:insert/2`. The process is
started, and holds the registered name, just before that; a reader that finds the name
without a row treats the class as not there yet, and `sync/1` waits for the request that
is running.

A process that is killed after its start leaves a row whose owner is dead, as any crash
does, and the class monitor restarts it. A registrar that is killed in the middle of a
request is restarted by `beamtalk_runtime_sup`. It keeps no state, so nothing is lost but
that request, whose caller gets `{error, {registrar_down, Reason}}`. What the caller can find
then:

- a definition, a redefinition or an edit was made or not made: the row is one insert. What
  follows the row (the index, the `uses:` list, the compiler's copy, the announcement) may be
  missing, and making the request again completes it;
- a rename took effect as a whole or not at all: the new registrar finishes the one it finds
  begun (`finish_rename/1`). Made again after it took effect, it answers `not_running`, because
  the old name has no class any more;
- a removal is done again by its caller (`remove/2`). The removal of a crashed class's row
  (`remove_dead/1`) is not: made again it can answer `gone`, and then nobody announces it.

The new registrar also drops the class processes that have no row yet, so the class is as it
was before the request, has the monitor watch every live class again, and stops the constructor
owners of classes that are gone.

## persistent_term

Replacing or erasing a `persistent_term` key can cost a scan of every process on the
node. A first registration only adds keys (`create`); only a write over an existing
row (`update`, a restart, a removal) replaces or erases one.

## Without the runtime

Test suites start classes without the runtime's supervision tree. The request then runs in
the caller. While `beamtalk_runtime_sup` is running, only a removal does that, because a
class process that is stopped at shutdown outlives the registrar.

Embedded boot (`-mode embedded`) is not supported: it loads every module before the runtime has
created the tables that their `-on_load` writes to. Releases use `-mode interactive`.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% API
-export([
    start_link/0,
    register/2,
    create/2,
    restart/2,
    adopt/3,
    update/2,
    rename/2,
    remove_class_method/2,
    set_doc/2,
    set_method_doc/3,
    remove/2,
    remove_dead/1,
    sync/1,
    request_error/2
]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-type class_name() :: atom().
-type selector() :: atom().
-type facts() :: beamtalk_class_facts:facts().
-type view() :: beamtalk_class_publish:reflection_view().

-type request() ::
    {register, facts()}
    | {create, facts()}
    | {restart, facts()}
    | {adopt, pid(), facts()}
    | {update, facts()}
    | {rename, class_name(), class_name()}
    | {remove_class_method, class_name(), selector()}
    | {set_doc, class_name(), term()}
    | {set_method_doc, class_name(), selector(), term()}
    | {remove, class_name(), pid()}
    | {remove_dead, class_name()}
    | sync.

%%====================================================================
%% API
%%====================================================================

-doc "Start the registrar (called by `beamtalk_runtime_sup`).".
-spec start_link() -> gen_server:start_ret().
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Define the class `ClassName`: start it when it has no process, else redefine it in place.

A class that is down (its restart limit is spent) starts with a fresh restart allowance: a
define is a deliberate act (BT-6471). A refused define changes nothing.
""".
-spec register(class_name(), map()) -> {ok, pid()} | {error, term()}.
register(ClassName, ClassInfo) ->
    define(register, ClassName, ClassInfo).

%% BT-6814: a crashed class that has no module cannot be restarted, so it is gone, also when
%% its row is not removed yet. A class defined under the name is a new one, which nothing that
%% stood for the crashed class (a rename record that leads to it) may reach.
-spec forget_crashed(class_name()) -> ok.
forget_crashed(ClassName) ->
    case beamtalk_class_registry:is_gone_without_module(ClassName) of
        {true, Module} ->
            _ = beamtalk_object_class_teardown:remove_dead_class_registration(ClassName, Module),
            ok;
        false ->
            ok
    end.

-doc "`register/2` for a class that must not exist yet: `{error, {already_started, Pid}}` when it does.".
-spec create(class_name(), map()) -> {ok, pid()} | {error, term()}.
create(ClassName, ClassInfo) ->
    define(create, ClassName, ClassInfo).

-doc """
Start a crashed class again (`beamtalk_class_registry:restart_class/1`).

Held to the restart limit (`beamtalk_class_restart_limit`), checked and recorded in the one
request, so every restart sees the attempts before it (BT-6628). A class that is running
answers `{error, {already_started, Pid}}` and spends nothing. A class whose row is gone was
removed meanwhile, and is not started.
""".
-spec restart(class_name(), map()) -> {ok, pid()} | {error, term()}.
restart(ClassName, ClassInfo) ->
    define(restart, ClassName, ClassInfo).

-doc "Publish the class whose process `Pid` the caller has started itself, linked (tests).".
-spec adopt(class_name(), pid(), map()) -> {ok, pid()} | {error, term()}.
adopt(ClassName, Pid, ClassInfo) ->
    beamtalk_class_publish:warn_if_unindexed(ClassName, ClassInfo),
    call({adopt, Pid, beamtalk_class_facts:new(ClassName, ClassInfo)}).

-doc """
Redefine the running class `ClassName`. `{ok, Fields}` with its instance variables;
`{error, not_running}` when it has no process, and nothing is changed.
""".
-spec update(class_name(), map()) -> {ok, [atom()]} | {error, not_running | term()}.
update(ClassName, ClassInfo) ->
    define(update, ClassName, ClassInfo).

-spec define(register | create | restart | update, class_name(), map()) ->
    {ok, pid() | [atom()]} | {error, term()}.
define(Operation, ClassName, ClassInfo) ->
    %% ADR 0153 Phase 3: a module with a different `module_abi` is refused before
    %% anything is changed.
    case beamtalk_module_abi:check_class_info_abi(ClassName, ClassInfo) of
        ok ->
            Module = maps:get(module, ClassInfo, ClassName),
            case beamtalk_code_switch:registering(Module) of
                ok ->
                    define_accepted(Operation, ClassName, ClassInfo);
                system_limit ->
                    {error, beamtalk_late_spawn:no_room_error(ClassName, register)}
            end;
        {error, _} = Refused ->
            Refused
    end.

-spec define_accepted(register | create | restart | update, class_name(), map()) ->
    {ok, pid() | [atom()]} | {error, term()}.
define_accepted(Operation, ClassName, ClassInfo) ->
    ok = forget_crashed(ClassName),
    Answer = call({Operation, beamtalk_class_facts:new(ClassName, ClassInfo)}),
    case Answer of
        {ok, _} -> beamtalk_class_publish:warn_if_unindexed(ClassName, ClassInfo);
        {error, _} -> ok
    end,
    Answer.

-doc """
Move the running class `OldName` to `NewName`, same process. See
`beamtalk_object_class:rename/2` for what moves.
""".
-spec rename(class_name(), class_name()) ->
    {ok, pid()} | {error, not_running | {already_registered, class_name()} | term()}.
rename(OldName, NewName) ->
    call({rename, OldName, NewName}).

-doc """
Remove the class-side runtime fun `Selector` (a `ClassBuilder classMethods:` fun). A send
then finds an inherited method, or none. `absent` when the class has no such fun.
""".
-spec remove_class_method(class_name(), selector()) -> removed | absent | {error, term()}.
remove_class_method(ClassName, Selector) ->
    call({remove_class_method, ClassName, Selector}).

-doc "Set the class doc (ADR 0033).".
-spec set_doc(class_name(), term()) -> ok | {error, class_not_found | term()}.
set_doc(ClassName, Doc) ->
    call({set_doc, ClassName, Doc}).

-doc "Set the doc of one instance method (ADR 0033).".
-spec set_method_doc(class_name(), selector(), term()) -> ok | {error, class_not_found | term()}.
set_method_doc(ClassName, Selector, Doc) ->
    call({set_method_doc, ClassName, Selector, Doc}).

-doc """
Remove everything the class process `Pid` holds of the class: its registered name, its row
and what hangs off it. `ClassName` is the name to use when the pid is not on record any
more. A class that was defined again under the name keeps what is its own.
""".
-spec remove(class_name(), pid()) -> ok.
remove(ClassName, Pid) ->
    case call({remove, ClassName, Pid}) of
        ok -> ok;
        %% A removal must not be lost with the registrar. Each step of it deletes only what
        %% `Pid` wrote, so it is safe to do again, and here.
        {error, _} -> handle({remove, ClassName, Pid})
    end.

-doc """
Remove the row of a class whose process is dead: `ok` when this call removed it, `gone`
when there was nothing to remove, `{alive, Pid}` when the class is running again.
""".
-spec remove_dead(class_name()) -> ok | gone | {alive, pid()} | {error, term()}.
remove_dead(ClassName) ->
    call({remove_dead, ClassName}).

-doc """
Wait until the requests that were made before this one are done, for at most `Timeout` ms.
""".
-spec sync(timeout()) -> ok | {error, timeout | term()}.
sync(Timeout) ->
    call(sync, Timeout).

-doc """
The structured error for a request on `ClassName` that answered `{error, Reason}`:
`class_unavailable`, with the reason in its details.
""".
-spec request_error(class_name(), term()) -> #beamtalk_error{}.
request_error(ClassName, Reason) ->
    beamtalk_error:with_details(
        beamtalk_error:with_message(
            beamtalk_error:new(class_unavailable, ClassName),
            <<"The change of the class did not complete">>
        ),
        #{reason => Reason}
    ).

%% A change waits without a bound. It waits for nothing that can wait for its caller (see
%% the module doc), and a caller that gave up would not know what became of its change.
-spec call(request()) -> term().
call(Request) ->
    call(Request, infinity).

-spec call(request(), timeout()) -> term().
call(Request, Timeout) ->
    case whereis(?MODULE) of
        undefined ->
            call_missing(Request);
        Self when Self =:= self() ->
            handle(Request);
        Pid ->
            try
                gen_server:call(Pid, Request, Timeout)
            catch
                exit:{timeout, {gen_server, call, _}} -> {error, timeout};
                exit:{Reason, {gen_server, call, _}} -> {error, {registrar_down, Reason}}
            end
    end.

-spec call_missing(request()) -> term().
call_missing(Request) ->
    case whereis(beamtalk_runtime_sup) of
        undefined -> handle(Request);
        _ when element(1, Request) =:= remove -> handle(Request);
        _ -> {error, {registrar_down, noproc}}
    end.

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    ok = beamtalk_logging_config:set_domain(runtime),
    ok = beamtalk_class_metadata:new(),
    ok = beamtalk_class_registry:ensure_pid_table(),
    lists:foreach(fun finish_rename/1, beamtalk_class_registry:unfinished_renames()),
    ok = drop_unfinished_starts(),
    ok = finish_definitions(),
    ok = beamtalk_constructor_owner:forget_gone_classes(),
    {ok, no_state}.

%% A registrar killed while it renamed a class leaves the mark it set. The class's process
%% tells how far it came: it holds the old name (nothing was changed), none (it gets the old
%% name back) or the new one (the rename is made again, and ends). A rename that cannot be
%% finished must not keep the registrar from starting.
-spec finish_rename({class_name(), pid()}) -> ok.
finish_rename({OldName, Registrar}) ->
    try
        case beamtalk_class_metadata:lookup_owner(OldName) of
            {ok, Pid} -> finish_rename(OldName, renamed_to(OldName, Pid), Pid);
            not_found -> settle_rename(OldName)
        end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_ERROR("Unfinished class rename could not be completed", #{
                class => OldName,
                error_class => Class,
                reason => Reason,
                stacktrace => Stacktrace,
                domain => [beamtalk, runtime]
            })
    end,
    beamtalk_class_registry:clear_renaming(OldName, Registrar).

-spec finish_rename(class_name(), class_name() | unknown, pid()) -> ok.
finish_rename(OldName, OldName, _Pid) ->
    ok;
finish_rename(OldName, unknown, Pid) ->
    try erlang:register(beamtalk_class_registry:registry_name(OldName), Pid) of
        true -> ok
    catch
        %% It died, so the class is a crashed one.
        error:badarg -> ok
    end;
finish_rename(OldName, NewName, Pid) ->
    move_class(OldName, NewName, Pid).

%% A process that died since holds no name. Its second row, if there is one, has the new name.
-spec renamed_to(class_name(), pid()) -> class_name() | unknown.
renamed_to(OldName, Pid) ->
    case beamtalk_class_registry:registered_class_name(Pid) of
        unknown ->
            Crashed = beamtalk_class_metadata:crashed(),
            case [Name || {Name, Owner} <- Crashed, Owner =:= Pid, Name =/= OldName] of
                [NewName] -> NewName;
                [] -> unknown
            end;
        Name ->
            Name
    end.

%% A registrar killed right after it wrote a row has not ended an earlier class's rename away
%% from the name, nor told the monitor. Both can be done again for every live class: to watch a
%% process that is watched already changes nothing. A class that has crashed is left to the
%% next lookup, which restarts it: after a stop and start of the runtime there is a row for every
%% class of before, and none of them is to come back by itself.
-spec finish_definitions() -> ok.
finish_definitions() ->
    lists:foreach(
        fun({Name, Pid}) ->
            ok = beamtalk_class_registry:forget_renames_from(Name),
            ok = beamtalk_class_monitor:watch(Name, Pid)
        end,
        beamtalk_class_registry:loaded_class_entries()
    ).

%% A registrar killed between the start of a class process and its row leaves a process that
%% holds the class's name and does not own its row. Without that process the class is what it
%% was: a crashed one, which the next lookup restarts, or none.
-spec drop_unfinished_starts() -> ok.
drop_unfinished_starts() ->
    lists:foreach(
        fun(Pid) ->
            Name = beamtalk_class_registry:registered_class_name(Pid),
            case Name =:= unknown orelse beamtalk_class_metadata:lookup_owner(Name) of
                true ->
                    ok;
                {ok, Pid} ->
                    ok;
                _ ->
                    ok = release_name(Name, Pid),
                    true = exit(Pid, kill)
            end
        end,
        beamtalk_class_sup:class_processes()
    ).

handle_call(Request, _From, State) ->
    {reply, handle(Request), State}.

handle_cast(_Message, State) ->
    {noreply, State}.

handle_info(_Message, State) ->
    {noreply, State}.

%% A request that raises (a definition that is not well formed) is its caller's error. It
%% must not take the registrar down with the requests that wait behind it.
-spec handle(request()) -> term().
handle(Request) ->
    try
        run(Request)
    catch
        Class:Reason:Stacktrace ->
            ?LOG_ERROR("Class registrar request failed", #{
                request => request_name(Request),
                error_class => Class,
                reason => Reason,
                stacktrace => Stacktrace,
                domain => [beamtalk, runtime]
            }),
            {error, {Reason, Stacktrace}}
    end.

-spec request_name(request()) -> term().
request_name({adopt, _Pid, #{name := Name}}) -> {adopt, Name};
request_name({Operation, #{name := Name}}) -> {Operation, Name};
request_name(Request) when is_tuple(Request) -> {element(1, Request), element(2, Request)};
request_name(Request) -> Request.

%%====================================================================
%% Requests
%%====================================================================

-spec run(request()) -> term().
run({register, #{name := Name} = Facts}) ->
    case state_of(Name) of
        {running, Pid} ->
            case update_running(Facts, Pid) of
                {ok, _Fields} -> {ok, Pid};
                {error, _} = Refused -> Refused
            end;
        {unpublished, Pid} ->
            publish_new(Facts, Pid);
        not_running ->
            start_new(Facts)
    end;
run({create, #{name := Name} = Facts}) ->
    case state_of(Name) of
        {running, Pid} -> {error, {already_started, Pid}};
        {unpublished, Pid} -> publish_new(Facts, Pid);
        not_running -> start_new(Facts)
    end;
run({restart, #{name := Name} = Facts}) ->
    case state_of(Name) of
        {running, Pid} -> {error, {already_started, Pid}};
        {unpublished, Pid} -> publish_new(Facts, Pid);
        not_running -> restart_dead(Facts)
    end;
run({adopt, Pid, Facts}) ->
    publish_new(Facts, Pid);
run({update, #{name := Name} = Facts}) ->
    case state_of(Name) of
        {running, Pid} -> update_running(Facts, Pid);
        _ -> {error, not_running}
    end;
run({rename, OldName, NewName}) ->
    case state_of(OldName) of
        {running, Pid} -> rename_running(OldName, NewName, Pid);
        _ -> {error, not_running}
    end;
run({remove_class_method, Name, Selector}) ->
    case beamtalk_class_metadata:lookup_class_method_fun(Name, Selector) of
        error -> absent;
        {ok, _} -> drop_class_method(Name, Selector)
    end;
run({set_doc, Name, Doc}) ->
    edit_view(Name, fun(View) -> View#{doc := Doc} end);
run({set_method_doc, Name, Selector, Doc}) ->
    %% BT-3832: the doc is part of the published CompiledMethod record.
    edit_view(Name, fun(#{method_docs := Docs} = View) ->
        View#{method_docs := Docs#{Selector => Doc}}
    end);
run({remove, Name, Pid}) ->
    remove_owned(Name, Pid);
run({remove_dead, Name}) ->
    remove_dead_class(Name);
run(sync) ->
    ok.

%% `unpublished`: the name is held by a process that has no row. A process that was started
%% while a killed registrar's successor looked for them (`drop_unfinished_starts/0`) is left.
-spec state_of(class_name()) -> {running | unpublished, pid()} | not_running.
state_of(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        undefined ->
            not_running;
        Pid ->
            case beamtalk_class_metadata:lookup_owner(Name) of
                {ok, Pid} -> {running, Pid};
                _ -> {unpublished, Pid}
            end
    end.

%%--------------------------------------------------------------------
%% Start
%%--------------------------------------------------------------------

-spec start_new(facts()) -> {ok, pid()} | {error, term()}.
start_new(#{name := Name} = Facts) ->
    WasDown = beamtalk_class_restart_limit:check(Name) =/= ok,
    case start_and_publish(Facts) of
        {ok, _} = Started when WasDown ->
            ok = beamtalk_class_restart_limit:forget(Name),
            Started;
        Answer ->
            Answer
    end.

-spec restart_dead(facts()) -> {ok, pid()} | {error, term()}.
restart_dead(#{name := Name} = Facts) ->
    case beamtalk_class_metadata:lookup_owner(Name) of
        not_found ->
            {error, {no_module_for_class, Name}};
        {ok, _DeadOwner} ->
            case beamtalk_class_restart_limit:check(Name) of
                ok ->
                    %% An attempt counts whether or not it succeeds.
                    try
                        start_and_publish(Facts)
                    after
                        ok = beamtalk_class_restart_limit:record(Name)
                    end;
                {error, _} = Spent ->
                    Spent
            end
    end.

-spec start_and_publish(facts()) -> {ok, pid()} | {error, term()}.
start_and_publish(#{name := Name} = Facts) ->
    case start_process(Name) of
        {ok, Pid} -> publish_new(Facts, Pid);
        {error, _} = Failed -> Failed
    end.

-spec start_process(class_name()) -> {ok, pid()} | {error, term()}.
start_process(Name) ->
    case whereis(beamtalk_class_sup) of
        undefined ->
            case whereis(beamtalk_runtime_sup) of
                undefined ->
                    ok;
                _ ->
                    ?LOG_WARNING("beamtalk_class_sup not running: class starts unsupervised", #{
                        class => Name, domain => [beamtalk, runtime]
                    })
            end,
            beamtalk_object_class:start_process(nolink, Name);
        _ ->
            beamtalk_class_sup:start_child(Name)
    end.

%% Publish the first row of the process `Pid`. When that fails, a name that had no class has
%% none afterwards. A class that was there, but crashed, stays: its row then names a dead
%% process, so the class can still be recovered (`beamtalk_class_registry:ensure_class/1`).
-spec publish_new(facts(), pid()) -> {ok, pid()} | {error, term()}.
publish_new(#{name := Name, meta := Meta, uses := Uses} = Facts, Pid) ->
    {MethodXref, StateVarXref} = XrefInputs = maps:get(xref_inputs, Facts),
    Existed = beamtalk_class_metadata:lookup_owner(Name) =/= not_found,
    try
        View = with_current_superclass(beamtalk_class_facts:view(Facts)),
        %% The pid index first: a reader that finds the row can name its process.
        ok = beamtalk_class_registry:record_class_pid(Pid, Name),
        ok = beamtalk_class_publish:publish_class(
            create,
            View#{owner => Pid},
            Meta,
            maps:get(is_constructible, Facts),
            XrefInputs
        ),
        %% The class holds the name now, so an earlier class's rename away from it is history.
        ok = beamtalk_class_registry:forget_renames_from(Name),
        ok = notify_compiler(Name, Meta),
        ok = index(Name, fun() -> beamtalk_class_publish:register_xref(Name, MethodXref) end),
        ok = index(Name, fun() ->
            beamtalk_class_publish:register_state_var_xref(Name, StateVarXref)
        end),
        ok = beamtalk_protocol_registry:register_uses(Name, Uses)
    of
        ok ->
            %% The monitor sees a process that died meanwhile too, and restarts it.
            ok = beamtalk_class_monitor:watch(Name, Pid),
            ok = announce_loaded(Name),
            {ok, Pid}
    catch
        Class:Reason:Stacktrace ->
            case Existed of
                true -> ok = release_name(Name, Pid);
                false -> ok = remove_owned(Name, Pid)
            end,
            %% Not `gen_server:stop/1`: the registrar never waits for a class process, and
            %% there is nothing left for its `terminate/2` to remove.
            true = erlang:unlink(Pid),
            true = exit(Pid, kill),
            erlang:raise(Class, Reason, Stacktrace)
    end.

%% Write to the cross-reference index. A `beamtalk_xref` that dies meanwhile does not undo the
%% definition: the class's row is in place and holds the same rows, and a new `beamtalk_xref`
%% builds its index from the rows of all classes (`beamtalk_xref:init/1`).
-spec index(class_name(), fun(() -> ok)) -> ok.
index(Name, Write) ->
    try
        Write()
    catch
        exit:{Reason, {gen_server, call, _}} ->
            ?LOG_WARNING("Cross-reference index went down during a class definition", #{
                class => Name, reason => Reason, domain => [beamtalk, runtime]
            }),
            ok
    end.

%% ADR 0050 Phase 3. A class without a meta map has nothing the compiler can use.
-spec notify_compiler(class_name(), map()) -> ok.
notify_compiler(_Name, Meta) when map_size(Meta) =:= 0 ->
    ok;
notify_compiler(Name, Meta) ->
    beamtalk_class_publish:notify_compiler_server_register(Name, Meta).

%% ADR 0093 §2: announced after the commit, so a subscriber that reads the class finds it.
%% The method set of the class may be new, which can change what conforms to a protocol.
-spec announce_loaded(class_name()) -> ok.
announce_loaded(Name) ->
    beamtalk_protocol_registry:invalidate_conforms_cache(),
    beamtalk_class_publish:announce_class_lifecycle('ClassLoaded', Name).

%% A definition names its superclass as its source does, or as it was when the definer looked.
%% When no class has that name and one was renamed away from it, that class is meant
%% (BT-6544, BT-6558). A class that took the name since is the superclass, as for a class
%% object that holds the name.
-spec with_current_superclass(view()) -> view().
with_current_superclass(#{superclass := none} = View) ->
    View;
with_current_superclass(#{superclass := Superclass} = View) ->
    case beamtalk_class_registry:current_name(Superclass) of
        {ok, Current} -> View#{superclass := Current};
        not_found -> View
    end.

%%--------------------------------------------------------------------
%% Redefinition and edits
%%--------------------------------------------------------------------

-spec update_running(facts(), pid()) -> {ok, [atom()]} | {error, term()}.
update_running(#{name := Name, module := Module} = Facts, Pid) ->
    {ok, #{module := OldModule} = Old} = beamtalk_class_facts:current_view(Name),
    case beamtalk_class_registry:validate_class_update(Name, OldModule, #{module => Module}) of
        {error, _} = Refused ->
            Refused;
        ok ->
            New = with_current_superclass(beamtalk_class_facts:view(Facts, Old)),
            %% Before the row changes, so a send that finds the new row is handled after it.
            ok = beamtalk_object_class:code_replaced(Pid),
            replace(Facts, Old, New),
            {ok, maps:get(fields, New)}
    end.

%% ADR 0082: a reload reconciles memory with the definition, and the definition wins: one
%% insert replaces the whole row, so a reader never sees some of it old and some new.
-spec replace(facts(), view(), view()) -> ok.
replace(#{name := Name, meta := Meta, uses := Uses} = Facts, Old, New) ->
    {MethodXref, StateVarXref} = XrefInputs = maps:get(xref_inputs, Facts),
    ok = beamtalk_class_publish:publish_class(
        reload, New, Meta, maps:get(is_constructible, Facts), XrefInputs
    ),
    ok = warn_about_subclasses(Name, Old, New),
    ok = notify_compiler(Name, Meta),
    ok = index(Name, fun() -> beamtalk_class_publish:refresh_xref(Name, MethodXref) end),
    %% `refresh_xref/2` has purged the state-variable rows with the others.
    ok = index(Name, fun() ->
        beamtalk_class_publish:register_state_var_xref(Name, StateVarXref)
    end),
    ok = beamtalk_protocol_registry:register_uses(Name, Uses),
    announce_loaded(Name).

%% What a loaded subclass was compiled against, and this change has changed (BT-4126, BT-6769).
-spec warn_about_subclasses(class_name(), view(), view()) -> ok.
warn_about_subclasses(
    Name,
    #{class_methods := OldClass, instance_methods := OldInstance},
    #{class_methods := NewClass, instance_methods := NewInstance}
) ->
    beamtalk_class_publish:warn_stale_subclass_constructors(Name, OldClass, NewClass),
    beamtalk_sealed_methods:warn_newly_sealed(Name, class, OldClass, NewClass),
    beamtalk_sealed_methods:warn_newly_sealed(Name, instance, OldInstance, NewInstance).

-spec edit_view(class_name(), fun((view()) -> view())) -> ok | {error, class_not_found}.
edit_view(Name, Edit) ->
    case beamtalk_class_facts:current_view(Name) of
        {ok, View} -> beamtalk_class_publish:publish_reflection(Edit(View));
        not_found -> {error, class_not_found}
    end.

-spec drop_class_method(class_name(), selector()) -> removed.
drop_class_method(Name, Selector) ->
    {ok, #{class_methods := Methods} = Old} = beamtalk_class_facts:current_view(Name),
    %% A fun that shadows a compiled method is in the funs table alone. Removing it leaves
    %% the compiled entry, with its source and types, in place.
    IsFun = beamtalk_class_publish:is_runtime_fun_info(maps:get(Selector, Methods, undefined)),
    New =
        case IsFun of
            true ->
                ok = beamtalk_class_publish:purge_xref_method(Name, true, Selector),
                lists:foldl(
                    fun(Key, View) ->
                        maps:update_with(Key, fun(M) -> maps:remove(Selector, M) end, View)
                    end,
                    Old,
                    [
                        class_methods,
                        class_method_source,
                        class_method_signatures,
                        class_method_docs,
                        class_method_return_types
                    ]
                );
            false ->
                Old
        end,
    ok = beamtalk_class_publish:publish_reflection(New),
    ok = beamtalk_class_publish:notify_hot_patch(New),
    beamtalk_protocol_registry:invalidate_conforms_cache(),
    removed.

%%--------------------------------------------------------------------
%% Rename
%%--------------------------------------------------------------------

-spec rename_running(class_name(), class_name(), pid()) -> {ok, pid()} | {error, term()}.
rename_running(OldName, NewName, Pid) ->
    NewRegName = beamtalk_class_registry:registry_name(NewName),
    case erlang:whereis(NewRegName) of
        undefined ->
            %% BT-6501: marked before the name goes, so a reader that finds the class alive
            %% and nameless waits for the rename (`beamtalk_class_registry:recover_class/1`).
            ok = beamtalk_class_registry:mark_renaming(OldName, self()),
            try move_name(beamtalk_class_registry:registry_name(OldName), NewRegName, Pid) of
                true ->
                    ok = move_class(OldName, NewName, Pid),
                    {ok, Pid};
                false ->
                    %% Killed meanwhile. The class is still `OldName`'s.
                    {error, not_running}
            after
                ok = beamtalk_class_registry:clear_renaming(OldName, self())
            end;
        _ ->
            {error, {already_registered, NewName}}
    end.

%% Only the registrar registers class names, so the one thing that can fail here is the
%% process: a dead one has lost its name and can take no other.
-spec move_name(atom(), atom(), pid()) -> boolean().
move_name(OldRegName, NewRegName, Pid) ->
    try
        true = erlang:unregister(OldRegName),
        true = erlang:register(NewRegName, Pid)
    catch
        error:badarg -> false
    end.

%% Every step can be made again: `finish_rename/1` starts from the first one. The old row
%% goes last, because it is what the others read.
-spec move_class(class_name(), class_name(), pid()) -> ok.
move_class(OldName, NewName, Pid) ->
    {ok, View} = beamtalk_class_facts:current_view(OldName),
    {ok, Row} = beamtalk_class_metadata:snapshot(OldName),
    Uses = beamtalk_protocol_registry:used_protocols(OldName),
    %% The row first, then the pid index: the class process can be dispatching meanwhile, and
    %% finds its facts by the name the index gives. `OldName`'s row goes last.
    ok = beamtalk_class_publish:publish_class(
        create,
        View#{name := NewName, owner => Pid},
        moved_meta(Row),
        maps:get(is_constructible, Row),
        %% The index keeps no rows under the new name, so the row holds none to rebuild.
        {[], []}
    ),
    ok = beamtalk_class_registry:record_class_pid(Pid, NewName),
    ok = beamtalk_class_registry:forget_renames_from(NewName),
    %% BT-6479: a class object that holds `OldName` follows the rename by name.
    ok = beamtalk_class_registry:record_rename(OldName, NewName),
    %% BT-4552: a class object taken before a crash and the rename recovers to this class.
    ok = beamtalk_class_registry:move_class_pids(
        beamtalk_class_registry:dead_pids_named(OldName), OldName, NewName
    ),
    ok = beamtalk_protocol_registry:register_uses(NewName, Uses),
    %% BT-6544: before the old row goes, so a walk up from a subclass finds a row at
    %% either name.
    lists:foreach(
        fun(Subclass) -> beamtalk_class_metadata:reparent(Subclass, OldName, NewName) end,
        beamtalk_class_metadata:match_subclasses(OldName)
    ),
    _ = beamtalk_class_metadata:delete_if_owner(OldName, Pid),
    ok = settle_rename(OldName),
    beamtalk_class_monitor:renamed(OldName, NewName, Pid).

%% What is left under the old name once its row is gone. ADR 0167 §4: what the class's
%% constructors made follows it. Here and not in the caller of the rename: a class that is
%% defined under the old name next would take the owner and its tables for its own.
-spec settle_rename(class_name()) -> ok.
settle_rename(OldName) ->
    ok = beamtalk_protocol_registry:unregister_uses(OldName),
    ok = beamtalk_constructor_owner:class_gone(OldName),
    beamtalk_protocol_registry:invalidate_conforms_cache().

%% The facts that come from a compiled module's meta, as the old row holds them, in the shape
%% `beamtalk_class_publish:publish_class/5` reads.
-spec moved_meta(#{atom() => term()}) -> map().
moved_meta(Row) ->
    maps:filter(
        fun(_Key, Value) -> Value =/= undefined end,
        #{
            direct_constructors => maps:get(direct_constructors, Row),
            defines_user_class_new1 => maps:get(defines_user_class_new1, Row),
            defines_user_class_new0 => maps:get(defines_user_class_new0, Row),
            process_bound_class_selectors => maps:get(process_bound_selectors, Row)
        }
    ).

%%--------------------------------------------------------------------
%% Removal
%%--------------------------------------------------------------------

%% The name goes with the row: a define that runs next starts its own process, and does not
%% take the one that is stopping for its class.
-spec remove_owned(class_name(), pid()) -> ok.
remove_owned(GivenName, Pid) ->
    Name =
        case beamtalk_class_registry:class_name_for_pid(Pid) of
            {ok, Known} -> Known;
            not_found -> GivenName
        end,
    ok = release_name(Name, Pid),
    _ = beamtalk_class_metadata:delete_if_owner(Name, Pid),
    ok = beamtalk_class_registry:forget_class_pids(Pid, Name),
    %% BT-6250: a removed class is not a crash loop.
    ok = beamtalk_class_restart_limit:forget(Name),
    %% Here and not in the caller, as for a rename (`settle_rename/1`): a class defined under
    %% the name next would keep the owner and the tables of this one.
    beamtalk_constructor_owner:class_gone(Name).

-spec release_name(class_name(), pid()) -> ok.
release_name(Name, Pid) ->
    case beamtalk_class_registry:whereis_class(Name) of
        Pid ->
            try erlang:unregister(beamtalk_class_registry:registry_name(Name)) of
                true -> ok
            catch
                %% It died since, and its name went with it.
                error:badarg -> ok
            end;
        _ ->
            ok
    end.

-spec remove_dead_class(class_name()) -> ok | gone | {alive, pid()}.
remove_dead_class(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            {alive, Pid};
        undefined ->
            Answer =
                case beamtalk_class_metadata:lookup_owner(Name) of
                    {ok, Owner} ->
                        true = beamtalk_class_metadata:delete_if_owner(Name, Owner),
                        %% As in `remove_owned/2`.
                        beamtalk_constructor_owner:class_gone(Name);
                    not_found ->
                        gone
                end,
            %% BT-6470: a class that was removed starts with a full allowance when it is
            %% defined again, however it died.
            ok = beamtalk_class_restart_limit:forget(Name),
            ok = beamtalk_class_registry:forget_dead_incarnations(Name),
            Answer
    end.
