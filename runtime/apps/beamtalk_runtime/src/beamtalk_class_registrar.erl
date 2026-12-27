%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_registrar).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
The one writer of class metadata (ADR 0167 §1).

Every change of a class (a registration, a redefinition, a rename, a
documentation edit, a removed class-side method, a removal) is one request to this
process, and the caller waits for the answer. The requests run one at a time, so a class is
never seen half way between two of them by a third, and register-or-update is one
operation.

Reads do not come here. They read the class's row (`beamtalk_class_metadata`).

## What the caller does, and what the registrar does

The caller builds the class's facts (`beamtalk_class_facts:new/2`), which reads the
class's module. The registrar only ever sees the result. It must not call into a module
of a class: a module's `-on_load` registers its class and waits here, and the code server
holds every other caller of that module back until the `-on_load` has returned, so the
two would wait for each other.

For the same reason the registrar never waits for a workspace edit: an edit waits here. It
tells `beamtalk_ets_heir` with a cast when a class that is gone has left a table there, which
can take long to delete. It does wait for `beamtalk_xref`, which calls nobody.

## Lock order

From the outside in:

1. the workspace's edit executor (ADR 0157). An edit calls the registrar; the registrar
   never submits an edit;
2. the registrar;
3. the per-tag lock of `beamtalk_class_shadow_flags`. Its holders only read and write ETS
   and `persistent_term`; they never call the registrar.

A process takes them only in this order.

## A class is its row

A class exists from the one `ets:insert/2` that writes its row until the row is deleted
(`beamtalk_class_registry:class_exists/1`). It has no process, so nothing can crash, and no
class is ever restarted.

A registrar that is killed in the middle of a request is restarted by `beamtalk_runtime_sup`.
It keeps no state, so nothing is lost but that request, whose caller gets
`{error, {registrar_down, Reason}}`. What the caller can find then:

- a definition, a redefinition or an edit was made or not made: the row is one insert. What
  follows the row (the index, the `uses:` list, the compiler's copy, the announcement) may be
  missing, and making the request again completes it. A redefinition can also leave the records
  of methods the class no longer has, so `Foo >> #sel` answers one, until then (BT-7070);
- a rename took effect as a whole or not at all: the new registrar finishes the one it finds
  begun (`finish_rename/1`). Made again after it took effect, it answers `class_not_found`,
  because the old name has no class any more;
- a removal took effect when the row is gone: its caller announces it, and the new registrar
  drops what still hangs off the class (`finish_unfinished/0`).

The new registrar also stops the constructor owners of classes that are gone.

## persistent_term

Replacing or erasing a `persistent_term` key can cost a scan of every process on the
node. A first registration only adds keys (`create`); only a write over an existing
row (`update`, a removal) replaces or erases one.

## Without the runtime

Test suites define classes without the runtime's supervision tree. The request then runs in
the caller, which also creates and owns the class tables that do not exist yet
(`ensure_tables/0`).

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
    update/2,
    rename/2,
    restore_rename/2,
    reparent_subclasses_of/2,
    remove_class_method/2,
    set_doc/2,
    set_method_doc/3,
    remove/1,
    assume/1,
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
    | {update, facts()}
    | {rename, class_name(), class_name()}
    | {restore_rename, class_name(), class_name()}
    | {reparent_subclasses, class_name(), class_name()}
    | {remove_class_method, class_name(), selector()}
    | {set_doc, class_name(), term()}
    | {set_method_doc, class_name(), selector(), term()}
    | {remove, class_name()}
    | {assume, [beamtalk_class_assumptions:assumption()]}
    | sync.

%%====================================================================
%% API
%%====================================================================

-doc "Start the registrar (called by `beamtalk_runtime_sup`).".
-spec start_link() -> gen_server:start_ret().
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Define the class `ClassName`: make it when there is no class of that name, else redefine it
in place. Answers the name. A refused define changes nothing.
""".
-spec register(class_name(), map()) -> {ok, class_name()} | {error, term()}.
register(ClassName, ClassInfo) ->
    define(register, ClassName, ClassInfo).

-doc "`register/2` for a class that must not exist yet: `{error, {already_started, ClassName}}` when it does.".
-spec create(class_name(), map()) -> {ok, class_name()} | {error, term()}.
create(ClassName, ClassInfo) ->
    define(create, ClassName, ClassInfo).

-doc """
Redefine the class `ClassName`. `{ok, Fields}` with its instance variables;
`{error, class_not_found}` when there is none, and nothing is changed.
""".
-spec update(class_name(), map()) -> {ok, [atom()]} | {error, class_not_found | term()}.
update(ClassName, ClassInfo) ->
    define(update, ClassName, ClassInfo).

-spec define(register | create | update, class_name(), map()) ->
    {ok, class_name() | [atom()]} | {error, term()}.
define(Operation, ClassName, ClassInfo) ->
    %% ADR 0153 Phase 3: a module with a different `module_abi` is refused before
    %% anything is changed, and so is a stdlib module that replaces a method compiled
    %% code stands in for (BT-7071).
    case check_loadable(ClassName, ClassInfo) of
        ok ->
            Module = maps:get(module, ClassInfo, ClassName),
            case beamtalk_code_switch:registering(Module) of
                ok ->
                    define_accepted(Operation, ClassName, ClassInfo);
                system_limit ->
                    {error, beamtalk_late_spawn:no_room_error(ClassName, register)}
            end;
        {error, _} = Refused ->
            %% BT-7120: compiled code may call this module directly. It has to look the class up now,
            %% to say that there is none, and why.
            ok = beamtalk_class_guard:change(ClassName, refused),
            Refused
    end.

-spec check_loadable(class_name(), map()) -> ok | {error, #beamtalk_error{}}.
check_loadable(ClassName, ClassInfo) ->
    case beamtalk_module_abi:check_class_info_abi(ClassName, ClassInfo) of
        ok -> beamtalk_inlined_method:check_load(ClassName, ClassInfo);
        {error, _} = Refused -> Refused
    end.

-spec define_accepted(register | create | update, class_name(), map()) ->
    {ok, class_name() | [atom()]} | {error, term()}.
define_accepted(Operation, ClassName, ClassInfo) ->
    Answer = call({Operation, beamtalk_class_facts:new(ClassName, ClassInfo)}),
    case Answer of
        {ok, _} -> beamtalk_class_publish:warn_if_unindexed(ClassName, ClassInfo);
        {error, _} -> ok
    end,
    Answer.

-doc """
Rename the class `OldName` to `NewName`. See
`beamtalk_object_class:rename/2` for what moves.
""".
-spec rename(class_name(), class_name()) ->
    {ok, class_name()} | {error, class_not_found | {already_registered, class_name()} | term()}.
rename(OldName, NewName) ->
    call({rename, OldName, NewName}).

-doc """
Record again that the class `OldName` is named `NewName` now (BT-7189): a class that took the
old name for a while ended the record (`create_class/2`), and is gone as if it had never been.
`not_recorded` when a class has the old name, or none has the new one.
""".
-spec restore_rename(class_name(), class_name()) -> ok | not_recorded | {error, term()}.
restore_rename(OldName, NewName) ->
    call({restore_rename, OldName, NewName}).

-doc """
Make `NewName` the superclass of the classes whose superclass is `OldName`, after a rename
that defined the class again under `NewName`. The subclasses with a source were compiled
again with it; this is for the others, which have only their row (BT-7105).
""".
-spec reparent_subclasses_of(class_name(), class_name()) -> ok | {error, term()}.
reparent_subclasses_of(OldName, NewName) ->
    call({reparent_subclasses, OldName, NewName}).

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
Remove the class `ClassName`: its row and what hangs off it, and announce `ClassRemoved`. `ok` when this call removed it,
`gone` when there is no such class.
""".
-spec remove(class_name()) -> ok | gone | {error, term()}.
remove(ClassName) ->
    Existed = class_exists(ClassName),
    case call({remove, ClassName}) of
        {error, {registrar_down, _}} = Down ->
            %% The row is what a class is. Once it is gone the removal took effect; the next
            %% registrar drops the rest.
            case Existed andalso not class_exists(ClassName) of
                true -> announce_removed(ClassName);
                false -> Down
            end;
        Answer ->
            Answer
    end.

-doc """
Keep what a module relies on (`beamtalk_class_assumptions:record/1`). A request, so that it is made
before or after each change of a class and never during one.
""".
-spec assume([beamtalk_class_assumptions:assumption()]) -> ok | {error, term()}.
assume(Assumptions) ->
    call({assume, Assumptions}).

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
        undefined ->
            ok = ensure_tables(),
            handle(Request);
        _ ->
            {error, {registrar_down, noproc}}
    end.

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    ok = beamtalk_logging_config:set_domain(runtime),
    ok = ensure_tables(),
    ok = beamtalk_class_metadata:drop_stale_subclass_edges(),
    lists:foreach(fun finish_rename/1, beamtalk_class_registry:unfinished_renames()),
    ok = finish_unfinished(),
    ok = finish_definitions(),
    ok = beamtalk_class_shadow_flags:erase_all_static_call_keys(),
    ok = beamtalk_class_assumptions:start(),
    ok = beamtalk_constructor_owner:forget_gone_classes(),
    {ok, no_state}.

%% The process that calls this owns each table it creates here. In the runtime that is the
%% registrar, and `beamtalk_ets_heir` inherits the tables when it ends. Without the runtime it is
%% whoever changes a class (`call_missing/1`), and there is no heir: the tables go when that
%% process ends, and starting the runtime in between does not help, because only the owner can
%% set the heir (`beamtalk_ets_heir:ensure_shared_table/2`). Every later change of a class then
%% fails. So start the runtime before the first change of a class. A test suite that does
%% without it calls `beamtalk_test_boot:registry/0` first, whose processes stay; a table added
%% here is added to its list too.
-spec ensure_tables() -> ok.
ensure_tables() ->
    ok = beamtalk_class_metadata:new(),
    ok = beamtalk_class_metadata:sync_exists_flags(),
    ok = beamtalk_class_registry:ensure_rename_tables(),
    ok = beamtalk_class_heritage:ensure_table(),
    beamtalk_class_registry:ensure_static_call_keys_table().

%% A registrar killed while it renamed a class leaves the mark it set. Only the registrar writes
%% rows, so the new name's row tells how far it came: without it nothing was changed, and with
%% it the rename is made again, and ends. A rename that cannot be finished must not keep the
%% registrar from starting.
-spec finish_rename({class_name(), class_name(), pid()}) -> ok.
finish_rename({OldName, NewName, Registrar}) ->
    try
        case {class_exists(NewName), class_exists(OldName)} of
            {true, true} -> move_class(OldName, NewName);
            {true, false} -> settle_rename(OldName);
            {false, _} -> ok
        end
    catch
        %% The comparison of all facts would end this registrar too. The mark stays.
        exit:{guard_not_loaded, _} = NotLoaded ->
            exit(NotLoaded);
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

%% A registrar killed while it defined a class can leave records without the row, and one killed
%% while it removed a class what hung off the row. Neither is a class.
-spec finish_unfinished() -> ok.
finish_unfinished() ->
    lists:foreach(
        fun(Name) ->
            _ = beamtalk_class_metadata:delete(Name),
            ok = forget_class(Name)
        end,
        beamtalk_class_metadata:unfinished()
    ),
    beamtalk_class_registry:forget_renames_to_gone().

%% A registrar killed right after it wrote a row has not ended an earlier class's rename away
%% from the name.
-spec finish_definitions() -> ok.
finish_definitions() ->
    lists:foreach(
        fun beamtalk_class_registry:forget_renames_from/1,
        beamtalk_class_registry:all_class_names()
    ).

handle_call(Request, _From, State) ->
    {reply, handle(Request), State}.

handle_cast(_Message, State) ->
    {noreply, State}.

handle_info(_Message, State) ->
    {noreply, State}.

%% A request that raises (a definition that is not well formed) is its caller's error. It
%% must not take the registrar down with the requests that wait behind it. A guard that did not
%% change must (BT-7120): compiled code would go on with what is no longer so.
-spec handle(request()) -> term().
handle(Request) ->
    try
        run(Request)
    catch
        exit:{guard_not_loaded, _} = NotLoaded ->
            exit(NotLoaded);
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
request_name({Operation, #{name := Name}}) -> {Operation, Name};
request_name(Request) when is_tuple(Request) -> {element(1, Request), element(2, Request)};
request_name(Request) -> Request.

%%====================================================================
%% Requests
%%====================================================================

-spec run(request()) -> term().
run({register, #{name := Name} = Facts}) ->
    case class_exists(Name) of
        true ->
            case update_class(Facts) of
                {ok, _Fields} -> {ok, Name};
                {error, _} = Refused -> Refused
            end;
        false ->
            create_class(Facts)
    end;
run({create, #{name := Name} = Facts}) ->
    case class_exists(Name) of
        true -> {error, {already_started, Name}};
        false -> create_class(Facts)
    end;
run({update, #{name := Name} = Facts}) ->
    case class_exists(Name) of
        true -> update_class(Facts);
        false -> {error, class_not_found}
    end;
run({reparent_subclasses, OldName, NewName}) ->
    reparent_subclasses(OldName, NewName);
run({rename, OldName, NewName}) ->
    case {class_exists(OldName), class_exists(NewName)} of
        {false, _} -> {error, class_not_found};
        {true, true} -> {error, {already_registered, NewName}};
        {true, false} -> rename_checked(OldName, NewName)
    end;
run({restore_rename, OldName, NewName}) ->
    case not class_exists(OldName) andalso class_exists(NewName) of
        true ->
            ok = beamtalk_class_registry:forget_renames_from(NewName),
            beamtalk_class_registry:record_rename(OldName, NewName);
        false ->
            not_recorded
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
run({remove, Name}) ->
    case remove_class(Name) of
        ok -> announce_removed(Name);
        gone -> gone
    end;
run({assume, Assumptions}) ->
    beamtalk_class_assumptions:recorded(Assumptions);
run(sync) ->
    ok.

-spec class_exists(class_name()) -> boolean().
class_exists(Name) ->
    beamtalk_class_registry:class_exists(Name).

%%--------------------------------------------------------------------
%% Definition
%%--------------------------------------------------------------------

%% When a step fails there is no class, as before the request.
-spec create_class(facts()) -> {ok, class_name()} | {error, #beamtalk_error{}}.
create_class(Facts) ->
    Given = beamtalk_class_facts:view(Facts),
    View = with_current_superclass(Given),
    case check_no_cycle(Given, View) of
        ok -> create_class(Facts, View);
        {error, _} = Refused -> Refused
    end.

-spec create_class(facts(), view()) -> {ok, class_name()}.
create_class(#{name := Name, meta := Meta, uses := Uses} = Facts, View) ->
    {MethodXref, StateVarXref} = XrefInputs = maps:get(xref_inputs, Facts),
    Heritage = beamtalk_class_heritage:before_change(Name),
    try
        ok = beamtalk_class_publish:publish_class(
            create,
            View,
            Meta,
            maps:get(is_constructible, Facts),
            XrefInputs
        ),
        %% The class holds the name now, so an earlier class's rename away from it is history.
        ok = beamtalk_class_registry:forget_renames_from(Name),
        ok = notify_compiler(Meta, View),
        ok = index(Name, fun() -> beamtalk_class_publish:register_xref(Name, MethodXref) end),
        ok = index(Name, fun() ->
            beamtalk_class_publish:register_state_var_xref(Name, StateVarXref)
        end),
        ok = beamtalk_protocol_registry:register_uses(Name, Uses)
    of
        ok ->
            ok = beamtalk_class_heritage:warn_changed(Name, Heritage, Meta),
            ok = announce_loaded(Name),
            {ok, Name}
    catch
        Class:Reason:Stacktrace ->
            _ = remove_class(Name),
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

%% ADR 0050 Phase 3. A class without a meta map has nothing the compiler can use. The compiler
%% gets the superclass of the row: the source can say the old name of a renamed class
%% (`with_current_superclass/1`), which is another class once one is defined under it (BT-7156).
-spec notify_compiler(map(), view()) -> ok.
notify_compiler(Meta, _View) when map_size(Meta) =:= 0 ->
    ok;
notify_compiler(Meta, #{name := Name, superclass := none}) ->
    beamtalk_class_publish:notify_compiler_server_register(Name, Meta);
notify_compiler(Meta, #{name := Name, superclass := Superclass}) ->
    beamtalk_class_publish:notify_compiler_server_register(Name, Meta#{superclass => Superclass}).

%% ADR 0093 §2: announced after the commit, so a subscriber that reads the class finds it.
%% The method set of the class may be new, which can change what conforms to a protocol.
-spec announce_loaded(class_name()) -> ok.
announce_loaded(Name) ->
    beamtalk_protocol_registry:invalidate_conforms_cache(),
    beamtalk_class_publish:announce_class_lifecycle('ClassLoaded', Name).

%% As for a definition: after the row is gone, so a subscriber that looks finds no class.
-spec announce_removed(class_name()) -> ok.
announce_removed(Name) ->
    beamtalk_class_publish:announce_class_lifecycle('ClassRemoved', Name).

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

%% BT-7131: every row's superclass passes here, so no chain of superclasses is ever a circle. In one,
%% `init/1` of an actor calls that of its superclass without end, until the node is out of
%% memory. The chain is followed by name, so it also ends at a class that is not there yet:
%% `A` below a missing `B` keeps `B` from being defined below `A`.
-spec check_no_cycle(view(), view()) -> ok | {error, #beamtalk_error{}}.
check_no_cycle(#{superclass := none}, _View) ->
    ok;
check_no_cycle(#{superclass := Given}, #{name := Name, module := Module, superclass := Current}) ->
    case beamtalk_class_registry:inherits_from(Current, Name) of
        false ->
            ok;
        true ->
            Error = superclass_cycle_error(Name, Given, Current),
            %% For the loaders: inside `-on_load` the code server reports only that it failed.
            Module =:= Name orelse beamtalk_class_registry:record_pending_load_error(Name, Error),
            {error, Error}
    end.

-spec superclass_cycle_error(class_name(), class_name(), class_name()) -> #beamtalk_error{}.
superclass_cycle_error(Name, Given, Current) ->
    Error = beamtalk_error:with_message(
        beamtalk_error:new(type_error, Name, 'superclass:'),
        beamtalk_error:format_text(
            "~tp can't be the superclass of ~tp: it is the class itself or below it. "
            "Nothing was changed",
            [Given, Name]
        )
    ),
    case Given of
        Current ->
            Error;
        _ ->
            beamtalk_error:with_hint(
                Error, beamtalk_error:format_text("~tp was renamed to ~tp", [Given, Current])
            )
    end.

%%--------------------------------------------------------------------
%% Redefinition and edits
%%--------------------------------------------------------------------

-spec update_class(facts()) -> {ok, [atom()]} | {error, term()}.
update_class(#{name := Name, module := Module} = Facts) ->
    {ok, #{module := OldModule} = Old} = beamtalk_class_facts:current_view(Name),
    case beamtalk_class_registry:validate_class_update(Name, OldModule, #{module => Module}) of
        {error, _} = Refused ->
            Refused;
        ok ->
            Given = beamtalk_class_facts:view(Facts, Old),
            New = with_current_superclass(Given),
            maybe
                ok ?= check_no_cycle(Given, New),
                replace(Facts, Old, New),
                {ok, maps:get(fields, New)}
            end
    end.

%% ADR 0082: a reload reconciles memory with the definition, and the definition wins: one
%% insert replaces the whole row, so a reader never sees some of it old and some new.
-spec replace(facts(), view(), view()) -> ok.
replace(#{name := Name, meta := Meta, uses := Uses} = Facts, Old, New) ->
    {MethodXref, StateVarXref} = XrefInputs = maps:get(xref_inputs, Facts),
    Heritage = beamtalk_class_heritage:before_change(Name),
    ok = beamtalk_class_publish:publish_class(
        reload, New, Meta, maps:get(is_constructible, Facts), XrefInputs
    ),
    ok = warn_newly_sealed(Name, Old, New),
    ok = notify_compiler(Meta, New),
    ok = beamtalk_class_heritage:warn_changed(Name, Heritage, Meta),
    ok = index(Name, fun() -> beamtalk_class_publish:refresh_xref(Name, MethodXref) end),
    %% `refresh_xref/2` has purged the state-variable rows with the others.
    ok = index(Name, fun() ->
        beamtalk_class_publish:register_state_var_xref(Name, StateVarXref)
    end),
    ok = beamtalk_protocol_registry:register_uses(Name, Uses),
    announce_loaded(Name).

%% What a loaded subclass was compiled against, and this change has changed (BT-6769).
-spec warn_newly_sealed(class_name(), view(), view()) -> ok.
warn_newly_sealed(
    Name,
    #{class_methods := OldClass, instance_methods := OldInstance},
    #{class_methods := NewClass, instance_methods := NewInstance}
) ->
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

%% A class below the renamed one can name a missing superclass `NewName`.
-spec rename_checked(class_name(), class_name()) -> {ok, class_name()} | {error, term()}.
rename_checked(OldName, NewName) ->
    {ok, View} = beamtalk_class_facts:current_view(OldName),
    Moved = moved_view(View, OldName, NewName),
    case check_no_cycle(Moved, Moved) of
        ok -> rename_class(OldName, NewName);
        {error, _} = Refused -> Refused
    end.

-spec rename_class(class_name(), class_name()) -> {ok, class_name()}.
rename_class(OldName, NewName) ->
    ok = beamtalk_class_registry:mark_renaming(OldName, NewName, self()),
    try
        ok = move_class(OldName, NewName),
        ok = beamtalk_class_registry:clear_renaming(OldName, self()),
        {ok, NewName}
    catch
        %% This ends the registrar, and the mark tells the next one to finish the rename.
        exit:{guard_not_loaded, _} = NotLoaded ->
            exit(NotLoaded);
        Class:Reason:Stacktrace ->
            ok = beamtalk_class_registry:clear_renaming(OldName, self()),
            erlang:raise(Class, Reason, Stacktrace)
    end.

%% Every step can be made again: `finish_rename/1` starts from the first one. The old row
%% goes last, because it is what the others read, so a reader finds the class at one of the
%% two names throughout.
-spec move_class(class_name(), class_name()) -> ok.
move_class(OldName, NewName) ->
    {ok, View} = beamtalk_class_facts:current_view(OldName),
    {ok, Row} = beamtalk_class_metadata:snapshot(OldName),
    Uses = beamtalk_protocol_registry:used_protocols(OldName),
    Meta = moved_meta(Row),
    Heritage = beamtalk_class_heritage:before_change(NewName),
    ok = beamtalk_class_publish:publish_class(
        create,
        moved_view(View, OldName, NewName),
        Meta,
        maps:get(is_constructible, Row),
        %% The index keeps no rows under the new name, so the row holds none to rebuild.
        {[], []}
    ),
    %% Classes can wait for a superclass `NewName`. Before the subclasses of `OldName` follow the
    %% rename: nothing changes for those.
    ok = beamtalk_class_heritage:warn_changed(NewName, Heritage, Meta),
    ok = beamtalk_class_registry:forget_renames_from(NewName),
    %% BT-6479: a class object that holds `OldName` follows the rename by name.
    ok = beamtalk_class_registry:record_rename(OldName, NewName),
    ok = beamtalk_protocol_registry:register_uses(NewName, Uses),
    %% BT-6544: before the old row goes, so a walk up from a subclass finds a row at
    %% either name.
    ok = reparent_subclasses(OldName, NewName),
    ok = beamtalk_class_heritage:renamed(OldName, NewName),
    true = beamtalk_class_metadata:delete(OldName),
    settle_rename(OldName).

%% A class made with ClassBuilder has its own name for a module
%% (`beamtalk_class_metadata:is_module_less/1`).
-spec moved_view(view(), class_name(), class_name()) -> view().
moved_view(#{module := OldName} = View, OldName, NewName) ->
    View#{name := NewName, module := NewName};
moved_view(View, _OldName, NewName) ->
    View#{name := NewName}.

-spec reparent_subclasses(class_name(), class_name()) -> ok.
reparent_subclasses(OldName, NewName) ->
    lists:foreach(
        fun(Subclass) -> beamtalk_class_metadata:reparent(Subclass, OldName, NewName) end,
        beamtalk_class_metadata:match_subclasses(OldName)
    ).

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
            process_bound_class_selectors => maps:get(process_bound_selectors, Row),
            left_module => maps:get(left_module, Row)
        }
    ).

%%--------------------------------------------------------------------
%% Removal
%%--------------------------------------------------------------------

-spec remove_class(class_name()) -> ok | gone.
remove_class(Name) ->
    Answer =
        case beamtalk_class_metadata:delete(Name) of
            true -> ok;
            false -> gone
        end,
    ok = forget_class(Name),
    Answer.

-spec forget_class(class_name()) -> ok.
forget_class(Name) ->
    ok = beamtalk_class_registry:forget_renames_to(Name),
    ok = beamtalk_class_heritage:removed(Name),
    %% Here and not in the caller, as for a rename (`settle_rename/1`): a class defined under
    %% the name next would keep the owner and the tables of this one.
    beamtalk_constructor_owner:class_gone(Name).
