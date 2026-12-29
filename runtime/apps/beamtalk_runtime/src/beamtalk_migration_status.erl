%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_migration_status).

%%% **DDD Context:** Hot Reload Context

-moduledoc """
What a hot reload is doing, or failed to do, to an actor's state, so that a caller
whose message the actor did not answer learns why (ADR 0123 §3).

A failed migration leaves the actor suspended: it answers no message until a
reload migrates it. `beamtalk_hot_reload:code_change/3` runs in the actor and
notes its progress in the actor's process dictionary (`track/2`), where it dies
with the actor. A send that timed out reads it (`timeout_error/2`). Nothing here
runs on a send that is answered.

An actor whose class is no actor any more is suspended too, and nothing of the reload ran in
it that could leave a note. Its module says so (BT-7179).

The note holds texts only, never the actor's state. An error a migration method
raises can quote field values, so its text is left out for a class with
`secretState`.

The note of a failure stays until the actor is migrated again. An actor that
someone resumed by hand and that is then suspended for another reason (by hand,
or because it waits for its turn in the next reload) is still explained by the
old failure.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([
    track/2,
    timeout_error/2,
    timeout_error/3,
    failure_text/1,
    is_not_an_actor/1,
    log_reason/2
]).

%% Called on the target's node.
-export([read/1]).

%% `upgrading` while the actor's migration runs, `{failed, Text}` once it failed.
-define(STATUS_KEY, '$beamtalk_migration').
%% How long a caller that already waited out its timeout waits for the answer to
%% why, and how long the actor gets to say that it is suspended.
-define(LOOK_MS, 200).
-define(SYS_STATUS_MS, 100).
%% A reason can quote the failure of another actor's migration, and so on.
-define(MAX_REASON_CHARS, 600).

-type status() ::
    none | {upgrading | not_an_actor | {failed, binary()}, Class :: atom(), Name :: atom()}.

-doc "Run the migration `Migrate` of an instance of `Class` in the actor, noting how it goes.".
-spec track(atom(), fun(() -> {ok, State} | {error, term()})) -> {ok, State} | {error, term()}.
track(Class, Migrate) ->
    _ = put(?STATUS_KEY, {upgrading, Class}),
    try Migrate() of
        {ok, _} = Migrated ->
            _ = erase(?STATUS_KEY),
            Migrated;
        {error, Reason} = Failed ->
            _ = put(?STATUS_KEY, {{failed, failure_text(Reason)}, Class}),
            Failed
    catch
        Kind:Reason:Stack ->
            _ = put(?STATUS_KEY, {{failed, failure_text(Reason)}, Class}),
            erlang:raise(Kind, Reason, Stack)
    end.

-doc """
The error for a send of `Selector` that `Dest` did not answer in time. Its kind is
`timeout` in every case. It names the cause when that is a reload: the actor is
suspended by a failed migration or because its class is no actor any more, it is still being
migrated, or the send came from a migration method.

Asking takes ?LOOK_MS at most and never fails: a dead actor, an unreachable node,
or one whose runtime does not know the question all give the plain error.
""".
-spec timeout_error(pid() | {atom(), node()}, atom()) -> #beamtalk_error{}.
timeout_error(Dest, Selector) ->
    timeout_error(Dest, Selector, unknown).

-doc "`timeout_error/2` for a caller that knows the class of the actor, for the message.".
-spec timeout_error(pid() | {atom(), node()}, atom(), atom()) -> #beamtalk_error{}.
timeout_error(Dest, Selector, SentTo) ->
    FromMigration =
        case get(?STATUS_KEY) of
            {upgrading, _} -> true;
            _ -> false
        end,
    case look(Dest) of
        {{failed, Reason}, Class, Name} ->
            explained(
                Selector,
                Class,
                [
                    actor_text(Class, Name, Dest),
                    <<" is suspended because its migration failed during a reload: ">>,
                    Reason,
                    <<". Fix it and reload ">>,
                    atom_to_binary(Class),
                    <<", or end the actor with 'kill'">>
                ],
                #{cause => migration_failed, reason => Reason, actor => Dest}
            );
        {not_an_actor, Class, Name} ->
            ClassText = atom_to_binary(Class),
            explained(
                Selector,
                Class,
                [
                    [actor_text(Class, Name, Dest), <<" is suspended because ">>, ClassText],
                    [<<" is no longer an actor class. It resumes once ">>, ClassText],
                    <<" is one again. To end it, use 'kill'">>
                ],
                #{cause => not_an_actor, actor => Dest}
            );
        {upgrading, Class, Name} ->
            explained(
                Selector,
                Class,
                [
                    actor_text(Class, Name, Dest),
                    <<" is being upgraded by a reload and its migration has not finished">>
                    | from_migration_text(FromMigration)
                ],
                #{cause => migration_running, actor => Dest}
            );
        none when FromMigration ->
            explained(
                Selector,
                {unknown, SentTo},
                [
                    <<"The actor did not respond within the timeout period">>
                    | from_migration_text(true)
                ],
                #{cause => sent_from_migration, actor => Dest}
            );
        none ->
            beamtalk_error:actor_timeout(SentTo, Selector, Dest)
    end.

-doc """
Why a migration failed, as shown to a user: the migration method and what it
raised. `Reason` is the error `beamtalk_hot_reload:code_change/3` answered, in any
of the wrappers `sys:change_code/4` and the reload put around it.
""".
-spec failure_text(term()) -> binary().
failure_text({left_suspended, Reason}) ->
    failure_text(Reason);
failure_text({error, Reason}) ->
    failure_text(Reason);
failure_text(#beamtalk_error{
    kind = shape_migration_failed, class = Class, hint = Hint, details = Details
}) ->
    case Details of
        #{selector := Selector, reason := _} ->
            case may_show_text(Class) of
                true ->
                    shorten(Hint);
                false ->
                    iolist_to_binary([
                        atom_to_binary(Class),
                        <<" class >> ">>,
                        atom_to_binary(Selector),
                        <<" raised an error (its text is left out because ">>,
                        atom_to_binary(Class),
                        <<" has secretState)">>
                    ])
            end;
        _ ->
            shorten(Hint)
    end;
failure_text(#beamtalk_error{message = Message}) ->
    shorten(Message);
failure_text(_Reason) ->
    <<"migration failed (the reason is in the log)">>.

-doc """
Whether a state change failed with `Reason` (in any wrapper, as for `failure_text/1`) because
the actor's class is no actor any more, and so has no code for it.
""".
-spec is_not_an_actor(term()) -> boolean().
is_not_an_actor({error, Reason}) -> is_not_an_actor(Reason);
is_not_an_actor({left_suspended, Reason}) -> is_not_an_actor(Reason);
is_not_an_actor({'EXIT', {undef, [{Module, code_change, _, _} | _]}}) -> has_no_actor_code(Module);
is_not_an_actor(_) -> false.

%% The compiler gives each actor class a `code_change/3`. A `native:` module may leave it out.
-spec has_no_actor_code(module()) -> boolean().
has_no_actor_code(Module) ->
    beamtalk_module_name:is_class_module(Module) andalso
        erlang:module_loaded(Module) andalso
        not erlang:function_exported(Module, code_change, 3).

-doc """
`Reason`, why the state change of an actor of `Module` failed, for a log. It can
quote field values, so for a class with secret slots only the class, the migration
method and the kind of error are kept (BT-6798). Never raises.
""".
-spec log_reason(module(), term()) -> term().
log_reason(Module, Reason) ->
    case beamtalk_actor_redaction:declares_secrets(Module) of
        true -> without_values(Reason);
        false -> Reason
    end.

-spec without_values(term()) -> map().
without_values({error, Reason}) ->
    without_values(Reason);
without_values(#beamtalk_error{class = Class, selector = Selector, details = Details} = Error) ->
    Raised =
        case Details of
            #{reason := {_Kind, Reason}} -> Reason;
            _ -> Error
        end,
    #{class => Class, selector => Selector, error => error_kind(Raised)};
without_values(Reason) ->
    #{error => error_kind(Reason)}.

%% Only an atom that names the error, never a part of what it carries.
-spec error_kind(term()) -> atom().
error_kind(#{error := #beamtalk_error{kind = Kind}}) -> Kind;
error_kind(#beamtalk_error{kind = Kind}) -> Kind;
error_kind({'EXIT', Reason}) -> error_kind(Reason);
error_kind({Kind, _}) when is_atom(Kind) -> Kind;
error_kind({{Kind, _}, Stack}) when is_atom(Kind), is_list(Stack) -> Kind;
error_kind(Kind) when Kind =:= badarg; Kind =:= badarith; Kind =:= function_clause -> Kind;
error_kind(_Reason) -> unknown.

-doc "The status of the local actor `Pid`, or of the one registered as `Name`.".
-spec read(pid() | atom()) -> status().
read(Name) when is_atom(Name) ->
    case whereis(Name) of
        Pid when is_pid(Pid) -> read(Pid);
        _ -> none
    end;
read(Pid) when is_pid(Pid) ->
    Items = [{dictionary, ?STATUS_KEY}, {dictionary, '$initial_call'}, registered_name],
    case process_info(Pid, Items) of
        [{_, Note}, {_, InitialCall}, {registered_name, Registered}] ->
            Name =
                case Registered of
                    [] -> nil;
                    _ -> Registered
                end,
            case left_without_code(Pid, InitialCall) of
                {true, Class} -> {not_an_actor, Class, Name};
                false -> read_note(Pid, Note, Name)
            end;
        _ ->
            none
    end.

-spec left_without_code(pid(), term()) -> {true, Class :: atom()} | false.
left_without_code(Pid, {Module, init, 1}) ->
    maybe
        true ?= has_no_actor_code(Module),
        [{_, Class, _}] ?= beamtalk_actor_scan:info(Pid),
        true ?= is_suspended(Pid),
        {true, Class}
    else
        _ -> false
    end;
left_without_code(_Pid, _InitialCall) ->
    false.

-spec read_note(pid(), term(), atom()) -> status().
read_note(_Pid, {upgrading, Class}, Name) ->
    {upgrading, Class, Name};
read_note(Pid, {{failed, _} = Failed, Class}, Name) ->
    %% Someone may have resumed it by hand.
    case is_suspended(Pid) of
        true -> {Failed, Class, Name};
        false -> none
    end;
read_note(_Pid, _Note, _Name) ->
    none.

%%====================================================================
%% Internal functions
%%====================================================================

-spec look(pid() | {atom(), node()}) -> status().
look(Dest) ->
    {Node, Target} =
        case Dest of
            {Registered, NameNode} -> {NameNode, Registered};
            Pid -> {node(Pid), Pid}
        end,
    try beamtalk_call_failure:erpc(Node, ?MODULE, read, [Target], ?LOOK_MS) of
        {ok, {Kind, Class, Name} = Status} when
            Kind =:= upgrading orelse Kind =:= not_an_actor, is_atom(Class), is_atom(Name)
        ->
            Status;
        {ok, {{failed, Text}, Class, Name} = Status} when
            is_binary(Text), is_atom(Class), is_atom(Name)
        ->
            Status;
        _ ->
            none
    catch
        _:_ -> none
    end.

-spec is_suspended(pid()) -> boolean().
is_suspended(Pid) ->
    try sys:get_status(Pid, ?SYS_STATUS_MS) of
        {status, _, _, [_Dictionary, suspended | _]} -> true;
        _ -> false
    catch
        _:_ -> false
    end.

-spec may_show_text(atom()) -> boolean().
may_show_text(Class) ->
    case beamtalk_class_metadata:lookup_module(Class) of
        {ok, Module} -> not beamtalk_actor_redaction:declares_secrets(Module);
        not_found -> false
    end.

-spec shorten(term()) -> binary().
shorten({beamtalk_string, Text}) ->
    shorten(Text);
shorten(Text) when is_binary(Text) ->
    case string:length(Text) > ?MAX_REASON_CHARS of
        true ->
            unicode:characters_to_binary([string:slice(Text, 0, ?MAX_REASON_CHARS), <<"...">>]);
        false ->
            Text
    end;
shorten(_NoText) ->
    failure_text(unknown).

-spec actor_text(atom(), atom(), pid() | {atom(), node()}) -> iodata().
actor_text(Class, Name, Dest) ->
    Shown =
        case Dest of
            _ when Name =/= nil -> atom_to_binary(Name);
            %% It lost the name between the two questions `read/1` asks.
            {Registered, _Node} -> atom_to_binary(Registered);
            Pid when is_pid(Pid) -> pid_to_list(Pid)
        end,
    [atom_to_binary(Class), <<" ">>, Shown].

-spec from_migration_text(boolean()) -> [binary()].
from_migration_text(false) ->
    [];
from_migration_text(true) ->
    [
        <<
            ". This message was sent by a migration method, which must not wait for another "
            "instance that the same reload upgrades"
        >>
    ].

%% `{unknown, SentTo}`: the actor did not say its class, the caller did.
-spec explained(atom(), atom() | {unknown, atom()}, iodata(), map()) -> #beamtalk_error{}.
explained(Selector, Class, Hint, #{actor := Dest} = Details) ->
    {Recorded, Named} =
        case Class of
            {unknown, _} -> Class;
            _ -> {Class, Class}
        end,
    Error = beamtalk_error:timeout(
        Recorded, Selector, unicode:characters_to_binary(Hint), Details
    ),
    beamtalk_error:slow_actor(Error, Named, Dest, <<>>).
