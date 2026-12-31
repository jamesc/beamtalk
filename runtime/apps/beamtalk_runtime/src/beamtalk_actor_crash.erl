%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_crash).

%%% **DDD Context:** Actor System Context

-moduledoc """
What the crash report of an actor says, as short texts to show to a person
(BT-7386): which actor it was, the error, the method and line, and what the actor
held at the end.

OTP writes a `terminate` report when a `gen_server` or a `gen_statem` ends with an
error, and writes it in the process that ends. `crashed/1` and `describe/2` are for a
logger handler, so they run in that process, too: what its dictionary says about it can
still be read. A normal end, a shutdown and a kill make no such report.

Nothing here runs user code or sends a message to another process (it reads what its
supervisor's process info says), and an answer holds texts and names only, never a term
of the actor.

## What is hidden

A handler gets the report after the logger's primary filters and the actor's own
`format_status/1` (`beamtalk_actor_redaction`, `beamtalk_value_redaction`): secret state,
the arguments of secret messages and the secret fields of values are replaced already.

Those declarations say nothing about the *reason* of a crash, and the log shows it as it
is. Here it is left out (`reason => hidden`) if its text may quote a secret, for which it is
enough that a class of the project declares one (`beamtalk_actor_redaction:may_name_secrets/2`),
and if it is too big to look through. The kind of error and the place stay.

A frame of the stack can hold the arguments of its call, and the reason of a failed call
the request. The place has no arguments, and a reason with either in it is left out.
""".

-include("beamtalk.hrl").

-export([crashed/1, describe/2, hide_declared/1, place/1]).
-export_type([crash/0, place/0]).

%% The most characters of a reason and of one value, and the most values.
-define(MAX_REASON, 300).
-define(MAX_VALUE, 120).
-define(MAX_VALUES, 20).

-type place() :: #{
    class := binary(),
    class_side := boolean(),
    selector := binary(),
    line := pos_integer() | nil
}.

-type crash() :: #{
    class := binary(),
    pid := binary(),
    %% The name that the actor was registered under.
    name := binary() | nil,
    %% The callback module of its supervisor, if it had one.
    supervisor := atom() | nil,
    %% The class of the error.
    error := binary(),
    reason := binary() | hidden,
    place := place() | nil,
    %% What it held: the names of its fields, and a short text for each value.
    held := [{binary(), binary()}]
}.

-doc """
The class of the actor whose end `Event` reports, if it is a crash of the calling process
and that is an actor. Cheap: it reads a few entries of the process's own dictionary.
""".
-spec crashed(logger:log_event()) -> {ok, atom()} | ignore.
crashed(#{msg := {report, #{label := {Behaviour, terminate}}}, meta := #{pid := Pid}}) when
    Pid =:= self(), Behaviour =:= gen_server orelse Behaviour =:= gen_statem
->
    case beamtalk_actor_scan:one_per_pid(beamtalk_actor_scan:info(Pid)) of
        [{Pid, Class, _StartedAt}] -> {ok, Class};
        [] -> ignore
    end;
crashed(_Event) ->
    ignore.

-doc "What to show of the crash that `Event` reports. `Class` is what `crashed/1` answered.".
-spec describe(logger:log_event(), atom()) -> crash().
describe(#{msg := {report, #{reason := Raw} = Report}}, Class) ->
    {Error, Reason, Stack} = raised(Class, Raw),
    #{
        class => atom_to_binary(Class),
        pid => list_to_binary(pid_to_list(self())),
        name => registered_name(),
        supervisor => supervisor(),
        error => Error,
        reason => Reason,
        place => place(Stack),
        held => held(maps:get(state, Report, undefined))
    }.

-doc """
`Crashes` as they may be shown now: a class can declare something secret after an actor
crashed. A text that was shown until then may quote it, and a slot of the actor may be it.
""".
-spec hide_declared([Crash]) -> [Crash] when
    Crash :: #{
        class := binary(),
        reason := binary() | hidden,
        held := [{binary(), binary()}],
        atom() => term()
    }.
hide_declared(Crashes) ->
    Texts = beamtalk_actor_redaction:project_may_have_secrets(),
    [
        Crash#{
            reason :=
                case Texts of
                    true -> hidden;
                    false -> Reason
                end,
            held := show_slots(Held, beamtalk_actor_redaction:slots_to_show(Class))
        }
     || #{class := Class, reason := Reason, held := Held} = Crash <- Crashes
    ].

-spec show_slots([{binary(), binary()}], [atom()]) -> [{binary(), binary()}].
show_slots(Held, Slots) ->
    Shown = [atom_to_binary(Slot) || Slot <- Slots],
    [
        case lists:member(Name, Shown) of
            true -> Slot;
            false -> {Name, ?BT_REDACTED}
        end
     || {Name, _Value} = Slot <- Held
    ].

%%% The error

%% Its class, its text and its stack. Only a reason that may be shown is made into a text,
%% which takes long for a big one.
-spec raised(atom(), term()) -> {binary(), binary() | hidden, list()}.
raised(Class, Raw) ->
    try
        %% Without the arguments in its own stack, which is never shown.
        Reason = beamtalk_call_failure:callee_reason(Raw),
        case beamtalk_actor_redaction:may_name_secrets(Class, Reason) of
            true ->
                {Exception, _Message} = cause(bare(Reason)),
                {class_name(Exception), hidden, raise_stack(Exception, Raw)};
            false ->
                {Exception, Message} = cause(Reason),
                Text = short(beamtalk_error:render_text(Message), ?MAX_REASON),
                {class_name(Exception), Text, raise_stack(Exception, Raw)}
        end
    catch
        %% A reason can be anything, also a stack that isn't one.
        _:_ -> {<<"Error">>, hidden, []}
    end.

-spec cause(term()) -> {map(), term()}.
cause(Reason) ->
    #{error := Raised} = beamtalk_exit_reason:from_term(Reason),
    Exception =
        case Raised of
            nil -> beamtalk_exception_handler:wrap(Reason);
            _ -> Raised
        end,
    #{error := #beamtalk_error{message = Message}} = Exception,
    {Exception, Message}.

%% Enough of `Reason` for the class of the error: a Beamtalk error has its text already, and of
%% another only the kind stays.
-spec bare(term()) -> term().
bare({#{error := #beamtalk_error{}}, _Stack} = Reason) -> Reason;
bare(#{error := #beamtalk_error{}} = Reason) -> Reason;
bare({_Class, Reason, Stack}) when is_list(Stack) -> bare({Reason, Stack});
bare({{badmap, _Value}, Stack}) when is_list(Stack) -> {badmap, nil};
bare({Kind, Stack}) when is_atom(Kind), is_list(Stack) -> Kind;
bare(Kind) when is_atom(Kind) -> Kind;
bare(_Reason) -> error.

%% Only the name of a class that is known here: a term can be made with any other in its place,
%% and this is shown also if the text is hidden.
-spec class_name(map()) -> binary().
class_name(Exception) ->
    Class = beamtalk_tagged_map:class_of(Exception, 'Error'),
    case beamtalk_class_metadata:lookup_module(Class) of
        {ok, _Module} -> atom_to_binary(Class);
        not_found -> <<"Error">>
    end.

-spec raise_stack(map(), term()) -> list().
raise_stack(Exception, Raw) ->
    beamtalk_exception_handler:raise_site_stacktrace(Exception, stack(Raw)).

%% The stack that OTP puts next to the reason, if the process ended by an error.
-spec stack(term()) -> list().
stack({_Class, _Error, Stack}) when is_list(Stack) -> frames(Stack);
stack({_Error, Stack}) when is_list(Stack) -> frames(Stack);
stack(_Raw) -> [].

-spec frames(list()) -> list().
frames([{Module, Function, _, Location} | _] = Stack) when
    is_atom(Module), is_atom(Function), is_list(Location)
->
    Stack;
frames(_NoStack) ->
    [].

%%% The place

-doc "The innermost method of the project's own code in a raw stack, or else of Beamtalk's.".
-spec place(list()) -> place() | nil.
place(Stack) ->
    try
        innermost(Stack)
    catch
        %% A reason can hold anything where its stack should be.
        _:_ -> nil
    end.

-spec innermost(list()) -> place() | nil.
innermost(Stack) ->
    Shown = [
        Frame
     || #{class_name := Class} = Frame <- beamtalk_stack_frame:visible_frames(
            beamtalk_stack_frame:wrap(Stack)
        ),
        Class =/= nil
    ],
    Own = [
        Frame
     || #{module := Module} = Frame <- Shown, not beamtalk_module_name:is_stdlib_module(Module)
    ],
    case Own ++ Shown of
        [Frame | _] ->
            maps:with(
                [class, class_side, selector, line],
                beamtalk_stack_frame:frame_parts(Frame, undefined)
            );
        [] ->
            nil
    end.

%%% The actor

-spec registered_name() -> binary() | nil.
registered_name() ->
    case erlang:process_info(self(), registered_name) of
        {registered_name, Name} -> atom_to_binary(Name);
        [] -> nil
    end.

%% `proc_lib` puts who started a process first in `'$ancestors'`: for a child its
%% supervisor, and otherwise any process.
-spec supervisor() -> atom() | nil.
supervisor() ->
    Parent =
        case erlang:get('$ancestors') of
            [Pid | _] when is_pid(Pid) -> Pid;
            [Name | _] when is_atom(Name) -> whereis(Name);
            _ -> undefined
        end,
    case is_pid(Parent) andalso node(Parent) =:= node() of
        true ->
            case proc_lib:translate_initial_call(Parent) of
                {supervisor, Callback, _Arity} -> Callback;
                _ -> nil
            end;
        false ->
            nil
    end.

%% The state of a `native:` actor is whatever its module makes of it, and is left out.
-spec held(term()) -> [{binary(), binary()}].
held(#{?BT_CLASS_MOD_KEY := _} = State) ->
    Fields = lists:sublist(lists:sort(beamtalk_tagged_map:user_field_keys(State)), ?MAX_VALUES),
    [{atom_to_binary(Field), value(maps:get(Field, State))} || Field <- Fields];
held(_State) ->
    [].

%% Its class for all but a simple value: to print any other can take long, or run a
%% `printString` of the project.
-spec value(term()) -> binary().
value(?BT_REDACTED) ->
    ?BT_REDACTED;
value(Value) when is_integer(Value), abs(Value) >= 1 bsl 256 ->
    <<"an Integer">>;
value(Value) when is_number(Value); is_atom(Value) ->
    short(beamtalk_primitive:print_string(Value), ?MAX_VALUE);
value({beamtalk_string, Text}) when is_binary(Text) ->
    <<"\"", (short(Text, ?MAX_VALUE))/binary, "\"">>;
value(Value) ->
    Class = atom_to_binary(beamtalk_primitive:class_of(Value)),
    case string:find(<<"AEIOU">>, binary:part(Class, 0, 1)) of
        nomatch -> <<"a ", Class/binary>>;
        _ -> <<"an ", Class/binary>>
    end.

%% One line of at most `Max` characters, in a binary of its own.
-spec short(binary(), pos_integer()) -> binary().
short(Text, Max) ->
    %% A character has at most four bytes, but a letter can have many characters.
    Part = binary:part(Text, 0, min(byte_size(Text), 4 * Max)),
    Chars =
        case unicode:characters_to_list(Part) of
            All when is_list(All) -> All;
            {_CutOrBad, Good, _Rest} -> Good
        end,
    Line = [
        case Char < 32 orelse Char =:= 127 of
            true -> $\s;
            false -> Char
        end
     || Char <- lists:sublist(Chars, Max)
    ],
    Cut = length(Chars) > Max orelse byte_size(Text) > byte_size(Part),
    unicode:characters_to_binary([string:trim(Line), [$… || Cut]]).
