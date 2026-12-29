%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_commands).

%%% **DDD Context:** REPL Session Context

-moduledoc """
What a line that starts with a colon means (`command` op, BT-7358), for every
surface that has a prompt: the terminal REPL and the Workspace box of the IDE.

The answer never does anything. It has a `kind`:

| `kind` | Other keys | What the client does |
|--------|------------|----------------------|
| `run` | `command`, `requests` | sends the requests in order, each an op of its own, and shows what they answer |
| `commands` | `commands` | shows the list (a bare `:help`) |
| `usage` | `command`, `message` | shows the message |
| `client` | `command` | does it itself: leaving, or a setting of the prompt |
| `unsupported` | `command` | the terminal has it, and here it is not said how |
| `unknown` | `command`, `nearest` | says so, with the nearest name if one is close |

So a command needs the access class of its requests, each checked when it is
sent, and Stop and live output work as for any request. A command that asks
first (`:remove-class`) can later be a kind of its own with a question and the
requests that follow a yes.

The terminal has the same table (`REPL_COMMAND_TABLE` in `commands.rs`), because it
completes and lists its commands without a workspace;
`test/fixtures/repl_commands.json` pins the two together.
""".

-export([handle/4, handle_term/4, answer/1, commands/0]).

%% Nearer than this, the nearest name is worth saying.
-define(NEAR, 0.75).

-type kind() :: run | client | unsupported.

-doc "WebSocket-edge wrapper: encodes the term result to JSON.".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc "Term-returning handler for the `command` op.".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"command">>, Params, _Msg, _SessionPid) ->
    case maps:get(<<"line">>, Params, undefined) of
        Line when is_binary(Line) ->
            case answer(Line) of
                not_a_command ->
                    {error,
                        beamtalk_repl_errors:make(
                            invalid_argument,
                            'REPL',
                            <<"command: a command starts with a colon, such as :help">>
                        )};
                Answer ->
                    {value, Answer}
            end;
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument, 'REPL', <<"command: line must be a String">>
                )}
    end.

-doc "What `Line` means. The keys are those of the reply.".
-spec answer(binary()) -> #{binary() => term()} | not_a_command.
answer(Line) ->
    case string:trim(Line) of
        <<":", _/binary>> = Trimmed ->
            {Word, Rest} = string:take(Trimmed, " \t\r\n", true),
            Args = string:trim(Rest),
            case [Row || {Name, Aliases, _, _} = Row <- table(), lists:member(Word, [Name | Aliases])] of
                [{Name, _, run, _}] -> run(Name, Args);
                [{Name, _, Kind, _}] -> answer(Kind, Name, #{});
                [] -> answer(unknown, Word, #{<<"nearest">> => nearest(Word)})
            end;
        _ ->
            not_a_command
    end.

-doc """
Every command: its name, its short forms, one line of help, and the `kind` of its
answer (`run`, `client` or `unsupported`).
""".
-spec commands() -> [#{binary() => term()}].
commands() ->
    [
        #{
            <<"name">> => Name,
            <<"aliases">> => Aliases,
            <<"help">> => Help,
            <<"kind">> => atom_to_binary(Kind)
        }
     || {Name, Aliases, Kind, Help} <- table()
    ].

-spec run(binary(), binary()) -> #{binary() => term()}.
run(<<":help">>, <<>>) ->
    #{<<"kind">> => <<"commands">>, <<"commands">> => commands()};
run(<<":help">> = Name, Args) ->
    requests(Name, [help(string:lexemes(Args, " \t\r\n"))]);
run(<<":test">> = Name, Args) ->
    Code =
        case Args of
            <<>> -> <<"Workspace test">>;
            Class -> <<"Workspace test: ", Class/binary>>
        end,
    requests(Name, [
        #{<<"op">> => <<"load-project">>, <<"include_tests">> => true},
        eval(Code)
    ]);
run(<<":sync">> = Name, <<>>) ->
    requests(Name, [#{<<"op">> => <<"load-project">>, <<"include_tests">> => false}]);
run(<<":sync">> = Name, _Args) ->
    usage(Name, <<" takes no arguments — it syncs the project from beamtalk.toml"/utf8>>);
run(<<":bindings">> = Name, <<>>) ->
    requests(Name, [eval(<<"Session current bindings keys">>)]);
run(<<":clear">> = Name, <<>>) ->
    requests(Name, [eval(<<"Session current clear">>)]);
run(Name, _Args) ->
    usage(Name, <<" takes no arguments">>).

%% `<Class>`, `<Class> class`, each also with a selector, and `Erlang <module>
%% [<function>]`. What follows is left out.
-spec help([binary()]) -> #{binary() => term()}.
help([<<"Erlang">>, Module]) ->
    #{<<"op">> => <<"erlang-help">>, <<"module">> => Module};
help([<<"Erlang">>, Module, Function | _]) ->
    #{<<"op">> => <<"erlang-help">>, <<"module">> => Module, <<"function">> => bare(Function)};
help([Class, <<"class">>]) ->
    help_of(<<Class/binary, " class">>);
help([Class, <<"class">>, Selector | _]) ->
    help_of(<<Class/binary, " class">>, Selector);
help([Class]) ->
    help_of(Class);
help([Class, Selector | _]) ->
    help_of(Class, Selector).

help_of(Receiver) ->
    eval(<<"Beamtalk help: ", Receiver/binary>>).

help_of(Receiver, Selector) ->
    eval(<<"Beamtalk help: ", Receiver/binary, " selector: #", (bare(Selector))/binary>>).

bare(Selector) ->
    string:trim(Selector, leading, "#").

eval(Code) ->
    #{<<"op">> => <<"eval">>, <<"code">> => Code}.

requests(Name, Requests) ->
    answer(run, Name, #{<<"requests">> => Requests}).

usage(Name, Why) ->
    answer(usage, Name, #{<<"message">> => <<Name/binary, Why/binary>>}).

-spec answer(kind() | usage | unknown, binary(), map()) -> #{binary() => term()}.
answer(Kind, Name, More) ->
    More#{<<"kind">> => atom_to_binary(Kind), <<"command">> => Name}.

-spec nearest(binary()) -> binary() | null.
nearest(Word) ->
    Scored = [{string:jaro_similarity(Word, Name), Name} || {Name, _, _, _} <- table()],
    case lists:max(Scored) of
        {Score, Name} when Score >= ?NEAR -> Name;
        _ -> null
    end.

-spec table() -> [{Name :: binary(), Aliases :: [binary()], kind(), Help :: binary()}].
table() ->
    [
        {<<":help">>, [<<":h">>, <<":?">>], run,
            <<"Show help, or `:help <Class>` / `:help <Class> <selector>` for docs">>},
        {<<":exit">>, [<<":quit">>, <<":q">>], client,
            <<"Exit the REPL">>},
        {<<":clear">>, [], run,
            <<"Clear the current session's local bindings">>},
        {<<":join">>, [], client,
            <<"Join another shell's session, sharing its bindings and eval queue: `:join <session-id>` (ids: `beamtalk workspace status`)">>},
        {<<":raw-mfa">>, [], client,
            <<"Show every stack frame with its raw module:function/arity for this session: `:raw-mfa [on|off]`">>},
        {<<":bindings">>, [<<":b">>], run,
            <<"List the current session's local binding names">>},
        {<<":sync">>, [<<":s">>], run,
            <<"Sync the workspace with the project on disk (takes no arguments)">>},
        {<<":unload">>, [], unsupported,
            <<"Unload a class from the workspace: `:unload <ClassName>`">>},
        {<<":test">>, [<<":t">>], run,
            <<"Run tests, optionally scoped to one class: `:test [<ClassName>]`">>},
        {<<":show-codegen">>, [<<":sc">>], unsupported,
            <<"Show generated Core Erlang for an expression: `:show-codegen <expr>`">>},
        {<<":interrupt">>, [<<":int">>], client,
            <<"Cancel a running evaluation">>},
        {<<":flush">>, [], unsupported,
            <<"Write pending ChangeLog entries to disk: `:flush [<Class>|#kind|#selector|<Class>>>#selector|#{#file => \"path\"}]`">>},
        {<<":changes">>, [], unsupported,
            <<"Show the workspace ChangeLog">>},
        {<<":dirty">>, [], unsupported,
            <<"Show per-class dirty (uncommitted) selectors">>},
        {<<":recheck">>, [], unsupported,
            <<"Re-check the whole live image: `:recheck image`">>},
        {<<":remove-method">>, [], unsupported,
            <<"Remove a method from a class: `:remove-method <Class> <selector>`">>},
        {<<":remove-class">>, [], unsupported,
            <<"Remove a class from the running system (prompts for confirmation): `:remove-class <Class>`">>},
        {<<":flush-destructive">>, [], unsupported,
            <<"Flush pending destructive (class-removal) ChangeLog entries to disk, deleting files (prompts for confirmation): `:flush-destructive [<Class>|#kind|#selector|<Class>>>#selector|#{#file => \"path\"}]`">>},
        {<<":rename-class">>, [], unsupported,
            <<"Rename a class in the running system (prompts for confirmation): `:rename-class <Class> <NewName>`">>},
        {<<":rename-method">>, [], unsupported,
            <<"Rename a method on a class (prompts for confirmation): `:rename-method <Class> <selector> <newSelector>`">>}
    ].
