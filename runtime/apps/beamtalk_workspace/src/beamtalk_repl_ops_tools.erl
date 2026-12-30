%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_tools).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers that answer what a Beamtalk message answers, without evaluating
code (ADR 0169, BT-7274).

The MCP tools behind these ops used to `eval` an expression, so a connection
needed the `change` access class to read a class's documentation. Each op calls
the function its message calls, with the names as params:

| Op | Message | Access |
|----|---------|--------|
| `help` | `Beamtalk help:`, `erlangHelp:`, each also with `selector:` | `read` |
| `packages` | `Package all`, `named:` | `read` |
| `package-classes` | `Package classes:` | `read` |
| `package-readme` | `(Package named:) readme` | `read` |
| `precheck-method` | `aClass precheckCompile:source:` | `read` |
| `recheck-image` | `Workspace recheckImage` | `read` |
| `try-method` | `aClass tryCompile:source:` | `change` |
| `reload-class` | `aClass reload` | `change` |
| `load-path` | `Workspace load:` | `change` |

All but `packages` and `package-readme` answer `{ok, Value, Output, Warnings}` as `eval` does, so the
value on the wire is the one the message has. A raised `#beamtalk_error{}` is
the reply. Looking up an unknown name creates no atom, except in `precheck-method`,
which compiles its source.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4]).

-doc "WebSocket-edge wrapper: encodes the term result to JSON.".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc "Term-returning handler for the ops in the module's table.".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"help">>, Params, _Msg, SessionPid) ->
    Read = [
        optional(<<"help">>, <<"class">>, maps:get(<<"class">>, Params, null)),
        optional(<<"help">>, <<"module">>, maps:get(<<"module">>, Params, null)),
        optional(<<"help">>, <<"selector">>, maps:get(<<"selector">>, Params, null))
    ],
    case Read of
        [{ok, Class}, {ok, undefined}, {ok, Selector}] when Class =/= undefined ->
            answer(<<"help">>, fun() ->
                known_class(Class, fun() -> class_help(Class, Selector, SessionPid) end)
            end);
        [{ok, undefined}, {ok, Module}, {ok, Selector}] when Module =/= undefined ->
            answer(<<"help">>, fun() -> erlang_help(Module, Selector) end);
        [{ok, _}, {ok, _}, {ok, _}] ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Workspace',
                    <<"help: pass either class or module">>,
                    <<"class names a Beamtalk class, module an Erlang one.">>
                )};
        _ ->
            hd([Err || {error, _} = Err <- Read])
    end;
handle_term(<<"packages">>, _Params, _Msg, _SessionPid) ->
    {value, #{<<"packages">> => packages()}};
handle_term(<<"package-classes">>, Params, _Msg, _SessionPid) ->
    beamtalk_repl_ops_edit:with_fields(
        <<"package-classes">>,
        [
            {<<"package">>, beamtalk_repl_params:nonempty_binary(Params, <<"package">>)}
        ],
        fun([Package]) ->
            answer(<<"package-classes">>, fun() -> beamtalk_package:classes(Package) end)
        end
    );
handle_term(<<"package-readme">>, Params, _Msg, _SessionPid) ->
    beamtalk_repl_ops_edit:with_fields(
        <<"package-readme">>,
        [
            {<<"package">>, beamtalk_repl_params:nonempty_binary(Params, <<"package">>)}
        ],
        fun([Package]) -> package_readme(Package) end
    );
handle_term(<<"precheck-method">>, Params, _Msg, _SessionPid) ->
    with_method(<<"precheck-method">>, Params, fun(ClassObject, Selector, Source) ->
        beamtalk_class_refactor:classPrecheckCompileSource(
            ClassObject, existing_atom_or_name(Selector), Source
        )
    end);
handle_term(<<"recheck-image">>, _Params, _Msg, _SessionPid) ->
    answer(<<"recheck-image">>, fun beamtalk_workspace_facade:recheckImage/0);
handle_term(<<"try-method">>, Params, _Msg, _SessionPid) ->
    beamtalk_repl_ops_edit:with_method_side(<<"try-method">>, Params, fun(Side) ->
        case beamtalk_repl_ops_edit:author(<<"try-method">>, Params) of
            {ok, Author} ->
                with_method(<<"try-method">>, Params, fun(ClassObject, Selector, Source) ->
                    beamtalk_class_refactor:classTryCompileSource(
                        beamtalk_repl_ops_edit:side_receiver(ClassObject, Side),
                        Selector,
                        Source,
                        Author
                    )
                end);
            {error, _} = Err ->
                Err
        end
    end);
handle_term(<<"reload-class">>, Params, _Msg, _SessionPid) ->
    beamtalk_repl_ops_edit:with_fields(
        <<"reload-class">>,
        [
            {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)}
        ],
        fun([Class]) ->
            with_class(Class, fun(ClassObject) ->
                answer(<<"reload-class">>, fun() ->
                    beamtalk_behaviour_intrinsics:classReload(ClassObject)
                end)
            end)
        end
    );
handle_term(<<"load-path">>, Params, _Msg, _SessionPid) ->
    beamtalk_repl_ops_edit:with_fields(
        <<"load-path">>,
        [
            {<<"path">>, beamtalk_repl_params:nonempty_binary(Params, <<"path">>)}
        ],
        fun([Path]) ->
            answer(<<"load-path">>, fun() -> beamtalk_workspace_facade:load(Path) end)
        end
    ).

%%% Internal helpers

%% Run `Fun`, answering its value as `eval` answers the message's, with the
%% warnings an edit or a load queued (BT-5084).
-spec answer(binary(), fun(() -> term())) -> beamtalk_repl_ops:op_result().
answer(Op, Fun) ->
    {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
        try
            {ok, Fun()}
        catch
            Kind:Reason:Stack ->
                {error,
                    beamtalk_repl_errors:from_raise(Kind, Reason, Stack, #{
                        msg => "op failed", op => Op
                    })}
        end
    end),
    case Result of
        {ok, Value} -> {ok, Value, <<>>, Warnings};
        {error, _} = Err -> Err
    end.

%% The op answers an unknown class as every other op does (BT-7298). The message's own error
%% names no workspace, since `Beamtalk help:` also runs where there is none.
-spec known_class(binary(), fun(() -> T)) -> T.
known_class(Class, Help) ->
    try
        Help()
    catch
        error:#{error := #beamtalk_error{kind = class_not_found, class = 'Beamtalk'}} ->
            beamtalk_error:raise(beamtalk_repl_errors:class_not_found(Class, repl))
    end.

%% `Beamtalk help: Name` in a session also answers for the session's type
%% aliases, which are no class (ADR 0108).
-spec class_help(binary(), binary() | undefined, pid()) -> beamtalk_string:t() | binary().
class_help(Class, undefined, SessionPid) ->
    case beamtalk_repl_eval:alias_help(Class, session_aliases(SessionPid)) of
        {ok, Text} -> Text;
        {error, Error} -> beamtalk_error:raise(Error);
        not_found -> beamtalk_interface:help(Class)
    end;
class_help(Class, Selector, _SessionPid) ->
    beamtalk_interface:help(Class, beamtalk_primitive:string_from_binary(Selector)).

%% None for a caller without a session.
-spec session_aliases(pid()) -> #{binary() => beamtalk_repl_state:alias_entry()}.
session_aliases(SessionPid) ->
    try
        {ok, Aliases} = beamtalk_repl_shell:get_alias_table(SessionPid),
        Aliases
    catch
        _:_ -> #{}
    end.

-spec erlang_help(binary(), binary() | undefined) -> beamtalk_string:t().
erlang_help(Module, undefined) ->
    beamtalk_interface:erlangHelp(Module);
erlang_help(Module, Selector) ->
    beamtalk_interface:erlangHelp(Module, Selector).

%% The method ops' `class`, `selector` and `source`, with the class resolved.
-spec with_method(
    binary(), map(), fun((beamtalk_class_object:class_object(), binary(), binary()) -> term())
) -> beamtalk_repl_ops:op_result().
with_method(Op, Params, Fun) ->
    Fields = [
        {<<"class">>, beamtalk_repl_params:nonempty_binary(Params, <<"class">>)},
        {<<"selector">>, beamtalk_repl_params:nonempty_binary(Params, <<"selector">>)},
        {<<"source">>, beamtalk_repl_params:nonempty_binary(Params, <<"source">>)}
    ],
    beamtalk_repl_ops_edit:with_fields(Op, Fields, fun([Class, Selector, Source]) ->
        with_class(Class, fun(ClassObject) ->
            answer(Op, fun() -> Fun(ClassObject, Selector, Source) end)
        end)
    end).

-spec with_class(binary(), fun((beamtalk_class_object:class_object()) -> Result)) ->
    Result | {error, #beamtalk_error{}}
when
    Result :: beamtalk_repl_ops:op_result().
with_class(Class, Fun) ->
    case beamtalk_repl_ops_edit:class_object(Class) of
        {ok, ClassObject} -> Fun(ClassObject);
        {error, _} = Err -> Err
    end.

%% A param that may be absent or `null`.
-spec optional(binary(), binary(), term()) ->
    {ok, binary() | undefined} | {error, #beamtalk_error{}}.
optional(_Op, _Key, null) ->
    {ok, undefined};
optional(Op, Key, Value) ->
    case beamtalk_repl_params:nonempty_binary(#{Key => Value}, Key) of
        {ok, _} = Ok -> Ok;
        error -> beamtalk_repl_ops_edit:blank_param(Op, Key)
    end.

%% The Symbol, or the name itself for one that has none (atoms are never freed).
-spec existing_atom_or_name(binary()) -> atom() | binary().
existing_atom_or_name(Selector) ->
    case beamtalk_text:to_existing_atom(Selector) of
        {ok, Atom} -> Atom;
        error -> Selector
    end.

%% One row per loaded package. One that is unloaded meanwhile is left out.
-spec packages() -> [map()].
packages() ->
    lists:filtermap(
        fun({beamtalk_string, Name}) ->
            try beamtalk_package:named(Name) of
                #{
                    version := Version,
                    classes := Classes,
                    dependencies := Dependencies,
                    description := Description,
                    licenses := Licenses,
                    repository := Repository,
                    documentation := Documentation
                } ->
                    {true, #{
                        <<"name">> => Name,
                        <<"version">> => text(Version),
                        <<"class_count">> => length(Classes),
                        <<"dependencies">> => [text(D) || D <- Dependencies],
                        <<"description">> => text_or_null(Description),
                        <<"licenses">> => [text(L) || L <- Licenses],
                        <<"repository">> => text_or_null(Repository),
                        <<"documentation">> => text_or_null(Documentation),
                        <<"fetched_from">> => or_null(beamtalk_package:fetched_from(Name)),
                        <<"fetched_commit">> => or_null(beamtalk_package:fetched_commit(Name)),
                        <<"repository_directory">> =>
                            or_null(beamtalk_package:repository_directory(Name))
                    }}
            catch
                error:#{error := #beamtalk_error{kind = package_not_found}} -> false
            end
        end,
        beamtalk_package:all()
    ).

%% The package's authors wrote the text: a client has to say so where it shows it.
-spec package_readme(binary()) -> beamtalk_repl_ops:op_result().
package_readme(Name) ->
    try beamtalk_package:named(Name) of
        _Loaded ->
            {Text, Truncated} =
                case beamtalk_package:readme_start(Name) of
                    {ok, Start, Cut} -> {Start, Cut};
                    none -> {null, false}
                end,
            {value, #{
                <<"package">> => Name, <<"text">> => Text, <<"truncated">> => Truncated
            }}
    catch
        error:#{error := #beamtalk_error{} = Error} -> {error, Error}
    end.

-spec or_null(binary() | undefined) -> binary() | null.
or_null(undefined) -> null;
or_null(Bin) -> Bin.

-spec text_or_null(beamtalk_string:t() | nil) -> binary() | null.
text_or_null(nil) -> null;
text_or_null(Text) -> text(Text).

-spec text(beamtalk_string:t() | binary()) -> binary().
text(Text) ->
    {ok, Bin} = beamtalk_text:unwrap(Text),
    Bin.
