%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_test_node).

%%% **DDD Context:** Workspace Context

-moduledoc """
Runs the project's tests in a program of their own (BT-7485), so that they don't meet the registered
names, ports and files of an application that runs in the workspace.

`run/2` starts a second node and answers what the `test` op answers here. The node has the state of
the workspace, also what is not saved: the same code paths, before them a directory with the code
that has no file (`beamtalk_workspace_loaded_code`), and the same classes loaded. A class that was
removed here but still has a compiled file is an empty module there. The node starts as
`beamtalk test` starts its own: with the native packages that the project needs, without the
project's application, and without a name, so nothing can connect to it.

The two talk through the node's stdout. A line with the mark of this run is news for the listener, or
the answer. Every other line is output of the tests and goes to the workspace's `Transcript`. What
the node writes to stderr is its log, and goes to the workspace's.

The node ends with the process that called `run/2`, also when that is killed
(`beamtalk_exec_port`), and so does its directory.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([run/2]).
%% The second node starts here.
-export([main/0]).
-ifdef(TEST).
-export([flags/0]).
-endif.

%% The end of the node's output is where the reason is when it ends early.
-define(MAX_OUTPUT, 4096).

%% What the second node is told, as a term in a file.
-type spec() :: #{
    mark := binary(),
    path := [file:filename()],
    root_package := binary() | undefined,
    needs := [atom()],
    modules := [module()],
    %% The params of the `test` op.
    test := map()
}.

-doc "What the `test` op answers for `Test`, run in a second node. `Listener` hears it as it goes.".
-spec run(map(), beamtalk_test_case:listener()) -> beamtalk_repl_ops:op_result().
run(Test, Listener) ->
    with_directory(fun(Dir) ->
        Mark = <<"bt-", (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary, " ">>,
        SpecFile = filename:join(Dir, "spec"),
        ok = file:write_file(SpecFile, term_to_binary(spec(Mark, Test, Dir))),
        start(SpecFile, Mark, Listener)
    end).

-spec start(file:filename(), binary(), beamtalk_test_case:listener()) ->
    beamtalk_repl_ops:op_result().
start(SpecFile, Mark, Listener) ->
    Caller = self(),
    Answer = make_ref(),
    Hear = fun
        ({news, News}) -> Listener(News);
        ({answer, Result}) -> Caller ! {Answer, Result}
    end,
    Pending = {?MODULE, make_ref()},
    put(Pending, []),
    Options = #{
        max_output => ?MAX_OUTPUT,
        env => #{<<"ERL_CRASH_DUMP_BYTES">> => <<"0">>},
        on_output => fun
            (stdout, Data) ->
                put(Pending, lines(Data, get(Pending), Mark, Hear));
            (stderr, Data) ->
                ?LOG_INFO("test node: ~ts", [text(Data)], #{domain => [beamtalk, runtime]})
        end
    },
    try beamtalk_exec_port:run(erl(), arguments(SpecFile), in_project(Options)) of
        Ended ->
            %% A node that ended while it told something leaves half a line.
            [Output | _] = binary:split(iolist_to_binary(get(Pending)), Mark),
            ok = say(Output),
            receive
                {Answer, Result} -> Result
            after 0 -> {error, ended_early(Ended, Mark)}
            end
    after
        erase(Pending)
    end.

%% Take the whole lines out of `Pending` and `Data`; answers what is left. `Pending` has no newline.
-spec lines(binary(), iodata(), binary(), fun((term()) -> term())) -> iodata().
lines(Data, Pending, Mark, Hear) ->
    case binary:split(Data, <<"\n">>) of
        [Part] ->
            [Pending, Part];
        [End, Rest] ->
            ok = line(iolist_to_binary([Pending, End]), Mark, Hear),
            lines(Rest, [], Mark, Hear)
    end.

%% A test may have printed something without a newline before the mark.
-spec line(binary(), binary(), fun((term()) -> term())) -> ok.
line(Line, Mark, Hear) ->
    case binary:split(Line, Mark) of
        [Output] ->
            say(Output);
        [Output, Told] ->
            ok = say(Output),
            _ = Hear(binary_to_term(base64:decode(string:trim(Told)))),
            ok
    end.

-spec say(binary()) -> ok.
say(<<>>) ->
    ok;
say(Output) ->
    nil = beamtalk_transcript_facade:showCr(string:trim(text(Output), trailing, "\r")),
    ok.

-spec text(binary()) -> binary().
text(Output) -> beamtalk_text:replace_invalid(Output).

-spec ended_early(term(), binary()) -> #beamtalk_error{}.
ended_early({error, {no_helper, Reason}}, _Mark) ->
    beamtalk_repl_errors:make(
        test_node_failed,
        'TestRunner',
        <<"The tests can't have a program of their own: ", (text(Reason))/binary>>,
        <<"Run them in the running program.">>
    );
ended_early({error, Reason}, _Mark) ->
    failed(beamtalk_error:format_text("The program of the tests failed: ~ts", [Reason]));
ended_early({ok, Status, Stdout, Stderr}, Mark) ->
    Printed = [Line || Line <- whole_lines(Stdout), is_output(Line, Mark)],
    Last = string:trim(text(iolist_to_binary([Stderr, "\n", lists:join("\n", Printed)]))),
    Ended = beamtalk_error:format_text(
        "The program of the tests ended before they did, with status ~b", [Status]
    ),
    failed(
        case Last of
            <<>> -> Ended;
            _ -> <<Ended/binary, ":\n", Last/binary>>
        end
    ).

%% Of a longer output only the end was kept, and its first line may have lost the mark.
-spec whole_lines(binary()) -> [binary()].
whole_lines(Stdout) ->
    [First | Rest] = binary:split(Stdout, <<"\n">>, [global]),
    case byte_size(Stdout) < ?MAX_OUTPUT of
        true -> [First | Rest];
        false -> Rest
    end.

-spec is_output(binary(), binary()) -> boolean().
is_output(Line, Mark) -> binary:match(Line, Mark) =:= nomatch.

-spec failed(binary()) -> #beamtalk_error{}.
failed(Message) -> beamtalk_repl_errors:make(test_node_failed, 'TestRunner', Message).

%%====================================================================
%% The start of the second node
%%====================================================================

-spec erl() -> binary().
erl() ->
    Bin = filename:join(code:root_dir(), "bin"),
    case os:find_executable("erl", Bin) of
        false -> <<"erl">>;
        Path -> beamtalk_native_text:from_native(Path)
    end.

-spec arguments(file:filename()) -> [binary()].
arguments(SpecFile) ->
    Own = filename:join(code:lib_dir(beamtalk_workspace), "ebin"),
    flags() ++
        [<<"-noinput">>, <<"-boot">>, <<"no_dot_erlang">>] ++
        [<<"-pa">>, beamtalk_native_text:from_native(Own)] ++
        [<<"-s">>, atom_to_binary(?MODULE), <<"main">>] ++
        [<<"-extra">>, beamtalk_native_text:from_native(SpecFile)].

%% Those of every node that Beamtalk starts, as in `beamtalk-process` (`erl/mod.rs`). The fixture
%% `erl_flags_conformance.json` checks both.
-spec flags() -> [binary()].
flags() ->
    [<<"+fnu">>, <<"-kernel">>, <<"standard_io_encoding">>, <<"unicode">>, <<"+zhft">>, <<"5000">>].

%% `beamtalk test` runs in the project's directory too.
-spec in_project(beamtalk_exec_port:run_options()) -> beamtalk_exec_port:run_options().
in_project(Options) ->
    case beamtalk_workspace_meta:get_metadata() of
        {ok, #{project_path := Path}} when Path =/= undefined ->
            Options#{dir => beamtalk_native_text:from_native(Path)};
        _ ->
            Options
    end.

-spec spec(binary(), map(), file:filename()) -> spec().
spec(Mark, Test, Dir) ->
    Overlay = filename:join(Dir, "ebin"),
    ok = file:make_dir(Overlay),
    Kept = beamtalk_workspace_loaded_code:kept(),
    Path = [filename:absname(D) || D <- code:get_path(), filelib:is_dir(D)],
    Root = beamtalk_package:root_package_name(),
    Gone = [{Module, empty(Module)} || Module <- not_loaded(Root, Path)],
    [
        ok = file:write_file(filename:join(Overlay, atom_to_list(Module) ++ ".beam"), Binary)
     || {Module, Binary} <- Kept ++ Gone
    ],
    #{
        mark => Mark,
        path => [Overlay | Path],
        root_package => Root,
        needs => needs(),
        modules => loaded(),
        test => Test
    }.

%% The class modules that the workspace has loaded, less the standard library's, which starts by
%% itself, and those that a renamed class has left.
-spec loaded() -> [module()].
loaded() ->
    [
        Module
     || {Module, _File} <- code:all_loaded(),
        beamtalk_module_activation:is_release_class_module(Module),
        erlang:module_loaded(Module),
        not lists:any(
            fun(Name) -> beamtalk_superclass_module:has_left(Name, Module) end,
            beamtalk_module_activation:extract_class_names(Module)
        )
    ].

%% The project's classes that have a file but are not in the workspace, such as one that was removed.
-spec not_loaded(binary() | undefined, [file:filename()]) -> [module()].
not_loaded(undefined, _Path) ->
    [];
not_loaded(Root, Path) ->
    [
        Module
     || Dir <- Path,
        Module <- beamtalk_module_activation:find_bt_modules_in_dir(Dir),
        beamtalk_module_name:package_of(Module) =:= Root,
        not erlang:module_loaded(Module)
    ].

-spec empty(module()) -> binary().
empty(Module) ->
    Forms = [{attribute, erl_anno:new(1), module, Module}],
    {ok, Module, Binary} = compile:forms(Forms, []),
    Binary.

%% The native packages that the project needs, in the order of their start.
-spec needs() -> [atom()].
needs() ->
    case application:get_env(beamtalk_workspace, project_application) of
        {ok, {#{needs := Needs}, _State}} -> Needs;
        _ -> []
    end.

%% A directory for `Fun`, which goes when `Fun` is done or this process is killed.
-spec with_directory(fun((file:filename()) -> Result)) -> Result.
with_directory(Fun) ->
    Temp = beamtalk_native_text:to_native(
        beamtalk_text:to_binary(beamtalk_file:'tempDirectory'())
    ),
    Name = "beamtalk-tests-" ++ binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(8))),
    Dir = filename:join(Temp, Name),
    ok = file:make_dir(Dir),
    %% It has the code of the project.
    ok = file:change_mode(Dir, 8#700),
    Owner = self(),
    {Keeper, Monitor} = spawn_monitor(fun() ->
        Ref = monitor(process, Owner),
        receive
            {'DOWN', Ref, process, Owner, _} -> ok;
            {Owner, done} -> ok
        end,
        file:del_dir_r(Dir)
    end),
    try
        Fun(Dir)
    after
        Keeper ! {Owner, done},
        receive
            {'DOWN', Monitor, process, Keeper, _} -> ok
        end
    end.

%%====================================================================
%% In the second node
%%====================================================================

-doc "Run the tests that the file in the arguments names, tell of them on stdout, and end the node.".
-spec main() -> no_return().
main() ->
    [SpecFile] = init:get_plain_arguments(),
    {ok, Binary} = file:read_file(SpecFile),
    #{mark := Mark, path := Path} = Spec = binary_to_term(Binary),
    true = code:set_path(Path),
    ok = beamtalk_logging_config:log_to_stderr(),
    Answer =
        try
            case prepare(Spec) of
                [] -> tests(Spec);
                Missing -> {error, not_there(Missing)}
            end
        catch
            _:Reason:Stack ->
                Text = beamtalk_error:format_safe(Reason, Stack),
                {error, failed(<<"The program of the tests could not start: ", Text/binary>>)}
        end,
    ok = tell(Mark, {answer, Answer}),
    beamtalk_script_harness:stop_node(0).

%% As `beamtalk test` does (`run_bunit_tests` in `test/execution.rs`).
%% Answers the project's modules that did not load: without them a run could pass with fewer tests.
-spec prepare(spec()) -> [module()].
prepare(#{root_package := Root, needs := Needs, modules := Modules}) ->
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    ok = beamtalk_workspace_callback:register_if_loaded(beamtalk_workspace_callback_impl),
    ok = set_root_package(Root),
    [{ok, _} = application:ensure_all_started(App) || App <- Needs],
    %% Why a module did not load is in the log.
    {ok, Errors} = beamtalk_module_activation:activate_modules(Modules, #{}),
    [
        Module
     || {Module, _Reason} <- Errors,
        Root =:= undefined orelse beamtalk_module_name:package_of(Module) =:= Root
    ].

-spec not_there([module()]) -> #beamtalk_error{}.
not_there(Modules) ->
    Names = lists:join(", ", [atom_to_binary(Module) || Module <- Modules]),
    beamtalk_repl_errors:make(
        test_node_failed,
        'TestRunner',
        iolist_to_binary(["The program of the tests could not load ", Names]),
        <<"Build the project, or load it from disk.">>
    ).

-spec set_root_package(binary() | undefined) -> ok.
set_root_package(undefined) -> ok;
set_root_package(Root) -> beamtalk_package:set_root_package(Root).

-spec tests(spec()) -> beamtalk_repl_ops:op_result().
tests(#{mark := Mark, test := Test}) ->
    beamtalk_test_case:with_listener(fun(News) -> tell(Mark, {news, News}) end, fun() ->
        beamtalk_repl_ops_dev:run_tests(Test)
    end).

-spec tell(binary(), term()) -> ok.
tell(Mark, Term) ->
    io:put_chars(user, [Mark, base64:encode(term_to_binary(Term)), "\n"]).
