%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_lint).

%%% **DDD Context:** Workspace Context

-moduledoc """
What `beamtalk lint` finds in the code that a live edit brought (BT-7491).

The passes and the project's settings are those of `beamtalk lint`; the compiler runs them on
the text of the class as the workspace has it, so an edit that is not in its file yet counts
too. Asked for once the edit is installed: a finding never refuses one, and when the compiler
does not answer there are none.

Not looked for here: what needs more than the text of the class. That is the methods of a
protocol, the `native/` files of a package, and what several files say together. `beamtalk lint`
checks those.
""".

-include_lib("kernel/include/logger.hrl").

-export([text/1, findings/3, notes/4]).

-export_type([edited/0]).

-type edited() :: class | {instance | class, Selector :: binary()}.

%% More than these are only counted: a new class can have one on every line.
-define(MOST, 20).

-doc "The text of `Class` as it runs now: taken before an edit, what `findings/3` compares with.".
-spec text(binary()) -> binary() | undefined.
text(Class) ->
    case beamtalk_repl_loader_protocol:is_protocol_name(Class) of
        true -> undefined;
        false -> beamtalk_workspace_class_source:text(Class)
    end.

-doc """
A text for each finding that `Class` has now and did not have as `Was` (`undefined` for a new
class). What the edited method, or the class, had before is one more text with their number,
when there is a new finding or not.
""".
-spec findings(binary(), binary() | undefined, edited()) -> [binary()].
findings(Class, Was, Edited) ->
    case text(Class) of
        undefined -> [];
        Was -> [];
        Now -> asked(Class, Now, Was, Edited)
    end.

-doc """
`findings/3` for code whose answer is a value (`evaluate`, `try-method`): only an agent gets
them. What a person sees in the REPL stays as it is.
""".
-spec notes(binary(), binary() | undefined, edited(), beamtalk_refactor_support:author()) ->
    [binary()].
notes(_Class, _Was, _Edited, {_, human}) -> [];
notes(Class, Was, Edited, {_, agent}) -> findings(Class, Was, Edited).

-spec asked(binary(), binary(), binary() | undefined, edited()) -> [binary()].
asked(Class, Now, Was, Edited) ->
    {_Module, Path} = beamtalk_repl_loader_support:patch_module_target(Class),
    File = beamtalk_repl_loader_support:source_path_binary(Path),
    Options = (beamtalk_repl_compiler:build_class_indexes())#{
        was => Was,
        class_name => Class,
        source_path => File,
        stdlib_mode => Path =/= undefined andalso beamtalk_repl_loader_support:is_stdlib_path(Path)
    },
    Text = planned(File, Now),
    case beamtalk_compiler:lint_source(Text, maps:merge(Options, method(Edited))) of
        {ok, #{lints := Lints, before := Before}} ->
            {Shown, More} = lists:split(min(?MOST, length(Lints)), Lints),
            [worded(Lint) || Lint <- Shown] ++ more(length(More)) ++ before(Before, Edited);
        {error, Why} ->
            ?LOG_WARNING("An edit could not be checked by lint", #{
                domain => [beamtalk, runtime], class => Class, reason => Why
            }),
            []
    end.

%% A class comment is recorded as typed, and only the flush breaks its lines.
-spec planned(binary() | undefined, binary()) -> binary().
planned(undefined, Text) -> Text;
planned(File, Text) -> beamtalk_workspace_layout:planned_text(File, Text).

-spec method(edited()) -> map().
method(class) ->
    #{};
method({Side, Selector}) ->
    #{selector => Selector, is_class_method => Side =:= class}.

-spec worded(beamtalk_compiler_server:lint()) -> binary().
worded(#{message := Message, line := Line, in_method := InMethod} = Lint) ->
    Where =
        case InMethod of
            true -> <<" of the method">>;
            false -> <<" of the class">>
        end,
    iolist_to_binary([
        <<"Lint">>,
        [[<<" (">>, Rule, <<")">>] || #{rule := Rule} <- [Lint]],
        [<<", line ">>, integer_to_binary(Line), Where, <<": ">>, Message],
        [[<<"\nHint: ">>, Hint] || #{hint := Hint} <- [Lint]]
    ]).

-spec more(non_neg_integer()) -> [binary()].
more(0) ->
    [];
more(Count) ->
    [<<"Lint: ", (integer_to_binary(Count))/binary, " more; `beamtalk lint` lists them all.">>].

-spec before(non_neg_integer(), edited()) -> [binary()].
before(0, _Edited) ->
    [];
before(Count, Edited) ->
    What =
        case Edited of
            class -> <<"class">>;
            {_, _} -> <<"method">>
        end,
    Findings =
        case Count of
            1 -> <<"1 finding">>;
            _ -> <<(integer_to_binary(Count))/binary, " findings">>
        end,
    [<<"Lint: the ", What/binary, " has ", Findings/binary, " from before this edit.">>].
