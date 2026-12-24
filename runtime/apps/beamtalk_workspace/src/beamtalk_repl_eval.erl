%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_eval).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Expression evaluation orchestration for the Beamtalk REPL

Orchestrates compilation, module loading, execution, and result processing
for REPL expressions. Delegates compilation to beamtalk_repl_compiler and
module loading to beamtalk_repl_loader.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    do_eval/2, do_eval/3,
    do_eval_trace/2, do_eval_trace/3,
    do_dispatch/5,
    dispatch_sync/3,
    dispatch_sync/4,
    validate_run_entry/3,
    do_show_codegen/2
]).
%% Cockpit reload-from-disk after a content-mutating git op. Reloads a
%% reverted `.bt` file into the live image (image == disk) and repopulates the
%% workspace_meta class-source cache. Called via RPC from the LiveView client.
-export([reload_file/1]).

%% ADR 0095 Phase 2 — stateless evaluate-in-context for the Inspector's
%% value `evaluate:`. Called from beamtalk_inspector
%% (beamtalk_runtime) via beamtalk_workspace_callback_impl.
-export([eval_with_self/2]).

%% ADR 0082 Phase 1 — stateless live method patch backing
%% `Behaviour compile:source:' / `tryCompile:source:'. Called via
%% beamtalk_workspace_callback_impl from beamtalk_class_refactor.
-export([compile_method/4, compile_method/6, compile_method/7]).

%% ADR 0105 Phase 3 — stateless pre-save advisory precheck backing
%% `Behaviour precheckCompile:source:'. Called via
%% beamtalk_workspace_callback_impl from beamtalk_class_refactor.
-export([precheck_method/4]).

%% ADR 0082 revert completeness — remove a live method (the
%% *add* revert case) and remove a live class (new-class revert).
%% ADR 0112 Phase 1 — remove_method/4 adds an explicit stdlib policy
%% so the future `removeSelector:` primitive can reach stdlib classes through
%% this SAME function rather than a forked copy; remove_method/3 keeps the
%% revert-of-an-add caller's unchanged refuse-stdlib default.
-export([remove_method/3, remove_method/4, remove_class/1]).

%% Workspace binding-mutation announcement with an explicit session id.
%% Called from `beamtalk_repl_shell` for the clear / pending put/remove paths,
%% whose shell gen_server process does not carry `beamtalk_session_id` in its
%% process dictionary (that is seeded only in eval workers).
-export([announce_binding_changed/3]).

%% Exported for testing (only in test builds)
-ifdef(TEST).
-export([
    apply_output_limit/3,
    with_changelog_warnings/1,
    announce_binding_changed/2,
    maybe_await_future/1,
    rebuild_bindings_from_steps/3,
    cleanup_module/1,
    strip_internal_bindings/1,
    inject_output/3,
    handle_class_definition/6,
    handle_method_definition/4,
    handle_protocol_definition/4,
    handle_type_alias_definition/3,
    maybe_help_for_alias/2,
    format_alias_help/2,
    wrap_load_err/3,
    resolve_entry/3,
    is_keyword_selector/1,
    class_name_binary/1,
    class_name_binaries/1
]).
-endif.

-define(WORKSPACE_BINDINGS_KEY, '__workspace_user_bindings__').

-doc """
Result of evaluating an expression. The `script_exit` shape carries the
status of a connected-session `Program exit: Code` so the shell can report it and
terminate the session; `ok`/`error` are the ordinary value/failure shapes.
""".
-type eval_result() ::
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {script_exit, non_neg_integer(), binary(), [beamtalk_repl_protocol:warning()],
        beamtalk_repl_state:state()}.

-export_type([eval_result/0]).

%% `plain` answers the last statement's value; `trace` one step per statement.
-type eval_mode() :: plain | trace.
%% What a loaded eval module answers, and which variables it assigns.
%% Per statement, in order: the variable it assigns and its value's static
%% class (BT-5833, BT-5834).
-type assignment() :: beamtalk_repl_compiler:assignment().
-type statements() ::
    {result, assignment(), [assignment()], [binary() | none]}
    | {steps, [assignment()], [binary() | none]}.

%%% Public API

-doc "Evaluate a Beamtalk expression.".
-spec do_eval(string(), beamtalk_repl_state:state()) -> eval_result().
do_eval(Expression, State) ->
    do_eval(Expression, State, undefined).

-doc "Evaluate with optional streaming subscriber.".
-spec do_eval(string(), beamtalk_repl_state:state(), pid() | undefined) -> eval_result().
do_eval(Expression, State, Subscriber) ->
    eval(plain, Expression, State, Subscriber).

-doc """
The one eval path behind `do_eval/3` and `do_eval_trace/3` (BT-5790).

`Mode` changes only how the statements of a plain expression are compiled and
answered: `plain` answers the last statement's value, `trace` one
`{SourceBin, Value}` step per top-level statement. Everything else is shared,
so the two cannot drift: `:help <Alias>`, the bindings and type aliases the
compile sees, class/method/protocol/type alias definitions (a traced
definition answers one step, its whole source with the plain value), the
`BindingChanged` announcements (`announce_assignments/2`), Character tagging
of each value (`maybe_tag_character/2`), errors, `Program exit:`, and the
output limit.
""".
-spec eval(eval_mode(), string(), beamtalk_repl_state:state(), pid() | undefined) ->
    eval_result().
eval(Mode, Expression, State, Subscriber) ->
    %% ADR 0108 Phase 8: `:help <Alias>` short-circuits before
    %% compilation — see maybe_help_for_alias/2 for why the ordinary
    %% `Beamtalk help: X` eval path cannot see session-local aliases.
    case maybe_help_for_alias(Expression, State) of
        {ok, HelpText} ->
            as_mode(Mode, Expression, {ok, HelpText, <<>>, [], State});
        {transcript, HelpText} ->
            %% BT-6184: the `:help` shape — text goes out as Transcript output
            %% and the value is `nil`, exactly what evaluating it would give.
            as_mode(Mode, Expression, {ok, nil, HelpText, [], State});
        not_found ->
            with_changelog_warnings(fun() ->
                do_eval_expression(Mode, Expression, State, Subscriber)
            end)
    end.

%% A whole-source result in `Mode`'s shape: trace mode answers it as one step
%% whose source is the whole expression. `Expression` is UTF-8 bytes, as the
%% compiler is sent it (`beamtalk_repl_compiler`'s `list_to_binary/1`).
-spec as_mode(eval_mode(), string(), eval_result()) -> eval_result().
as_mode(trace, Expression, {ok, Value, Output, Warnings, State}) ->
    {ok, [{list_to_binary(Expression), Value}], Output, Warnings, State};
as_mode(_Mode, _Expression, Result) ->
    Result.

-doc """
Run `Fun` (an eval) and add to its reply the warnings for any ChangeLog entry
that could not be recorded for a change the eval made live (BT-5084). The
primitives that make such changes (`removeSelector:`, `renameTo:`,
`removeFromSystem`, `newClass:at:`, ...) return a plain value, so they queue the
warning in this process (`beamtalk_refactor_support:note_changelog_result/1`).
""".
-spec with_changelog_warnings(fun(() -> Result)) -> Result when
    Result :: tuple().
with_changelog_warnings(Fun) ->
    case beamtalk_refactor_support:collect_changelog_warnings(Fun) of
        {Result, []} -> Result;
        {Result, Extra} -> setelement(4, Result, element(4, Result) ++ Extra)
    end.

-spec do_eval_expression(eval_mode(), string(), beamtalk_repl_state:state(), pid() | undefined) ->
    eval_result().
do_eval_expression(Mode, Expression, State, Subscriber) ->
    Counter = beamtalk_repl_state:get_eval_counter(State),
    ModuleName = beamtalk_module_name:repl_eval_module(Counter),
    NewState = beamtalk_repl_state:increment_eval_counter(State),

    SessionBindings = beamtalk_repl_state:get_bindings(State),
    %% Merge workspace user bindings into session bindings.
    WorkspaceUserBindings = beamtalk_workspace_interface_primitives:get_user_bindings(),
    WorkspaceOnlyBindings = maps:without(maps:keys(SessionBindings), WorkspaceUserBindings),
    Bindings0 = maps:merge(WorkspaceUserBindings, SessionBindings),
    Bindings = Bindings0#{?WORKSPACE_BINDINGS_KEY => WorkspaceOnlyBindings},

    case compile_definition_or_expression(Mode, Expression, ModuleName, Bindings, State) of
        {redefine, ClassName, Definition, <<>>} ->
            as_mode(Mode, Expression, redefine_class(ClassName, Definition, NewState));
        {redefine, ClassName, Definition, Rest} ->
            maybe
                {ok, Answer, _, Warnings, State1} ?=
                    redefine_class(ClassName, Definition, NewState),
                Result = do_eval_expression(Mode, binary_to_list(Rest), State1, Subscriber),
                after_redefinition(Mode, Definition, Answer, Warnings, Result)
            end;
        %% Inline class definition
        {ok, class_definition, ClassInfo, Warnings} ->
            as_mode(
                Mode,
                Expression,
                handle_class_definition(
                    ClassInfo, Warnings, Expression, Bindings, NewState, Subscriber
                )
            );
        %% Standalone method definition
        {ok, method_definition, MethodInfo, Warnings} ->
            as_mode(
                Mode,
                Expression,
                handle_method_definition(MethodInfo, Warnings, Expression, NewState)
            );
        %% Protocol definition
        {ok, protocol_definition, ProtocolInfo, Warnings} ->
            as_mode(
                Mode,
                Expression,
                handle_protocol_definition(ProtocolInfo, Warnings, Expression, NewState)
            );
        %% ADR 0108 Phase 8: type alias definition
        {ok, type_alias_definition, AliasInfo, Warnings} ->
            as_mode(Mode, Expression, handle_type_alias_definition(AliasInfo, Warnings, NewState));
        {ok, Binary, ExprInfo, Warnings} ->
            case code:load_binary(ModuleName, "", Binary) of
                {module, ModuleName} ->
                    eval_loaded_module(
                        ModuleName,
                        statements(Mode, ExprInfo),
                        Bindings,
                        Subscriber,
                        Warnings,
                        NewState
                    );
                {error, Reason} ->
                    wrap_load_err(Reason, Warnings, NewState)
            end;
        {error, Reason} ->
            wrap_compile_err(Reason, NewState)
    end.

%% The header and fields of a class that has a file are not compiled here: they
%% make a class only together with the methods it keeps (BT-6973).
compile_definition_or_expression(Mode, Expression, ModuleName, Bindings, State) ->
    case beamtalk_repl_loader_redefine:target(Expression) of
        {ok, ClassName, Definition, Rest} ->
            {redefine, ClassName, Definition, Rest};
        {error, _} = Error ->
            Error;
        none ->
            %% ADR 0108 Phase 8: forward this session's earlier-turn
            %% alias declarations so `::` annotations in Expression resolve them.
            KnownTypeAliasSources = beamtalk_repl_state:known_type_alias_sources(State),
            compile_expression(Mode, Expression, ModuleName, Bindings, KnownTypeAliasSources)
    end.

compile_expression(plain, Expression, ModuleName, Bindings, KnownTypeAliasSources) ->
    beamtalk_repl_compiler:compile_expression(
        Expression, ModuleName, Bindings, KnownTypeAliasSources
    );
compile_expression(trace, Expression, ModuleName, Bindings, KnownTypeAliasSources) ->
    beamtalk_repl_compiler:compile_expression_trace(
        Expression, ModuleName, Bindings, KnownTypeAliasSources
    ).

%% The result of the expressions that follow a definition, with what became of the
%% class: a step of its own in trace mode, else the first warning. An error of the
%% expressions says it too, since the class stays changed (BT-6981).
-spec after_redefinition(
    eval_mode(), binary(), binary(), [beamtalk_repl_protocol:warning()], eval_result()
) -> eval_result().
after_redefinition(trace, Definition, Answer, Warnings, {ok, Steps, Output, More, State}) ->
    {ok, [{Definition, Answer} | Steps], Output, Warnings ++ More, State};
after_redefinition(_Mode, _Definition, Answer, Warnings, Result) ->
    setelement(4, Result, [Answer | Warnings] ++ element(4, Result)).

%% What the loaded module's `eval/1` answers, from the compiler's answer about
%% which variable each statement assigns (BT-4911).
statements(plain, #{
    assigned_var := AssignedVar, step_assignments := StepAssignments, step_classes := StepClasses
}) ->
    %% An older port binary reports only `assigned_var'.
    Assignments =
        case {StepAssignments, AssignedVar} of
            {[], {var, _}} -> [AssignedVar];
            _ -> StepAssignments
        end,
    {result, AssignedVar, Assignments, StepClasses};
statements(trace, #{step_assignments := StepAssignments, step_classes := StepClasses}) ->
    {steps, StepAssignments, StepClasses}.

-doc """
Intercept `:help <Alias>` before compilation (ADR 0108 Phase 8).

`:help <Name>` is client-side sugar (`crates/beamtalk-cli/src/commands/repl/mod.rs`'s
`handle_help_topic`) for evaluating `Beamtalk help: <Name>`, ordinarily routed
through `beamtalk_interface:handle_help/1` — which only resolves *global*
`beamtalk_class_registry` entries. A REPL-session-declared type alias has no
live BEAM class or process to register there (aliases erase entirely at
resolution time — ADR 0108 Semantics), so that path can never see one.
Intercepting here, where `State` (and therefore the session's `alias_table`)
is directly available, answers a bare `Beamtalk help: <Name>` naming a known
alias without reaching the compiler/eval pipeline at all. Anything else — a
class/protocol name, or the `selector:`/`class` forms `:help` also builds —
does not match the exact-bare-identifier pattern and falls through to the
ordinary eval path unchanged.

BT-6184: the REPL's `:help` does not send the bare form — it sends
`Transcript show: (Beamtalk help: <Name>). nil` (so multi-line text prints
unquoted, BT-4167) — and the bare-only pattern never matched it, so
`:help <Alias>` reported "Class not found". Both shapes are accepted; the
wrapped one answers as Transcript output with value `nil`, like the eval would.
The shape is pinned on both sides: `help_topic_command_evaluates_beamtalk_help`
(Rust) asserts the exact string the CLI sends, and the `help_alias`
repl-protocol case runs `:help <Alias>` through the real CLI path.
""".
-spec maybe_help_for_alias(string(), beamtalk_repl_state:state()) ->
    {ok, binary()} | {transcript, binary()} | not_found.
maybe_help_for_alias(Expression, State) ->
    case
        re:run(
            Expression,
            "^(?:(Transcript show: \\()?Beamtalk help: ([A-Za-z][A-Za-z0-9_]*)(?(1)\\)\\. nil))$",
            [{capture, all_but_first, binary}]
        )
    of
        {match, [Wrapper, Name]} ->
            case lookup_alias(Name, State) of
                {ok, Entry} when Wrapper =:= <<>> -> {ok, format_alias_help(Name, Entry)};
                {ok, Entry} -> {transcript, format_alias_help(Name, Entry)};
                error -> not_found
            end;
        _ ->
            not_found
    end.

-doc """
The alias `Name` for `:help`: the session's own table first (REPL-declared and
stdlib aliases), then the aliases declared by the workspace project's source
files (BT-6589). A file the workspace loaded never reaches the session table,
because aliases erase at compile time and leave no loaded module to read them
from; the compiler's project scan (`beamtalk_compiler:project_alias_declarations/1`,
the derivation `beamtalk build` writes into the `.app` file) is the one place
that sees them. The scan reads and parses every project file through the shared
compiler server, so it is the slow path: it runs only for a name that is neither
a session alias nor a loaded class. A session alias wins over a project alias of
the same name. No project, or a scan that fails, is just `error`: `:help` then
reports the name as unknown, as before.
""".
-spec lookup_alias(binary(), beamtalk_repl_state:state()) ->
    {ok, beamtalk_repl_state:alias_entry()} | error.
lookup_alias(Name, State) ->
    case maps:find(Name, beamtalk_repl_state:get_alias_table(State)) of
        {ok, _} = Found ->
            Found;
        error ->
            %% A loaded class is never an alias (the compiler rejects the
            %% clash), so skip the project scan for the common `:help <Class>`.
            case is_loaded_class(Name) of
                true -> error;
                false -> lookup_project_alias(Name)
            end
    end.

-spec is_loaded_class(binary()) -> boolean().
is_loaded_class(Name) ->
    try binary_to_existing_atom(Name, utf8) of
        Atom -> beamtalk_class_registry:class_exists(Atom)
    catch
        error:badarg -> false
    end.

-spec lookup_project_alias(binary()) -> {ok, beamtalk_repl_state:alias_entry()} | error.
lookup_project_alias(Name) ->
    case beamtalk_repl_paths:project_root() of
        {ok, Root} ->
            case beamtalk_compiler:project_alias_declarations(Root) of
                {ok, Rows} ->
                    case [R || #{name := N} = R <- Rows, N =:= Name] of
                        [Row | _] -> {ok, project_alias_entry(Row)};
                        [] -> error
                    end;
                {error, _Class, _Message} ->
                    error
            end;
        {error, _} ->
            error
    end.

-spec project_alias_entry(map()) -> beamtalk_repl_state:alias_entry().
project_alias_entry(Row) ->
    #{
        params => maps:get(params, Row, []),
        recursive => maps:get(recursive, Row, false) =:= true,
        expansion => maps:get(expansion, Row),
        doc_comment => maps:get(doc, Row, undefined),
        declared_in => maps:get(source_file, Row, <<"project">>)
    }.

-doc """
Render `:help <Alias>` output (ADR 0108 Phase 8).

`type Name = <expansion>` (with its parameter list, `type Table(K, V) =
...`, for a parametric alias: ADR 0164), then — only when a doc comment is
present — a
blank line and the indented doc text, then a blank line and
`Declared in: <declared_in>`. `declared_in` is `<<"REPL">>` for a
session-declared alias (this issue's chosen convention, flagged in the PR
description for maintainer sign-off per AGENTS.md's REPL-output rule,
alongside the `type` declaration's own echo-value decision) or
`<<"stdlib">>` for one seeded from stdlib's own compiled declarations
(`beamtalk_repl_state:stdlib_alias_table/0`) — same sign-off flag, chosen to
match `package => 'stdlib'`'s existing convention elsewhere (e.g.
`format_stdlib_class_entry`) rather than a full `source_file` path.
""".
-spec format_alias_help(binary(), beamtalk_repl_state:alias_entry()) -> binary().
format_alias_help(Name, #{doc_comment := DocComment, declared_in := DeclaredIn} = Entry) ->
    Header = beamtalk_repl_state:alias_declaration(Name, Entry),
    CommentBlock =
        case DocComment of
            undefined -> <<>>;
            Doc -> <<"\n\n  ", Doc/binary>>
        end,
    %% ADR 0164: a recursive alias says so, on its own line above `Declared in:`.
    RecursiveLine =
        case maps:get(recursive, Entry, false) of
            true -> <<"\n\nRecursive: yes">>;
            false -> <<>>
        end,
    <<Header/binary, CommentBlock/binary, RecursiveLine/binary, "\n\nDeclared in: ",
        DeclaredIn/binary>>.

-doc "Handle a `type Name = ...` declaration (ADR 0108 Phase 8).".
-spec handle_type_alias_definition(
    map(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()
) ->
    eval_result().
handle_type_alias_definition(AliasInfo, Warnings, State) ->
    #{alias_name := Name, expansion := Expansion, doc_comment := DocComment} = AliasInfo,
    Entry = #{
        params => maps:get(params, AliasInfo, []),
        recursive => maps:get(recursive, AliasInfo, false) =:= true,
        expansion => Expansion,
        doc_comment => DocComment,
        declared_in => <<"REPL">>
    },
    NewState = beamtalk_repl_state:put_alias(Name, Entry, State),
    %% ADR 0108 hot-reload re-check trigger: keep the compiler
    %% server's ambient alias cache in sync with session state so a later
    %% `diagnostics/3` re-check round trip (`beamtalk_recheck.erl`) — and
    %% every subsequent `compile`/`compile_method` this session — resolves
    %% `::` annotations against this (possibly just-redefined) alias table.
    %% Then trigger the dependent-site re-check: a redefinition of `Name`
    %% invalidates any annotation-resolution or exhaustiveness proof
    %% computed against its previous expansion — this is a no-op query
    %% (`beamtalk_alias_xref:dependents_of/1` returns `[]`) for a brand-new
    %% alias name with no recorded dependents yet.
    beamtalk_compiler_server:register_aliases(
        beamtalk_repl_state:known_type_alias_sources(NewState)
    ),
    beamtalk_repl_loader_recheck:spawn_alias_change_recheck([Name]),
    %% REPL display-value decision (flagged in the PR description for
    %% maintainer sign-off per AGENTS.md's REPL-output rule): echo the
    %% declared name as a plain binary. BT-4167: binaries (Strings) now
    %% display quoted (`"Direction"`), distinct from bare class names
    %% (`Counter`) — the alias echo is a String value, not a class
    %% reference, so quoting is correct. Unlike a class name, this never
    %% needs to become an atom (no BEAM module to load under it), so the
    %% binary is used directly.
    {ok, Name, <<>>, Warnings, NewState}.

-doc """
Dispatch a class entry method (`ClassName selector [argv]`) in this connected
session (ADR 0099 §3 / Phase 5).

The connected-mode counterpart of run-mode's `beamtalk_script_harness:dispatch/3`:
`beamtalk run ClassName selector [args] --connect` sends a `run-entry` op, which
lands here on a session eval worker. The class is resolved from the live image,
then `beamtalk_class_dispatch:class_send/3` runs the entry on **this worker's own
synchronous call chain** — so a `Program exit: N` raised by the entry unwinds as
`{beamtalk_script_exit, N}` and is caught here exactly like the `do_eval` path,
letting the shell report the status and end the session while the shared node
stays up.

`SelectorBin` carries the trailing `:` for the arity-1 keyword (`main:`) form, in
which case `Argv` (the program arguments as a `List(String)`, i.e. a list of
UTF-8 binaries) is passed as the single method argument; a unary entry (`run`)
receives no arguments. `Subscriber` is the streaming output sink (the connecting
client) — `Console` writes reach it via the captured group leader, mirroring the
streaming `eval` path. The capture process is also published as the *entry group
leader*, for the constructors the entry calls; see the inline note below.

Returns the shared `eval_result()` shape (`{ok, …}` / `{error, …}` /
`{script_exit, …}`) so the shell's existing `eval_result` handling applies
unchanged. A class that is not loaded, or a selector the class does not
understand, is returned as a structured `#beamtalk_error{}` error rather than
raised.
""".
-spec do_dispatch(
    binary(), binary(), [binary()], pid() | undefined, beamtalk_repl_state:state()
) -> eval_result().
do_dispatch(ClassNameBin, SelectorBin, Argv, Subscriber, State) ->
    {CapturePid, _PrevGroupLeader} = CaptureRef = beamtalk_io_capture:start(Subscriber),
    %% `beamtalk_io_capture:start/1` only redirects *this* worker's IO. The
    %% entry runs here, but a constructor it calls can run in its class's
    %% constructor owner, which keeps the node's group leader — so its
    %% `Console` output would go to the detached node's stdout and the client
    %% would see nothing. Publishing the capture process as the entry group
    %% leader makes the owner adopt it for the duration of the call
    %% (`beamtalk_class_session:seed_session_context_from/1`), giving
    %% `--connect` the same "the program's output is my output" contract run
    %% mode gets for free from the node's own stdout. Scoped to this
    %% `run-entry` path: `do_eval` never seeds the key, so REPL `eval` keeps
    %% routing output exactly as before.
    PrevEntryGl = put(beamtalk_entry_group_leader, CapturePid),
    EvalResult =
        try dispatch_sync(ClassNameBin, SelectorBin, Argv) of
            {ok, Value} -> {ok, Value, State};
            {script_exit, Code} -> {script_exit, Code, State};
            {error, Err} -> {error, Err, State}
        after
            %% Unlike the eval path there is no transient eval module to
            %% purge — the entry runs in already-loaded class code. The
            %% capture process outlives this call only as a proxy to the
            %% original group leader, so drop the key before it can name a
            %% sink that is no longer streaming.
            case PrevEntryGl of
                undefined -> erase(beamtalk_entry_group_leader);
                _ -> put(beamtalk_entry_group_leader, PrevEntryGl)
            end
        end,
    Output = beamtalk_io_capture:stop(CaptureRef),
    inject_output(EvalResult, Output, []).

%% Resolve a `(ClassName, Selector)` entry against the live image for
%% `dispatch_sync/3`. Both names must already exist (the receiver is loaded; the
%% selector names one of its methods), so we use existing-atom lookups and never
%% grow the atom table from client-supplied strings. A missing receiver or
%% selector becomes a structured error the caller surfaces verbatim.
%%
%% The receiver name must be a registered class, dispatched class-side. That
%% includes the class-side facades `Beamtalk`, `Workspace` and `Transcript`
%% (ADR 0129): there are no singleton instances to resolve.
-type entry_receiver() :: {class, atom()}.
-spec resolve_entry(binary(), binary(), beamtalk_repl_errors:class_not_found_context()) ->
    {ok, entry_receiver(), atom()} | {error, #beamtalk_error{}}.
resolve_entry(ClassNameBin, SelectorBin, Context) ->
    case resolve_entry_receiver(ClassNameBin) of
        {ok, Receiver} ->
            case beamtalk_repl_errors:safe_to_existing_atom(SelectorBin) of
                {ok, Selector} ->
                    {ok, Receiver, Selector};
                {error, _} ->
                    {error, dispatch_dnu_error(ClassNameBin, SelectorBin)}
            end;
        error ->
            {error, beamtalk_repl_errors:class_not_found(ClassNameBin, Context)}
    end.

-spec resolve_entry_receiver(binary()) -> {ok, entry_receiver()} | error.
resolve_entry_receiver(ClassNameBin) ->
    case beamtalk_repl_errors:safe_to_existing_atom(ClassNameBin) of
        {ok, Name} ->
            case beamtalk_runtime_api:class_exists(Name) of
                false -> error;
                true -> {ok, {class, Name}}
            end;
        {error, _} ->
            error
    end.

%% Send a resolved entry class-side; the method runs in this process.
-spec send_entry(entry_receiver(), atom(), list()) -> term().
send_entry({class, ClassName}, Selector, Args) ->
    beamtalk_class_dispatch:class_send(ClassName, Selector, Args).

%% True when the selector is the arity-1 keyword form (`main:`), i.e. it ends in
%% a single trailing colon — the CLI validates the shape, so a non-empty binary
%% ending in `:` is the keyword entry and anything else is the unary entry.
%% Delegates to the canonical `beamtalk_class_builder:is_keyword_selector/1`
%% via `beamtalk_runtime_api` instead of duplicating it.
-spec is_keyword_selector(binary()) -> boolean().
is_keyword_selector(SelectorBin) -> beamtalk_runtime_api:is_keyword_selector(SelectorBin).

-doc """
Synchronous run-entry dispatch (ADR 0125 §1.7) — the resolve+dispatch+
exception-mapping core `do_dispatch/5` itself calls, wrapped there in the
async-streaming/IO-capture plumbing only a REPL session needs. Also called
directly by `beamtalk_release_launcher`'s `eval`/`rpc` launcher verbs
(BT-3573), which have no subscriber to stream to: `eval` runs in a throwaway
VM and inherits the VM's own stdout, and `rpc`'s caller only wants the final
result. One function, two callers — never a parallel dispatcher. Resolves
`ClassNameBin`/`SelectorBin` via the same `resolve_entry/3` +
`is_keyword_selector/1` this module already uses, and maps `Program exit: N`
(`throw({beamtalk_script_exit, N})`) to `{script_exit, N}` rather than letting
it propagate — so a caller on the *dispatching* side (the `eval` VM, the
process `rpc:call/5` spawns on the target node, or `do_dispatch/5`'s own
caller) always gets back data, never an exception.
""".
-spec dispatch_sync(binary(), binary(), [binary()]) ->
    {ok, term()} | {script_exit, integer()} | {error, #beamtalk_error{} | term()}.
dispatch_sync(ClassNameBin, SelectorBin, Argv) ->
    dispatch_sync(ClassNameBin, SelectorBin, Argv, connect).

-doc """
`dispatch_sync/3` with the `class_not_found` hint context named by the caller:
`connect` for the WebSocket `run-entry` op, `release` for the release
launcher's `eval`/`rpc` verbs (BT-5408), whose hint must not point at a REPL
or `--connect` that do not exist for a release.
""".
-spec dispatch_sync(
    binary(), binary(), [binary()], beamtalk_repl_errors:class_not_found_context()
) ->
    {ok, term()} | {script_exit, integer()} | {error, #beamtalk_error{} | term()}.
dispatch_sync(ClassNameBin, SelectorBin, Argv, Context) ->
    case resolve_entry(ClassNameBin, SelectorBin, Context) of
        {ok, Receiver, Selector} ->
            DispatchArgs =
                case is_keyword_selector(SelectorBin) of
                    true -> [Argv];
                    false -> []
                end,
            try send_entry(Receiver, Selector, beamtalk_script_harness:entry_args(DispatchArgs)) of
                RawResult ->
                    case maybe_await_future(RawResult) of
                        {future_rejected, FutureReason} ->
                            {error, beamtalk_exception_handler:ensure_wrapped(FutureReason)};
                        Value ->
                            {ok, Value}
                    end
            catch
                throw:{beamtalk_script_exit, Code} ->
                    {script_exit, Code};
                Class:Reason:Stacktrace ->
                    %% `{eval_error, Class, ExObj}` — not the bare wrapped
                    %% object — is deliberate: `beamtalk_repl_errors`/
                    %% `beamtalk_repl_json` pattern-match this exact shape
                    %% for WS-facing formatting (`do_dispatch/5`'s original
                    %% contract, preserved here since `do_dispatch/5` now
                    %% calls this function). Every other caller
                    %% (`beamtalk_release_launcher`'s `eval`/`rpc`) only ever
                    %% formats it via `beamtalk_error:format_safe/2`, which
                    %% recurses into any tuple to find the `#beamtalk_error{}`
                    %% inside regardless of this wrapper.
                    CaughtExObj = beamtalk_exception_handler:ensure_wrapped(
                        Class, Reason, Stacktrace
                    ),
                    {error, {eval_error, Class, CaughtExObj}}
            end;
        {error, Err} ->
            {error, Err}
    end.

-doc """
Validate the run-entry shape (`ClassBin`/`SelectorBin`/`RawArgs`) shared by
every run-entry consumer — the WebSocket `run-entry` op
(`beamtalk_ws_handler:handle_run_entry_async/3`) and the release launcher's
`eval`/`rpc` verbs (BT-3573). `class`/`selector` must be non-empty binaries,
`selector` must be a unary selector or a single arity-1 keyword selector, and
`args` must be a (possibly empty) list of binaries. Moved here (from
`beamtalk_ws_handler`, its sole caller until BT-3573) rather than duplicated —
see `docs/development/architecture-principles.md` § Duplication.
""".
-spec validate_run_entry(term(), term(), term()) ->
    {ok, [binary()]} | {error, #beamtalk_error{}}.
validate_run_entry(ClassBin, SelectorBin, RawArgs) when
    is_binary(ClassBin), ClassBin =/= <<>>, is_binary(SelectorBin), SelectorBin =/= <<>>
->
    case is_valid_run_entry_selector(SelectorBin) of
        true ->
            case run_entry_args(RawArgs, []) of
                {ok, Argv} ->
                    {ok, Argv};
                error ->
                    Err = beamtalk_error:new(invalid_argument, 'Program'),
                    Err1 = beamtalk_error:with_message(
                        Err, <<"run-entry `args` must be a list of strings">>
                    ),
                    {error, Err1}
            end;
        false ->
            Err = beamtalk_error:new(invalid_argument, 'Program'),
            Err1 = beamtalk_error:with_message(
                Err,
                <<
                    "Invalid run-entry selector: only a unary selector (e.g. `run`) "
                    "or a single arity-1 keyword selector (e.g. `main:`) is accepted"
                >>
            ),
            {error, Err1}
    end;
validate_run_entry(_ClassBin, _SelectorBin, _RawArgs) ->
    Err = beamtalk_error:new(invalid_argument, 'Program'),
    Err1 = beamtalk_error:with_message(
        Err, <<"run-entry requires non-empty `class` and `selector` strings">>
    ),
    {error, Err1}.

%% True when `SelectorBin` has a valid run-entry shape: an ASCII identifier
%% (`[A-Za-z_][A-Za-z0-9_]*`) optionally followed by one trailing `:` — a unary
%% selector (`run`) or a single arity-1 keyword selector (`main:`). Binary and
%% multi-keyword selectors, spaces and non-ASCII are rejected (BT-4917). Stays
%% in Erlang because release nodes may have no compiler (ADR 0125); pinned
%% against Rust `is_valid_selector` by `run_entry_selector_corpus.json`. See
%% `validate_run_entry/3`'s doc for callers.
-spec is_valid_run_entry_selector(binary()) -> boolean().
is_valid_run_entry_selector(SelectorBin) ->
    case re:run(SelectorBin, <<"^[A-Za-z_][A-Za-z0-9_]*:?\\z">>, [{capture, none}]) of
        match -> true;
        nomatch -> false
    end.

-spec run_entry_args(term(), [binary()]) -> {ok, [binary()]} | error.
run_entry_args([], Acc) -> {ok, lists:reverse(Acc)};
run_entry_args([Arg | Rest], Acc) when is_binary(Arg) -> run_entry_args(Rest, [Arg | Acc]);
run_entry_args(_, _Acc) -> error.

-spec dispatch_dnu_error(binary(), binary()) -> #beamtalk_error{}.
dispatch_dnu_error(ClassNameBin, SelectorBin) ->
    Err0 = beamtalk_error:new(does_not_understand, 'Program'),
    beamtalk_error:with_message(
        Err0,
        <<"Class '", ClassNameBin/binary, "' has no entry method '", SelectorBin/binary, "'.">>
    ).

-doc """
Evaluate a Beamtalk expression in trace mode.

Returns `{ok, Steps, Output, Warnings, State}' where
`Steps = [{SourceBin, Value}]' — one entry per top-level statement, or one for
a whole definition — or `{error, Reason, Output, Warnings, State}' on failure.
Shares `do_eval/3`'s path (`eval/4`), so a traced eval accepts what a plain
eval accepts, and each step's value is what a plain eval of the source up to
that step answers.
""".
-spec do_eval_trace(string(), beamtalk_repl_state:state()) -> eval_result().
do_eval_trace(Expression, State) ->
    do_eval_trace(Expression, State, undefined).

-doc """
`do_eval_trace/2` with an optional streaming subscriber, which receives the
eval's output as it is written (as for `do_eval/3`).
""".
-spec do_eval_trace(string(), beamtalk_repl_state:state(), pid() | undefined) -> eval_result().
do_eval_trace(Expression, State, Subscriber) ->
    eval(trace, Expression, State, Subscriber).

-doc "Compile a Beamtalk expression and return Core Erlang source.".
-spec do_show_codegen(string(), beamtalk_repl_state:state()) ->
    {ok, binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
do_show_codegen(Expression, State) ->
    Counter = beamtalk_repl_state:get_eval_counter(State),
    NewState = beamtalk_repl_state:increment_eval_counter(State),
    SessionBindings = beamtalk_repl_state:get_bindings(State),
    WorkspaceUserBindings = beamtalk_workspace_interface_primitives:get_user_bindings(),
    Bindings = maps:merge(WorkspaceUserBindings, SessionBindings),
    SourceBin = list_to_binary(Expression),
    ModNameBin = iolist_to_binary(["beamtalk_repl_codegen_", integer_to_list(Counter)]),
    KnownVars = beamtalk_repl_compiler:known_vars(Bindings),
    case beamtalk_repl_compiler:compile_for_codegen(SourceBin, ModNameBin, KnownVars) of
        {ok, CoreErlang, Warnings} ->
            {ok, CoreErlang, Warnings, NewState};
        {error, Reason} ->
            {error, Reason, [], NewState}
    end.

-doc """
Reload a `.bt` file from disk into the live image, returning the names of the
classes it defines.

The clean-returning entry the cockpit uses after a content-mutating git op (e.g.
`git restore -- <path>`): the on-disk working tree has just changed, so the live
image is re-installed from disk to keep image == disk (git-first / disk-as-
source-of-truth). The hot redefinition fires a `ClassLoaded`
announcement on the `classes` stream, so subscribed surfaces (the cockpit) refresh
their open windows.

The reload records the reverted file as each class's stored source, under the
one edit of the single writer (BT-5724), so a subsequent `Class >> selector` method patch
diffs against the reverted body rather than a stale pre-revert snapshot.

Returns `{ok, [ClassName :: binary()]}` (the reloaded class names) or
`{error, Reason}` (a structured reload error: file not found, compile failure,
etc.). `Path` is a project-relative `.bt` path (the same form git restored).
""".
-spec reload_file(string()) -> {ok, [binary()]} | {error, term()}.
reload_file(Path) ->
    %% The `reload-file` op's chokepoint. The op seam already gates it, but the
    %% function keeps its own check so a direct caller is gated too (ADR 0125 §1.5).
    case beamtalk_capability:check(reload, 'Workspace', <<"Reloading a file">>) of
        ok -> do_reload_file(Path);
        {error, _} = Refusal -> Refusal
    end.

-spec do_reload_file(string()) -> {ok, [binary()]} | {error, term()}.
do_reload_file(Path) ->
    case beamtalk_repl_loader_reload:reload_class_file(Path) of
        {ok, ClassNames} ->
            %% The reload recorded each class's stored source (the file it
            %% compiled) in one edit of the single writer (BT-5724).
            {ok, class_name_binaries(ClassNames)};
        {error, Reason} ->
            {error, Reason}
    end.

-spec class_name_binaries([map()]) -> [binary()].
class_name_binaries(ClassNames) ->
    [Bin || Entry <- ClassNames, Bin <- [class_name_binary(Entry)], Bin =/= undefined].

%% Extract a class name as a binary from a reload payload entry, mirroring the
%% defensive shape-matching in `handle_load_after_native/1` (atom | binary |
%% string name keys). Returns `undefined` for an unrecognised shape.
-spec class_name_binary(map()) -> binary() | undefined.
class_name_binary(#{name := Atom}) when is_atom(Atom) -> atom_to_binary(Atom, utf8);
class_name_binary(#{name := Bin}) when is_binary(Bin) -> Bin;
class_name_binary(#{name := Str}) when is_list(Str) -> list_to_binary(Str);
class_name_binary(_) -> undefined.

-doc """
Evaluate `Source` (a Beamtalk expression) with `self` bound to `Self`, returning
`{ok, Value}` or `{error, #beamtalk_error{}}` (ADR 0095 §1).

Stateless evaluate-in-context for the Inspector's value `evaluate:`: the
expression is compiled with `self` as a known free variable (resolved from the
bindings map in REPL codegen) and evaluated in this worker with
`#{self => Self}` as the only binding. No session state is touched, no workspace
bindings are merged, and the eval module is purged afterwards. Compile and runtime
failures are returned as structured `#beamtalk_error{}` — never raised — so the
Inspector lifts them to a `Result error:` at the FFI boundary. The one exception
is a `$bt_nlr` throw (a `^` from a block captured elsewhere): control flow, not a
failure, so it is re-raised untouched to its home frame (BT-3735).

Called via `beamtalk_workspace_callback` from `beamtalk_inspector` so the
runtime keeps no compile-time dependency on beamtalk_workspace.
""".
-spec eval_with_self(term(), binary() | string()) ->
    {ok, term()} | {error, #beamtalk_error{}}.
eval_with_self(Self, Source) ->
    %% Compiles source, so a release without a compiler refuses it
    %% (ADR 0125 §1.5) — this entry point bypasses the REPL op seam.
    case beamtalk_capability:check('evaluate:', 'Inspector', <<"Inspector evaluate:">>) of
        ok -> do_eval_with_self(Self, Source);
        {error, _} = Refusal -> Refusal
    end.

-spec do_eval_with_self(term(), binary() | string()) ->
    {ok, term()} | {error, #beamtalk_error{}}.
do_eval_with_self(Self, Source) ->
    SourceStr = unicode:characters_to_list(Source),
    %% Reuse a per-process module name (minted once, cached in the process
    %% dictionary) instead of a fresh atom per call, so a hot `evaluate:` loop in
    %% one process cannot exhaust the never-reclaimed atom table.
    ModuleName = eval_module_name(),
    Bindings = #{self => Self},
    %% Use the no-registration variant — every definition-shaped
    %% result below is rejected immediately via eval_not_an_expression_error/0,
    %% so there is no reader for a beamtalk_alias_xref edge (or even a wasted
    %% bytecode compile) that compile_expression/3 would otherwise trigger.
    case
        beamtalk_repl_compiler:compile_expression_no_registration(SourceStr, ModuleName, Bindings)
    of
        {ok, class_definition, _Info, _Warnings} ->
            eval_not_an_expression_error();
        {ok, method_definition, _Info, _Warnings} ->
            eval_not_an_expression_error();
        {ok, protocol_definition, _Info, _Warnings} ->
            eval_not_an_expression_error();
        {ok, type_alias_definition, _Info, _Warnings} ->
            eval_not_an_expression_error();
        {ok, Binary, _ResultExpr, _Warnings} ->
            run_self_eval_module(ModuleName, Binary, Bindings);
        {error, Reason} ->
            {error, eval_with_self_error(Reason)}
    end.

%% The error for `evaluate:` given a class/method/protocol definition rather than
%% a value expression.
-spec eval_not_an_expression_error() -> {error, #beamtalk_error{}}.
eval_not_an_expression_error() ->
    {error,
        beamtalk_error:new(
            eval_failed,
            'Inspector',
            'evaluate:',
            <<"evaluate: expects an expression, not a class/method definition">>
        )}.

%% Load the compiled eval module, run its `eval/1` with the self-binding, and
%% purge it. Any throw/error/exit is captured into a structured error so the
%% Inspector never sees a raise, except a `$bt_nlr` throw (a `^` from a captured
%% block), which is re-raised to its home frame (BT-3735).
-spec run_self_eval_module(atom(), binary(), map()) ->
    {ok, term()} | {error, #beamtalk_error{}}.
run_self_eval_module(ModuleName, Binary, Bindings) ->
    %% Fully unload any module left in this process's recycled eval slot before
    %% loading the new one, so a prior call's code never lingers.
    purge_eval_module(ModuleName),
    case code:load_binary(ModuleName, "", Binary) of
        {module, ModuleName} ->
            try
                %% A `^` (`$bt_nlr`) unwinding out of a block run here is
                %% re-raised below to its home frame (BT-3735).
                {RawResult, _UpdatedBindings} = apply(ModuleName, eval, [Bindings]),
                case maybe_await_future(RawResult) of
                    {future_rejected, FutureReason} ->
                        %% An awaited future that rejected/timed out is an error,
                        %% not a success — honour the structured-error contract
                        %% rather than leaking the internal `{future_rejected, _}`
                        %% tuple through `{ok, _}` (mirrors process_eval_result/5).
                        FutExObj = beamtalk_exception_handler:ensure_wrapped(FutureReason),
                        {error, beamtalk_repl_errors:ensure_structured_error(FutExObj)};
                    Value ->
                        %% BT-5019: a block in the result is a value the caller
                        %% may call later, so its module must stay loaded.
                        ok = retain_eval_module_if_referenced(ModuleName, Value),
                        {ok, Value}
                end
            catch
                %% BT-3735: a `^` out of a captured block is control flow aimed at
                %% a catch frame further up the caller's stack, not a failure.
                %% Re-raise it untouched (either tuple shape). If its home frame
                %% is already gone, no frame matches and the outermost boundary
                %% (REPL eval / dispatch) wraps it as a structured error.
                throw:Nlr:NlrStack when ?IS_NLR(Nlr) ->
                    erlang:raise(throw, Nlr, NlrStack);
                Class:Reason:Stacktrace ->
                    ExObj = beamtalk_exception_handler:ensure_wrapped(Class, Reason, Stacktrace),
                    {error, beamtalk_repl_errors:ensure_structured_error(ExObj)}
            after
                %% The module name is private to this process (never shared with
                %% an actor). Unless the result holds a block of it (retained
                %% above), unload it, without killing any process that is still
                %% running its code (BT-5019).
                release_eval_module(ModuleName)
            end;
        {error, LoadReason} ->
            {error, eval_with_self_error({load_error, LoadReason})}
    end.

%% The per-process module name for stateless `evaluate:` compilation. Minted once
%% per process and cached in the process dictionary so repeated `evaluate:` calls
%% (e.g. a tight loop in one worker) reuse a single atom rather than leaking one
%% never-reclaimed atom per call. The name is private to the calling process, so
%% recycling it is race-free: only sequential same-process calls share it, and no
%% other process can be executing its code when it is purged.
-spec eval_module_name() -> atom().
eval_module_name() ->
    case get('$beamtalk_inspector_eval_module') of
        undefined ->
            Unique = erlang:unique_integer([positive]),
            ModuleName = beamtalk_module_name:inspector_eval_module(Unique),
            put('$beamtalk_inspector_eval_module', ModuleName),
            ModuleName;
        ModuleName ->
            ModuleName
    end.

%% Fully unload a transient `evaluate:` module. `code:delete/1` moves the current
%% code to old; `code:purge/1` then reclaims it. The order matters: `purge` before
%% `delete` is a no-op for a module with no *old* code, so a freshly loaded module
%% would otherwise stay resident forever. Only for the recycled slot at the start
%% of a call, where nothing can still reference the module (see
%% `release_eval_module/1` for the after-eval path).
-spec purge_eval_module(atom()) -> ok.
purge_eval_module(ModuleName) ->
    code:delete(ModuleName),
    code:purge(ModuleName),
    ok.

%% BT-5019: a block (fun) of the eval module in the `evaluate:` result is held
%% by the caller and `check_process_code/2` cannot see fun holders, so deleting
%% and purging the module would turn the block into a `badfun`. Keep the module
%% loaded and retire this process's cached module name so the next `evaluate:`
%% loads a fresh module instead of replacing this one.
%%
%% Only the returned value is inspected: a block that escapes some other way
%% (stored in an actor's state or an ETS table, say) is not detected and can
%% still hit `badfun` once its module is purged. `evaluate:` is documented as
%% values-only, so this is the supported boundary.
%%
%% The retained module is never released automatically: nothing can tell when
%% the last holder of the block is gone (the same trade-off `cleanup_module/1`
%% makes for REPL eval modules). It costs one module and one atom per
%% `evaluate:` call that returns a block. BT-5084 item 12: accepted as is. Any
%% bound (a cap, a sweep) would turn a block a caller still holds into a
%% `badfun`, which is worse than the retained module; a leak-free fix needs a
%% way to know when the last holder is gone, which the VM does not give us.
-spec retain_eval_module_if_referenced(atom(), term()) -> ok.
retain_eval_module_if_referenced(ModuleName, Value) ->
    case holds_fun_of(Value, ModuleName) of
        true -> erase('$beamtalk_inspector_eval_module');
        false -> ok
    end,
    ok.

%% Unload the eval module after a call unless `retain_eval_module_if_referenced/2`
%% retired it. Never kills a process: when one still runs the module's code
%% (e.g. spawned from the evaluated source) the old code stays until a later
%% call finds it unused, and this process moves to a fresh module name.
-spec release_eval_module(atom()) -> ok.
release_eval_module(ModuleName) ->
    PendingKey = '$beamtalk_inspector_eval_pending',
    Pending = [M || M <- get_list(PendingKey), not code:soft_purge(M)],
    case get('$beamtalk_inspector_eval_module') of
        ModuleName ->
            code:delete(ModuleName),
            case code:soft_purge(ModuleName) of
                true ->
                    put(PendingKey, Pending);
                false ->
                    erase('$beamtalk_inspector_eval_module'),
                    put(PendingKey, [ModuleName | Pending])
            end;
        _Retired ->
            put(PendingKey, Pending)
    end,
    ok.

-spec get_list(term()) -> [atom()].
get_list(Key) ->
    case get(Key) of
        undefined -> [];
        L -> L
    end.

%% Does `Term` contain a fun defined in `Module`, directly or captured in the
%% environment of another fun?
-spec holds_fun_of(term(), atom()) -> boolean().
holds_fun_of(F, Module) when is_function(F) ->
    case erlang:fun_info(F, module) of
        {module, Module} ->
            true;
        _ ->
            %% A closure from another module may capture one of ours.
            {env, Env} = erlang:fun_info(F, env),
            holds_fun_of(Env, Module)
    end;
holds_fun_of([H | T], Module) ->
    holds_fun_of(H, Module) orelse holds_fun_of(T, Module);
holds_fun_of(T, Module) when is_tuple(T) ->
    holds_fun_of(tuple_to_list(T), Module);
holds_fun_of(M, Module) when is_map(M) ->
    holds_fun_of(maps:to_list(M), Module);
holds_fun_of(_, _) ->
    false.

%% Wrap a compile/load failure from `eval_with_self/2` as a structured error.
-spec eval_with_self_error(term()) -> #beamtalk_error{}.
eval_with_self_error(Reason) ->
    Message = beamtalk_error:format_text("evaluate: failed: ~tp", [Reason]),
    Err = beamtalk_error:new(eval_failed, 'Inspector', 'evaluate:'),
    beamtalk_error:with_message(Err, Message).

-doc """
Install a live method patch from a `(ClassName, Selector, Source, Intent)' tuple
without REPL session state (ADR 0082 Phase 1).

Equivalent to `compile_method/6' with the author defaulting to `<<"repl">>' /
`human' — used by callers (e.g. tests) that do not carry audit metadata.
""".
-spec compile_method(binary(), atom() | binary(), binary(), durable | ephemeral) ->
    {ok, binary()} | {error, term()}.
compile_method(ClassNameBin, Selector, Source, Intent) ->
    compile_method(ClassNameBin, Selector, Source, Intent, <<"repl">>, human).

-doc """
Install a live method patch, threading the caller's audit metadata
(ADR 0082 Phase 1).

Backs `Behaviour compile:source:' (`Intent = durable') and
`tryCompile:source:' (`Intent = ephemeral'). `Source' is the method definition
String exactly as the caller supplied it. The accepted forms are:

  - A **full method definition** that names its own parameters, for any selector
    arity: unary (`increment => body'), keyword (`at: k put: v => body'), or
    binary (`+ other => body'). This is the form tools should always send.
  - A **bare body** with no header — only meaningful for a **unary** selector,
    where the canonical `selector => ' header is prepended. A bare body cannot
    supply parameter names for a keyword/binary selector, so for those a full
    definition is required (a bare body would fail to compile).

A definition without a `///' comment or an `@expect' keeps those that the method has now,
in the running class and in the file. `{whole, Source}' (`compile_method/7') deletes them
(BT-7103).

Either way the synthesized `>>' expression (`ClassName >> definition') is
recompiled to recover the canonical MethodInfo.

`Author' / `AuthorKind' identify the caller for the ChangeLog audit trail:
agent-driven patches (MCP `save_method' / `try_method') pass `AuthorKind = agent';
the human REPL path passes `human'. They are stamped onto the MethodInfo so the
install chokepoint records them verbatim instead of defaulting to `human'.

The patch compiles and installs in memory, and the install chokepoint
(`beamtalk_repl_loader_methods:load_recompiled_method/7') attempts (best-effort) to emit
a ChangeLog entry tagged with `Intent' and the author metadata. Returns
`{ok, ClassName}' on success or `{error, Reason}' on compile/install failure
(memory unchanged — the all-or-nothing contract for the install).
""".
-spec compile_method(
    binary(), atom() | binary(), binary(), durable | ephemeral, binary(), human | agent
) ->
    {ok, binary()} | {error, term()}.
compile_method(ClassNameBin, Selector, Source, Intent, Author, AuthorKind) ->
    compile_method(ClassNameBin, Selector, Source, Intent, Author, AuthorKind, instance).

-doc """
Install a live method patch on a chosen side.

`Side` is `instance` (the `compile:source:` / IDE-save default) or `class` (a
class-side / static method). Backs class-side revert re-installs, which must
recompile the class with the prior class-side body. Otherwise equivalent to
`compile_method/6`.
""".
-spec compile_method(
    binary(),
    atom() | binary(),
    beamtalk_repl_loader_methods:method_text(),
    durable | ephemeral,
    binary(),
    human | agent,
    instance | class
) ->
    {ok, binary()} | {error, term()}.
compile_method(ClassNameBin, Selector, Source, Intent, Author, AuthorKind, Side) ->
    SelectorBin = beamtalk_repl_protocol:to_binary(Selector),
    %% Obey project mode: a built-in (stdlib) class is compiled in stdlib mode and
    %% its bodies may use `@intrinsic'/`@primitive', which the workspace's
    %% project-mode recompile cannot reproduce. Refuse the patch up front with a
    %% clear error rather than attempt a recompile that cannot succeed.
    case stdlib_class_module(ClassNameBin) of
        {ok, _Module} ->
            {error, stdlib_method_read_only_error(ClassNameBin, SelectorBin)};
        none ->
            do_compile_method(ClassNameBin, SelectorBin, Source, Intent, Author, AuthorKind, Side)
    end.

-doc """
Pre-save advisory precheck (ADR 0105 Phase 3): compile a pending
method edit and report would-be-stale dependents without installing.

Backs `Behaviour precheckCompile:source:'. `Selector`/`Source` mirror
`compile_method/6`'s arguments (`Source` is the method body String, with the
same bare-body-vs-full-definition normalization); there is no `Intent` /
`Author` / `AuthorKind` because nothing is recorded to the ChangeLog — a
precheck is read-only. `Side` selects instance vs. class-side, matching
`compile_method/7`.

Refuses stdlib classes (their methods are read-only in the workspace) the
same way `compile_method/6,7` does. Returns `{ok, beamtalk_recheck:result()}`
or `{error, Reason}`.
""".
-spec precheck_method(binary(), atom() | binary(), binary(), instance | class) ->
    {ok, beamtalk_recheck:result()} | {error, term()}.
precheck_method(ClassNameBin, Selector, Source, Side) ->
    SelectorBin = beamtalk_repl_protocol:to_binary(Selector),
    case stdlib_class_module(ClassNameBin) of
        {ok, _Module} ->
            {error, stdlib_method_read_only_error(ClassNameBin, SelectorBin)};
        none ->
            IsClassMethod = (Side =:= class),
            beamtalk_repl_loader_methods:precheck_method(
                ClassNameBin, SelectorBin, Source, IsClassMethod
            )
    end.

-doc """
Remove a live method from a class (an *add* revert case).

`Side` (`instance | class`) selects which side's method to drop. Recompiles the
class without the method and hot-reloads it; the live image is unchanged on error.
Returns `{ok, ClassNameBin}` or `{error, Reason}`. Refuses stdlib classes (their
methods are read-only in the workspace) — equivalent to
`remove_method/4` with `refuse_stdlib`, the policy every caller of this arity
gets (currently just the revert-of-an-add path, which has no legitimate
"revert" of a patch that was never flushable in the first place).
""".
-spec remove_method(binary(), atom() | binary(), instance | class) ->
    {ok, binary()} | {error, term()}.
remove_method(ClassNameBin, Selector, Side) ->
    remove_method(ClassNameBin, Selector, Side, refuse_stdlib).

-doc """
Remove a live method from a class, with an explicit stdlib policy (ADR 0112
Phase 1).

Same removal mechanism as `remove_method/3` (recompiles the class without the
method and hot-reloads it; the live image is unchanged on error), but the
stdlib gate is now conditional on `StdlibPolicy`:

- `refuse_stdlib` — reject a stdlib class up front with
  `stdlib_method_read_only_error/2`, matching `remove_method/3`'s behavior
  (the revert-of-an-add caller keeps this: there is no legitimate "revert" of
  a patch that was never flushable).
- `allow_stdlib` — skip the gate and let the removal reach stdlib classes too,
  matching `compile:source:`'s existing flushability rule (ADR 0082) rather
  than `removeFromSystem`'s hard block. For the future `removeSelector:`
  primitive (ADR 0112 Phase 2), which must install in memory even on stdlib
  classes — flushability, not refusal, is enforced later at the ChangeLog
  layer, not here.

One shared code path for both policies (AGENTS.md's no-duplicate-
implementations rule) — only the gate decision forks. `StdlibPolicy` is
matched exhaustively (`refuse_stdlib` / `allow_stdlib` only) rather than via a
catch-all `_` clause, so an unrecognised policy atom fails loudly
(`case_clause`) instead of silently falling through to the permissive path.
""".
-spec remove_method(binary(), atom() | binary(), instance | class, refuse_stdlib | allow_stdlib) ->
    {ok, binary()} | {error, term()}.
remove_method(ClassNameBin, Selector, Side, StdlibPolicy) ->
    SelectorBin = beamtalk_repl_protocol:to_binary(Selector),
    case {StdlibPolicy, stdlib_class_module(ClassNameBin)} of
        {refuse_stdlib, {ok, _Module}} ->
            {error, stdlib_method_read_only_error(ClassNameBin, SelectorBin)};
        {allow_stdlib, _} ->
            beamtalk_repl_loader_methods:remove_method(ClassNameBin, SelectorBin, Side);
        {refuse_stdlib, none} ->
            beamtalk_repl_loader_methods:remove_method(ClassNameBin, SelectorBin, Side)
    end.

-doc """
Remove a live class from the system (a new-class revert case).

Delegates to `beamtalk_runtime_api:remove_class_from_system/1`, which unregisters
the class, purges its module, and cleans up runtime state. Returns
`{ok, Module} | {error, #beamtalk_error{}}`.
""".
-spec remove_class(binary()) -> {ok, module()} | {error, #beamtalk_error{}}.
remove_class(ClassNameBin) ->
    case beamtalk_repl_errors:safe_to_existing_atom(ClassNameBin) of
        {ok, ClassName} ->
            beamtalk_runtime_api:remove_class_from_system(ClassName);
        {error, _} ->
            {error, beamtalk_repl_errors:class_not_found(ClassNameBin, repl)}
    end.

-spec do_compile_method(
    binary(),
    binary(),
    beamtalk_repl_loader_methods:method_text(),
    durable | ephemeral,
    binary(),
    human | agent,
    instance | class
) ->
    {ok, binary()} | {error, term()}.
do_compile_method(ClassNameBin, SelectorBin, Source, Intent, Author, AuthorKind, Side) ->
    %% `compile:source:` / MCP `save_method` pass the method BODY only (no
    %% `selector => ' header); the IDE save passes a full method definition. The
    %% backend parses the source standalone and synthesises the header itself for
    %% the bare-body case (it is given the selector, BT-4911), so comments and
    %% formatting round-trip exactly and the patched class keeps its
    %% package-qualified module name + on-disk source attribution (flushable +
    %% revertable).
    State = beamtalk_repl_state:new(),
    IsClassMethod = (Side =:= class),
    case
        beamtalk_repl_loader_methods:install_method(
            ClassNameBin,
            SelectorBin,
            Source,
            Intent,
            Author,
            AuthorKind,
            [],
            State,
            IsClassMethod
        )
    of
        {ok, _Result, _Output, Warnings, _S} ->
            %% The install reply carries the compiler's warnings (BT-6757) and a
            %% ChangeLog append failure (BT-5013). Queue their text for the
            %% caller's collector
            %% (`beamtalk_refactor_support:collect_changelog_warnings/1`, used by
            %% the `save-method` operation) instead of dropping it; outside a
            %% collector this is a no-op.
            lists:foreach(
                fun(W) ->
                    Text = beamtalk_repl_protocol:warning_text(W),
                    beamtalk_refactor_support:note_changelog_result({warning, Text})
                end,
                Warnings
            ),
            {ok, ClassNameBin};
        {error, Reason, _Output, _W, _S} ->
            {error, Reason}
    end.

%% `{ok, Module}' when `ClassNameBin' names a loaded built-in (stdlib) class,
%% `none' otherwise (`beamtalk_class_registry:is_builtin_module/1', asked for the
%% module that defines a protocol, BT-6993); an unknown / not-yet-loaded
%% class is `none' so the normal compile path surfaces its own error.
-spec stdlib_class_module(binary()) -> {ok, module()} | none.
stdlib_class_module(ClassNameBin) ->
    case beamtalk_repl_errors:safe_to_existing_atom(ClassNameBin) of
        {ok, ClassName} ->
            try
                case beamtalk_runtime_api:class_exists(ClassName) of
                    false ->
                        none;
                    true ->
                        Module = beamtalk_protocol_registry:defining_module(
                            ClassName, beamtalk_runtime_api:module_name(ClassName)
                        ),
                        case beamtalk_class_registry:is_builtin_module(Module) of
                            true -> {ok, Module};
                            false -> none
                        end
                end
            catch
                %% The class can be removed between the look-up and the read: treat it as
                %% "not stdlib" and let the normal compile path surface its own error.
                error:#{error := #beamtalk_error{kind = class_not_found}} -> none
            end;
        {error, _} ->
            none
    end.

%% Structured rejection for a method patch against a built-in class. Mirrors the
%% stdlib-protection error raised by `classRemoveFromSystemByName' so both
%% "can't touch stdlib" refusals read consistently.
-spec stdlib_method_read_only_error(binary(), binary()) -> #beamtalk_error{}.
stdlib_method_read_only_error(ClassNameBin, SelectorBin) ->
    %% stdlib_class_module/1 found the class, so the atom already exists.
    ClassName = binary_to_existing_atom(ClassNameBin, utf8),
    Err0 = beamtalk_error:new(runtime_error, ClassName),
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([
            <<"Cannot recompile '">>,
            SelectorBin,
            <<"' on stdlib class '">>,
            ClassNameBin,
            <<"': built-in methods are read-only in the workspace">>
        ])
    ),
    beamtalk_error:with_hint(
        Err1,
        <<"Built-in (stdlib) classes ship with the standard library; edit them in the Beamtalk source tree and rebuild, not from the workspace.">>
    ).

%%% Internal functions

-doc "Handle inline class definition: load class module, eval trailing expressions.".
-spec handle_class_definition(
    map(),
    [beamtalk_repl_protocol:warning()],
    string(),
    map(),
    beamtalk_repl_state:state(),
    pid() | undefined
) ->
    eval_result().
handle_class_definition(
    ClassInfo, CompileWarnings, Expression, MergedBindings, State, Subscriber
) ->
    %% Read before the load: afterwards the class has no file.
    FileWarnings = lost_file_warnings(ClassInfo),
    Warnings = CompileWarnings ++ FileWarnings,
    case beamtalk_repl_loader:load_class_module(ClassInfo, Expression, State) of
        {ok, ClassName, no_trailing, NewState2} ->
            {ok, ClassName, <<>>, Warnings, NewState2};
        {ok, _ClassName, {trailing, TrailingModName, TrailingBinary}, NewState2} ->
            %% Eval trailing expressions after class load
            case code:load_binary(TrailingModName, "", TrailingBinary) of
                {module, TrailingModName} ->
                    %% The trailing statements' facts come with the class compile.
                    #{step_assignments := TrailingAssignments, step_classes := TrailingClasses} =
                        maps:get(trailing_expression_info, ClassInfo, #{
                            step_assignments => [], step_classes => []
                        }),
                    %% A single `name := ...` leaves its binding to the evaluator, as a
                    %% text of only that statement does.
                    AssignedVar =
                        case TrailingAssignments of
                            [Single] -> Single;
                            _ -> none
                        end,
                    eval_loaded_module(
                        TrailingModName,
                        {result, AssignedVar, TrailingAssignments, TrailingClasses},
                        MergedBindings,
                        Subscriber,
                        Warnings,
                        NewState2
                    );
                {error, LoadReason} ->
                    wrap_load_err(LoadReason, Warnings, NewState2)
            end;
        {error, Reason, NewState2} ->
            Err = beamtalk_repl_errors:ensure_structured_error(Reason),
            {error, Err, <<>>, CompileWarnings, NewState2}
    end.

%% A text that defines a whole class replaces the class of a file, methods and link to
%% the file included. Nothing else says so before a flush skips it.
-spec lost_file_warnings(map()) -> [binary()].
lost_file_warnings(#{classes := Classes}) ->
    lists:append([
        lost_file_warning(beamtalk_repl_loader_support:normalize_class_source_key(Name))
     || #{name := Name} <- Classes
    ]).

-spec lost_file_warning(binary()) -> [binary()].
lost_file_warning(ClassName) ->
    case beamtalk_repl_loader_changelog_entries:class_source_file(ClassName) of
        nil ->
            [];
        File ->
            [
                <<
                    "This text replaced the whole class ",
                    ClassName/binary,
                    ", so a flush does not write it to ",
                    File/binary,
                    ". Load the file to get the class of the file back"
                >>
            ]
    end.

-doc """
Handle the header and fields of a class that has a file: its methods stay. The
answer says so, and names what the new definition leaves out.
""".
-spec redefine_class(binary(), binary(), beamtalk_repl_state:state()) -> eval_result().
redefine_class(ClassName, Definition, State) ->
    case beamtalk_repl_loader_redefine:redefine(ClassName, Definition) of
        {ok, #{methods := Methods, missing := Missing, warnings := Warnings}} ->
            Kept =
                case Methods of
                    1 -> <<"1 method kept">>;
                    _ -> [integer_to_binary(Methods), <<" methods kept">>]
                end,
            LeftOut = [[<<"; left out: ">>, lists:join(<<", ">>, Missing)] || Missing =/= []],
            Answer = iolist_to_binary([ClassName, <<" redefined, ">>, Kept, LeftOut]),
            {ok, Answer, <<>>, Warnings, State};
        {error, Reason} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Reason), <<>>, [], State}
    end.

-doc "Handle standalone method definition: recompile and reload target class.".
-spec handle_method_definition(
    map(), [beamtalk_repl_protocol:warning()], string(), beamtalk_repl_state:state()
) ->
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
handle_method_definition(MethodInfo, Warnings, Expression, State) ->
    beamtalk_repl_loader:reload_method_definition(MethodInfo, Warnings, Expression, State).

-doc "Handle protocol definition: load module and register protocol.".
-spec handle_protocol_definition(
    map(), [beamtalk_repl_protocol:warning()], string(), beamtalk_repl_state:state()
) ->
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
handle_protocol_definition(ProtocolInfo, Warnings, Expression, State) ->
    #{protocols := Protocols} = ProtocolInfo,
    %% BT-4864: load through the loader's scoped load so a structured refusal
    %% (`abi_mismatch`, `stdlib_shadowing`) parked by the module's -on_load hook
    %% is drained, instead of a bare `code:load_binary/3` that never sees it.
    case beamtalk_repl_loader:define_protocol_inline(ProtocolInfo, Expression, State) of
        {ok, _ProtocolClassNames, NewState} ->
            ProtocolNames = [binary_to_list(P) || P <- Protocols],
            DisplayStr =
                case ProtocolNames of
                    [Single] ->
                        list_to_binary("Protocol " ++ Single ++ " defined");
                    Multiple ->
                        list_to_binary(
                            "Protocols " ++ string:join(Multiple, ", ") ++ " defined"
                        )
                end,
            {ok, DisplayStr, <<>>, Warnings, NewState};
        {error, Reason, ErrState} ->
            Err = beamtalk_repl_errors:ensure_structured_error(Reason),
            {error, Err, <<>>, Warnings, ErrState}
    end.

-doc "Evaluate a loaded module: capture IO, execute, process result, cleanup.".
-spec eval_loaded_module(
    atom(),
    statements(),
    map(),
    pid() | undefined,
    [beamtalk_repl_protocol:warning()],
    beamtalk_repl_state:state()
) ->
    eval_result().
eval_loaded_module(
    ModuleName, Statements, Bindings, Subscriber, Warnings, State
) ->
    CaptureRef = beamtalk_io_capture:start(Subscriber),
    EvalResult =
        try
            execute_and_process(ModuleName, Statements, Bindings, State)
        catch
            throw:{beamtalk_script_exit, Code} ->
                %% `Program exit: Code` evaluated in a connected session
                %% (ADR 0099 §3 / Phase 5). This is the job-level exit signal raised
                %% by `beamtalk_program:exit/1`, not a user error — surface the
                %% status so the shell reports it and terminates the session. Caught
                %% ahead of the generic clause so it is never wrapped as an error.
                {script_exit, Code, State};
            Class:Reason:Stacktrace ->
                CaughtExObj = beamtalk_exception_handler:ensure_wrapped(Class, Reason, Stacktrace),
                CaughtBindings = Bindings#{'_error' => CaughtExObj},
                CaughtState = beamtalk_repl_state:set_bindings(CaughtBindings, State),
                {error, {eval_error, Class, CaughtExObj}, CaughtState}
        after
            cleanup_module(ModuleName)
        end,
    Output = beamtalk_io_capture:stop(CaptureRef),
    apply_output_limit(inject_output(EvalResult, Output, Warnings), Bindings, State).

-doc """
Execute module and process the result (assignment/future handling).

A plain module answers one value; a trace module answers one
`{SourceBin, Value}` step per statement. Either way each value is awaited, a
rejected future fails the eval, every variable a statement assigned is
announced (`announce_assignments/2`), and each answered value is
Character-tagged by its statement's static class (`maybe_tag_character/2`).
""".
-spec execute_and_process(atom(), statements(), map(), beamtalk_repl_state:state()) ->
    {ok, term(), beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
execute_and_process(
    ModuleName, {result, AssignedVar, StepAssignments, StepClasses}, Bindings, State
) ->
    {RawResult, UpdatedBindings} = apply(ModuleName, eval, [Bindings]),
    {Ran, ReturnedBindings} = take_return_taken(UpdatedBindings),
    CleanBindings = strip_internal_bindings(ReturnedBindings),
    Result = maybe_await_future(RawResult),
    process_eval_result(
        Result,
        AssignedVar,
        ran_assignments(StepAssignments, Ran),
        StepClasses,
        CleanBindings,
        State
    );
execute_and_process(ModuleName, {steps, StepAssignments, StepClasses}, Bindings, State) ->
    {RawSteps, UpdatedBindings} = apply(ModuleName, eval, [Bindings]),
    {Ran, ReturnedBindings} = take_return_taken(UpdatedBindings),
    CleanBindings = strip_internal_bindings(ReturnedBindings),
    AwaitedSteps = [{Src, maybe_await_future(Val)} || {Src, Val} <- RawSteps],
    case [Rejected || {_Src, {future_rejected, _} = Rejected} <- AwaitedSteps] of
        [FirstRejected | _] ->
            reject_future(FirstRejected, CleanBindings, State);
        [] ->
            case step_bindings(AwaitedSteps, StepAssignments, Ran, CleanBindings) of
                {ok, FinalBindings} ->
                    announce_assignments(ran_assignments(StepAssignments, Ran), FinalBindings),
                    Tagged = [
                        {Src, maybe_tag_character(Val, Class)}
                     || {{Src, Val}, Class} <- lists:zip(
                            AwaitedSteps, pad_classes(StepClasses, length(AwaitedSteps))
                        )
                    ],
                    {ok, Tagged, beamtalk_repl_state:set_bindings(FinalBindings, State)};
                {future_rejected, _} = Rejected ->
                    reject_future(Rejected, CleanBindings, State)
            end
    end.

%% A traced eval's bindings. One step per statement: rebuilt from the awaited
%% step values, so an assignment whose RHS was a future holds the resolved
%% value rather than the raw future handle. A `^` that ended the eval answers
%% one step for the whole source instead (BT-5851): the bindings are those the
%% `^` left, with any future-valued assignment awaited, as for a plain eval.
-spec step_bindings(
    [{binary(), term()}], [assignment()], non_neg_integer() | none, map()
) ->
    {ok, map()} | {future_rejected, term()}.
step_bindings(Steps, StepAssignments, _Ran, Bindings) when
    length(Steps) =:= length(StepAssignments)
->
    {ok, rebuild_bindings_from_steps(Steps, StepAssignments, Bindings)};
step_bindings(_Steps, StepAssignments, Ran, Bindings) ->
    %% Only the assignments that ran: a skipped statement's variable keeps
    %% what it held, as in plain eval (BT-5852).
    await_assigned(ran_assignments(StepAssignments, Ran), Bindings).

-doc """
Split the statement index a taken `^` recorded (`?BT_REPL_RETURN_TAKEN_KEY`,
BT-5852) out of the bindings the eval answered: `{Index | none, Bindings}`.
`none` when no `^` ended the eval.
""".
-spec take_return_taken(map()) -> {non_neg_integer() | none, map()}.
take_return_taken(Bindings) ->
    case maps:take(?BT_REPL_RETURN_TAKEN_KEY, Bindings) of
        {Index, Rest} when is_integer(Index) -> {Index, Rest};
        _ -> {none, Bindings}
    end.

-doc """
The per-statement assignments that ran: all of them, unless a `^` ended the
eval in statement `Index`, which skipped the statements after it, so their
variables are not announced (BT-5852). An assignment never holds the `^`
itself (BT-4312), so the statements before `Index` are exactly those that ran.
""".
-spec ran_assignments([assignment()], non_neg_integer() | none) -> [assignment()].
ran_assignments(StepAssignments, none) ->
    StepAssignments;
ran_assignments(StepAssignments, Index) ->
    lists:sublist(StepAssignments, Index).

-doc "Process evaluation result: handle rejected futures and assignments.".
-spec process_eval_result(
    term(),
    assignment(),
    [assignment()],
    [binary() | none],
    map(),
    beamtalk_repl_state:state()
) ->
    {ok, term(), beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
process_eval_result(
    {future_rejected, _} = Rejected,
    _AssignedVar,
    _StepAssignments,
    _StepClasses,
    CleanBindings,
    State
) ->
    reject_future(Rejected, CleanBindings, State);
process_eval_result(Result, AssignedVar, StepAssignments, StepClasses, CleanBindings, State) ->
    %% A statement before the last may have bound a future: await it, as a
    %% traced eval awaits each step, so the binding and its announcement hold
    %% the resolved value; a rejected one fails the eval (BT-5833).
    case await_assigned(StepAssignments, CleanBindings) of
        {ok, AwaitedBindings} ->
            settle_result(
                Result, AssignedVar, StepAssignments, StepClasses, AwaitedBindings, State
            );
        {future_rejected, _} = Rejected ->
            reject_future(Rejected, CleanBindings, State)
    end.

settle_result(Result, AssignedVar, StepAssignments, StepClasses, CleanBindings, State) ->
    %% `AssignedVar' comes from the compiler (the source is one `name := ...'
    %% statement) — the workspace does not re-parse the source to find it.
    %% Bindings keep the RAW value (Character-ness is display-only;
    %% `x := $A` binds 65 so later `x + 1` still works), while the
    %% returned display value is tagged for `$X` rendering (BT-4167).
    NewBindings =
        case AssignedVar of
            none -> CleanBindings;
            {var, VarName} -> CleanBindings#{VarName => Result}
        end,
    announce_assignments(StepAssignments, NewBindings),
    ResultClass =
        case StepClasses of
            [] -> none;
            _ -> lists:last(StepClasses)
        end,
    {ok, maybe_tag_character(Result, ResultClass),
        beamtalk_repl_state:set_bindings(NewBindings, State)}.

%% Await every assigned variable whose binding is a future; the first
%% rejection is returned instead.
-spec await_assigned([assignment()], map()) -> {ok, map()} | {future_rejected, term()}.
await_assigned(StepAssignments, Bindings) ->
    lists:foldl(
        fun
            (_VarName, {future_rejected, _} = Rejected) ->
                Rejected;
            (VarName, {ok, Acc}) ->
                case Acc of
                    #{VarName := {beamtalk_future, _} = Future} ->
                        case maybe_await_future(Future) of
                            {future_rejected, _} = Rejected -> Rejected;
                            Value -> {ok, Acc#{VarName => Value}}
                        end;
                    #{} ->
                        {ok, Acc}
                end
        end,
        {ok, Bindings},
        assigned_names(StepAssignments)
    ).

%% The variables the statements assign, each once, in the order first assigned.
-spec assigned_names([assignment()]) -> [atom()].
assigned_names(StepAssignments) ->
    lists:uniq([Name || {var, Name} <- StepAssignments]).

%% A rejected future fails the eval: the error is stored in `_error'.
reject_future({future_rejected, ErrorReason}, CleanBindings, State) ->
    FutExObj = beamtalk_exception_handler:ensure_wrapped(ErrorReason),
    FutBindings = CleanBindings#{'_error' => FutExObj},
    {error, FutExObj, beamtalk_repl_state:set_bindings(FutBindings, State)}.

-doc """
Announce `BindingChanged` once for each variable the eval's statements
assigned, in the order first assigned, with the value it ends up bound to
(BT-5833). Plain and traced eval share this rule, so `a := 1. b := 2`
announces `a` and `b` either way.

ADR 0093 §2: a workspace assignment (`x := ...`) is a BindingChanged system
event, announced best-effort and fault-isolated (see
`announce_binding_changed/2`).
""".
-spec announce_assignments([assignment()], map()) -> ok.
announce_assignments(StepAssignments, Bindings) ->
    lists:foreach(
        fun(VarName) ->
            case Bindings of
                #{VarName := Value} -> announce_binding_changed(VarName, Value);
                #{} -> ok
            end
        end,
        assigned_names(StepAssignments)
    ).

%% One static class per step: an older port binary that reports none leaves
%% every step untagged.
pad_classes(Classes, N) when length(Classes) =:= N -> Classes;
pad_classes(_Classes, N) -> lists:duplicate(N, none).

-doc """
Tag a Character-typed integer result for distinct REPL display (BT-4167).

`Class` is the statement's static class, which the compiler reports with every
expression compile (`step_classes`, BT-5834), typed by the same rule as the
completion fallback (`resolve_completion_type`). A `<<"Character">>` class
tags an integer in the Unicode scalar range as `{beamtalk_character, CP}`, so
`beamtalk_repl_json:term_to_json/1` renders `$X` instead of the codepoint
decimal — distinct from Integers. Any other class, `none`, or a value that is
not such an integer is returned as it is.

Lives here (not in `beamtalk_repl_ops_eval`) so the sync `handle_term` path
and the streaming `handle_async` path (`beamtalk_repl_shell:eval_async/4`,
which returns no value to the op handler) share one tagging site, for plain
results and trace steps alike. Bindings are unaffected: callers store the raw
value and tag only the returned display value.

Known scope boundaries (matching `class` dispatch, which also uses static
Character-ness): cross-turn variables (`x := $A` then `x` next turn),
`run-entry` results, and Inspector `evaluate:` show the raw codepoint — only
a statically Character-typed eval result or step is tagged. From the first
statement holding a `^` that can end the eval on, nothing is tagged, in either
mode: the compiler reports no class there (BT-5851), since the value may be
the `^`'s rather than the statement's.
""".
-spec maybe_tag_character(term(), binary() | none) -> term().
maybe_tag_character(Result, <<"Character">>) when
    is_integer(Result),
    Result >= 0,
    Result =< 16#10FFFF,
    not (Result >= 16#D800 andalso Result =< 16#DFFF)
->
    {beamtalk_character, Result};
maybe_tag_character(Result, _Class) ->
    Result.

-doc """
Announce `BindingChanged` on the `SystemAnnouncer` bus after a workspace variable
is assigned (ADR 0093 §2).

The payload carries `sessionId` — the protocol session id of the evaluating
session, read from the eval worker's process dictionary (seeded by
`beamtalk_repl_shell:seed_session_context/3`) — so a multi-session consumer can
attribute the change without a round-trip. `nil` when the eval runs
outside a shell-spawned worker.

Guarded by a `whereis` check (the announcements worker may be absent on a
minimal runtime) and wrapped in try/catch: announcing is a best-effort
observability side effect and must never fail or delay the eval reply.
""".
-spec announce_binding_changed(atom(), term()) -> ok.
announce_binding_changed(VarName, Value) ->
    SessionId =
        case get(beamtalk_session_id) of
            undefined -> nil;
            Id -> Id
        end,
    announce_binding_changed(VarName, Value, SessionId).

-doc """
As `announce_binding_changed/2`, but with an explicit `SessionId` rather than
reading it from the process dictionary.

Used by `beamtalk_repl_shell` for the workspace binding-mutation paths — `Session
clear` (`handle_call(clear_bindings, …)`) and the pending `put`/`remove`/`clear`
edits applied after a worker returns. Those run in the shell gen_server process,
which does **not** carry `beamtalk_session_id` (it is seeded only in eval
workers), so the session id is threaded from the shell's state tuple. This keeps
the `bindings` push stream refreshing on every binding change, not just on `:=`
assignment, restoring the coarse refresh the retired `beamtalk_bindings_events`
channel provided — now as a typed, session-scoped `BindingChanged`.
""".
-spec announce_binding_changed(atom(), term(), binary() | nil) -> ok.
announce_binding_changed(VarName, Value, SessionId) ->
    beamtalk_announcements:system_announce_safe('BindingChanged', #{
        name => VarName, value => Value, sessionId => SessionId
    }).

-doc """
Release an eval module's old code if nothing runs it (BT-4945, ADR 0150).

Asks the code server instead of enumerating actors: `code:soft_purge/1`
removes old code only if no process still runs it, and never kills anyone.
Returns `purged` or `retained` (old code is still referenced and stays).

The module is deliberately NOT `code:delete/1`d. `check_process_code/2` (and
so `soft_purge/1`) sees processes *running* the module but not processes that
merely hold one of its funs (verified on OTP 28): deleting and purging would
leave a block stored in a REPL binding or an actor with a `badfun`. The module
therefore stays loaded, which is what happened before this change (see
`beamtalk_repl_eval_tests`, "cleanup_module tests").
""".
-spec cleanup_module(atom()) -> purged | retained.
cleanup_module(ModuleName) ->
    case code:soft_purge(ModuleName) of
        true -> purged;
        false -> retained
    end.

-doc """
Rebuild bindings from awaited trace steps.

`StepAssignments` is the compiler's per-step answer (one entry per step, in
order, BT-4911): `{var, Name}` for the variable a step assigns, or `none`. Each assigning step's
binding is updated with the awaited (resolved) value from the step. This ensures
that if the RHS was a future the session binding holds the final value, not the
raw `{beamtalk_future, Pid}` handle stored by the evaluator before awaiting.
""".
-spec rebuild_bindings_from_steps([{binary(), term()}], [assignment()], map()) -> map().
rebuild_bindings_from_steps(Steps, StepAssignments, Bindings) ->
    lists:foldl(
        fun
            ({{_Src, AwaitedVal}, {var, VarName}}, Acc) ->
                Acc#{VarName => AwaitedVal};
            ({_Step, none}, Acc) ->
                Acc
        end,
        Bindings,
        lists:zip(Steps, StepAssignments)
    ).

-doc "Auto-await a Future if the result is a tagged future tuple.".
-spec maybe_await_future(term()) -> term().
maybe_await_future({beamtalk_future, _} = Future) ->
    try beamtalk_runtime_api:future_await(Future, 30000) of
        AwaitedValue -> AwaitedValue
    catch
        throw:#beamtalk_error{kind = timeout} = TimeoutError ->
            {future_rejected, TimeoutError};
        throw:{future_rejected, #beamtalk_error{} = Reason} ->
            {future_rejected, Reason};
        throw:{future_rejected, Reason} ->
            {future_rejected, Reason}
    end;
maybe_await_future(Value) ->
    Value.

-doc "Strip internal plumbing keys from bindings map.".
-spec strip_internal_bindings(map()) -> map().
strip_internal_bindings(Bindings) ->
    %% Strip workspace-only binding keys injected by do_eval.
    case maps:find(?WORKSPACE_BINDINGS_KEY, Bindings) of
        {ok, WorkspaceOnlyBindings} when is_map(WorkspaceOnlyBindings) ->
            WithoutMeta = maps:remove(?WORKSPACE_BINDINGS_KEY, Bindings),
            maps:fold(
                fun(Key, OriginalValue, Acc) ->
                    % elp:fixme W0032 maps:find with complex branch logic
                    case maps:find(Key, Acc) of
                        {ok, OriginalValue} -> maps:remove(Key, Acc);
                        _ -> Acc
                    end
                end,
                WithoutMeta,
                WorkspaceOnlyBindings
            );
        _ ->
            Bindings
    end.

-doc "Inject captured output and warnings into an eval result tuple.".
-spec inject_output(
    {ok, term(), beamtalk_repl_state:state()}
    | {error, term(), beamtalk_repl_state:state()}
    | {script_exit, non_neg_integer(), beamtalk_repl_state:state()},
    binary(),
    [beamtalk_repl_protocol:warning()]
) -> eval_result().
inject_output({ok, Result, State}, Output, Warnings) ->
    {ok, Result, Output, Warnings, State};
inject_output({error, Reason, State}, Output, Warnings) ->
    {error, Reason, Output, Warnings, State};
%% Connected-session `Program exit:` — carry the status alongside any
%% output captured before the exit signal fired.
inject_output({script_exit, Code, State}, Output, Warnings) ->
    {script_exit, Code, Output, Warnings, State}.

-doc """
BT-5418: an evaluation whose output went past the workspace limit answers the
output-limit error, with the output kept up to the limit, whatever it would
have answered: user code may have caught the error the limit raised and
carried on. Its state is that of any failed evaluation: the evaluation's input
`Bindings` with the error in `_error`, on `State`; whatever it assigned is
dropped. Anything else is returned as it is. Runs in the evaluation worker,
which holds the budget.
""".
-spec apply_output_limit(Result, map(), beamtalk_repl_state:state()) -> Result when
    Result :: tuple().
apply_output_limit({Kind, _Value, Output, Warnings, _State} = Result, Bindings, State) when
    Kind =:= ok; Kind =:= error
->
    case beamtalk_eval_limits:output_exceeded() of
        {true, LimitMb} ->
            Err = beamtalk_eval_limits:output_limit_error(LimitMb),
            ExObj = beamtalk_exception_handler:wrap(Err),
            ErrState = beamtalk_repl_state:set_bindings(Bindings#{'_error' => ExObj}, State),
            {error, Err, Output, Warnings, ErrState};
        false ->
            Result
    end;
apply_output_limit(Result, _Bindings, _State) ->
    Result.

-doc "Wrap a compile error as a structured #beamtalk_error{} result tuple.".
-spec wrap_compile_err(term(), beamtalk_repl_state:state()) ->
    {error, #beamtalk_error{}, binary(), [beamtalk_repl_protocol:warning()],
        beamtalk_repl_state:state()}.
wrap_compile_err(Reason, State) ->
    Err = beamtalk_repl_errors:ensure_structured_error({compile_error, Reason}),
    {error, Err, <<>>, [], State}.

-doc "Wrap a load error as a structured #beamtalk_error{} result tuple.".
-spec wrap_load_err(term(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()) ->
    {error, #beamtalk_error{}, binary(), [beamtalk_repl_protocol:warning()],
        beamtalk_repl_state:state()}.
wrap_load_err(Reason, Warnings, State) ->
    Err = beamtalk_repl_errors:ensure_structured_error({load_error, Reason}),
    {error, Err, <<>>, Warnings, State}.
