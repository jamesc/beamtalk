%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_compiler).

%%% **DDD Context:** Compilation (Anti-Corruption Layer)

-moduledoc """
Public API for the Beamtalk compiler (ADR 0022).

This module is the single entry point for all compilation via OTP Port.

All functions delegate to `beamtalk_compiler_server' (port backend).

## API

- `compile_expression/3' — Compile a REPL expression
- `compile/2' — Compile a file/class definition (`:load')
- `diagnostics/1' — Get parse/semantic diagnostics only (default "expression" mode)
- `diagnostics/2' — Get parse/semantic diagnostics under a named parse mode
- `diagnostics/3' — Get parse/semantic diagnostics with options (e.g. opt-in class-hierarchy awareness)
- `version/0' — Get compiler version
- `compile_core_erlang/1' — Core Erlang → BEAM bytecode (in-memory)
- `class_meta_from_core_erlang/1' — read a compile's `__beamtalk_meta/0' without loading it
""".

-export([
    compile_expression/3, compile_expression/4,
    compile_expression_trace/3, compile_expression_trace/4,
    compile/2,
    compile_method/3,
    diagnostics/1,
    diagnostics/2,
    diagnostics/3,
    version/0,
    compile_core_erlang/1,
    compile_core_erlang_ahead/1,
    use_compiled_ahead/1,
    class_meta_from_core_erlang/1,
    resolve_completion_type/1,
    find_all_sends_in_source/1,
    find_names_in_source/2,
    statement_texts/2,
    input_finished/2,
    find_field_readers_in_source/2,
    find_field_writers_in_source/2,
    find_ffi_sites_in_source/4,
    find_announce_sites_in_source/1,
    resolve_method_span/4,
    resolve_class_span/2,
    is_method_of_source/5,
    class_definition_source/2,
    resolve_method_insertion/2,
    parse_errors/1,
    format_source/3,
    lint_source/2,
    categorize_methods/2,
    leading_class_definition/1,
    replace_class_definition/3,
    reindent_method_source/2,
    reindent_method_source/3,
    reshape_method_source/3,
    complete_method_source/3,
    find_selector_send_spans/4,
    find_class_reference_spans/2,
    find_declaration_uses/4,
    find_uses_outside_classes/2,
    find_definition_selector_spans/5,
    build_class_module_index_in_source/3,
    module_name_for_path/3,
    outline_source/1,
    scan_source_dependencies/1,
    project_alias_declarations/1,
    check_min_beamtalk/1,
    dependency_state/1,
    unaffected_files/2,
    batch_interfaces/2,
    batch_known/1
]).

-export_type([dependency_state/0, batch_file/0, unaffected_request/0]).

%% A file of a project load. Without `source` the port reads it from disk. `other_module`: the
%% module that its path gives has another class, so it gets `module_name`, which is free now.
-type batch_file() :: #{
    path := binary(), source => binary(), module_name => binary(), other_module => true
}.

%% `names` are the classes, protocols and type aliases that changed in a project's dependencies.
%% `sources` are the texts of changed files, whose names count as changed too.
%% `since`: the Unix time from which on the names tell every change.
-type unaffected_request() :: #{
    since := non_neg_integer(),
    names := [binary()],
    sources := [binary()],
    files := [#{path := binary(), module_name := binary()}]
}.

-doc "The dependencies of a project in build order, and whether `_build/` is current.".
-type dependency_state() :: #{
    current := boolean(),
    dependencies := [#{name := binary(), native_modules := [binary()]}],
    %% The rebar3 packages of the lockfile.
    packages := [binary()]
}.

-doc """
Compile a REPL expression.

`Source' is the expression source code as a binary.
`ModuleName' is the unique module name for this evaluation.
`KnownVars' is a list of variable name binaries from the REPL session.

Returns `{ok, CoreErlang, Warnings, ExprInfo}' for expressions,
`{ok, class_definition, ClassInfo}' for inline class definitions,
`{ok, method_definition, MethodInfo}' for standalone method definitions,
or `{error, Diagnostics}' on failure, where each diagnostic is a map with
`message', `line' (1-based), and optionally `hint'.
""".
-spec compile_expression(binary(), binary(), [binary()]) ->
    {ok, binary(), [beamtalk_compiler_port:warning()], beamtalk_compiler_port:expression_info()}
    | {ok, class_definition, map()}
    | {ok, method_definition, map()}
    | {ok, protocol_definition, map()}
    | {ok, type_alias_definition, map()}
    | {error, [map()]}.
compile_expression(Source, ModuleName, KnownVars) ->
    beamtalk_compiler_server:compile_expression(Source, ModuleName, KnownVars).

-doc """
Compile a REPL expression with optional compilation options.

Options:
  class_superclass_index => #{binary() => binary()} — cross-file superclass info
""".
-spec compile_expression(binary(), binary(), [binary()], map()) ->
    {ok, binary(), [beamtalk_compiler_port:warning()], beamtalk_compiler_port:expression_info()}
    | {ok, class_definition, map()}
    | {ok, method_definition, map()}
    | {ok, protocol_definition, map()}
    | {ok, type_alias_definition, map()}
    | {error, [map()]}.
compile_expression(Source, ModuleName, KnownVars, Options) ->
    beamtalk_compiler_server:compile_expression(Source, ModuleName, KnownVars, Options).

-doc """
Compile a REPL expression in trace mode.

Answers exactly as `compile_expression/3,4' does for a definition (BT-5790).
For plain statements returns `{ok, CoreErlang, Warnings, ExprInfo}' where the
generated module's `eval/1' returns `{[{<<"src0">>, Val0}, ...], FinalState}'
instead of `{Result, FinalState}'.
""".
-spec compile_expression_trace(binary(), binary(), [binary()]) ->
    beamtalk_compiler_port:expression_result().
compile_expression_trace(Source, ModuleName, KnownVars) ->
    beamtalk_compiler_server:compile_expression_trace(Source, ModuleName, KnownVars, #{}).

-spec compile_expression_trace(binary(), binary(), [binary()], map()) ->
    beamtalk_compiler_port:expression_result().
compile_expression_trace(Source, ModuleName, KnownVars, Options) ->
    beamtalk_compiler_server:compile_expression_trace(Source, ModuleName, KnownVars, Options).

-doc """
Compile a file/class definition.

`Source' is the file source code as a binary.
`Options' is a map with optional keys:
  - `stdlib_mode' (boolean, default false) — enable `@primitive' pragmas

Returns `{ok, #{core_erlang, module_name, classes, warnings}}',
`{ok, protocol_definition, #{core_erlang, module_name, protocols, warnings}}',
or `{error, Diagnostics}'.
""".
-spec compile(binary(), map()) ->
    {ok, map()} | {ok, protocol_definition, map()} | {error, [map()]}.
compile(Source, Options) ->
    beamtalk_compiler_server:compile(Source, Options).

-doc """
Structured single-method compile (the live-image write-surface idiom).

Parses `MethodSource' as a BARE method body (no `Class >>' wrap, no
header-sniffing), merges it into `ClassSource''s class, and compiles. The
returned `method_source' round-trips byte-for-byte. See
`beamtalk_compiler_server:compile_method/3' for the options/result shape.
""".
-spec compile_method(binary(), binary(), map()) -> {ok, map()} | {error, [map()]}.
compile_method(ClassSource, MethodSource, Options) ->
    beamtalk_compiler_server:compile_method(ClassSource, MethodSource, Options).

-doc """
Get diagnostics for source code (no code generation).

Returns `{ok, [#{message, severity, category, subject, start, end}]}' or
`{error, Diagnostics}'. `category' (ADR 0105 Phase 1) is a binary label
(`<<"Dnu">>', `<<"Type">>', ...) when the checker tagged one, or the atom
`undefined' otherwise. `subject' (BT-6062) is the compiler's typed
`DiagnosticSubject' — what the diagnostic is about — as a map
`#{kind := Kind, ...}' with binary-valued fields, or the atom `undefined'
when it carries none. Kinds: `unknown_selector' (`selector'), `state_key'
(`class', `key'), `match_scrutinee' (`classes'), `unresolved_class'
(`class'), `pre_loaded_alias_collision'. Consumers such as
`beamtalk_recheck' attribute diagnostics from it, never from `message'.
""".
-spec diagnostics(binary()) ->
    {ok, [map()]} | {error, [binary()]}.
diagnostics(Source) ->
    diagnostics(Source, <<"expression">>).

-doc """
Get diagnostics for source code under a parse `Mode` (no code generation).
Equivalent to `diagnostics/3` with `#{}` — see its doc for the `Mode` values,
the response shape (`diagnostics/1`'s doc), and the opt-in `class_hierarchy`
option.
""".
-spec diagnostics(binary(), binary()) ->
    {ok, [map()]} | {error, [binary()]}.
diagnostics(Source, Mode) ->
    beamtalk_compiler_server:diagnostics(Source, Mode).

-doc """
Get diagnostics for source code under a parse `Mode`, with options (no code
generation).

`Mode' selects the grammar the buffer is analysed under:

  * `<<"expression">>' — a top-level script (the default): full-module parse
    plus semantic analysis.
  * `<<"method">>' — a BARE method body (the System Browser method editor),
    parsed with the standalone method grammar so the `=>' body separator no
    longer trips a false `expected expression' error. Parse-only: a method has
    no class context here, so semantic checks (which would false-positive on
    field/`self' references) are deferred to Compile.

`Options`: `class_hierarchy => boolean() | #{atom() => map()}` (ADR 0105
Phase 1, default `false`) — thread the ambient class cache (`true`)
or a caller-built overlay map (ADR 0105 Phase 3) into the check, so
a receiver resolving to an already-loaded class is checked against its
*current* (or hypothetical, for an overlay) interface. See
`beamtalk_compiler_server:diagnostics/3` for why this is opt-in rather than
the `diagnostics/2` default, and for the overlay's per-request-only scope.
""".
-spec diagnostics(binary(), binary(), map()) ->
    {ok, [map()]} | {error, [binary()]}.
diagnostics(Source, Mode, Options) ->
    beamtalk_compiler_server:diagnostics(Source, Mode, Options).

-doc "Get compiler version.".
-spec version() -> {ok, binary()} | {error, term()}.
version() ->
    beamtalk_compiler_server:version().

-doc """
Resolve the type of an expression for REPL completion fallback.

`Expression' is the receiver expression-up-to-cursor with the incomplete
prefix stripped. Returns `{ok, ClassName}' or `{error, type_unknown}'.
""".
-spec resolve_completion_type(binary()) -> {ok, atom()} | {error, type_unknown}.
resolve_completion_type(Expression) ->
    beamtalk_compiler_server:resolve_completion_type(Expression).

-doc """
Compile Core Erlang source to BEAM bytecode in memory.

Uses `beamtalk_core_text:parse/1' → `compile:forms/2'.
No temp files on disk.

Returns `{ok, ModuleName, Binary}' or `{error, Reason}'.
""".
-spec compile_core_erlang(binary()) -> {ok, atom(), binary()} | {error, term()}.
compile_core_erlang(CoreErlangBin) ->
    beamtalk_compiler_server:compile_core_erlang(CoreErlangBin).

-doc """
`compile_core_erlang/1` in the calling process, for a text that may not be needed: it logs nothing,
and answers `none` for one with an error, so that whoever needs it compiles it and reports that.
Killing the caller ends the compile. `use_compiled_ahead/1` makes the usual answer of it.
""".
-spec compile_core_erlang_ahead(binary()) -> beamtalk_compiler_server:compiled_ahead() | none.
compile_core_erlang_ahead(CoreErlangBin) ->
    beamtalk_compiler_server:compile_core_erlang_ahead(CoreErlangBin).

-doc "What `compile_core_erlang/1` would answer for the text, and it logs the warnings as that does.".
-spec use_compiled_ahead(beamtalk_compiler_server:compiled_ahead()) -> {ok, atom(), binary()}.
use_compiled_ahead(Compiled) ->
    beamtalk_compiler_server:use_compiled_ahead(Compiled).

-doc """
Read the static class metadata a compiled class module's `__beamtalk_meta/0'
would return, straight from its Core Erlang text — without compiling it to
BEAM or loading it (BT-4285).

Loading a generated class module is never side-effect free: its
`on_load' (`register_class/0') registers the class with the live runtime.
A caller that only wants to *inspect* a pending compile (e.g.
`beamtalk_repl_loader_methods:precheck_class_shape/2') reads the metadata here
instead, so no module is ever loaded and nothing is registered.

`__beamtalk_meta/0' is generated as a body that is a single constant map
(`class_meta.rs'), which `core_parse' already yields as a literal;
`cerl:fold_literal/1' covers any constant compound data it leaves unfolded.
Returns `not_available' when the source does not parse, defines no
`__beamtalk_meta/0', or that function's body is not a constant map.
""".
-spec class_meta_from_core_erlang(binary()) -> {ok, map()} | not_available.
class_meta_from_core_erlang(CoreErlangBin) ->
    case beamtalk_core_text:parse(CoreErlangBin) of
        {ok, CoreModule} ->
            constant_meta(CoreModule);
        {error, _} ->
            not_available
    end.

-spec constant_meta(cerl:c_module()) -> {ok, map()} | not_available.
constant_meta(CoreModule) ->
    MetaFuns = [
        Fun
     || {Name, Fun} <- cerl:module_defs(CoreModule),
        cerl:fname_id(Name) =:= '__beamtalk_meta',
        cerl:fname_arity(Name) =:= 0
    ],
    case MetaFuns of
        [Fun] ->
            Body = cerl:fold_literal(cerl:fun_body(Fun)),
            case cerl:is_literal(Body) andalso cerl:concrete(Body) of
                Meta when is_map(Meta) -> {ok, Meta};
                _ -> not_available
            end;
        _ ->
            not_available
    end.

-doc """
Find every message send in a single method's source.

`Source' is the source of a single compiled method (as returned by
`CompiledMethod source'). Returns EVERY send in the source.

Returns `{ok, [Send]}' on success, where each `Send' is a map
`#{selector := binary(), line := pos_integer(), recv := self | self_after | super | erlang_ffi | other}'.
Returns `{ok, []}' when the source has no sends or cannot be parsed. Returns
`{error, Diagnostics}' if the compiler port is unavailable.

Backs `SelectorAudit unimplementedSelectors' — the classic typo-finder
(`allSentSelectors − allDefinedSelectors').
""".
-spec find_all_sends_in_source(binary()) ->
    {ok, [map()]} | {error, [map()]}.
find_all_sends_in_source(Source) ->
    beamtalk_compiler_server:find_all_sends_in_source(Source).

-doc """
Find every place in a method's source that names a class or a sent selector,
waiting at most `TimeoutMs` for the compiler.

Returns `{ok, [Name]}' in source order, each a map `#{from, to, kind, name}'
(byte offsets, `class | selector', the name), or `{error, Diagnostics}'. Backs
the links in the LiveView IDE's code view (ADR 0169 Decision 7).
""".
-spec find_names_in_source(binary(), pos_integer()) ->
    {ok, [map()]} | {error, [map()]}.
find_names_in_source(Source, TimeoutMs) ->
    beamtalk_compiler_server:find_names_in_source(Source, TimeoutMs).

-doc """
The statements of a text typed to be run, in order, waiting at most `TimeoutMs`
for the compiler: evaluating them one after the other in one session does what
evaluating the text does. Backs the `statements` op (BT-7041).
""".
-spec statement_texts(binary(), pos_integer()) -> {ok, [binary()]} | {error, [map()]}.
statement_texts(Source, TimeoutMs) ->
    beamtalk_compiler_server:statement_texts(Source, TimeoutMs).

-doc """
Whether a text typed to be run needs no further line, waiting at most `TimeoutMs`
for the compiler. The rule is the one of the terminal's prompt, blank line
included. Backs the `input-finished` op (BT-7358).
""".
-spec input_finished(binary(), pos_integer()) -> {ok, boolean()} | {error, [map()]}.
input_finished(Source, TimeoutMs) ->
    beamtalk_compiler_server:input_finished(Source, TimeoutMs).

-doc """
Find every `announce:' emission in a single method's source.

`Source' is the source of a single compiled method (as returned by
`CompiledMethod source'). Recognises `announce:', `announceAndWait:', and
`announceAndWait:timeout:', resolving each event argument to its announcement
class name where it is a constructor call on a bare class reference.

Returns `{ok, [Site]}' on success, where each `Site' is a map
`#{selector := binary(), line := pos_integer(), announcement_class := binary()}'.
The `announcement_class' is an empty binary when the event argument is
unresolvable (`Dynamic'-typed / indirect). Returns `{ok, []}' when the source
has no emissions or cannot be parsed. Returns `{error, Diagnostics}' if the
compiler port is unavailable.

Backs `SystemNavigation announcementsSentBy:' — the static dual of
`AnnouncementNavigation' (ADR 0093 §7).
""".
-spec find_announce_sites_in_source(binary()) ->
    {ok, [map()]} | {error, [map()]}.
find_announce_sites_in_source(Source) ->
    beamtalk_compiler_server:find_announce_sites_in_source(Source).

-doc """
Find reads of an field in a single method's source.

`Source' is the source of a single compiled method (as returned by
`CompiledMethod source'). `Field' is the target field name as an
atom or binary (without a leading `#').

Returns `{ok, [Line]}' on success, where each line is a 1-based line number
within `Source' at which the slot is read (`self.x' outside an assignment
target). Returns `{ok, []}' when no reads are found or the source cannot be
parsed. Returns `{error, Diagnostics}' if the compiler port is unavailable.

Backs `SystemNavigation fieldReadersOf:in:' for System Browser-style
"which methods read this slot?" navigation.
""".
-spec find_field_readers_in_source(binary(), atom() | binary()) ->
    {ok, [pos_integer()]} | {error, [map()]}.
find_field_readers_in_source(Source, Field) ->
    beamtalk_compiler_server:find_field_readers_in_source(Source, Field).

-doc """
Find writes of an field in a single method's source.

`Source' is the source of a single compiled method (as returned by
`CompiledMethod source'). `Field' is the target field name as an
atom or binary (without a leading `#').

Returns `{ok, [Line]}' on success, where each line is a 1-based line number
within `Source' at which the slot is written (`self.x := ...', the assignment
target). Returns `{ok, []}' when no writes are found or the source cannot be
parsed. Returns `{error, Diagnostics}' if the compiler port is unavailable.

Backs `SystemNavigation fieldWritersOf:in:' for System Browser-style
"which methods write this slot?" navigation.
""".
-spec find_field_writers_in_source(binary(), atom() | binary()) ->
    {ok, [pos_integer()]} | {error, [map()]}.
find_field_writers_in_source(Source, Field) ->
    beamtalk_compiler_server:find_field_writers_in_source(Source, Field).

-doc """
Find Erlang FFI call sites in a single method's source.

`Source' is the source of a single compiled method (as returned by
`CompiledMethod source'). `Module' and `Function' name the target Erlang
function (atom or binary, without a leading `#'). `Arity' is a non-negative
integer to constrain the match to that argument count, or the atom `any' to
match any arity.

Returns `{ok, [Line]}' on success, where each line is a 1-based line number
within `Source' at which the named Erlang function is invoked through the
`Erlang' FFI bridge. Returns `{ok, []}' when no sites are found or the source
cannot be parsed. Returns `{error, Diagnostics}' if the compiler port is
unavailable.

Backs `SystemNavigation ffiSitesFor:' for System Browser-style "who calls this
Erlang function?" navigation.
""".
-spec find_ffi_sites_in_source(
    binary(), atom() | binary(), atom() | binary(), non_neg_integer() | any
) ->
    {ok, [pos_integer()]} | {error, [map()]}.
find_ffi_sites_in_source(Source, Module, Function, Arity) ->
    beamtalk_compiler_server:find_ffi_sites_in_source(Source, Module, Function, Arity).

-doc """
Resolve the byte span of a method definition in `Source' (ADR 0082 Phase 1).

Given the current on-disk source of a `.bt' file and a target
`(ClassName, Selector, Side)' (`Side' is `instance' or `class'), returns
`{ok, #{start := S, end := E}, PrevSource}' with the exact byte span of that
method's definition and the bytes currently occupying it. Splicing `PrevSource'
back into the span is a no-op, which is the load-bearing property the
`Workspace flush' splice relies on.

Resolution failures (`class_not_found' / `selector_not_found' / `ambiguous')
and transport failures (`port_error' / `noproc' / `timeout') both return
`{error, Reason, Message}'. The live-patch install hook uses a clean `{ok, ...}'
to record a *flushable* ChangeEntry with the resolved span. On error it still
appends a ChangeEntry (the patch is already installed in memory) — for
`selector_not_found' (a brand-new method not yet on disk) the entry stays
flushable with no prior span; any other error downgrades the entry to
`flushable: false' with a `not_flushable_reason'. The error never blocks or
undoes the in-memory install.

Backs the `>>' / `compile:source:' install hook.
""".
-spec resolve_method_span(binary(), atom() | binary(), atom() | binary(), instance | class) ->
    {ok, #{start := non_neg_integer(), 'end' := non_neg_integer()}, binary()}
    | {error, atom(), binary()}.
resolve_method_span(Source, ClassName, Selector, Side) ->
    beamtalk_compiler_server:resolve_method_span(Source, ClassName, Selector, Side).

-doc """
Resolve the byte span of a class's declaration line through its last
`state:'/`field:' declaration in `Source', against the current on-disk `.bt'
file (ADR 0082 extension).

Backs the CHANGES dock's disk-vs-memory diff for a `'class-def'' ChangeEntry
(the cockpit `:def' tab's "Compile" action against an *existing* class):
given the current on-disk source and a target `ClassName', resolves the byte
span of that class's header + state declarations — deliberately **never**
its methods; see
`beamtalk_core::source_analysis::resolve_class_span''s own module doc for the
data-loss bug that boundary avoids — plus the bytes currently occupying it.
On success: `{ok, Span, PrevSource}'.

A `class_not_found' error means the disk file no longer declares this class
(renamed/moved out from under the live class); `ambiguous' means the file
declares the class more than once. Either degrades the diff to "not
computable" — never blocks or undoes anything, since nothing here writes.
""".
-spec resolve_class_span(binary(), atom() | binary()) ->
    {ok, #{start := non_neg_integer(), 'end' := non_neg_integer()}, binary()}
    | {error, atom(), binary()}.
resolve_class_span(Source, ClassName) ->
    beamtalk_compiler_server:resolve_class_span(Source, ClassName).

-doc """
Resolve the exact byte span(s) of every self/super-directed send of
`OldSelector' within `MethodSource' (ADR 0114).

Backs `Behaviour>>renameSelector:to:''s reference-site rewrite
(`beamtalk_selector_refactor:classRenameSelector/3'):
`beamtalk_xref:senders_of/1' only carries a *line* number per sending
method, and a whole-method span is too coarse to splice a single send's
selector token(s) without corrupting the rest of the body. `MethodSource'
is expected to be the OWNING method's own body text, already sliced via
`resolve_method_span/4' — the caller translates the spans this returns back
to absolute file offsets by adding that method's own span start.

Returns `{ok, Occurrences}' — `Occurrences' a list of lists, one inner list
per matched self/super send (a keyword selector contributes one
`#{start := S, 'end' := E, new_text := NewText}' map per keyword part; a
unary/binary selector contributes a single-element inner list). An empty
outer list means no matching send was found, `MethodSource' didn't parse,
or a match's keyword arity mismatched `NewSelector''s (see
`crates/beamtalk-core/src/method_source_walker.rs`'s
`find_selector_send_spans' doc for the full "why not regex" rationale).

Returns `{error, invalid_selector, Message}' when `NewSelector' is not a
selector (`beamtalk_core::method_source_walker::validate_rename_selector', BT-5728): it would be spliced into
source as the replacement text. Transport failures return
`{error, port_error | noproc | timeout, Message}'.
""".
-spec find_selector_send_spans(binary(), atom() | binary(), atom() | binary(), boolean()) ->
    {ok, [[#{start := non_neg_integer(), 'end' := non_neg_integer(), new_text := binary()}]]}
    | {error, atom(), binary()}.
find_selector_send_spans(MethodSource, OldSelector, NewSelector, InActor) ->
    beamtalk_compiler_server:find_selector_send_spans(
        MethodSource, OldSelector, NewSelector, InActor
    ).

-doc """
Resolve the byte span of every reference to class `ClassName' within
`MethodSource', from the syntax tree (BT-6233). `MethodSource' is the OWNING
method's own text, already sliced via `resolve_method_span/4'. A class name in
a string literal, a comment or a `#Name' symbol is not a reference and is not
returned (see `beamtalk_compiler_port:find_class_reference_spans/3').

Returns `{ok, Spans}', `Spans' a list of `#{start := S, 'end' := E}' maps in
source order. `{error, method_parse_error, Message}' when the method does not
parse and mentions `ClassName' (BT-6248): the caller must refuse, not read it as
"no references". Transport failures return
`{error, port_error | noproc | timeout, Message}'.
""".
-spec find_class_reference_spans(binary(), atom() | binary()) ->
    {ok, [#{start := non_neg_integer(), 'end' := non_neg_integer()}]}
    | {error, atom(), binary()}.
find_class_reference_spans(MethodSource, ClassName) ->
    beamtalk_compiler_server:find_class_reference_spans(MethodSource, ClassName).

-doc """
The uses of the class or selector `Name' in the declaration of `ClassName' in `Source',
outside its methods (BT-6990). See `beamtalk_compiler_port:find_declaration_uses/5'.
""".
-spec find_declaration_uses(binary(), binary(), binary(), class | selector) ->
    {ok, #{
        start := non_neg_integer(),
        spans := [#{start := non_neg_integer(), 'end' := non_neg_integer()}]
    }}
    | {error, atom(), binary()}.
find_declaration_uses(Source, ClassName, Name, Kind) ->
    beamtalk_compiler_server:find_declaration_uses(Source, ClassName, Name, Kind).

-doc """
The protocols and type aliases in `Source' that refer to the class `Name' (BT-6990).
See `beamtalk_compiler_port:find_uses_outside_classes/3'.
""".
-spec find_uses_outside_classes(binary(), binary()) ->
    {ok, [binary()]} | {error, atom(), binary()}.
find_uses_outside_classes(Source, Name) ->
    beamtalk_compiler_server:find_uses_outside_classes(Source, Name).

-doc """
Resolve `ClassName''s `(OldSelector, Side)' method DEFINITION's own bare
selector-token span(s) within `Source' (ADR 0114).

Backs `Behaviour>>renameSelector:to:''s definition-site rewrite: the
`'rename-method'' ChangeLog schema's `sites[0]' must be a narrow
selector-token splice, never the whole method body — replacing the whole
body via `rewrite_sites/2' would corrupt the method's own parameter
names/logic. For a keyword selector this is just the resolved definition's
own `KeywordPart' spans (exact, from the parser); for unary/binary — which
carry no dedicated selector span at all — this resolves it via a small
modifier-skipping re-lex of the definition's own AST span
(`crates/beamtalk-core/src/method_source_walker.rs`'s
`find_definition_selector_spans' doc has the full mechanism).

Returns `{ok, Spans}' on success (empty when `OldSelector'/`NewSelector'
differ in keyword arity — never a panic). Resolution failures
(`class_not_found' / `selector_not_found' / `ambiguous') and transport
failures (`port_error' / `noproc' / `timeout') both return
`{error, Reason, Message}', mirroring `resolve_method_span/4' exactly.
`{error, invalid_selector, Message}' means `NewSelector' is not a selector
(`beamtalk_core::method_source_walker::validate_rename_selector', BT-5728), checked before anything resolves.
""".
-spec find_definition_selector_spans(
    binary(), atom() | binary(), atom() | binary(), atom() | binary(), instance | class
) ->
    {ok, [#{start := non_neg_integer(), 'end' := non_neg_integer(), new_text := binary()}]}
    | {error, atom(), binary()}.
find_definition_selector_spans(Source, ClassName, OldSelector, NewSelector, Side) ->
    beamtalk_compiler_server:find_definition_selector_spans(
        Source, ClassName, OldSelector, NewSelector, Side
    ).

-doc """
Group a class's methods by its `// === Name ===' section dividers.

Given the source text of a `.bt' file and a target `ClassName', returns
`{ok, Categories}' — the class's methods grouped by the divider comments
that precede them, in source order, exactly matching
`beamtalk_core::source_analysis::categorize_methods_in_source' (the shared
Rust recognizer introduced for the LSP outline). See
`beamtalk_compiler_port:categorize_methods/3' for the full response shape —
a list of `#{name := binary() | undefined, divider_span := #{start := S,
'end' := E} | undefined, methods := [#{selector := binary(), side :=
instance | class, span := #{start := S, 'end' := E}}]}' categories, where
`name'/`divider_span' are `undefined' (never an omitted key) for the
implicit leading, unnamed category.

Two consumers:

* `beamtalk_interface:format_class_help/2' (`Beamtalk help: ClassName' — the
  CLI REPL's `:help' and the MCP `docs' tool both evaluate this),
  reading only `name'/`selector'/`side' — a class with a `.bt' source file
  on disk gets its `Instance methods:' listing grouped the same way the
  editor's Outline view already does.
* The Cockpit System Browser's divider-grouped method view and file-level
  section rename/insert (`save-section'), which also needs
  `divider_span' and each method's `span' to locate the byte range of an
  existing divider or method for a splice.

A `class_not_found'/`ambiguous' error means the on-disk source doesn't
match the requested class cleanly; the REPL/MCP path degrades to a
flat, alphabetical listing rather than erroring.
""".
-spec categorize_methods(binary(), atom() | binary()) ->
    {ok, [map()]} | {error, atom(), binary()}.
categorize_methods(Source, ClassName) ->
    beamtalk_compiler_server:categorize_methods(Source, ClassName).

-doc """
Build the class→module-name index for a single `src/**/*.bt` file.

Given the file's source text, its path relative to the project's `src/`
directory (extension included, `/`-joined — e.g. `<<"util/http_response.bt">>`),
and the project's package name, parses the file with the real grammar and
computes the package-qualified module atom the CLI's own index build would
produce for it — see `beamtalk_compiler_server:build_class_module_index_in_source/3'
for the full doc. Backs `beamtalk_workspace_native_build:build_source_class_module_index/2'
(the REPL/workspace cold-load fallback for `class_module_index`, ADR 0050),
replacing that module's former independent regex scan + hand-rolled
snake-casing.

Returns `{ok, ModuleName, ClassNames}` on success. Resolution failures (a
`relative_path` segment outside `[A-Za-z0-9_]`) return
`{error, invalid_path_segment | reserved_test_directory, Message}`; transport failures return
`{error, noproc | timeout | port_error, Message}`.
""".
-spec build_class_module_index_in_source(binary(), binary(), binary()) ->
    {ok, binary(), [binary()]} | {error, atom(), binary()}.
build_class_module_index_in_source(Source, RelativePath, PackageName) ->
    beamtalk_compiler_server:build_class_module_index_in_source(
        Source, RelativePath, PackageName
    ).

-doc """
The module name of the source file at `Path` — the one path-to-module rule
the build, `beamtalk test` and the REPL loader share (BT-4868, ADR 0026).

`RootKind` says what `Path` is relative to: `src` (the package's `src/`:
`bt@{Package}@{path}`), `test` (its `test/`: `bt@{Package}@test@{path}`) or
`none` (a file under neither root: `bt@{stem}`, `Package` ignored). Parse-free:
no source is read. See `beamtalk_compiler_port:module_name_for_path/4`.

Returns `{ok, ModuleName}`; a segment outside `[A-Za-z0-9_]` returns
`{error, invalid_path_segment | reserved_test_directory, Message}`; transport failures return
`{error, noproc | timeout | port_error, Message}`.
""".
-spec module_name_for_path(binary(), binary(), src | test | none) ->
    {ok, binary()} | {error, atom(), binary()}.
module_name_for_path(Path, PackageName, RootKind) ->
    beamtalk_compiler_server:module_name_for_path(Path, PackageName, RootKind).

-doc """
The classes and methods in `Source`, and what they send and refer to, without a compile (BT-7374):
see `beamtalk_compiler_port:outline_source/2`.
""".
-spec outline_source(binary()) ->
    {ok, beamtalk_compiler_port:source_outline()} | {error, atom(), binary()}.
outline_source(Source) ->
    beamtalk_compiler_server:outline_source(Source).

-doc """
Class declarations (with superclass), protocol names and native-module references in `Source',
from the real parser rather than a regex (BT-4861) — see
`beamtalk_compiler_port:scan_source_dependencies/2'.
""".
-spec scan_source_dependencies(binary()) ->
    {ok, beamtalk_compiler_port:source_scan()} | {error, atom(), binary()}.
scan_source_dependencies(Source) ->
    beamtalk_compiler_server:scan_source_dependencies(Source).

-doc """
The `type` aliases declared by the source files of the project at
`ProjectRoot` (BT-6589), for `:help <Alias>` on an alias from a loaded file —
see `beamtalk_compiler_port:project_alias_declarations/2'.
""".
-spec project_alias_declarations(binary()) -> {ok, [map()]} | {error, atom(), binary()}.
project_alias_declarations(ProjectRoot) ->
    beamtalk_compiler_server:project_alias_declarations(ProjectRoot).

-doc """
Whether this toolchain supports the project at `ProjectRoot` and its
dependencies, by their `min-beamtalk` (BT-6837) — see
`beamtalk_compiler_port:check_min_beamtalk/2'.
""".
-spec check_min_beamtalk(binary()) ->
    supported | {refused | allowed, binary()} | {error, atom(), binary()}.
check_min_beamtalk(ProjectRoot) ->
    beamtalk_compiler_server:check_min_beamtalk(ProjectRoot).

-doc """
Whether the compiled dependencies of the project at `ProjectRoot` were built from
what is on disk now, and which they are, in build order (BT-6888) — see
`beamtalk_compiler_port:dependency_state/2'.
""".
-spec dependency_state(binary()) -> {ok, dependency_state()} | {error, atom(), binary()}.
dependency_state(ProjectRoot) ->
    beamtalk_compiler_server:dependency_state(ProjectRoot).

-doc """
The files of a project that a change of its dependencies cannot have reached (BT-7365), and the
names that changed — see
`beamtalk_compiler_port:unaffected_files/3'.
""".
-spec unaffected_files(binary(), unaffected_request()) ->
    {ok, [binary()], [binary()]} | {error, atom(), binary()}.
unaffected_files(BuildDir, Request) ->
    beamtalk_compiler_server:unaffected_files(BuildDir, Request).

-doc """
Read the files that the project load `Batch` is about to compile, so that every `compile/2` with
`project_batch => Batch` sees the new version of the others, loaded or not (BT-7240).
""".
-spec batch_interfaces(binary(), [batch_file()]) -> ok | {error, atom(), binary()}.
batch_interfaces(Batch, Files) ->
    beamtalk_compiler_server:batch_interfaces(Batch, Files).

-doc """
Whether every compile of the project load `Batch` until now had the files of `batch_interfaces/2`. Not
when the compiler was started again since.
""".
-spec batch_known(binary()) -> boolean() | {error, atom(), binary()}.
batch_known(Batch) ->
    beamtalk_compiler_server:batch_known(Batch).

-doc """
The class whose header and fields `Source' begins with, and where they end
(BT-6973). See `beamtalk_compiler_port:leading_class_definition/2'.
""".
-spec leading_class_definition(binary()) ->
    {ok, {binary(), non_neg_integer()} | none} | {error, atom(), binary()}.
leading_class_definition(Source) ->
    beamtalk_compiler_server:leading_class_definition(Source).

-doc """
Replace the header and fields of `ClassName' in `Source' with `Definition', its
methods kept (BT-6973). See `beamtalk_compiler_port:replace_class_definition/4'.
""".
-spec replace_class_definition(binary(), atom() | binary(), binary()) ->
    {ok, beamtalk_compiler_port:class_replacement()} | {error, atom(), binary()}.
replace_class_definition(Source, ClassName, Definition) ->
    beamtalk_compiler_server:replace_class_definition(Source, ClassName, Definition).

-doc """
Re-indent a canonical (column-0) method body to `BaseIndent'.

Shifts the compiler's canonical `unparse_method' output to the on-disk
byte-span shape so the live-patch install hook can store a `source' that is a
drop-in for `disk[span]' — making `source_ref == disk[span]' by construction
and retiring the former `beamtalk_workspace_flush:reindent/2' splice reshape.

`BaseIndent' is the leading whitespace (spaces/tabs) of the on-disk
definition's first line; an empty `BaseIndent' is the identity transform.
Returns `{ok, Source}' or `{error, Reason, Message}'.
""".
-spec reindent_method_source(binary(), binary()) ->
    {ok, binary()} | {error, atom(), binary()}.
reindent_method_source(Source, BaseIndent) ->
    beamtalk_compiler_server:reindent_method_source(Source, BaseIndent).

-doc """
[reindent_method_source/2] for the file `SourceFile' (BT-6344): the body is laid
out to the `[format] line-length' of that file's project, the width `beamtalk
fmt' wrote the file at, so `source_ref == disk[span]' holds at any width.
""".
-spec reindent_method_source(binary(), binary(), binary()) ->
    {ok, binary()} | {error, atom(), binary()}.
reindent_method_source(Source, BaseIndent, SourceFile) ->
    beamtalk_compiler_server:reindent_method_source(Source, BaseIndent, SourceFile).

-doc """
Lay out the method in `Source' as a drop-in for `Replaced', the text it replaces in
`SourceFile' (BT-6940). See `beamtalk_compiler_port:reshape_method_source/4'.
""".
-spec reshape_method_source(binary(), binary(), binary() | undefined) ->
    {ok, binary()} | {error, atom(), binary()}.
reshape_method_source(Source, Replaced, SourceFile) ->
    beamtalk_compiler_server:reshape_method_source(Source, Replaced, SourceFile).

-doc """
Whether `MethodSource' is the method `Source' defines (BT-6972). See
`beamtalk_compiler_port:is_method_of_source/6'.
""".
-spec is_method_of_source(
    binary(), atom() | binary(), atom() | binary(), instance | class, binary()
) -> {ok, boolean()} | {error, atom(), binary()}.
is_method_of_source(Source, ClassName, Selector, Side, MethodSource) ->
    beamtalk_compiler_server:is_method_of_source(
        Source, ClassName, Selector, Side, MethodSource
    ).

-doc """
The definition of `ClassName' as `Source' writes it (BT-6973). See
`beamtalk_compiler_port:class_definition_source/3'.
""".
-spec class_definition_source(binary(), atom() | binary()) ->
    {ok, binary(), [{binary(), binary() | none}], binary() | none} | {error, atom(), binary()}.
class_definition_source(Source, ClassName) ->
    beamtalk_compiler_server:class_definition_source(Source, ClassName).

-doc """
The byte offset in `Source' at which a new method of the class or protocol
`ClassName' goes (BT-6940). See `beamtalk_compiler_port:resolve_method_insertion/3'.
""".
-spec resolve_method_insertion(binary(), atom() | binary()) ->
    {ok, non_neg_integer()} | {error, atom(), binary()}.
resolve_method_insertion(Source, ClassName) ->
    beamtalk_compiler_server:resolve_method_insertion(Source, ClassName).

-doc """
The syntax errors in `Source' (BT-6940). See `beamtalk_compiler_port:parse_errors/2'.
""".
-spec parse_errors(binary()) -> {ok, [binary()]} | {error, atom(), binary()}.
parse_errors(Source) ->
    beamtalk_compiler_server:parse_errors(Source).

-doc """
`Source' as `beamtalk fmt' lays it out for `SourceFile' (BT-7486). See
`beamtalk_compiler_port:format_source/4'.
""".
-spec format_source(binary(), binary() | undefined, binary() | undefined) ->
    {ok, binary()} | {error, atom(), binary()}.
format_source(Source, SourceFile, Was) ->
    beamtalk_compiler_server:format_source(Source, SourceFile, Was).

-doc """
What `beamtalk lint' finds in `Source', the text of a class, and doesn't find in the text
`was' (BT-7491): each finding as `t:beamtalk_compiler_server:lint/0', and the number of those
that stood there before. What the compiler reports too is left out.

Options, all but the first from what a compile gets: `was', absent for a new class;
`class_name', `selector' and `is_class_method' for an edit of one method, whose findings
then have their lines in it and are the only ones counted in `before'; `source_path';
`stdlib_mode'; the class indexes.
""".
-spec lint_source(binary(), map()) ->
    {ok, beamtalk_compiler_server:lints()} | {error, [map()]}.
lint_source(Source, Options) ->
    beamtalk_compiler_server:lint_source(Source, Options).

-doc """
The complete method definition for `Source' patching `Selector' (BT-4911).

A full definition comes back unchanged; a bare method body gets the
`Selector => ' header synthesised in front of it (after any leading comments).
See `beamtalk_compiler_port:complete_method_source/4' for `Standing'.
Returns `{ok, Source}' or `{error, Reason, Message}'.
""".
-spec complete_method_source(binary(), binary(), {binary(), boolean()} | undefined) ->
    {ok, binary()} | {error, atom(), binary()}.
complete_method_source(Source, Selector, Standing) ->
    beamtalk_compiler_server:complete_method_source(Source, Selector, Standing).
