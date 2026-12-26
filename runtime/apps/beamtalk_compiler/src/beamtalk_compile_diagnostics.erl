%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_compile_diagnostics).

-moduledoc """
Formats `compile:forms/2' error terms produced while compiling
Beamtalk-generated Core Erlang to BEAM bytecode.

Every error `compile:forms/2' can return at this pipeline stage is an
internal-compiler-error by definition: the input is compiler-generated
Core Erlang, not user source, so a well-formedness failure here — most
commonly `core_lint''s `unbound_var'/`duplicate_var' (see
`docs/development/debugging.md' § Codegen Debugging) — means codegen
produced invalid output, not that the user wrote bad Beamtalk.

`core_lint' already runs *unconditionally* as part of OTP's `from_core'
compile pipeline: `compile:forms(Forms, [from_core | Opts])' always
includes `core_lint_module' in `core_passes(non_verified_core)'
(`compiler-*/src/compile.erl'), completely independent of the
`clint'/`clint0'/`no_lint' options — those only gate lint re-runs on the
`verified_core' branch taken when compiling from Erlang *source*, which
this from-Core-Erlang pipeline never does. So detection was never the
gap here; readability was. `compile:forms' with `return_errors' hands
back a raw `[{File,[{Loc,Mod,ErrDesc}]}]' term with no formatting,
unlike `compile:file'/`compile:forms' with `report_errors', which prints
through `sys_messages:format_messages/4' — the exact same OTP-internal
function this module calls, so the text this module produces is
byte-for-byte what `report_errors' would have printed (verified: both
render as `"<file>: unbound variable 'State' in foo/1"' for the same
input).

Used by both `beamtalk_build_worker' and `beamtalk_compiler_server' (the
in-memory Port backend, ADR 0022 Phase 3) so the two never drift. The more
obvious `report_errors'/`report_warnings' options are actively wrong here:
they print through the compiling
process's default group leader, which lands on stdout, not stderr — the
Rust CLI's stdout parser only recognises the `beamtalk-compile-*'
protocol markers and silently drops every other line, so the message was
being lost outright rather than merely unformatted.

This module also formats warnings via `format_warnings/1' for the same
reason on the *warning* path, fixing both compile-from-Core-Erlang
callers:

  * `beamtalk_build_worker' (the `beamtalk build' batch CLI worker)
    passed `report_warnings' to `compile:forms/2', which hits the same
    stdout-not-stderr sink and the same silent-drop as the error path
    described above.
  * `beamtalk_compiler_server' (the in-memory Port backend, ADR 0022
    Phase 3, backing the REPL/LSP/live-compile path) passed neither
    `report_warnings' nor `return_warnings' at all, so `compile:forms'
    computed warnings and then discarded them unconditionally — not
    printed anywhere, not even to stdout.

Either way, `compile:forms' warnings (e.g. unused-variable warnings in
generated Core Erlang) were never surfaced to the developer.
""".

-export([format_errors/1, format_warnings/1, print_warnings/1, write_stderr/2]).

-doc """
Turn a `compile:forms/2' `{error, Errors, Warnings}' error list into a
single human-readable binary, one line per underlying error, each
carrying whatever identifying detail the originating lint pass reports
(e.g. the unbound variable's name and the enclosing function/arity for
`core_lint').

Prepends [`bug_header/0`](`bug_header/0`) — every error reachable here is,
per this module's moduledoc, an internal-compiler bug by construction, so
the message says so up front instead of leaving the reader to guess
whether their `.bt` source is at fault. `format_messages/2' (shared with
[`format_warnings/1`](`format_warnings/1`)) does the `'class_<selector>''
demangling.
""".
-spec format_errors([{file:filename() | string() | binary(), [tuple()]}]) -> binary().
format_errors(Errors) when is_list(Errors) ->
    case format_messages(Errors, "") of
        <<>> ->
            <<>>;
        Body ->
            <<(bug_header())/binary, Body/binary>>
    end.

-doc """
Header prepended to every non-empty [`format_errors/1`](`format_errors/1`)
result. This pipeline stage only ever compiles Core Erlang the beamtalk
compiler itself generated (never user source directly), so a failure here
always means codegen produced invalid output — see this module's moduledoc.
""".
-spec bug_header() -> binary().
bug_header() ->
    <<
        "Beamtalk compiler bug: code generation produced Core Erlang that "
        "does not compile. This is a bug in the beamtalk compiler itself, "
        "NOT an error in your .bt source; please file an issue with a "
        "minimal repro: https://github.com/jamesc/beamtalk/issues/new\n\n"
    >>.

-doc """
Best-effort readability pass over already-formatted `sys_messages' text:
rewrites every `'class_<selector>'' occurrence (the Core Erlang export name
a beamtalk class-side method compiles to, ADR 0032) to `class method
'<selector>'', and every `'__method_<selector>'' (an instance method, BT-7074) to
`method '<selector>''. Purely cosmetic — falls back to the original text unchanged
if the pattern isn't present, so it can never turn a formattable message
into an unformattable one.
""".
-spec demangle_methods(binary()) -> binary().
demangle_methods(Text) ->
    ClassSide = re:replace(Text, "'class_([^']*)'", "class method '\\1'", [global, {return, binary}]),
    re:replace(ClassSide, "'__method_([^']*)'", "method '\\1'", [global, {return, binary}]).

-doc """
Turn a `compile:forms/2' `Warnings' list (from `return_warnings') into a
single human-readable binary, one line per underlying warning, prefixed
`"Warning: "' — matching the wording `report_warnings' would have
printed. Demangled the same way `format_errors/1' is (see
`format_messages/2'), for surface parity between the two: a warning about
a class-side method reads `class method '<selector>'' regardless of which
backend/call path produced it.
""".
-spec format_warnings([{file:filename() | string() | binary(), [tuple()]}]) -> binary().
format_warnings(Warnings) when is_list(Warnings) ->
    format_messages(Warnings, "Warning: ").

%% Shared by format_errors/1 and format_warnings/1: renders via
%% sys_messages:format_messages/4, then demangle_methods/1.
format_messages(Messages, Prefix) ->
    Lines = [
        Text
     || {File, ErrorInfos} <- Messages,
        {_Loc, Text} <- sys_messages:format_messages(to_filename(File), Prefix, ErrorInfos, [])
    ],
    demangle_methods(unicode:characters_to_binary(Lines)).

-doc """
Print a `compile:forms/2' `Warnings' list (from `return_warnings') to
`standard_error' via [`format_warnings/1`](`format_warnings/1`), or do
nothing for an empty list.

The sink for `beamtalk_build_worker' (the batch `beamtalk build' worker),
called directly after `compile:forms' returns. `beamtalk_compiler_server'
runs inside a live node and logs its warnings instead (BT-5420); both share
`format_warnings/1' for *how* they are formatted.
""".
-spec print_warnings([{file:filename() | string() | binary(), [tuple()]}]) -> ok.
print_warnings([]) ->
    ok;
print_warnings(Warnings) ->
    write_stderr("~ts", [format_warnings(Warnings)]).

-doc """
Writes formatted text to `standard_error`. A closed one (its reader has gone) drops the
text: what a build has to report there must not fail the build (BT-6971).
""".
-spec write_stderr(io:format(), [term()]) -> ok.
write_stderr(Format, Args) ->
    %% `io:put_chars/2` is this request, but raises when it fails.
    _ = io:request(standard_error, {put_chars, unicode, io_lib:format(Format, Args)}),
    ok.

%% sys_messages:format_messages/4 expects a string() file identifier;
%% compile:forms/2's error tuples may carry it as a binary depending on
%% how the module name/filename was set upstream.
to_filename(File) when is_binary(File) -> unicode:characters_to_list(File);
to_filename(File) -> File.
