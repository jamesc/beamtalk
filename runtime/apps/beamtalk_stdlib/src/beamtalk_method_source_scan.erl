%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_method_source_scan).

%%% **DDD Context:** Object System Context

-moduledoc """
Per-method source scanners behind the `MethodSourceScan` wrapper (BT-6300).

Each function parses one method's source through the compiler port
(`beamtalk_compiler`) and returns the sites it found. A release does not start
the compiler port, so every scanner degrades to `[]` without it and logs the
reason (`log_compiler_diagnostics/2`).

Moved from `beamtalk_interface` (ADR 0101 Part 4, step 4 of the SystemNavigation
design, `docs/development/system-navigation-native-wrappers.md` D4): a pure
code move, no behaviour change. `MethodSourceScan` binds `allSendsIn`,
`findFieldReadersIn`, `findFieldWritersIn` and `announceSitesIn`.
`findSendersIn` and `findReferencesToIn` have no Beamtalk caller since the
index took over `sendersOf:` and `referencesTo:` (BT-6294); they moved with the
rest and keep their tests.
""".

-include_lib("kernel/include/logger.hrl").

-export([
    findSendersIn/2,
    allSendsIn/1,
    findReferencesToIn/2,
    findFieldReadersIn/2,
    findFieldWritersIn/2,
    announceSitesIn/1
]).

-ifdef(TEST).
-export([log_compiler_diagnostics/2]).
-endif.

%%% ============================================================================
%%% Scanners
%%% ============================================================================

-doc """
Find call sites of a selector within a single method's source.

Formerly backed `SystemNavigation sendersOf:`; no Beamtalk code calls it since the
index took that query (BT-6294). Delegates to `beamtalk_compiler:find_senders_in_source/2`,
which parses the source via the OTP-port compiler and walks the AST for
matching `MessageSend` / `Cascade` nodes.

Called via `(Erlang beamtalk_method_source_scan) findSendersIn: source selector: aSelector`.
The selector argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]` if no senders are
found or the source cannot be parsed.
""".
-spec findSendersIn(binary() | beamtalk_string:t(), atom() | binary() | beamtalk_string:t()) ->
    [pos_integer()].
findSendersIn(SourceArg, SelectorArg) ->
    Message = <<
        "findSendersIn:selector: expects a binary source and an atom or "
        "binary selector"
    >>,
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'MethodSourceScan', 'findSendersIn:selector:', Message
    ),
    SelectorBin = name_arg(SelectorArg, 'findSendersIn:selector:', Message),
    case beamtalk_compiler:find_senders_in_source(Source, SelectorBin) of
        {ok, Lines} ->
            Lines;
        {error, Diagnostics} ->
            %% Log the diagnostics before returning []. We still return [] because
            %% the per-method fault-tolerance contract is unchanged: a transient port
            %% failure on one method's source must not abort the whole `sendersOf:`
            %% iteration. The log exists for systemic-failure visibility — if the
            %% compiler port is wedged, every call will emit a warning (or an
            %% error for port-unavailability) and operators can see the pattern
            %% in the log rather than getting silently empty results.
            log_compiler_diagnostics(Diagnostics, 'findSendersIn:selector:'),
            []
    end.

-doc """
Find every message send within a single method's source.

Backs `SelectorAudit unimplementedSelectors`. Single-pass companion to
`findSendersIn/2`: delegates to `beamtalk_compiler:find_all_sends_in_source/1`,
which parses the source via the OTP-port compiler and walks the AST collecting
EVERY `MessageSend` / `Cascade` send (selector, line, receiver kind) rather than
filtering by one selector.

Called via `(Erlang beamtalk_method_source_scan) allSendsIn: source`. Each compiler-side
send map `#{selector := Bin, line := Line, recv := Recv}` is converted to a
3-TUPLE `{Selector, Line, Recv}` where `Selector` is the selector atom and
`Recv` is `self`, `super`, `erlang_ffi`, or `other`. `binary_to_atom/2` (not
`binary_to_existing_atom`) is used because a send may reference a selector atom
that does not yet exist anywhere in the loaded image — that is precisely the
typo case the caller is hunting for. Returning 3-tuples lets BT code read the
data with `entry at: N`.

Returns a list of 3-tuples; returns `[]` if the source has no sends, cannot be
parsed, or the compiler port is unavailable. The degrade-on-error behaviour
mirrors `findSendersIn/2`: a transient port failure on one method's source must
not abort the whole `unimplementedSelectors` walk.
""".
-spec allSendsIn(binary() | beamtalk_string:t()) -> [{atom(), pos_integer(), atom()}].
allSendsIn(SourceArg) ->
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'MethodSourceScan', 'allSendsIn:', <<"allSendsIn: expects a binary source">>
    ),
    case beamtalk_compiler:find_all_sends_in_source(Source) of
        {ok, Sends} ->
            [
                {binary_to_atom(Sel, utf8), Line, Recv}
             || #{selector := Sel, line := Line, recv := Recv} <- Sends
            ];
        {error, _Diagnostics} ->
            %% Compiler port unavailable — degrade to "no sends found" rather
            %% than crashing the caller. Iteration in `unimplementedSelectors`
            %% should not be aborted by a transient port failure on one
            %% method's source.
            []
    end.

-doc """
Find every `announce:' emission within a single method's source.

Backs `SystemNavigation announcementsSentBy:' — the static dual of
`AnnouncementNavigation' (ADR 0093 §7). Delegates to
`beamtalk_compiler:find_announce_sites_in_source/1', which parses the source via
the OTP-port compiler and walks the AST for `announce:' / `announceAndWait:' /
`announceAndWait:timeout:' sends, resolving each event argument to its
announcement class name.

Called via `(Erlang beamtalk_method_source_scan) announceSitesIn: source'. Each
compiler-side site map `#{selector := _, line := Line, announcement_class :=
ClassBin}' is converted to a 2-TUPLE `{Line, ClassNameBinary}' accessed via
`entry at: N' (mirroring `allSendsIn:'). `ClassNameBinary' is the resolved
announcement class name, or the empty binary `<<>>' when the argument is
unresolvable (`Dynamic'-typed / indirect). The caller resolves the binary to a
live class via `Beamtalk classNamed:' (which answers `nil' for the empty binary), so no
atom is interned here for an unresolvable site.

Returns a list of 2-tuples; returns `[]' if the source has no emissions, cannot
be parsed, or the compiler port is unavailable. The degrade-on-error behaviour
mirrors `allSendsIn/1': a transient port failure on one method's source must not
abort the whole `announcementsSentBy:' walk.
""".
-spec announceSitesIn(binary()) -> [{pos_integer(), binary()}].
announceSitesIn(SourceArg) ->
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg,
        'MethodSourceScan',
        'announceSitesIn:',
        <<"announceSitesIn: expects a binary source">>
    ),
    case beamtalk_compiler:find_announce_sites_in_source(Source) of
        {ok, Sites} ->
            [
                {Line, ClassBin}
             || #{line := Line, announcement_class := ClassBin} <- Sites
            ];
        {error, _Diagnostics} ->
            %% Compiler port unavailable — degrade to "no emissions found" rather
            %% than crashing the caller. Iteration in `announcementsSentBy:'
            %% should not be aborted by a transient port failure on one method's
            %% source.
            []
    end.

-doc """
Find references to a class within a single method's source.

Formerly backed `SystemNavigation referencesTo:'; no Beamtalk code calls it since the
index took that query (BT-6294). Delegates to
`beamtalk_compiler:find_references_to_in_source/2', which parses the source
via the OTP-port compiler and walks the AST for matching `ClassReference'
nodes (plus class names in type annotations).

Called via `(Erlang beamtalk_method_source_scan) findReferencesToIn: source class: aClassName'.
The class-name argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]' if no references are
found or the source cannot be parsed.
""".
-spec findReferencesToIn(binary(), atom() | binary()) -> [pos_integer()].
findReferencesToIn(SourceArg, ClassName) ->
    Message = <<
        "findReferencesToIn:class: expects a binary source and an atom or "
        "binary class name"
    >>,
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'MethodSourceScan', 'findReferencesToIn:class:', Message
    ),
    ClassNameBin = name_arg(ClassName, 'findReferencesToIn:class:', Message),
    case beamtalk_compiler:find_references_to_in_source(Source, ClassNameBin) of
        {ok, Lines} ->
            Lines;
        {error, Diagnostics} ->
            %% Log the diagnostics before returning []. We still return [] because
            %% the per-method fault-tolerance contract is unchanged: a transient port
            %% failure on one method's source must not abort the whole `referencesTo:'
            %% iteration. The log exists for systemic-failure visibility — if the
            %% compiler port is wedged, every call will emit a warning (or an
            %% error for port-unavailability) and operators can see the pattern
            %% in the log rather than getting silently empty results.
            log_compiler_diagnostics(Diagnostics, 'findReferencesToIn:class:'),
            []
    end.

-doc """
Find reads of an field within a single method's source.

Backs `SystemNavigation fieldReadersOf:in:`. Delegates to
`beamtalk_compiler:find_field_readers_in_source/2`, which parses the source
via the OTP-port compiler and walks the AST for `FieldAccess` nodes (`self.x`)
whose field name matches the slot and that are NOT an assignment target.

Called via `(Erlang beamtalk_method_source_scan) findFieldReadersIn: source field: aName`.
The slot-name argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]` if no reads are found
or the source cannot be parsed.
""".
-spec findFieldReadersIn(binary(), atom() | binary()) -> [pos_integer()].
findFieldReadersIn(Source, Field) ->
    find_field_access(Source, Field, readers, 'findFieldReadersIn:field:').

-doc """
Find writes of an field within a single method's source.

Backs `SystemNavigation fieldWritersOf:in:`. Delegates to
`beamtalk_compiler:find_field_writers_in_source/2`, which parses the source
via the OTP-port compiler and walks the AST for assignment targets (`self.x :=
...`) whose field name matches the slot.

Called via `(Erlang beamtalk_method_source_scan) findFieldWritersIn: source field: aName`.
The slot-name argument is normalised to a binary before delegation so that a
Symbol from Beamtalk and a String both work. Returns a list of 1-based line
numbers (relative to the supplied source); returns `[]` if no writes are found
or the source cannot be parsed.
""".
-spec findFieldWritersIn(binary(), atom() | binary()) -> [pos_integer()].
findFieldWritersIn(Source, Field) ->
    find_field_access(Source, Field, writers, 'findFieldWritersIn:field:').

-doc """
Shared driver for the field reader/writer FFI calls.

`Kind` selects the underlying compiler query (`readers' or `writers'); both
take a binary source and an field name and return a list of
1-based line numbers, so they share the validation and fault-tolerance path.
Mirrors `findSendersIn/2`: a transient port failure on one method's source is
logged and degraded to `[]` rather than aborting the caller's whole iteration.
""".
-spec find_field_access(binary(), atom() | binary(), readers | writers, atom()) ->
    [pos_integer()].
find_field_access(SourceArg, Field, Kind, Selector) ->
    Message = <<
        "expects a binary source and an atom or binary "
        "field name"
    >>,
    Source = beamtalk_text:unwrap_or_raise_message(
        SourceArg, 'MethodSourceScan', Selector, Message
    ),
    IVarBin = name_arg(Field, Selector, Message),
    Result =
        case Kind of
            readers -> beamtalk_compiler:find_field_readers_in_source(Source, IVarBin);
            writers -> beamtalk_compiler:find_field_writers_in_source(Source, IVarBin)
        end,
    case Result of
        {ok, Lines} ->
            Lines;
        {error, Diagnostics} ->
            %% Degrade to [] on a per-method basis (same contract as
            %% findSendersIn/2): a transient port failure on one method's
            %% source must not abort the whole fieldReadersOf:/fieldWritersOf:
            %% walk. The log gives systemic-failure visibility.
            log_compiler_diagnostics(Diagnostics, Selector),
            []
    end.

%% A name argument that is an atom, a bare binary or a tagged `String`, as a
%% binary; anything else raises the `type_error` for `Selector` with `Message`.
-spec name_arg(term(), atom(), binary()) -> binary().
name_arg(Name, _Selector, _Message) when is_atom(Name) ->
    beamtalk_text:to_binary(Name);
name_arg(Name, Selector, Message) ->
    beamtalk_text:unwrap_or_raise_message(Name, 'MethodSourceScan', Selector, Message).

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

-doc """
Log compiler-port diagnostics at the appropriate OTP logger level.

Called when `beamtalk_compiler' returns `{error, Diagnostics}' from a source-
analysis call (find_senders_in_source, find_references_to_in_source, etc.).

Uses `?LOG_ERROR' if the diagnostics indicate port unavailability (messages
containing "not available" or "timed out"), `?LOG_WARNING' otherwise (e.g. a
parse failure on a specific method's source).

Includes `domain => [beamtalk, stdlib]' metadata on every log call per project
convention (AGENTS.md).
""".
-spec log_compiler_diagnostics([map()], atom()) -> ok.
log_compiler_diagnostics(Diagnostics, Selector) ->
    IsPortUnavailable = lists:any(
        fun(D) ->
            Msg = maps:get(message, D, <<>>),
            %% Lowercase before matching so capitalised variants (e.g. "Timed out")
            %% are still classified as port-unavailability (error, not warning).
            %% BT-4173: decoded diagnostics may carry tagged Strings.
            MsgLc =
                case Msg of
                    {beamtalk_string, MsgBin} -> string:lowercase(MsgBin);
                    RawBin when is_binary(RawBin) -> string:lowercase(RawBin);
                    _ -> <<>>
                end,
            binary:match(MsgLc, <<"not available">>) =/= nomatch orelse
                binary:match(MsgLc, <<"timed out">>) =/= nomatch
        end,
        Diagnostics
    ),
    %% Include a short summary in the message body itself: in text log mode the
    %% handler template renders only `msg`, so the full `diagnostics` payload in
    %% metadata is invisible there (it only shows up in structured/JSON logs).
    Summary = summarise_diagnostics(Diagnostics),
    Meta = #{selector => Selector, diagnostics => Diagnostics},
    case IsPortUnavailable of
        true ->
            ?LOG_ERROR(
                "Compiler port unavailable in ~p: ~ts — returning [] (per-method fault-tolerance preserved)",
                [Selector, Summary],
                Meta#{domain => [beamtalk, stdlib]}
            );
        false ->
            ?LOG_WARNING(
                "Compiler port returned diagnostics in ~p: ~ts — returning [] (per-method fault-tolerance preserved)",
                [Selector, Summary],
                Meta#{domain => [beamtalk, stdlib]}
            )
    end.

-doc "Build a short human-readable summary of compiler diagnostics for a log message body.".
-spec summarise_diagnostics([map()]) -> binary().
summarise_diagnostics([]) ->
    <<"(no diagnostics)">>;
summarise_diagnostics([First | Rest]) ->
    MsgBin = diagnostic_message(First),
    case Rest of
        [] -> MsgBin;
        _ -> iolist_to_binary([MsgBin, " (+", integer_to_binary(length(Rest)), " more)"])
    end.

-doc "Extract a diagnostic's `message` as a binary, falling back to a printed term.".
-spec diagnostic_message(map()) -> binary().
diagnostic_message(D) ->
    case maps:get(message, D, <<"(no message)">>) of
        Msg when is_binary(Msg) -> Msg;
        Other -> beamtalk_error:chars_to_binary(io_lib:format("~tp", [Other]))
    end.
