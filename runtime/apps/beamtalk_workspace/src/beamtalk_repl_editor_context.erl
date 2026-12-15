%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_editor_context).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Text-level editor-context analysis for the REPL read surface (complete, hover,
go-to-definition): the hand-written scanners that recover a receiver, a
completion prefix, a keyword send or a unary/binary send chain from the line
(or buffer) an editor sends up.

Everything here is a pure function of the input text, plus the class registry's
declared method return types for the chain walkers. There is no session or
binding state and no op handling: `beamtalk_repl_ops_dev` classifies the
receivers these scanners find against the session's bindings and live classes,
and shapes the op responses.

Contents:

  * `parse_receiver_and_prefix/1` — completion receiver and prefix of a line
    (including pipeline `|>` stages, ADR 0145)
  * `keyword_send_at/3` — the keyword send whose keyword ends at a hovered
    offset (hover and the `nav-query` `keyword_selector` kind)
  * `tokenise_send_chain/1`, `tokenise_binary_chain/1` — unary and mixed
    unary/binary send chains
  * `receiver_literal_class/1` — the class a literal receiver token completes
    against (`42` → `Integer`, `"hi"` → `String`)
  * `walk_chain/2`, `walk_chain_class/2`, `walk_mixed_chain/2`,
    `walk_mixed_chain_class/2` — follow a chain's declared return types
  * `is_identifier_char/1` — the completion word-boundary rule
  * `skip_string_literal/1`, `skip_character_literal/1`, `skip_line_comment/1`,
    `skip_block_comment_opener/1` — lexeme skippers for the hover scanner

These deliberately live beside, not on top of, the Rust compiler's lexer: the
live REPL resolves against the running image, not an AST
(`docs/development/surface-parity.md`, `complete` and `hover`). The word
boundary rule, the lexeme skippers, the send-chain tokenisers and receiver-literal
classification are each pinned to the Rust lexer by a shared corpus (see
`test/fixtures/`).

Extracted from beamtalk_repl_ops_dev (BT-4706).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([
    parse_receiver_and_prefix/1,
    keyword_send_at/3,
    tokenise_send_chain/1,
    tokenise_binary_chain/1,
    receiver_literal_class/1,
    walk_chain/2,
    walk_chain_class/2,
    walk_mixed_chain/2,
    walk_mixed_chain_class/2,
    skip_string_literal/1,
    skip_string_literal/2,
    string_mode/1,
    skip_character_literal/1,
    skip_line_comment/1,
    skip_block_comment_opener/1,
    is_definition_header/1
]).

%% Export internals for white-box testing.
-ifdef(TEST).
-export([
    %% White-box test of the completion word-boundary rule against
    %% the shared Rust/Erlang conformance corpus.
    is_identifier_char/1
]).
-endif.

-export_type([chain_hop/0]).

%% Most bytes of editor context (before + code + suffix) the hover keyword-send
%% scanner reads; the client sends a few lines either side of the hovered one.
-define(HOVER_MAX_SCAN_BYTES, 16384).

-doc """
Recover the keyword send whose keyword part ends exactly at the end of `Code`.

`Before` is the buffer text before `Code`'s line (empty, or ending in a
newline), `Code` the line up to and including the hovered token, and `Suffix`
the rest of the buffer after it. Returns:

  * `not_keyword`               — the hovered token is not a keyword part
                                  (the caller takes the unary/class path)
  * `{ok, Receiver, Selector}`  — the send's single-token receiver and its full
                                  keyword selector
  * `none`                      — a keyword-looking token was hovered but no
                                  send resolves: an expression receiver, a
                                  cascade continuation, a keyword inside a string
                                  or comment, or text we do not scan
                                  (interpolated string, oversized context)

The text is scanned into tokens (strings, character literals and comments are
skipped atomically by the lexeme skippers below). A newline is a
statement boundary unless the next line starts with a keyword part — the
language's own rule for splitting a send across lines. From the hovered keyword
we walk outward over its bracket level until a statement boundary (newline,
`.`, `;`, `^`, `:=`, a block's `|`) or the enclosing bracket; the keywords at
that level, in order, form the selector, and the tokens before the first one
are the receiver. Arguments may be any expression — keywords nested inside
brackets belong to inner sends and are skipped.

Examples (`Before` = `<<>>`):
  <<"Fetcher fetch:">>, <<" \"u\" options: #()">>
      → {ok, <<"Fetcher">>, <<"fetch:options:">>}
  <<"Fetcher fetch: \"u\" options:">>, <<" #()">>
      → {ok, <<"Fetcher">>, <<"fetch:options:">>}
  <<"x := (d at:">>, <<" 1 put: 2) size">>
      → {ok, <<"d">>, <<"at:put:">>}
  <<"Integer max">>, <<>>    → not_keyword
""".
-spec keyword_send_at(binary(), binary(), binary()) ->
    {ok, binary(), binary()} | none | not_keyword.
keyword_send_at(Before, Code, Suffix) when
    byte_size(Before) + byte_size(Code) + byte_size(Suffix) > ?HOVER_MAX_SCAN_BYTES
->
    %% Hover fires whenever the pointer rests, so bound the scan rather than
    %% stall on a huge pasted buffer.
    keyword_fallback(Code);
keyword_send_at(Before, Code, Suffix) ->
    Text = binary_to_list(<<Before/binary, Code/binary, Suffix/binary>>),
    HoverEnd = byte_size(Before) + byte_size(Code),
    Total = length(Text),
    case hover_tokens(Text, Total, {Total, string_mode(Text)}, []) of
        unsupported ->
            %% An interpolated string makes the text unscannable here.
            keyword_fallback(Code);
        {ok, Tokens} ->
            {Left, Right} = lists:splitwith(
                fun({_Kind, _Text, End}) -> End =< HoverEnd end,
                hover_resolve_newlines(Tokens)
            ),
            case lists:reverse(Left) of
                [{keyword, _, HoverEnd} = Hovered | LeftRev] ->
                    Segment =
                        hover_walk_left(LeftRev, 0, []) ++
                            [{0, Hovered}] ++
                            hover_walk_right(Right, 0),
                    keyword_send_of(Segment);
                _ ->
                    %% Not a keyword token. A `…:` hovered inside a string or
                    %% comment must not fall back to a one-keyword lookup.
                    keyword_fallback(Code)
            end
    end.

%% No keyword send to resolve: a hovered `…:` (the client only sends one for a
%% keyword part) shows nothing (`none`); any other token keeps the unary/class
%% path, which does not need the scan.
-spec keyword_fallback(binary()) -> none | not_keyword.
keyword_fallback(Code) ->
    case binary:longest_common_suffix([Code, <<":">>]) of
        1 -> none;
        0 -> not_keyword
    end.

-spec keyword_send_of([{non_neg_integer(), hover_token()}]) ->
    {ok, binary(), binary()} | none.
keyword_send_of(Segment) ->
    IsTopKeyword = fun
        ({0, {keyword, _, _}}) -> true;
        (_) -> false
    end,
    Keywords = [Text || {0, {keyword, Text, _}} <- Segment],
    case lists:takewhile(fun(T) -> not IsTopKeyword(T) end, Segment) of
        [{0, {word, Receiver, _}}] ->
            {ok, Receiver, iolist_to_binary(Keywords)};
        _ ->
            none
    end.

%% A scanned token: kind, source text, and end offset (bytes) in the text.
-type hover_token() :: {
    keyword | word | param | open | close | sep | newline | other, binary(), non_neg_integer()
}.

%% A newline ends the statement unless the next line starts with a keyword
%% part, which continues the send above (docs/beamtalk-language-features.md
%% § Splitting a Message Send Across Lines).
-spec hover_resolve_newlines([hover_token()]) -> [hover_token()].
hover_resolve_newlines([{newline, _, _} | [{newline, _, _} | _] = Rest]) ->
    hover_resolve_newlines(Rest);
hover_resolve_newlines([{newline, _, _} | [{keyword, _, _} | _] = Rest]) ->
    hover_resolve_newlines(Rest);
hover_resolve_newlines([{newline, Text, End} | Rest]) ->
    [{sep, Text, End} | hover_resolve_newlines(Rest)];
hover_resolve_newlines([T | Rest]) ->
    [T | hover_resolve_newlines(Rest)];
hover_resolve_newlines([]) ->
    [].

%% Walk left from the hovered keyword (tokens nearest-first), tagging each with
%% its bracket depth relative to the hovered keyword; stop at the enclosing open
%% bracket or a depth-0 statement boundary. Returns tokens in source order.
-spec hover_walk_left([hover_token()], non_neg_integer(), list()) ->
    [{non_neg_integer(), hover_token()}].
hover_walk_left([], _Depth, Acc) ->
    Acc;
hover_walk_left([{close, _, _} = T | Rest], Depth, Acc) ->
    hover_walk_left(Rest, Depth + 1, [{Depth, T} | Acc]);
hover_walk_left([{open, _, _} | _], 0, Acc) ->
    Acc;
hover_walk_left([{open, _, _} = T | Rest], Depth, Acc) ->
    hover_walk_left(Rest, Depth - 1, [{Depth - 1, T} | Acc]);
hover_walk_left([{sep, _, _} | _], 0, Acc) ->
    Acc;
hover_walk_left([T | Rest], Depth, Acc) ->
    hover_walk_left(Rest, Depth, [{Depth, T} | Acc]).

%% Mirror of `hover_walk_left/3` rightwards: stop at the enclosing close
%% bracket or a depth-0 statement boundary.
-spec hover_walk_right([hover_token()], non_neg_integer()) ->
    [{non_neg_integer(), hover_token()}].
hover_walk_right([], _Depth) ->
    [];
hover_walk_right([{open, _, _} = T | Rest], Depth) ->
    [{Depth, T} | hover_walk_right(Rest, Depth + 1)];
hover_walk_right([{close, _, _} | _], 0) ->
    [];
hover_walk_right([{close, _, _} = T | Rest], Depth) ->
    [{Depth - 1, T} | hover_walk_right(Rest, Depth - 1)];
hover_walk_right([{sep, _, _} | _], 0) ->
    [];
hover_walk_right([T | Rest], Depth) ->
    [{Depth, T} | hover_walk_right(Rest, Depth)].

%% The whole text's length and its string header mode (see `hover_tokens/4`).
-type hover_ctx() :: {non_neg_integer(), header_mode()}.

%% Scan text (a byte list) into hover tokens. `Len` is the length of the
%% remaining text; `Ctx` holds the length of the whole, so a token ending with
%% `Len'` bytes left ends at offset `Total - Len'`, and the one header mode
%% every string in the text is read in (`string_mode/1`, BT-5726). Returns
%% `unsupported` when an interpolated string makes the text unscannable.
-spec hover_tokens(string(), non_neg_integer(), hover_ctx(), [hover_token()]) ->
    {ok, [hover_token()]} | unsupported.
hover_tokens([], _Len, _Ctx, Acc) ->
    {ok, lists:reverse(Acc)};
hover_tokens([$\n | _] = Cs, Len, Ctx, Acc) ->
    hover_push(newline, Cs, 1, Len, Ctx, Acc);
hover_tokens([C | Rest], Len, Ctx, Acc) when C =:= $\s; C =:= $\t; C =:= $\r ->
    hover_tokens(Rest, Len - 1, Ctx, Acc);
hover_tokens([$/, $/ | _] = Cs, _Len, Ctx, Acc) ->
    hover_skip(skip_line_comment(Cs), Ctx, Acc);
hover_tokens([$/, $* | _] = Cs, _Len, Ctx, Acc) ->
    hover_skip(skip_block_comment_opener(Cs), Ctx, Acc);
hover_tokens([$" | _] = Cs, Len, Ctx, Acc) ->
    {_Total, Mode} = Ctx,
    case skip_string_literal(Cs, Mode) of
        {ok, Rest} -> hover_push(word, Cs, Len - length(Rest), Len, Ctx, Acc);
        unsupported -> unsupported
    end;
hover_tokens([$$ | _] = Cs, Len, Ctx, Acc) ->
    Rest = skip_character_literal(Cs),
    hover_push(word, Cs, Len - length(Rest), Len, Ctx, Acc);
hover_tokens([$#, C | _] = Cs, Len, Ctx, Acc) when C =:= $(; C =:= $[; C =:= ${ ->
    hover_push(open, Cs, 2, Len, Ctx, Acc);
hover_tokens([$#, $' | Rest] = Cs, Len, Ctx, Acc) ->
    %% Quoted symbol `#'…'` (no escapes inside symbol literals).
    {Body, Close} = lists:splitwith(fun(C) -> C =/= $' end, Rest),
    hover_push(word, Cs, 2 + length(Body) + min(length(Close), 1), Len, Ctx, Acc);
hover_tokens([$# | Rest] = Cs, Len, Ctx, Acc) ->
    %% Symbol literal `#foo` / `#at:put:` — colons included, so a symbol's
    %% keywords are never mistaken for a send's.
    {Sym, _} = lists:splitwith(fun is_identifier_char/1, Rest),
    hover_push(word, Cs, 1 + length(Sym), Len, Ctx, Acc);
hover_tokens([C | _] = Cs, Len, Ctx, Acc) when C =:= $(; C =:= $[; C =:= ${ ->
    hover_push(open, Cs, 1, Len, Ctx, Acc);
hover_tokens([C | _] = Cs, Len, Ctx, Acc) when C =:= $); C =:= $]; C =:= $} ->
    hover_push(close, Cs, 1, Len, Ctx, Acc);
hover_tokens([$:, $= | _] = Cs, Len, Ctx, Acc) ->
    hover_push(sep, Cs, 2, Len, Ctx, Acc);
hover_tokens([$:, $: | _] = Cs, Len, Ctx, Acc) ->
    hover_push(other, Cs, 2, Len, Ctx, Acc);
hover_tokens([$:, C | Rest] = Cs, Len, Ctx, Acc) when
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse C =:= $_
->
    %% Block parameter `:x`.
    {Name, _} = lists:splitwith(fun is_name_char/1, Rest),
    hover_push(param, Cs, 2 + length(Name), Len, Ctx, Acc);
hover_tokens([$., C | _] = Cs, Len, Ctx, Acc) when
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse C =:= $_
->
    %% `self.count` field access, not a statement-ending `.`.
    hover_push(other, Cs, 1, Len, Ctx, Acc);
hover_tokens([$| | _] = Cs, Len, Ctx, [{param, _, _} | _] = Acc) ->
    %% The `|` closing a block's parameters (`[:x | …]`). Elsewhere `|` is
    %% the binary `or` and stays inside the expression.
    hover_push(sep, Cs, 1, Len, Ctx, Acc);
hover_tokens([C | _] = Cs, Len, Ctx, Acc) when C =:= $.; C =:= $;; C =:= $^ ->
    hover_push(sep, Cs, 1, Len, Ctx, Acc);
hover_tokens([C | Rest] = Cs, Len, Ctx, Acc) when C >= $0, C =< $9 ->
    hover_push(word, Cs, Len - length(hover_skip_number(Rest)), Len, Ctx, Acc);
hover_tokens([C | Rest] = Cs, Len, Ctx, Acc) when
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse C =:= $_
->
    {Name, After} = lists:splitwith(fun is_name_char/1, Rest),
    NameLen = 1 + length(Name),
    case After of
        [$:, N | _] when N =:= $:; N =:= $= ->
            hover_push(word, Cs, NameLen, Len, Ctx, Acc);
        [$: | _] ->
            hover_push(keyword, Cs, NameLen + 1, Len, Ctx, Acc);
        _ ->
            hover_push(word, Cs, NameLen, Len, Ctx, Acc)
    end;
hover_tokens([_ | _] = Cs, Len, Ctx, Acc) ->
    %% A binary-operator run is one token, `//` or `/*` inside it included
    %% (`lex_binary_selector`): only a run's start can open a comment, and the
    %% `//` / `/*` clauses above take that first (BT-6286). Any other byte is
    %% one `other` token. Only keyword/word/bracket/boundary tokens drive send
    %% recovery, so finer splitting is unnecessary.
    TokLen = max(1, operator_run_length(Cs)),
    hover_push(other, Cs, TokLen, Len, Ctx, Acc).

%% Length of the binary-selector run at the head of `Cs`, 0 if it does not
%% start one. `-` before a digit starts a negative number, not a run
%% (`lex_binary_selector`).
-spec operator_run_length(string()) -> non_neg_integer().
operator_run_length([$-, D | _]) when D >= $0, D =< $9 ->
    0;
operator_run_length(Cs) ->
    length(lists:takewhile(fun beamtalk_runtime_api:is_binary_selector_char/1, Cs)).

%% Emit the `TokLen`-byte token at the head of `Cs` and continue after it.
-spec hover_push(
    atom(), string(), pos_integer(), non_neg_integer(), hover_ctx(), [hover_token()]
) ->
    {ok, [hover_token()]} | unsupported.
hover_push(Kind, Cs, TokLen, Len, {Total, _Mode} = Ctx, Acc) ->
    {TokChars, Rest} = lists:split(TokLen, Cs),
    RestLen = Len - TokLen,
    hover_tokens(Rest, RestLen, Ctx, [
        {Kind, list_to_binary(TokChars), Total - RestLen} | Acc
    ]).

%% Continue after a skipped comment (no token emitted).
-spec hover_skip(string(), hover_ctx(), [hover_token()]) ->
    {ok, [hover_token()]} | unsupported.
hover_skip(Rest, Ctx, Acc) ->
    hover_tokens(Rest, length(Rest), Ctx, Acc).

%% Number literal tail: digits/letters/`_` (radix `16rFF`, exponents) and a `.`
%% only when a digit follows (`3.14`, not the statement-ending `3.`).
-spec hover_skip_number(string()) -> string().
hover_skip_number([$., D | Rest]) when D >= $0, D =< $9 ->
    hover_skip_number(Rest);
hover_skip_number([C | Rest]) when
    (C >= $0 andalso C =< $9) orelse (C >= $a andalso C =< $z) orelse
        (C >= $A andalso C =< $Z) orelse C =:= $_
->
    hover_skip_number(Rest);
hover_skip_number(Rest) ->
    Rest.

%% An identifier character other than `:` (see `is_identifier_char/1`).
-spec is_name_char(char()) -> boolean().
is_name_char($:) -> false;
is_name_char(C) -> is_identifier_char(C).

-doc """
Parse the line up to the cursor into a receiver and prefix.

Returns:
  {undefined, Prefix}                — no receiver (bare prefix, e.g. <<"s">>)
  {ReceiverToken, Prefix}            — single-token receiver (e.g. <<"Integer">>, <<"42">>)
  {expression, ReceiverExpr, Prefix} — multi-token receiver expression (e.g. <<"\"hello\" size">>)

Examples:
  <<"Integer s">>       → {<<"Integer">>, <<"s">>}
  <<"Integer ">>        → {<<"Integer">>, <<>>}
  <<"42 s">>            → {<<"42">>, <<"s">>}
  <<"\"hello\" size c">>→ {expression, <<"\"hello\" size">>, <<"c">>}
  <<"s">>               → {undefined, <<"s">>}
  <<>>                  → {undefined, <<>>}
  <<"\"hi\" size |> ab">> → {expression, <<"\"hi\" size">>, <<"ab">>}

After a pipeline `|>` (ADR 0145) the receiver is the value before the last
`|>`, so `x m1 |> pre` completes `pre` against `x m1`, as the LSP does
(`pipeline_receiver_end` in `completion_provider.rs`). Both are pinned to the
shared corpus `test/fixtures/completion_pipeline_receiver_corpus.json`.
""".
-spec parse_receiver_and_prefix(binary()) ->
    {binary() | undefined, binary()} | {expression, binary(), binary()}.
parse_receiver_and_prefix(<<>>) ->
    {undefined, <<>>};
parse_receiver_and_prefix(Line) when is_binary(Line) ->
    Str = binary_to_list(Line),
    RevStr = lists:reverse(Str),
    %% Extract trailing identifier characters (the completion prefix)
    {PrefixCharsRev, Rest} = lists:splitwith(fun is_identifier_char/1, RevStr),
    Prefix = list_to_binary(lists:reverse(PrefixCharsRev)),
    %% Skip whitespace before the prefix
    {SpaceChars, ReceiverPartRev} = lists:splitwith(
        fun(C) -> C =:= $\s orelse C =:= $\t end, Rest
    ),
    case {ReceiverPartRev, SpaceChars} of
        {[$>, $| | BeforePipeRev], _} ->
            %% `value |> prefix`: completing a pipeline stage (ADR 0145).
            pipeline_stage_receiver(BeforePipeRev, Prefix);
        {_, []} ->
            %% No space before prefix — single token, no receiver
            {undefined, Prefix};
        _ ->
            %% Extract the token immediately before the space (the receiver)
            {ReceiverCharsRev, Tail} = lists:splitwith(
                fun(C) -> C =/= $\s andalso C =/= $\t end, ReceiverPartRev
            ),
            case ReceiverCharsRev of
                [] ->
                    {undefined, Prefix};
                _ ->
                    ReceiverToken = list_to_binary(lists:reverse(ReceiverCharsRev)),
                    %% Check if Tail contains non-whitespace — only then is it multi-token.
                    %% Leading indentation (e.g. "  Integer s") must not trigger the
                    %% expression path; Tail would be all-whitespace in that case.
                    case
                        lists:any(
                            fun(C) -> C =/= $\s andalso C =/= $\t end, Tail
                        )
                    of
                        false ->
                            %% Single-token receiver (possibly with leading whitespace)
                            {ReceiverToken, Prefix};
                        true ->
                            %% Multi-token receiver expression
                            ReceiverExpr = list_to_binary(lists:reverse(ReceiverPartRev)),
                            {expression, ReceiverExpr, Prefix}
                    end
            end
    end.

-doc """
The receiver and prefix when completing a pipeline stage: `Prefix` follows
the last `|>`, and `BeforePipeRev` is the reversed text before that `|>`.
The receiver is whatever `parse_receiver_and_prefix/1` finds at the end of
that text, as if the cursor sat after it.
""".
-spec pipeline_stage_receiver(string(), binary()) ->
    {binary() | undefined, binary()} | {expression, binary(), binary()}.
pipeline_stage_receiver(BeforePipeRev, Prefix) ->
    case parse_receiver_and_prefix(list_to_binary(lists:reverse(BeforePipeRev, " "))) of
        {expression, ReceiverExpr, <<>>} -> {expression, ReceiverExpr, Prefix};
        {Receiver, <<>>} -> {Receiver, Prefix}
    end.

-spec is_identifier_char(char()) -> boolean().
is_identifier_char(C) ->
    (C >= $a andalso C =< $z) orelse
        (C >= $A andalso C =< $Z) orelse
        (C >= $0 andalso C =< $9) orelse
        C =:= $_ orelse
        %% Colons are identifier chars so keyword selectors like `ifTrue:` and
        %% `ifTrue:ifFalse:` complete as a unit.  The rule is the Rust
        %% `completion_word_start` in
        %% crates/beamtalk-core/src/source_analysis/mod.rs; the shared corpus
        %% test/fixtures/completion_word_boundary_corpus.json pins both.
        C =:= $: orelse
        %% @ is an identifier char so `json@Parser` is treated as a
        %% single token for completions and receiver parsing.
        C =:= $@.

%%% Chain tokenisers

-doc """
Parse a binary expression into a receiver token and a list of unary selectors.

Accepts only simple unary send chains: whitespace-separated tokens where the first
is a receiver (literal, class name, or variable) and the rest are unary selectors.
Returns `error` for keyword sends mid-chain, parenthesised subexpressions, or `>>`.

Examples:
  <<"\"hello\" size">>    → {ok, <<"\"hello\"">>, [size]}
  <<"counter getValue">>  → {ok, <<"counter">>, [getValue]}
  <<"\"hello\" size abs">>→ {ok, <<"\"hello\"">>, [size, abs]}
  <<"\"hello\" |> size abs">> → {ok, <<"\"hello\"">>, [size, abs]}
  <<"inject: 0 into:">>   → error  (keyword send)
  <<"(myList size)">>     → error  (paren)
""".
-spec tokenise_send_chain(binary()) -> {ok, binary(), [atom()]} | error.
tokenise_send_chain(<<>>) ->
    error;
tokenise_send_chain(Expr) when is_binary(Expr) ->
    Parts = chain_tokens(Expr),
    case Parts of
        [] ->
            error;
        [_] ->
            %% Single token — no sends, nothing to chain-walk
            error;
        [ReceiverToken | Selectors] ->
            case validate_chain_tokens(ReceiverToken, Selectors) of
                ok ->
                    %% Use binary_to_existing_atom to avoid atom table exhaustion from
                    %% user input.  Valid selectors are already loaded as method atoms;
                    %% unknown selectors mean the chain will break anyway.
                    case existing_atoms(Selectors) of
                        {ok, SelectorAtoms} -> {ok, ReceiverToken, SelectorAtoms};
                        error -> error
                    end;
                error ->
                    error
            end
    end.

%% All-or-nothing existing-atom conversion: `error` if any name has no atom.
-spec existing_atoms([binary()]) -> {ok, [atom()]} | error.
existing_atoms(Names) ->
    existing_atoms(Names, []).

-spec existing_atoms([binary()], [atom()]) -> {ok, [atom()]} | error.
existing_atoms([], Acc) ->
    {ok, lists:reverse(Acc)};
existing_atoms([Name | Rest], Acc) ->
    case beamtalk_text:to_existing_atom(Name) of
        {ok, Atom} -> existing_atoms(Rest, [Atom | Acc]);
        error -> error
    end.

-doc """
Split a receiver expression into whitespace-separated tokens for the chain
tokenisers, dropping each pipeline `|>` token: in a chain of unary and binary
sends walked left to right, `a m1 |> m2` is the same chain as `a m1 m2`
(ADR 0145).
""".
-spec chain_tokens(binary()) -> [binary()].
chain_tokens(Expr) ->
    [
        list_to_binary(T)
     || T <- string:tokens(binary_to_list(Expr), " \t"),
        T =/= "|>"
    ].

-spec validate_chain_tokens(binary(), [binary()]) -> ok | error.
validate_chain_tokens(ReceiverToken, Selectors) ->
    AllTokens = [ReceiverToken | Selectors],
    HasInvalid = lists:any(
        fun(T) ->
            binary:match(T, <<"(">>) =/= nomatch orelse
                binary:match(T, <<")">>) =/= nomatch orelse
                binary:match(T, <<">>">>) =/= nomatch
        end,
        AllTokens
    ),
    case HasInvalid of
        true ->
            error;
        false ->
            case lists:all(fun is_valid_unary_selector/1, Selectors) of
                true -> ok;
                false -> error
            end
    end.

-doc """
A valid unary selector starts with a letter or underscore and contains no colon.
""".
-spec is_valid_unary_selector(binary()) -> boolean().
is_valid_unary_selector(<<>>) ->
    false;
is_valid_unary_selector(<<H, _/binary>> = Sel) when
    (H >= $a andalso H =< $z) orelse (H >= $A andalso H =< $Z) orelse H =:= $_
->
    binary:match(Sel, <<":">>) =:= nomatch;
is_valid_unary_selector(_) ->
    false.

-doc """
Returns true if the first character of a token is a binary selector character.

Binary selector characters: + - * / < > = ~ % & ? , \
These are the same characters recognised by the Beamtalk lexer.
""".
-spec is_binary_selector_token(binary()) -> boolean().
is_binary_selector_token(<<$-, D, _/binary>>) when D >= $0, D =< $9 ->
    %% `-5` is one Integer token in the Rust lexer, never a binary selector.
    false;
is_binary_selector_token(<<H, _/binary>>) ->
    lists:member(H, "+-*/<>=~%&?,\\");
is_binary_selector_token(<<>>) ->
    false.

-doc """
Returns true if the token contains characters that make it un-parseable
as part of a simple chain (parentheses or the `>>` method-reference operator).
""".
-spec has_invalid_chain_chars(binary()) -> boolean().
has_invalid_chain_chars(T) ->
    binary:match(T, <<"(">>) =/= nomatch orelse
        binary:match(T, <<")">>) =/= nomatch orelse
        binary:match(T, <<">>">>) =/= nomatch.

-doc """
Parse a whitespace-separated expression into a receiver token and a list
of mixed unary/binary hops.

Extends `tokenise_send_chain/1` to handle binary message sends mid-chain:
each binary operator token consumes the following token as its argument.
Binary hops are tagged `{binary, Selector}` and unary hops `{unary, Selector}`.

Returns `error` for:
- Empty or single-token expressions (no chain to walk)
- Tokens containing parentheses or `>>` (complex sub-expressions)
- Binary operators with no following argument token
- Keyword sends (tokens containing `:`)

Examples:
  <<"counter value + 1">>  → {ok, <<"counter">>, [{unary, value}, {binary, '+'}]}
  <<"\"foo\" , \"bar\"">>  → {ok, <<"\"foo\"">>, [{binary, ','}]}
  <<"myList size + offset">>→ {ok, <<"myList">>, [{unary, size}, {binary, '+'}]}
  <<"x + 1 * 2">>          → {ok, <<"x">>, [{binary, '+'}, {binary, '*'}]}
""".
-type chain_hop() :: {unary, atom()} | {binary, atom()}.
-spec tokenise_binary_chain(binary()) -> {ok, binary(), [chain_hop()]} | error.
tokenise_binary_chain(<<>>) ->
    error;
tokenise_binary_chain(Expr) when is_binary(Expr) ->
    Parts = chain_tokens(Expr),
    case Parts of
        [] ->
            error;
        [_] ->
            %% Single token — no sends to walk
            error;
        [ReceiverToken | HopTokens] ->
            case has_invalid_chain_chars(ReceiverToken) of
                true ->
                    error;
                false ->
                    case parse_binary_hops(HopTokens) of
                        error -> error;
                        {ok, []} -> error;
                        {ok, Hops} -> {ok, ReceiverToken, Hops}
                    end
            end
    end.

-spec parse_binary_hops([binary()]) -> {ok, [chain_hop()]} | error.
parse_binary_hops([]) ->
    {ok, []};
parse_binary_hops([Token | Rest]) ->
    case has_invalid_chain_chars(Token) of
        true ->
            error;
        false ->
            case is_binary_selector_token(Token) of
                true ->
                    %% Binary op: consume the following token as the argument
                    case Rest of
                        [] ->
                            %% Binary operator with no argument — malformed
                            error;
                        [ArgToken | Rest2] ->
                            case
                                has_invalid_chain_chars(ArgToken) orelse
                                    binary:match(ArgToken, <<":">>) =/= nomatch
                            of
                                true ->
                                    error;
                                false ->
                                    case beamtalk_text:to_existing_atom(Token) of
                                        {ok, Sel} ->
                                            case parse_binary_hops(Rest2) of
                                                {ok, MoreHops} -> {ok, [{binary, Sel} | MoreHops]};
                                                error -> error
                                            end;
                                        error ->
                                            error
                                    end
                            end
                    end;
                false ->
                    %% Must be a valid unary selector (no colon, starts with letter/_)
                    case is_valid_unary_selector(Token) of
                        true ->
                            case beamtalk_text:to_existing_atom(Token) of
                                {ok, Sel} ->
                                    case parse_binary_hops(Rest) of
                                        {ok, MoreHops} -> {ok, [{unary, Sel} | MoreHops]};
                                        error -> error
                                    end;
                                error ->
                                    error
                            end;
                        false ->
                            %% Keyword send or other unrecognised token
                            error
                    end
            end
    end.

-doc """
The class a literal receiver token completes against, or `undefined`.

A token is an `Integer` when it is one Integer token of the Rust lexer
(`lex_number` / `lex_number_from`): digits, optionally `r` and
alphanumerics (radix `16rFF`, `2r1010`), optionally after a `-` directly
followed by the digits (`-5`, `-16rFF`, BT-5182). The sign is part of the
token whatever precedes it, which is why only a `-` glued to its digit counts
here: `a - 5 ab` ends in the token `5`, a binary send, and `a -5 ab` in the
literal `-5`. Floats and exponent forms (`3.14`, `-1.5`, `1e10`, `1e-3`) are
not classified. A token that starts with `"` is a
`String`; anything else is not a literal this rule classifies. Narrower than
the Rust lexer where completion runs on half-typed lines, and pinned to it by
the shared corpora `test/fixtures/completion_receiver_literal_corpus.json`
and `test/fixtures/completion_negative_literal_context_corpus.json`, whose
`divergence` notes record every case where the two differ on purpose.
""".
-spec receiver_literal_class(binary()) -> 'Integer' | 'String' | undefined.
receiver_literal_class(<<$", _/binary>>) ->
    'String';
receiver_literal_class(<<$-, H, _/binary>> = Receiver) when H >= $0, H =< $9 ->
    <<$-, Unsigned/binary>> = Receiver,
    receiver_literal_class(Unsigned);
receiver_literal_class(<<H, _/binary>> = Receiver) when H >= $0, H =< $9 ->
    {_Digits, Rest} = lists:splitwith(fun is_digit/1, binary_to_list(Receiver)),
    case Rest of
        [] -> 'Integer';
        [$r | Radix] -> radix_class(Radix);
        _ -> undefined
    end;
receiver_literal_class(_) ->
    undefined.

-spec radix_class(string()) -> 'Integer' | undefined.
radix_class(Radix) ->
    case lists:all(fun is_ascii_alphanumeric/1, Radix) of
        true -> 'Integer';
        false -> undefined
    end.

-spec is_digit(char()) -> boolean().
is_digit(C) -> C >= $0 andalso C =< $9.

-spec is_ascii_alphanumeric(char()) -> boolean().
is_ascii_alphanumeric(C) ->
    is_digit(C) orelse (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z).

-doc """
Walk an instance-side send chain containing mixed unary and binary hops.

For each `{unary, Sel}` hop: looks up `get_method_return_type(ClassName, Sel)`.
For each `{binary, Sel}` hop: looks up `get_method_return_type(ClassName, Sel)`.
Returns `undefined` (graceful fallback) when any hop lacks a return-type annotation.
""".
-spec walk_mixed_chain(atom(), [chain_hop()]) -> {ok, atom(), instance | class} | undefined.
walk_mixed_chain(ClassName, Hops) ->
    walk_mixed_chain(ClassName, Hops, 0).

-spec walk_mixed_chain(atom(), [chain_hop()], non_neg_integer()) ->
    {ok, atom(), instance | class} | undefined.
walk_mixed_chain(ClassName, [], _Depth) ->
    {ok, ClassName, instance};
walk_mixed_chain(_ClassName, _Hops, Depth) when Depth > ?MAX_HIERARCHY_DEPTH ->
    undefined;
walk_mixed_chain(ClassName, [{unary, class} | Rest], _Depth) ->
    %% `instance class` transitions to the class side.
    walk_mixed_chain_class(ClassName, Rest);
walk_mixed_chain(ClassName, [{_Kind, Sel} | Rest], Depth) ->
    case beamtalk_class_registry:get_method_return_type(ClassName, Sel) of
        {ok, NextClass} when is_atom(NextClass) ->
            walk_mixed_chain(NextClass, Rest, Depth + 1);
        %% ADR 0068: Tagged tuple return types (type_param, generic) cannot be
        %% resolved without caller annotation context — graceful fallback.
        {ok, _TaggedTuple} ->
            undefined;
        {error, not_found} ->
            undefined
    end.

-doc """
Walk a chain starting from the class side with mixed unary/binary hops.

The first hop uses `get_class_method_return_type`; subsequent hops transition to
instance-side via `walk_mixed_chain/3`.
""".
-spec walk_mixed_chain_class(atom(), [chain_hop()]) -> {ok, atom(), instance | class} | undefined.
walk_mixed_chain_class(ClassName, []) ->
    {ok, ClassName, class};
walk_mixed_chain_class(ClassName, [{unary, class} | Rest]) ->
    %% `ClassName class` → metaclass; stay on the class side for completions.
    walk_mixed_chain_class(ClassName, Rest);
walk_mixed_chain_class(ClassName, [{_Kind, Sel} | Rest]) ->
    case beamtalk_class_registry:get_class_method_return_type(ClassName, Sel) of
        {ok, NextClass} when is_atom(NextClass) ->
            walk_mixed_chain(NextClass, Rest, 1);
        %% ADR 0068: Tagged tuple return types — graceful fallback.
        {ok, _TaggedTuple} ->
            undefined;
        {error, not_found} ->
            undefined
    end.

%%% Chain walkers

-doc """
Walk an instance-side send chain, following method return types at each hop.

Returns `{ok, FinalClassName}` when every hop has a known return type,
or `undefined` when any hop breaks (annotation absent or non-Simple).
""".
-spec walk_chain(atom(), [atom()]) -> {ok, atom(), instance | class} | undefined.
walk_chain(ClassName, Selectors) ->
    walk_chain(ClassName, Selectors, 0).

-spec walk_chain(atom(), [atom()], non_neg_integer()) -> {ok, atom(), instance | class} | undefined.
walk_chain(ClassName, [], _Depth) ->
    {ok, ClassName, instance};
walk_chain(_ClassName, _Selectors, Depth) when Depth > ?MAX_HIERARCHY_DEPTH ->
    undefined;
walk_chain(ClassName, [class | Rest], _Depth) ->
    %% `instance class` transitions to the class side — offer class methods.
    walk_chain_class(ClassName, Rest);
walk_chain(ClassName, [Selector | Rest], Depth) ->
    case beamtalk_runtime_api:get_method_return_type(ClassName, Selector) of
        {ok, NextClass} when is_atom(NextClass) ->
            walk_chain(NextClass, Rest, Depth + 1);
        %% ADR 0068: Tagged tuple return types — graceful fallback.
        {ok, _TaggedTuple} ->
            undefined;
        {error, not_found} ->
            undefined
    end.

-doc """
Walk a chain starting from the class side.

The first hop uses `class_method_return_types`; subsequent hops transition to the
instance side via `walk_chain/2`.

Special case: `class` is an instance method on ProtoObject (not annotated with a
return type). When a class object receives `class`, it returns its metaclass, which
has the same class-side methods for completion purposes. We stay on the class side
rather than failing the chain.
""".
-spec walk_chain_class(atom(), [atom()]) -> {ok, atom(), instance | class} | undefined.
walk_chain_class(ClassName, []) ->
    {ok, ClassName, class};
walk_chain_class(ClassName, [class | Rest]) ->
    %% `ClassName class` → metaclass; for completions treat as still on the class side.
    walk_chain_class(ClassName, Rest);
walk_chain_class(ClassName, [Selector | Rest]) ->
    case beamtalk_runtime_api:get_class_method_return_type(ClassName, Selector) of
        {ok, NextClass} when is_atom(NextClass) ->
            walk_chain(NextClass, Rest, 1);
        %% ADR 0068: Tagged tuple return types — graceful fallback.
        {ok, _TaggedTuple} ->
            undefined;
        {error, not_found} ->
            undefined
    end.

%%% Lexeme skippers (conformance-tested against the Rust lexer)

-doc """
Skips one string literal starting at the opening `"`, returning
`{ok, Rest}` with the characters immediately after its closing `"`, or
`unsupported` if the string is malformed beyond what the lexer would accept
(an interpolation or nested string left unterminated).

Mirrors `lex_string/0` (`source_analysis/lexer.rs`): `""` (doubled delimiter)
is a literal `"` inside the string, and `\` escapes whatever character
follows it — including another `\`, a `"`, or a `{` — so that pair is always
consumed together and never independently reopens/closes the string. A
string still open at a line that starts a definition
(`is_definition_header/1`) is read as written only when the whole text
closes every string (`string_mode/1`, BT-5726); otherwise it stops there, and an unterminated plain string ends at the end
of the line it opens on, as the lexer recovers (BT-5182), so the text after
a missing `"` still scans as code.

An unescaped `{` starts a string interpolation, skipped by
`skip_interpolation_body/1`, a mirror of `lex_interpolation_body` (brace
depth, nested strings, comments, character literals, backslash pairs, the
empty `{}` and doubled `{{ … }}` forms). A single BT string token can thus
contain more than two `"` characters.

Conformance-tested against the real Rust lexer via the shared corpus
`runtime/apps/beamtalk_workspace/test/fixtures/
string_and_character_literal_span_corpus.json`, interpolated cases included —
see
`beamtalk_repl_editor_context_tests:string_and_character_literal_span_matches_shared_corpus_test/0`
and `source_analysis::lexer::tests::string_and_character_literal_span_matches_shared_corpus`.
""".
%% `Chars` is the whole text: the header mode is decided from all of it
%% (`string_mode/1`), as the lexer decides it from the whole file.
-spec skip_string_literal(string()) -> {ok, string()} | unsupported.
skip_string_literal(Chars) ->
    skip_string_literal(Chars, string_mode(Chars)).

%% `skip_string_literal/1` for a string in a text whose header mode is `Mode`
%% (`string_mode/1` of the whole text).
-spec skip_string_literal(string(), header_mode()) -> {ok, string()} | unsupported.
skip_string_literal([$" | Rest], Mode) ->
    case skip_string_literal_body(Rest, Mode) of
        unterminated -> {ok, drop_to_line_end(Rest)};
        {unsupported, _} -> unsupported;
        {ok, _} = Done -> Done
    end.

-doc """
The header mode for every string in `Text` (a whole text): `as_written` if
`Text`, read as written, leaves no string open at its end, so no string is
seen to be missing its closing quote and the header recovery would only
misread a valid string; otherwise `headers`. One answer per text, so once the recovery
has shifted the pairing of later quotes no later string reads differently.
Mirrors `Lexer::file_closes_every_string` (`source_analysis/lexer.rs`,
BT-5726): code is scanned skipping line comments, the line of a stray `/*`,
character literals, single-quoted strings and quoted symbols, which can hold
a `"`. The hover scanner passes its window around the pointer, not the whole
file, so near a string that starts or ends outside that window its mode can
differ from the compiler's; hover is best-effort there.
""".
-spec string_mode(string()) -> header_mode().
string_mode(Text) ->
    case code_closes_every_string(Text) of
        true -> as_written;
        false -> headers
    end.

%% How a string reads over a line that starts a definition: `headers` stops
%% there (the recovery for a missing `"`), `as_written` reads on. Mirrors the
%% lexer's `HeaderMode` (`source_analysis/lexer.rs`).
-type header_mode() :: headers | as_written.

%% `true` if a line beginning at `Next` stops a string read in `Mode`.
-spec stops_at_line(string(), header_mode()) -> boolean().
stops_at_line(Next, headers) -> is_definition_header(Next);
stops_at_line(_Next, as_written) -> false.

-spec code_closes_every_string(string()) -> boolean().
code_closes_every_string([]) ->
    true;
code_closes_every_string([$" | Rest]) ->
    case skip_string_literal_body(Rest, as_written) of
        {ok, After} -> code_closes_every_string(After);
        unterminated -> false;
        %% A nested string in an interpolation ran to end of input: the lexer
        %% reports an unescaped `{`, reads that nested `"` as the outer close
        %% and resumes lexing code after it.
        {unsupported, After} -> code_closes_every_string(After)
    end;
code_closes_every_string([$/, $/ | _] = Chars) ->
    code_closes_every_string(skip_line_comment(Chars));
code_closes_every_string([$/, $* | _] = Chars) ->
    code_closes_every_string(skip_block_comment_opener(Chars));
code_closes_every_string([$$ | _] = Chars) ->
    code_closes_every_string(skip_character_literal(Chars));
code_closes_every_string([$#, $' | Rest]) ->
    code_closes_every_string(skip_quoted_symbol(Rest));
code_closes_every_string([$' | Rest]) ->
    code_closes_every_string(skip_single_quoted(Rest));
code_closes_every_string([C | Rest]) ->
    case beamtalk_runtime_api:is_binary_selector_char(C) of
        %% An operator run is one binary selector, `//` or `/*` inside it
        %% included (`lex_binary_selector`); only a run's start can open a
        %% comment, which the clauses above take first.
        true ->
            code_closes_every_string(
                lists:dropwhile(fun beamtalk_runtime_api:is_binary_selector_char/1, Rest)
            );
        false ->
            code_closes_every_string(Rest)
    end.

%% The text after a quoted symbol's closing `'` (`''` is an escaped quote);
%% unclosed, the symbol runs to end of input, as in `lex_symbol_or_hash`.
-spec skip_quoted_symbol(string()) -> string().
skip_quoted_symbol([]) -> [];
skip_quoted_symbol([$', $' | Rest]) -> skip_quoted_symbol(Rest);
skip_quoted_symbol([$' | Rest]) -> Rest;
skip_quoted_symbol([_ | Rest]) -> skip_quoted_symbol(Rest).

%% The text after a single-quoted string's closing `'` (a backslash escapes
%% the next character); unclosed, it runs to end of input, as in
%% `lex_single_quoted_string_error` (ADR 0023).
-spec skip_single_quoted(string()) -> string().
skip_single_quoted([]) -> [];
skip_single_quoted([$' | Rest]) -> Rest;
skip_single_quoted([$\\, _ | Rest]) -> skip_single_quoted(Rest);
skip_single_quoted([_ | Rest]) -> skip_single_quoted(Rest).

-spec skip_string_literal_body(string(), header_mode()) ->
    {ok, string()} | unterminated | {unsupported, string()}.
skip_string_literal_body([], _Mode) ->
    unterminated;
skip_string_literal_body([$\n | Next], Mode) ->
    case stops_at_line(Next, Mode) of
        true -> unterminated;
        false -> skip_string_literal_body(Next, Mode)
    end;
skip_string_literal_body([${ | Rest], Mode) ->
    case skip_interpolation_body(Rest, Mode) of
        {ok, After} -> skip_string_literal_body(After, Mode);
        Stopped -> Stopped
    end;
skip_string_literal_body([$", $" | Rest], Mode) ->
    skip_string_literal_body(Rest, Mode);
skip_string_literal_body([$" | Rest], _Mode) ->
    {ok, Rest};
skip_string_literal_body([$\\, $\n | Next], Mode) ->
    %% A backslash before the line ending (an unknown escape) still leaves
    %% the next line subject to the definition-header check.
    skip_string_literal_body([$\n | Next], Mode);
skip_string_literal_body([$\\, _Escaped | Rest], Mode) ->
    skip_string_literal_body(Rest, Mode);
skip_string_literal_body([$\\], _Mode) ->
    unterminated;
skip_string_literal_body([_ | Rest], Mode) ->
    skip_string_literal_body(Rest, Mode).

%% The characters from the end of the current line on: its `\n`, or the
%% `\r\n` of a CRLF line ending, is not consumed (`advance_to_line_end`).
-spec drop_to_line_end(string()) -> string().
drop_to_line_end([]) -> [];
drop_to_line_end([$\n | _] = Chars) -> Chars;
drop_to_line_end([$\r, $\n | _] = Chars) -> Chars;
drop_to_line_end([_ | Rest]) -> drop_to_line_end(Rest).

-doc """
Whether `Line` (text from column 1 of a line) starts a top-level class or
protocol definition: optional `abstract` / `sealed` / `typed` / `internal`
modifiers, a superclass name (optionally package-qualified, `json@Parser`,
and with type arguments, `Collection(E)`), then `subclass:`; or
`Protocol define:`. An unterminated string stops before
such a line (BT-5182).

Mirrors `is_definition_header` (`source_analysis/lexer.rs`); both run the
shared corpus `test/fixtures/definition_header_corpus.json` — see
`beamtalk_repl_editor_context_tests:definition_header_matches_shared_corpus_test/0`
and `source_analysis::parser::tests::lexer_recovery_tests::definition_header_agrees_with_parser`.
""".
-spec is_definition_header(string()) -> boolean().
is_definition_header(Line) ->
    case header_identifier(Line) of
        {"Protocol", After} -> lists:prefix("define:", skip_blanks(After));
        {Name, After} -> header_after_modifiers(Name, After);
        none -> false
    end.

-spec header_after_modifiers(string(), string()) -> boolean().
header_after_modifiers(Name, After) when
    Name =:= "abstract"; Name =:= "sealed"; Name =:= "typed"; Name =:= "internal"
->
    case header_identifier(skip_blanks(After)) of
        {Next, Rest} -> header_after_modifiers(Next, Rest);
        none -> false
    end;
header_after_modifiers(_Superclass, After) ->
    case header_qualifier(After) of
        {ok, Rest} ->
            case header_type_args(Rest) of
                {ok, Tail} -> lists:prefix("subclass:", skip_blanks(Tail));
                error -> false
            end;
        error ->
            false
    end.

%% Package qualifier: `@Parser` after `json`.
-spec header_qualifier(string()) -> {ok, string()} | error.
header_qualifier([$@ | Rest]) ->
    case header_identifier(Rest) of
        {_, After} -> {ok, After};
        none -> error
    end;
header_qualifier(Rest) ->
    {ok, Rest}.

%% Superclass type arguments: `(E)`, `(K, Seq(V))`, closed on the same line.
-spec header_type_args(string()) -> {ok, string()} | error.
header_type_args([$( | _] = Chars) -> header_parens(Chars, 0);
header_type_args(Chars) -> {ok, Chars}.

-spec header_parens(string(), non_neg_integer()) -> {ok, string()} | error.
header_parens([], _Depth) -> error;
header_parens([$\n | _], _Depth) -> error;
header_parens([$( | Rest], Depth) -> header_parens(Rest, Depth + 1);
header_parens([$) | Rest], 1) -> {ok, Rest};
header_parens([$) | Rest], Depth) -> header_parens(Rest, Depth - 1);
header_parens([_ | Rest], Depth) -> header_parens(Rest, Depth).

-spec header_identifier(string()) -> {string(), string()} | none.
header_identifier([C | _] = Chars) when
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse C =:= $_
->
    lists:splitwith(fun(Ch) -> is_ascii_alphanumeric(Ch) orelse Ch =:= $_ end, Chars);
header_identifier(_) ->
    none.

-spec skip_blanks(string()) -> string().
skip_blanks(Chars) ->
    lists:dropwhile(fun(C) -> C =:= $\s orelse C =:= $\t end, Chars).

%% Mirror of `lex_interpolation_body` (`source_analysis/lexer.rs`): `Chars`
%% starts just after the interpolation's opening `{`; returns the characters
%% after its matching `}`. Like the lexer, an interpolation read in `headers`
%% mode never runs over a definition-header line: reaching one, or end of
%% input, leaves the whole string `unterminated` (BT-5182); `as_written`
%% mode reads on (BT-5726). A nested string that never closes is
%% `{unsupported, Rest}`, `Rest` the text after that nested `"` (the lexer
%% reads it as the outer close, reports an unescaped `{` and resumes there).
-spec skip_interpolation_body(string(), header_mode()) ->
    {ok, string()} | unterminated | {unsupported, string()}.
skip_interpolation_body([${ | _] = Chars, Mode) ->
    %% Doubled `{{`: `skip_doubled_braces` consumes to the matching depth-0
    %% `}` counting only braces (no strings or comments).
    skip_doubled_braces(Chars, 1, Mode);
skip_interpolation_body(Chars, Mode) ->
    case lists:dropwhile(fun(C) -> lists:member(C, " \t\r\n") end, Chars) of
        [$} | Rest] ->
            %% Empty `{}` (whitespace only): the lexer reports an error token
            %% but its extent still ends at this `}`.
            {ok, Rest};
        _ ->
            skip_interpolation_chars(Chars, 1, Mode)
    end.

-spec skip_doubled_braces(string(), non_neg_integer(), header_mode()) ->
    {ok, string()} | unterminated.
skip_doubled_braces(Rest, 0, _Mode) ->
    {ok, Rest};
skip_doubled_braces([], _Depth, _Mode) ->
    unterminated;
skip_doubled_braces([$\n | Next], Depth, Mode) ->
    case stops_at_line(Next, Mode) of
        true -> unterminated;
        false -> skip_doubled_braces(Next, Depth, Mode)
    end;
skip_doubled_braces([${ | Rest], Depth, Mode) ->
    skip_doubled_braces(Rest, Depth + 1, Mode);
skip_doubled_braces([$} | Rest], Depth, Mode) ->
    skip_doubled_braces(Rest, Depth - 1, Mode);
skip_doubled_braces([_ | Rest], Depth, Mode) ->
    skip_doubled_braces(Rest, Depth, Mode).

-spec skip_interpolation_chars(string(), pos_integer(), header_mode()) ->
    {ok, string()} | unterminated | {unsupported, string()}.
skip_interpolation_chars([], _Depth, _Mode) ->
    unterminated;
skip_interpolation_chars([$\n | Next], Depth, Mode) ->
    case stops_at_line(Next, Mode) of
        true -> unterminated;
        false -> skip_interpolation_chars(Next, Depth, Mode)
    end;
skip_interpolation_chars([$" | Rest], Depth, Mode) ->
    case skip_nested_string(Rest, Mode) of
        {ok, After} -> skip_interpolation_chars(After, Depth, Mode);
        %% The lexer reads this `"` as the outer string's close and resumes
        %% after it; the text there is kept for `code_closes_every_string/1`.
        unsupported -> {unsupported, Rest}
    end;
skip_interpolation_chars([${ | Rest], Depth, Mode) ->
    skip_interpolation_chars(Rest, Depth + 1, Mode);
skip_interpolation_chars([$/, $/ | _] = Chars, Depth, Mode) ->
    skip_interpolation_chars(skip_line_comment(Chars), Depth, Mode);
skip_interpolation_chars([$$ | _] = Chars, Depth, Mode) ->
    skip_interpolation_chars(skip_character_literal(Chars), Depth, Mode);
skip_interpolation_chars([$} | Rest], 1, _Mode) ->
    {ok, Rest};
skip_interpolation_chars([$} | Rest], Depth, Mode) ->
    skip_interpolation_chars(Rest, Depth - 1, Mode);
skip_interpolation_chars([$\\, $\n | Next], Depth, Mode) ->
    skip_interpolation_chars([$\n | Next], Depth, Mode);
skip_interpolation_chars([$\\, _ | Rest], Depth, Mode) ->
    skip_interpolation_chars(Rest, Depth, Mode);
skip_interpolation_chars([_ | Rest] = Chars, Depth, Mode) ->
    %% An operator run is one binary selector, `//` inside it included; only a
    %% run's start can open a comment, which the `//` clause above takes first
    %% (BT-6286). A `\` at a run's start keeps its escape meaning above.
    case operator_run_length(Chars) of
        0 -> skip_interpolation_chars(Rest, Depth, Mode);
        N -> skip_interpolation_chars(lists:nthtail(N, Chars), Depth, Mode)
    end.

%% Mirror of `skip_nested_string` (`source_analysis/lexer.rs`): `Chars` starts
%% just after the nested string's opening `"`. EOF or a definition-header
%% line before the closing quote is `unsupported` (the lexer treats that `"`
%% as the outer string's close and reports an error).
-spec skip_nested_string(string(), header_mode()) -> {ok, string()} | unsupported.
skip_nested_string([], _Mode) ->
    unsupported;
skip_nested_string([$\n | Next], Mode) ->
    case stops_at_line(Next, Mode) of
        true -> unsupported;
        false -> skip_nested_string(Next, Mode)
    end;
skip_nested_string([$\\, $\n | Next], Mode) ->
    skip_nested_string([$\n | Next], Mode);
skip_nested_string([$", $" | Rest], Mode) ->
    skip_nested_string(Rest, Mode);
skip_nested_string([$" | Rest], _Mode) ->
    {ok, Rest};
skip_nested_string([$\\, _ | Rest], Mode) ->
    skip_nested_string(Rest, Mode);
skip_nested_string([_ | Rest], Mode) ->
    skip_nested_string(Rest, Mode).

-doc """
Skips one character literal starting at `$`, returning the characters
immediately after its single payload character.

Mirrors `lex_character/0` (`source_analysis/lexer.rs`) exactly: `$x` (any
payload character, including `(`, `"`, `.`, another `$`, ...) or `$\x` (an
escaped payload — `$\n`, `$\{`, ...) is consumed atomically as one token,
never letting the payload be read as bracket/quote/period syntax. A `$`
with no payload (malformed/truncated input) returns `[]`.
""".
-spec skip_character_literal(string()) -> string().
skip_character_literal([$$, $\\, _Escaped | Rest]) ->
    Rest;
skip_character_literal([$$, _Payload | Rest]) ->
    Rest;
skip_character_literal([$$]) ->
    [].

-doc """
Skips one `//...` line comment starting at the opening `//`, returning the
characters from (and including) the terminating `\n` (or the `\r\n` of a
CRLF line ending), or `[]` if the comment runs to end of input.

Mirrors `lex_line_comment/0` (`source_analysis/lexer.rs`): the comment body
is everything up to but not including the next `\n` or `\r\n`, consumed atomically
so a `.`, bracket, or `"` inside it is never read as real code. The `\n`
itself is left in `Rest` so the caller's own newline-boundary check
(a caller's own newline-boundary check) still applies to
it exactly as if the comment weren't there. A `///` doc comment shares this
same span rule (only its semantics differ, not its termination), so this
also handles doc comments correctly without a separate clause.

Conformance-tested against the real Rust lexer via the shared corpus
`runtime/apps/beamtalk_workspace/test/fixtures/comment_span_corpus.json` —
see `beamtalk_repl_editor_context_tests:comment_span_matches_shared_corpus_test/0` and
`source_analysis::lexer::tests::comment_span_matches_shared_corpus`.
""".
-spec skip_line_comment(string()) -> string().
skip_line_comment([$/, $/ | Rest]) ->
    skip_line_comment_body(Rest).

-spec skip_line_comment_body(string()) -> string().
skip_line_comment_body([]) ->
    [];
skip_line_comment_body([$\n | _] = Chars) ->
    Chars;
skip_line_comment_body([$\r, $\n | _] = Chars) ->
    Chars;
skip_line_comment_body([_ | Rest]) ->
    skip_line_comment_body(Rest).

-doc """
Skips a stray `/*` block-comment opener, returning the characters from the end
of its line on. Block comments are not part of the language (BT-5229): the
lexer reports one diagnostic and skips the rest of the opener's line, so a
`.`, bracket, or `"` after the `/*` on that line is never read as real code.

Mirrors `lex_block_comment_opener/0` (`source_analysis/lexer.rs`).
Conformance-tested against the real Rust lexer via the shared corpus
`runtime/apps/beamtalk_workspace/test/fixtures/comment_span_corpus.json` —
see `beamtalk_repl_editor_context_tests:comment_span_matches_shared_corpus_test/0` and
`source_analysis::lexer::tests::comment_span_matches_shared_corpus`.
""".
-spec skip_block_comment_opener(string()) -> string().
skip_block_comment_opener([$/, $* | Rest]) ->
    drop_to_line_end(Rest).
