%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_module_name).

%%% **DDD Context:** Object System Context / Shared Kernel

-moduledoc """
Single Erlang-side authority for the `ClassName ⇄ bt@[pkg@]snake_case`
naming convention (ADR 0016).

Before this module, the CamelCase→snake_case conversion was re-typed four
times: `beamtalk_primitive:camel_to_snake/1`, a byte-identical copy in
`beamtalk_repl_ops_dev`, another in `beamtalk_test_case:class_name_to_snake/1`,
and a *drifted* one in `beamtalk_repl_loader_support:to_snake_case/1` — the last of
which force-lowercased the first character unconditionally instead of
tracking whether it actually started lowercase, and used Unicode
`string:to_lower/1` where the other three used ASCII-only `$A..$Z`
arithmetic. All four now delegate here.

## Forward conversion

`camel_to_snake/1` mirrors the Rust authority
(`crates/beamtalk-core/src/ast/mod.rs` `to_module_name`) character for
character: insert `_` before an uppercase letter only when the *previous*
character was lowercase, then lowercase the uppercase letter; every other
character (including an already-lowercase, digit, or non-alphabetic leading
character) passes through unchanged. It is Unicode-aware — like Rust's
`char::is_uppercase`/`to_lowercase` — not ASCII-only, so it treats accented
and other non-ASCII letters the same way both sides of the compiler agree on.

## Assembly

`to_module_atom/1` and `to_stdlib_module_atom/1` build the two `bt@…`
module-atom shapes the compiler and runtime use on trusted (already-atom)
class names: unqualified static (`bt@{snake}`) and stdlib
(`bt@stdlib@{snake}`).

The package-qualified shape (`bt@{Package}@{snake}`) is built by
`to_qualified_module_atom/2` — takes the snake_case segment (already computed
by the caller, so this makes no assumption about where it came from — a
trusted atom via `camel_to_snake/1`, or raw REPL text) plus the package name,
and never creates an atom: `list_to_existing_atom`, returning `undefined` on
a miss rather than raising — needed because callers span both raw, unbounded
REPL user input (`beamtalk_repl_errors:resolve_qualified_class_name/1`) and
trusted `ClassAtom` input (`beamtalk_workspace_meta`'s restore-time freshness
check); the `"bt@" ++ Package ++ "@" ++ Snake` assembly is the shared part
regardless of the input's trust level.

## Inverse (lossy — fallback only)

`snake_to_class/1` is the naive inverse: split on `_`, capitalize each
segment. It is **provably lossy** for acronym-cased classes — `BEAMError`
(module `bt@stdlib@beamerror`) round-trips to `'Beamerror'`, not
`'BEAMError'` — because the original casing inside a run of letters is
gone once folded to snake_case. Never treat this as the source of truth for
module→class resolution; `beamtalk_stack_frame:module_to_class/1` consults
the live class registry first (which knows the real casing) and falls back
to this heuristic only when a module isn't a registered class.
""".

-define(REPL_EVAL_PREFIX, "beamtalk_repl_eval_").

-export([
    camel_to_snake/1,
    to_module_atom/1,
    to_stdlib_module_atom/1,
    to_qualified_module_atom/2,
    is_stdlib_module/1,
    is_class_module/1,
    is_user_class_module/1,
    package_of/1,
    snake_to_class/1,
    repl_eval_module/1,
    repl_eval_index/1,
    is_compiled_beamtalk_module/1
]).

%%====================================================================
%% Forward: CamelCase -> snake_case
%%====================================================================

-doc """
Convert a CamelCase string to snake_case, matching Rust `to_module_name`
(`crates/beamtalk-core/src/ast/mod.rs`) exactly — see the moduledoc.

## Examples

```
1> beamtalk_module_name:camel_to_snake("Counter").
"counter"
2> beamtalk_module_name:camel_to_snake("MyCounterActor").
"my_counter_actor"
3> beamtalk_module_name:camel_to_snake("HTTPRouter").
"httprouter"
4> beamtalk_module_name:camel_to_snake("myClass").
"my_class"
```
""".
-spec camel_to_snake(string()) -> string().
camel_to_snake(Str) when is_list(Str) ->
    camel_to_snake(Str, false, []).

%% Acc is built up in reverse (standard Erlang accumulator idiom) and
%% reversed once at the end, so every step is O(1) amortized rather than
%% the O(n) list-append per character an `Acc ++ [...]` pattern would cost.
-spec camel_to_snake(string(), boolean(), string()) -> string().
camel_to_snake([], _PrevWasLower, Acc) ->
    lists:reverse(Acc);
camel_to_snake([Ch | Rest], PrevWasLower, Acc) ->
    case is_upper_char(Ch) of
        true ->
            %% to_lower_chars/1 is almost always one character, but a
            %% handful of codepoints lower to more than one — reverse that
            %% short run before prepending so the final reverse restores it
            %% in the right order.
            RevLowerChars = lists:reverse(to_lower_chars(Ch)),
            NewAcc =
                case PrevWasLower of
                    true -> RevLowerChars ++ [$_ | Acc];
                    false -> RevLowerChars ++ Acc
                end,
            camel_to_snake(Rest, false, NewAcc);
        false ->
            camel_to_snake(Rest, is_lower_char(Ch), [Ch | Acc])
    end.

%% Unicode-aware uppercase test for a single codepoint: true when the char
%% has distinct case and is already in its upper form (mirrors Rust's
%% `char::is_uppercase`). Case-less codepoints (digits, CJK, …) are neither
%% upper nor lower, same as Rust.
-spec is_upper_char(char()) -> boolean().
is_upper_char(Ch) ->
    Upper = string:to_upper([Ch]),
    Lower = string:to_lower([Ch]),
    Upper =/= Lower andalso Upper =:= [Ch].

%% Unicode-aware lowercase test for a single codepoint — see is_upper_char/1.
-spec is_lower_char(char()) -> boolean().
is_lower_char(Ch) ->
    Upper = string:to_upper([Ch]),
    Lower = string:to_lower([Ch]),
    Upper =/= Lower andalso Lower =:= [Ch].

%% A handful of codepoints lowercase to more than one character (mirrors
%% Rust's `char::to_lowercase()`, which is also multi-char for those); this
%% returns every resulting character, not just the first.
-spec to_lower_chars(char()) -> string().
to_lower_chars(Ch) ->
    string:to_lower([Ch]).

%%====================================================================
%% Assembly: ClassName atom -> bt@... module atom
%%====================================================================

-doc "Unqualified static module atom: `bt@{snake_case}` (no `stdlib` segment).".
-spec to_module_atom(atom()) -> atom().
to_module_atom(ClassName) when is_atom(ClassName) ->
    to_atom("bt@" ++ camel_to_snake(atom_to_list(ClassName))).

-doc "Stdlib module atom: `bt@stdlib@{snake_case}`.".
-spec to_stdlib_module_atom(atom()) -> atom().
to_stdlib_module_atom(ClassName) when is_atom(ClassName) ->
    to_atom("bt@stdlib@" ++ camel_to_snake(atom_to_list(ClassName))).

-doc """
Package-qualified module atom: `bt@{PackageName}@{Snake}`, or `undefined` if
no such atom has ever been created in this VM.

Unlike `to_module_atom/1`/`to_stdlib_module_atom/1`, never creates an atom
(`list_to_existing_atom`, not `to_atom/1`'s create-on-miss fallback) — a
package-qualified module only ever gets its atom from actually being
compiled/loaded, never from a caller merely asking about it, so a miss here
means "not loaded" and should resolve to that, not mint a fresh unused atom.
`Snake` is the caller's already-computed snake_case class-name segment (e.g.
via `camel_to_snake/1`), not a `ClassName` atom — this function makes no
assumption about whether the caller's input was trusted.
""".
-spec to_qualified_module_atom(string(), binary() | string()) -> atom() | undefined.
to_qualified_module_atom(Snake, PackageName) when is_binary(PackageName) ->
    to_qualified_module_atom(Snake, binary_to_list(PackageName));
to_qualified_module_atom(Snake, PackageName) when is_list(PackageName) ->
    ModNameStr = "bt@" ++ PackageName ++ "@" ++ Snake,
    try list_to_existing_atom(ModNameStr) of
        Atom -> Atom
    catch
        error:badarg -> undefined
    end.

-spec to_atom(string()) -> atom().
to_atom(Str) ->
    try
        list_to_existing_atom(Str)
    catch
        error:badarg ->
            % elp:fixme W0023 intentional atom creation
            list_to_atom(Str)
    end.

%%====================================================================
%% is_stdlib_module/1
%%
%% Single source of truth: beamtalk_class_registry and
%% beamtalk_behaviour_intrinsics both delegate here rather than reimplementing.
%%====================================================================

-doc "Whether a module atom belongs to the Beamtalk stdlib (`bt@stdlib@` prefix).".
-spec is_stdlib_module(atom()) -> boolean().
is_stdlib_module(Module) when is_atom(Module) ->
    case atom_to_binary(Module, utf8) of
        <<"bt@stdlib@", _/binary>> -> true;
        _ -> false
    end;
is_stdlib_module(_) ->
    false.

-doc """
Whether a module atom (or module-name binary or string, so callers holding
names need not create atoms) is a compiler-generated class module, stdlib or not. Single source of truth
for the class-module prefix check.
""".
-spec is_class_module(term()) -> boolean().
is_class_module(Module) when is_atom(Module) ->
    is_class_module(atom_to_binary(Module, utf8));
is_class_module(<<"bt@", _/binary>>) ->
    true;
is_class_module("bt@" ++ _) ->
    true;
is_class_module(_) ->
    false.

-doc """
Whether a module atom (or module-name binary or string) is a user-defined class module:
a compiler-generated class module that is not part of the stdlib.
""".
-spec is_user_class_module(term()) -> boolean().
is_user_class_module(Module) when is_atom(Module) ->
    is_user_class_module(atom_to_binary(Module, utf8));
is_user_class_module(<<"bt@stdlib@", _/binary>>) ->
    false;
is_user_class_module("bt@stdlib@" ++ _) ->
    false;
is_user_class_module(Name) ->
    is_class_module(Name).

%%====================================================================
%% package_of/1
%%
%% Single source of truth for "which package does this module belong to".
%%====================================================================

-doc """
Package segment of a package-qualified module name, or `undefined`.

Only modules shaped `bt@{pkg}@{class}[@…]` (three or more `@`-separated
segments, non-empty `{pkg}`) have a package, returned as a binary — no atom
is created from the module name. Everything else answers `undefined`:

- `bt@counter` — a two-part name is an unqualified static class module
  (`to_module_atom/1`), whose second segment is the *class*, not a package.
  (`beamtalk_package:package_name/1` used to read it as package `counter`;
  that was a drift, not an intent — BT-4675.)
- `bt@stdlib@integer` — package `<<"stdlib">>` (the stdlib is a package
  here; use `is_stdlib_module/1` to tell it apart).
- a module that does not start with `bt@` (`lists`, `beamtalk_actor`).

## Examples

```
1> beamtalk_module_name:package_of('bt@json@parser').
<<"json">>
2> beamtalk_module_name:package_of('bt@json@sub@parser').
<<"json">>
3> beamtalk_module_name:package_of('bt@counter').
undefined
4> beamtalk_module_name:package_of(lists).
undefined
```
""".
-spec package_of(atom()) -> binary() | undefined.
package_of(Module) when is_atom(Module) ->
    case binary:split(atom_to_binary(Module, utf8), <<"@">>, [global]) of
        [<<"bt">>, Pkg, _Class | _Rest] when Pkg =/= <<>> -> Pkg;
        _ -> undefined
    end.

%%====================================================================
%% Per-evaluation modules (REPL, inspector) and compiled-code detection
%%
%% The single source of truth for these names: `beamtalk_eval_module_pool`
%% builds them here, and `beamtalk_erlang_proxy` recognises Beamtalk code with
%% `is_compiled_beamtalk_module/1` (BT-4055).
%%====================================================================

-doc """
The module name `beamtalk_repl_eval_<N>`. `beamtalk_eval_module_pool` says which
evaluation gets which `N`, and uses them again, so that the atoms stay bounded.
""".
-spec repl_eval_module(non_neg_integer()) -> atom().
repl_eval_module(N) when is_integer(N), N >= 0 ->
    % elp:fixme W0023 intentional atom creation, bounded by beamtalk_eval_module_pool
    list_to_atom(?REPL_EVAL_PREFIX ++ integer_to_list(N)).

-doc "The `N` of a `repl_eval_module/1` name; `error` for any other module.".
-spec repl_eval_index(atom()) -> {ok, non_neg_integer()} | error.
repl_eval_index(Module) when is_atom(Module) ->
    case atom_to_list(Module) of
        ?REPL_EVAL_PREFIX ++ Rest ->
            case is_digits(Rest) of
                true -> {ok, list_to_integer(Rest)};
                false -> error
            end;
        _ ->
            error
    end.

-doc """
Whether a module was emitted by the Beamtalk compiler: a class module
(`bt@…`) or the module of an evaluation (`repl_eval_module/1`).
""".
-spec is_compiled_beamtalk_module(atom()) -> boolean().
is_compiled_beamtalk_module(Module) when is_atom(Module) ->
    case atom_to_list(Module) of
        "bt@" ++ _ -> true;
        _ -> repl_eval_index(Module) =/= error
    end.

is_digits([_ | _] = Str) -> lists:all(fun(C) -> C >= $0 andalso C =< $9 end, Str);
is_digits([]) -> false.

%%====================================================================
%% Inverse (lossy) — snake_case -> CamelCase, fallback only
%%====================================================================

-doc """
Best-effort snake_case → CamelCase class name guess: split on `_`, capitalize
each segment, and turn the result into an atom via `list_to_existing_atom`
(returns `nil` if that atom was never created — e.g. no such class exists).

**Lossy** — see the moduledoc. Prefer resolving a module to its class via the
live class registry (`beamtalk_class_registry:class_name_for_module/1`) and
use this only as a last-resort fallback.
""".
-spec snake_to_class(string()) -> atom() | 'nil'.
snake_to_class(Snake) ->
    Words = string:split(Snake, "_", all),
    Capitalized = [capitalize(W) || W <- Words],
    try
        list_to_existing_atom(lists:flatten(Capitalized))
    catch
        error:badarg -> nil
    end.

-spec capitalize(string()) -> string().
capitalize([]) ->
    [];
capitalize([H | T]) ->
    to_upper_chars(H) ++ T.

-spec to_upper_chars(char()) -> string().
to_upper_chars(Ch) ->
    string:to_upper([Ch]).
