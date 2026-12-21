# Binary Operator Implementation Status

**Status:** Current - Tracks implementation vs. specification. Paths were refreshed for BT-6063; line numbers are left out because they drift.

Cross-reference of binary operators documented in Beamtalk specifications versus actual implementation across the codebase.

## Source Documents

- **Syntax Rationale**: `docs/beamtalk-syntax-rationale.md` (lines 117-130)
- **Language Features**: `docs/beamtalk-language-features.md` (lines 158-198)

## Documented Operator Precedence

From `../beamtalk-syntax-rationale.md`:

```
Binary operators have precedence levels:
1. `**` (highest - exponentiation, right-associative)
2. `*`, `/`, `%` (multiplicative)
3. `+`, `-`, `++` (additive and string concatenation)
4. `<`, `>`, `<=`, `>=` (comparison)
5. `=:=`, `==`, `/=`, `=/=` (equality - strict and loose)
```

**Note:** `&&`, `||`, `and`, `or` are **not** binary operators. They are keyword messages that take blocks for short-circuit evaluation.

## Implementation Status by Operator

| Operator | Docs | Lexer | Parser | Codegen | Runtime | REPL | Test | Notes |
|----------|------|-------|--------|---------|---------|------|------|-------|
| **Arithmetic** |
| `*` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 40 |
| `/` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 40 |
| `%` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 40, maps to `rem` |
| `+` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 30 |
| `-` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 30 |
| `**` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 50, right-associative, `math:pow` + `round` |
| **String** |
| `++` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 30, string concatenation |
| **Comparison** |
| `<` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 20 |
| `>` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 20 |
| `<=` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 20, maps to `=<` |
| `>=` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 20 |
| **Equality** |
| `=:=` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 10, strict equality `=:=` |
| `==` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 10, loose equality `==` |
| `/=` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 10, loose inequality `/=` |
| `=/=` | ✓ | ✓ | ✓ | ✓ | N/A | N/A | ✓ | Precedence 10, strict inequality `=/=` |
| **Logical (Not Operators - Keyword Messages)** | | | | | | | | |
| `and:` | Partial | Keyword | Keyword | Partial | N/A | N/A | ✓ | Short-circuit via keyword message with block |
| `or:` | Partial | Keyword | Keyword | Partial | N/A | N/A | ✓ | Short-circuit via keyword message with block |
| **Removed** | | | | | | | | |
| `!=` | ❌ | ❌ | ❌ | ❌ | N/A | N/A | ❌ | Removed - use `/=` instead |
| `&&` | ❌ | ❌ | ❌ | ❌ | N/A | N/A | ❌ | Not an operator - use `and:` keyword message |
| `\|\|` | ❌ | ❌ | ❌ | ❌ | N/A | N/A | ❌ | Not an operator - use `or:` keyword message |

## Implementation Details

### Lexer (`crates/beamtalk-core/src/source_analysis/lexer.rs`)

**Implemented:**
- Single-char operators: `+`, `-`, `*`, `/`, `<`, `>`, `=`
- Multi-char operators: `<=`, `>=`, `==`, `/=`, `=:=`, `=/=`, `++`, `**`

**Not Needed:**
- `!=` - Removed, use `/=` instead
- `&&`, `||` - Not operators, use `and:` and `or:` keyword messages
- `and`, `or` - Keyword messages, not binary operators

### Parser (`crates/beamtalk-core/src/source_analysis/parser/mod.rs`)

**Implemented** (`binary_binding_power`):
- Precedence 10: `=:=`, `==`, `/=`, `=/=` (equality, via `is_equality_operator`)
- Precedence 20: `<`, `>`, `<=`, `>=` (comparison)
- Precedence 30: `+`, `-`, `++` (additive and concatenation)
- Precedence 40: `*`, `/`, `%` (multiplicative)
- Precedence 50: `**` (exponentiation, right-associative)
- Two more entries sit below these and are not arithmetic: `->` (association, ADR 0047, precedence 3) and `>>` (method lookup, precedence 5).

**Note:** Lower numbers = lower precedence (inverted from typical convention), but relative order is correct.

### Codegen (`crates/beamtalk-codegen/src/core_erlang/operators.rs`)

**Implemented** (`generate_binary_op`):
- `+`, `-`, `*`, `/`, `%` → Erlang arithmetic
- `==` → Erlang loose equality (`==`)
- `=:=` → Erlang strict equality (`=:=`)
- `/=` → Erlang loose inequality (`/=`)
- `=/=` → Erlang strict inequality (`=/=`)
- `<`, `>`, `<=`, `>=` → Erlang comparison (`<`, `>`, `=<`, `>=`)
- `++` → String concatenation via one binary construction (`<<A/binary, B/binary>>`), so the BEAM appends to the accumulator in place; a left-nested chain builds one construction of all its parts (BT-6580)
- `**` → Exponentiation via `math:pow` + `erlang:round` (`generate_power_op`)

**Removed:**
- `!=` → Removed (use `/=` instead)

**Not Operators:**
- `&&`, `||`, `and:`, `or:` - These are keyword messages with blocks, not binary operators

### Runtime

Binary operators compile to Erlang BIFs or stdlib functions. No runtime implementation needed beyond what Erlang provides.

### REPL

The REPL uses the same codegen path (through the compiler port), so operator support matches codegen.

### Tests

Compiler snapshot cases live in `test-package-compiler/cases/`. Language-level operator tests live in `stdlib/test/*.bt` and `stdlib/bootstrap-test/*.btscript`.

**Tested:**
- `+`, `-`, `*`, `/`, `%` - multiple cases
- `<`, `>`, `<=`, `>=` - `binary_operators` case
- `=:=`, `==`, `/=`, `=/=` - `binary_operators` case
- `++` - `ws_stdlib_string`, `binary_operators`
- `and:`, `or:` - `ws_stdlib_boolean`

## Summary

All binary operators are now consistently implemented across lexer, parser, codegen, and documentation:

### Fully Supported (13 operators)
- Arithmetic: `+`, `-`, `*`, `/`, `%`
- String: `++`
- Comparison: `<`, `>`, `<=`, `>=`
- Equality: `=:=`, `==`, `/=`, `=/=`

### Not Operators (Keyword Messages)
- `and:`, `or:` - Short-circuit evaluation via keyword messages with blocks

### Removed
- `!=` - Use `/=` for inequality
- `&&`, `||` - Use `and:` and `or:` keyword messages
