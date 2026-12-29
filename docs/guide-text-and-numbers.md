# Text and Numbers

Part of the [language guide](beamtalk-language-features.md): strings, characters, UTF-8, binaries and number literals.

**On this page:** [String Encoding and UTF-8](#string-encoding-and-utf-8) · [Number Literals](#number-literals) · [Binary — Byte-Level Data](#binary--byte-level-data) · [Bitstring — Unaligned Bits](#bitstring--unaligned-bits)

## String Encoding and UTF-8

**Beamtalk strings are UTF-8 by default.** This follows modern BEAM conventions and matches Elixir's approach. String is a subclass of Binary (`Collection > Binary > String`) — see [Binary — Byte-Level Data](#binary--byte-level-data) for byte-level operations inherited by String.

### String Types

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Double-quoted strings - UTF-8 binaries
name := "Alice"
greeting := "Hello, 世界! 🌍"

// String interpolation (ADR 0023)
message := "Welcome, {name}!"
emoji := "Status: {status} ✓"

// Escape sequences inside strings (ADR 0138):
//   \r   carriage return (U+000D)
//   \n   line feed (U+000A)
//   \t   horizontal tab (U+0009)
//   \\   backslash
//   \"   double quote ("" doubling still works too)
//   \0   NUL (U+0000) — exactly one char, no C-style octal continuation
//   ""   doubled delimiter → literal double-quote character
//   \{   literal { — backslash consumed (prevents interpolation)
//   \}   literal } — backslash consumed
// A backslash before anything else is a compile error pointing at the
// backslash: "\q" → unknown escape '\q' … (use '\\' for a literal backslash).
// Symbol literals (#'…') have no backslash handling: #'a\nb' is backslash-n.
// Character literals share the same escape table (BT-5182): $\n, $\t, $\r,
// $\\, $\", $\0 (NUL, as "\0" is), $\{ and $\}. Any other $\x is the same
// unknown-escape compile error; write the character itself instead ($q, $').
quote := """"                    // 1-char string containing "
dialog := "She said ""hello"""  // → She said "hello"
crlf := "\r\n"                   // 1 grapheme — byte-identical to (Character value: 13) asString ++ (Character value: 10) asString

// In Erlang, strings are tagged tuples holding UTF-8 binaries:
//   "hello"  →  {beamtalk_string, <<"hello">>}
```

**Source text and literal limits (BT-5182).** A source file may start with a UTF-8 byte-order mark, which is ignored, and may use CRLF line endings; the `\r` is never part of a comment's text. A string literal may span lines, including lines that look like a class or protocol definition (`Object subclass: Foo`, `Protocol define: P`, at column 1), so a string can hold class source. Only in a file that leaves a string open at its end (some string is missing its closing `"`) does recovery stop every string at the next such definition line, so one missing quote cannot swallow the definitions after it (BT-5726). A string holding such a line gets a warning, because that is also what a missing quote looks like when later quotes happen to pair up. In the REPL, such a string can be typed line by line or pasted: while the input read as written leaves a string open, the REPL waits for the closing `"` with a `.."> ` continuation prompt (BT-5778), and Ctrl+C cancels the entry after a genuine missing quote. A string with no closing `"` is reported as `unterminated string literal starting at line L, column C` (or, when a definition line comes first, `string literal starting at line L, column C is not closed before the definition on line M`), covering only the line it opens on; parsing resumes on the next line, so the definitions after a missing quote still compile and still show in the editor. Block comments (`/* */`) do not exist: a `/*` is reported as `block comments are not supported; use `//` on each line`, covering the `/*` to the end of its line, and parsing resumes on the next line (BT-5229). Integer literals have no size limit: `100000000000000000000` and `16rFFFFFFFFFFFFFFFFFF` are BEAM bignums, up to 10,000 digits, and a `-` written directly before a radix literal is part of it (`-16rFF` is -255). Brackets and other nested constructs (`( )`, `[ ]` blocks, `{ }`, `#( )`, `#[ ]`, `#{ }`, `<< >>`, string interpolation, type annotations, patterns, a right-associative `**` chain) nest at most 64 levels deep, counting the statement itself as one level (so a value inside 63 nested `( )` or `[ ]` parses, and inside 64 does not), and one expression's tree at most 512 levels (which also caps a flat chain such as `a + b + c ...`). Past the limit the construct is reported once, as `Expression nesting is too deep (maximum 64 levels)` at its first token past the limit; the rest of it, up to its matching closer, is skipped, and parsing goes on after it. Brackets left unclosed are reported where the input ends, once for each kind of missing closer, not once per bracket (BT-5181, BT-5779). The CLI, the language server and MCP all parse with these limits and report the same diagnostic.

### Character Encoding

| Beamtalk | Erlang/BEAM | Notes |
|----------|-------------|-------|
| `"hello"` | `{beamtalk_string, <<"hello">>}` | Tagged UTF-8 binary (BT-4173) |
| `"Hi, {name}"` | `{beamtalk_string, <<"Hi, ", Name/binary>>}` | Interpolated UTF-8 (ADR 0023) |
| Grapheme cluster | Via `:string` module | `"👨‍👩‍👧‍👦"` is one grapheme, multiple codepoints |
| `$a` | `97` (codepoint) | Character literal = Unicode codepoint |

### Character Methods

Character-typed receivers dispatch through the Character method table, so methods like `asString`, `printString`, `uppercase`, `lowercase`, and `class` return Character-appropriate values. This applies to character literals (`$A`), the `Character value:` class factory, chained `uppercase`/`lowercase` sends, `ifTrue:ifFalse:` conditionals whose outcome is statically Character, and single-block `ifTrue:`/`ifFalse:`/`and:`/`or:` sends whose literal receiver takes a Character-answering block — all statically Character-typed forms. A two-branch conditional is transparent when a literal condition takes the known branch, or when both branches agree (a non-constant condition with mixed branches stays Integer-dispatched). A single-block send is transparent only when its receiver is the literal that runs the block (`true ifTrue:`, `false ifFalse:`, `true and:`, `false or:`): on the other path it answers a Boolean (`false ifTrue: [$A]` answers `false`, not `nil`), so a non-constant receiver stays Integer-dispatched:

```beamtalk
$A asInteger              // => 65
$A asString               // => "A"
$A printString            // => "$A"
$A uppercase              // => $A
$A lowercase              // => $a
$A class                  // => Character
$A respondsTo: #uppercase // => true
Character value: 65       // => $A
(Character value: 10) asString   // => "\n"  // LF, not "10"
$a uppercase asString            // => "A"
(true ifTrue: [Character value: (48 + 6)] ifFalse: [0]) asString  // => "6"
(true and: [$A]) printString     // => "$A"
(false ifTrue: [$A]) class       // => False
```

**A Character is an Integer code point at run time.** There is no run-time tag that tells `$a` from `97`. The forms listed above are Character-typed because the compiler sees them; once the value is stored and read back somewhere the compiler cannot see its type, it dispatches as an `Integer`, so `class` answers `Integer` and `printString` shows the number. This is the case for:

- a local assigned from a Character (`x := $a` then `x class`), in a method and in the REPL;
- an element read from a collection (`#($a) first`), a `Dictionary` value, or a block parameter in `do:`;
- a method parameter, a field or a method result declared `:: Character` or `-> Character`: a declared type is not enforced at run time and does not change dispatch, so the value still dispatches as an `Integer`;
- a value returned from a send the compiler cannot type as a Character, and the result of any user method, even one that answers `$a`.

A `String` is not a collection of Characters: `"abc" first`, `"abc" at: 1` and `"abc" do:` answer one-grapheme `String`s, not Characters or code points.

To get the Character view back, pass the code point through `Character value:`, which is Character-typed wherever it is written:

```beamtalk
x := $a
x class                          // => Integer
x printString                    // => "97"
(Character value: x) class       // => Character
(Character value: x) printString // => "$a"
#($a) first printString          // => "97"
(Character value: #($a) first) printString // => "$a"
"abc" first class                // => String
```

Pinned by `stdlib/test/character_dispatch_limits_test.bt`; see also [Known Limitations](known-limitations.md#a-character-is-an-integer-once-its-type-is-out-of-sight).

### String Operations (Grapheme-Aware)

String operations respect Unicode grapheme clusters (user-perceived characters):

```beamtalk
// Length in graphemes, not bytes
"Hello" length        // => 5
"世界" length          // => 2  // not 6 bytes
"👨‍👩‍👧‍👦" length        // => 1  // family emoji is 1 grapheme, 7 codepoints

// Slicing by grapheme
"Hello" at: 1         // => "H"
"世界" at: 1           // => "世"

// First / last grapheme
"Hello" first         // => "H"
"Hello" last          // => "o"
"über" first          // => "ü"  // one grapheme, two UTF-8 bytes

// Iteration over graphemes
"Hello" do: [:char | Transcript show: char]

// Case conversion (locale-aware)
"HELLO" lowercase     // => "hello"
"Content-TYPE" asciiLowercase  // => "content-type"  // only A-Z fold; non-ASCII untouched
"straße" uppercase    // => "STRASSE"  // German ß → SS
```

**Regular expressions are code-point-based on Strings (BT-5030).** A `String` pattern (`matchesRegex:`, `allMatches:`, `replaceAllRegex:with:`, `Regex from:`, ...) compiles in Unicode mode, so indexes and lengths inside a match count code points, not bytes (`.` matches one code point, not one grapheme: use `\X` for a whole grapheme such as `e` plus a combining accent):

```beamtalk
"héllo" allMatches: "."                    // => #("h", "é", "l", "l", "o")
"héllo wörld" allMatches: "\\w+"            // => #("héllo", "wörld")
"ÉCOLE" matchesRegex: "école" options: #(#caseless)  // => true
```

Before BT-5030 the same calls ran in byte mode: `.` matched one byte, so the first two raised `parse_error` ("Match boundary splits a multi-byte character") or, for `\w`, split words at every non-ASCII letter, and caseless matching ignored non-ASCII case. `\d` now also matches non-ASCII decimal digits; write `[0-9]` when only ASCII digits are wanted. A bare Erlang binary pattern passed through the FFI keeps byte semantics. `startsWith:`, `endsWith:` and `includesSubstring:` compare bytes, and `words` splits on ASCII whitespace only, while `indexOf:`, `take:` and `drop:` count graphemes (see the class docs).

### Inherited Byte-Level Methods

String inherits byte-level methods from Binary. These provide unambiguous byte access regardless of grapheme semantics:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Binary (raw bytes, not String)` vs `"hel"`) -->
```beamtalk
// Byte access (inherited from Binary)
"hello" byteAt: 0      // => 104  // byte value, 0-based
"hello" toBytes size   // => 5  // byte count — `size` itself counts graphemes
"café" toBytes size    // => 5  // bytes — more than 4 graphemes due to UTF-8

// Byte-level slicing returns Binary, not String
"hello" part: 0 size: 3  // => Binary (raw bytes, not String)

// Byte-level concatenation returns Binary
"hello" concat: " world"  // => Binary (use ++ for String concatenation)

// Byte list conversion
"hello" toBytes        // => #(104, 101, 108, 108, 111)
```

See [Binary — Byte-Level Data](#binary--byte-level-data) for the full Binary API.

### BEAM Mapping

| Beamtalk | Erlang | Notes |
|----------|--------|-------|
| `"string"` | `{beamtalk_string, <<"string">>}` | Tagged binary, not charlist |
| `"世界"` | `{beamtalk_string, <<228,184,150,231,149,140>>}` | UTF-8 encoded bytes |
| String operations | `:string` module | Grapheme-aware (`:string.length/1`) |
| `$x` | Integer codepoint | `$a` = 97, `$世` = 19990 |
| Charlist (legacy) | `[104,101,108,108,111]` | Via Erlang interop |

### Why UTF-8 by Default?

1. **Modern web/API standard** - JSON, HTTP, REST APIs all use UTF-8
2. **Compact for ASCII** - 1 byte per ASCII character (most code/English text)
3. **Elixir compatibility** - Seamless interop with Elixir libraries
4. **BEAM convention** - Erlang's `:string` module is Unicode-aware
5. **Agent/LLM-friendly** - AI models output UTF-8; easy integration

### Legacy Charlist Support

Charlists are Erlang lists of integer codepoints. Beamtalk uses binaries for strings, but you can convert when needed for Erlang interop via `binary_to_list` / `list_to_binary`.

## Number Literals

Integers and floats have three spellings beyond plain decimal digits. All of them are
ordinary `Integer` and `Float` values at run time; the spelling only matters in source.

**Radix integers** are written `<radix>r<digits>`: the radix is a decimal number from 2 to
36, and the digits are `0`-`9` and `A`-`Z` (upper or lower case) for that radix. A `-`
written directly in front is part of the literal.

```beamtalk
16rFF       // => 255
2r1010      // => 10
36rZZ       // => 1295
-16rFF      // => -255
16rFF + 1   // => 256
```

Radix integers have no practical size limit, like decimal ones (`16rFFFFFFFFFFFFFFFFFF` is
4722366482869645213695, a BEAM bignum); a literal over 10,000 characters is rejected. A radix outside 2-36 (`37r1`), a digit that is not
valid in the radix (`16rG`) and a missing digit (`16r`) are compile errors.

**Exponent floats** are a decimal number, an `e` or `E`, an optional `+` or `-`, and at
least one digit. A literal with an exponent is always a `Float`, even with no decimal
point:

```beamtalk
2.5e3 == 2500.0 // => true
1e-3 == 0.001   // => true
1e3 == 1000.0   // => true
1e3 class       // => Float
```

A float prints in the shortest form that reads back as the same number, and which form that
is depends on the value: `1e2` prints `100.0`, while `1e3` and `1000.0` both print `1.0e3`.

An exponent with no digits (`1e`) is a compile error, and so is a literal that overflows a
64-bit float (`1e309`: "Float literal out of range").

**`Float` has no NaN and no infinity on the BEAM.** Erlang floats are always finite, so
arithmetic that would overflow or be undefined raises an error instead of producing an
unordered or infinite value. For that reason `Float` has no `isNaN`, `isInfinite` or
`Float infinity` (removed in BT-6405; they only ever answered `false` or raised). To test
for overflow, catch the error; for an unbounded limit use a `#infinity` Symbol where an API
takes one (for example a supervisor's `shutdown`).

`beamtalk fmt` keeps the spelling you wrote (`16rFF` stays `16rFF`, `1e-3` stays `1e-3`).

## Binary — Byte-Level Data

Binary is a sealed Collection subclass for byte-level data. String is a subclass of Binary that adds grapheme-aware text operations. The class hierarchy is `Collection > Binary > String` ([ADR 0086](ADR/0086-string-subclass-of-binary.md)).

On BEAM, a Binary is a bare Erlang `binary()`, while a String is the tagged
tuple `{beamtalk_string, Bin}` holding UTF-8 bytes (BT-4173). Representation
is by construction: `Binary fromBytes:` answers a Binary even when the bytes
happen to be valid UTF-8, and a String literal answers a String. The runtime
never sniffs bytes to decide — `class` answers the construction type, and
dispatch follows the class.

**A String never equals a Binary, even with the same bytes.** `"abc" ==
(Binary fromBytes: #(97, 98, 99))` is `false` (in either order, and for
`=:=`), their hashes differ, a `Dictionary` keyed by `"abc"` does not find the
Binary, and a `Set` holds both. Convert first: `aBinary asString` (validated,
answers a Result) or `asStringUnchecked`. Because the mismatch fails quietly —
bytes from Erlang looked up in a String-keyed Dictionary just come back
absent — the compiler gives a `binary-string-compare` hint (BT-4257) when a
value that is provably a raw Binary meets a `String`-typed value in `==`,
`/=`, `=:=` or `=/=`, as the key of a `Dictionary(String, V)` `at:`,
`at:ifAbsent:`, `at:put:`, `includesKey:` or `removeKey:`, or as the argument
of a `Set(String)` `includes:` or `add:`:

```
hint[binary-string-compare]: a Binary never equals a String, even with the same bytes
  = help: convert the Binary first with `asString` (validated, answers a Result) or `asStringUnchecked`
```

"Provably a raw Binary" means built by a Binary-only producer — `Binary
fromBytes:`/`fromIolist:`/`withAll:`/`serialize:`/`empty`, a `Digest` hash,
`<<...>>`, `unwrap` of what `File readBinary:`, `FileHandle read:` or
`FileHandle readAll` answers, or `concat:`/`part:size:` of one of those — or a
local last assigned from one. A value merely *typed* `Binary` (a parameter, a field, a
method result) may be a String (String is a subclass of Binary), so it never
triggers the hint, and neither does `Dynamic`. For the same reason a
`Dictionary(Binary, V)` probed with a String is not reported. Suppress the
hint with `@expect binary_string_compare`, or package-wide with
`binary-string-compare = "off"` under `[diagnostics]` in `beamtalk.toml`.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Binary (bytes 2, 3, 4)` vs `""`) -->
```beamtalk
// Construction
bin := Binary fromBytes: #(104, 101, 108, 108, 111)
bin := Binary fromIolist: #("hello", " ", "world")
bin := Binary empty                  // canonical empty binary (<<>>)
bin := <<104, 101, 108, 108, 111>>   // bit syntax, see Binary construction (ADR 0143)

// Byte access (1-based, Collection protocol) — elements are byte Integers
bin := Binary fromBytes: #(104, 101, 108)
bin at: 1                    // => 104
bin size                     // => 3  // byte count

// Byte access (0-based, Erlang-compatible)
bin byteAt: 0                // => 104  // byte value

// Zero-copy slicing
bin := Binary fromBytes: #(1, 2, 3, 4, 5)
bin part: 1 size: 3          // => Binary (bytes 2, 3, 4)

// Concatenation
a := Binary fromBytes: #(1, 2)
b := Binary fromBytes: #(3, 4)
a concat: b                  // => Binary (1, 2, 3, 4)

// Byte list conversion
bin toBytes                   // => #(1, 2, 3, 4, 5)
Binary fromBytes: #(65, 66)  // => Binary

// UTF-8 decoding (Binary → String) answers a Result uniformly (BT-4169)
((Binary fromBytes: #(104, 101, 108, 108, 111)) asString) unwrap  // => "hello"
(Binary fromBytes: #(104, 101, 108, 108, 111)) asStringUnchecked   // => "hello"

// Invalid UTF-8: asString answers `Result error:` with the byte offset
((Binary fromBytes: #(255, 254)) asString) isError                // => true
((Binary fromBytes: #(255, 254)) asString) error message          // => "Invalid UTF-8 at byte offset 0"

// Lossy decoding: U+FFFD for each invalid sequence, always a String
(Binary fromBytes: #(104, 105)) asStringLossy                     // => "hi"
(Binary fromBytes: #(97, 255, 98)) asStringLossy size             // => 3

// Serialization (class methods)
etf := Binary serialize: #(1, 2, 3)
Binary deserialize: etf               // => #(1, 2, 3)
Binary deserializeWithUsed: etf       // => #(value, bytesConsumed)

// Collection protocol — Binary is a collection of byte Integers
bin := Binary fromBytes: #(65, 66, 67, 68, 69)
bin collect: [:b | b]         // => Binary (65, 66, 67, 68, 69)
bin select: [:b | b /= 67]    // => Binary (65, 66, 68, 69)
bin includes: 66              // => true
bin isEmpty                   // => false

// Byte-level substring search (BT-4190)
data := Binary fromBytes: #(1, 2, 3, 4, 5, 3, 4)
needle := Binary fromBytes: #(3, 4)
data includesSubstring: needle   // => true
data indexOf: needle             // => 3  // 1-based byte index of first match
data indexOf: (Binary fromBytes: #(9, 9))  // => nil  // not found
(Binary fromBytes: #()) includesSubstring: (Binary fromBytes: #())  // => true
(Binary fromBytes: #()) indexOf: (Binary fromBytes: #())            // => nil
```

**Method override table (Binary vs String):**

| Method | On Binary | On String |
|--------|-----------|-----------|
| `at: index` | byte Integer (1-based) | grapheme String (1-based) |
| `size` | byte count | grapheme count (alias for `length`) |
| `byteAt: offset` | byte value (0-based) | inherited — byte value (0-based) |
| `do: block` | iterate bytes, answers nil | iterate graphemes |
| `collect:` / `select:` / `reject:` | byte-level, answer Binary | grapheme-level, answer String |
| `includes:` / `detect:` / `anySatisfy:` / `allSatisfy:` | byte-level (Integer elements) | grapheme-level (String elements) |
| `part: offset size: n` | byte-level slice, returns Binary | inherited — byte-level slice, returns Binary |
| `concat:` | byte concatenation, returns Binary | inherited — byte concatenation, returns Binary |
| `asString` | `Result ok:` String, or `Result error:` with offset | no-op, returns self |
| `asStringUnchecked` | unchecked cast to String | no-op, returns self |
| `asStringLossy` | UTF-8 decode, U+FFFD for each invalid sequence | inherited — same decode |
| `includesSubstring:` | byte-level substring test | grapheme-level substring test |
| `indexOf:` | 1-based byte index or `nil` | 1-based grapheme index or `nil` |

(`byteSize` was removed in BT-4173 — `size` is the byte count on Binary.)

### Binary vs String at Runtime

A Binary and a String holding the same bytes are different values with
different classes: `"hi"` is `{beamtalk_string, <<"hi">>}` (class String)
while `Binary fromBytes: #(104, 105)` is `<<"hi">>` (class Binary), even
though both render as `"hi"`. `class` answers the construction type, and
dynamic dispatch of `size`, `at:`, `do:`, and the Collection protocol follows
the class — byte-level on Binary, grapheme-aware on String:

```beamtalk
bytes := Binary fromBytes: #(255, 254, 253)
bytes class name    // => #Binary
bytes size          // => 3  // bytes, not graphemes
bytes printString   // => "<<FF FE FD>>"  // hex — never raw invalid UTF-8

text := Binary fromBytes: #(104, 105)
text class name     // => #Binary  // construction type — never sniffed
text size           // => 2
text at: 1          // => 104  // byte Integer, not "h"
```

Equality is representation-strict: `"a" =:= (Binary fromBytes: #(97))` is
false, and so is `==` — a String never equals a Binary. Convert explicitly
(`asString` / `asStringUnchecked`) before comparing across the two.

The byte/text distinction also holds at the boundaries: FFI calls and file
reads answer Binary for bytes (`Erlang file read_file:`, `File readBinary:`),
while text entry points (string literals, `File readAll:`, JSON string leaves)
answer String. Native code validates untrusted bytes with UTF-8 checks before
constructing a String; only `asStringUnchecked` skips validation, and only
callers that already know the bytes are text may use it.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Byte loop over Binary data — elements are Integers throughout
checksum: data =>
  (0 to: data size - 1) inject: 0 into: [:acc :i | acc + (data byteAt: i)]
```

## Bitstring — Unaligned Bits

A `Bitstring` is a sequence of bits that is not a whole number of bytes
([ADR 0141](ADR/0141-bitstring-sealed-class-for-unaligned-bitstrings.md)). The
class follows the value's shape, as in Erlang: a BEAM bitstring whose bit size
is a multiple of 8 is a binary (`Binary`, or `String`), and any other bitstring
is a `Bitstring`. `Bitstring` is a sealed sibling of `Binary`, not its
superclass or subclass, so `isKindOf: Binary` and `:: Binary` are false for it.
Bitstrings come from binary patterns: a `/bitstring` (or `/bits`) segment
binds whatever bits are left.

```beamtalk
tail := (Binary fromBytes: #(234)) match: [<<_:3, rest/bitstring>> -> rest]
tail class                // => Bitstring
tail bitSize              // => 5
tail toBits               // => #(0, 1, 0, 1, 0)  // most significant bit first
tail printString          // => "<<10:5>>"  // Erlang notation
tail asBinary isError     // => true  // kind #unaligned_bitstring
(Binary fromBytes: #(1, 2)) bitSize   // => 16
```

| Selector | Answer |
|---|---|
| `bitSize` | number of bits (also on `Binary`: 8 × byte count) |
| `toBits` | `List(Integer)` of 0/1, most significant bit first |
| `concat:` | the joined bits — a `Binary` when byte-aligned, else a `Bitstring`; a `String` argument joins by its bytes. `Binary>>concat:` stays bytes-only: a `Bitstring` argument is a `type_error`, so join bits from the Bitstring side |
| `asBinary` | always `Result error:` of kind `#unaligned_bitstring`; no silent padding or truncation |
| `printString` / `displayString` | Erlang notation, e.g. `<<2:3>>` |
| `=:=`, `==`, `hash` | structural equality, inherited |

The byte protocol of `Binary` and `Collection` is deliberately not understood:
`size`, `do:`, `at:`, `byteAt:`, `part:size:`, `toBytes`, `includesSubstring:`,
`indexOf:`, `asString`, `asStringUnchecked`, `asBase64`, `asBase64Url`, `asHex`,
`collect:`, `select:`, `inject:into:`, `isEmpty`, `includes:`, and the rest.
Each raises a structured `does_not_understand` whose hint names the bit size:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
tail size
// => does_not_understand: Bitstring does not understand 'size'
//    Hint: a Bitstring is not byte-aligned (5 bits); use 'bitSize'/'toBits',
//    or 'asBinary' to check alignment
```
