# Text and Numbers

Part of the [language guide](beamtalk-language-features.md): strings, characters, number literals, binaries and bits.

| You have | Class | An element is |
|---|---|---|
| text: `"Hello, 世界"` | `String` | a one-character `String` (a grapheme) |
| one character: `$a` | `Character`, at run time an `Integer` | |
| bytes: `Binary fromBytes: #(1, 2)`, `<<1, 2>>` | `Binary` | an Integer from 0 to 255 |
| bits that don't fill whole bytes: `<<2:3>>` | `Bitstring` | |
| numbers: `42`, `16rFF`, `2.5e3` | `Integer`, `Float` | |

`String` is a subclass of `Binary`, and `Binary` of `Collection`. A `Bitstring` is neither.

## Strings

A `String` is UTF-8 text. Its messages count graphemes, the characters that a reader sees, and not bytes:

```beamtalk
"Hello" length        // => 5
"世界" length          // => 2
"👨‍👩‍👧‍👦" length        // => 1  // one grapheme of 7 code points
"世界" at: 1           // => "世"
"Hello" first         // => "H"
"über" first          // => "ü"
"Hello" last          // => "o"
"straße" uppercase    // => "STRASSE"
"Content-TYPE" asciiLowercase  // => "content-type"  // changes A-Z only
"ab" ++ "cd"          // => "abcd"
"Hello" do: [:char | Transcript show: char]
```

- `size` is the same as `length`. `at:`, `do:`, `first` and `indexOf:` give or count graphemes, never code points or `Character`s. So do `take:` and `drop:`.
- `startsWith:`, `endsWith:` and `includesSubstring:` compare bytes. `words` splits at ASCII whitespace only.

### Interpolation and Escapes

```beamtalk
name := "Alice"
"Welcome, {name}!"               // => "Welcome, Alice!"
"She said ""hello""" size        // => 16
"\{name\}" size                  // => 6   // braces without interpolation
"\r\n" length                    // => 1   // CR LF is one grapheme
```

| In a string | Means |
|---|---|
| `{expression}` | the value as text |
| `\{`, `\}` | a brace |
| `""` or `\"` | a double quote |
| `\\` | a backslash |
| `\n`, `\r`, `\t`, `\0` | line feed, carriage return, tab, NUL. `\0` is always one character: no octal digits follow |

- A backslash before anything else is a compile error.
- Character literals have the same escapes (`$\n`, `$\\`, `$\{`, …). For any other character write it itself: `$q`, `$'`.
- Symbols have none: `#'a\nb'` has a backslash and an `n` in it.
- A string may span lines. One with a line that looks like a class or protocol definition (`Object subclass: Foo` in column 1) gets a warning, since a missing `"` looks the same. After a string that is never closed, compiling goes on at the next line or definition. In the REPL an open string gives the prompt `.."> `: go on typing, or press Ctrl+C.

### Regular Expressions

In a pattern that is a `String` (`matchesRegex:`, `allMatches:`, `replaceAllRegex:with:`, `Regex from:`, …) indexes and lengths count code points: `.` matches one code point. Use `\\X` for a whole grapheme.

```beamtalk
"héllo" allMatches: "."                    // => #("h", "é", "l", "l", "o")
"héllo wörld" allMatches: "\\w+"            // => #("héllo", "wörld")
"ÉCOLE" matchesRegex: "école" options: #(#caseless)  // => true
```

`\\d` matches digits of all scripts; write `[0-9]` for ASCII only. A raw Erlang binary as a pattern works on bytes.

### Strings as Bytes

A `String` has the byte messages of `Binary` too. They count from 0 and answer a `Binary`, which is no `String` even if it prints like one:

```beamtalk
"café" size                      // => 4
"café" toBytes size              // => 5
"hello" byteAt: 0                // => 104
("hello" part: 0 size: 3) class  // => Binary
("hello" concat: " world") class // => Binary   // use ++ for a String
"hello" toBytes                  // => #(104, 101, 108, 108, 111)
```

## Characters

`$a` is a character literal: the Unicode code point as a number.

```beamtalk
$A asInteger              // => 65
$A asString               // => "A"
$A printString            // => "$A"
$A lowercase              // => $a
$A class                  // => Character
$A respondsTo: #uppercase // => true
Character value: 65       // => $A
(Character value: 10) asString   // => "\n"  // LF, not "10"
(true ifTrue: [Character value: (48 + 6)] ifFalse: [0]) asString  // => "6"
```

**At run time a Character is an Integer.** Nothing tells `$a` from `97`. The value acts as a `Character` only where the compiler sees one written: a literal, `Character value:`, `uppercase` and `lowercase` sent to these, an interpolation of one of these (`"{$a}"` is `"a"`), and a conditional whose two branches both answer one, or whose condition is a literal `true` or `false`. Everywhere else it acts as an `Integer`: `class` answers `Integer` and `printString` the number. That is so for:

- a variable (`x := $a`), a parameter or a field, also if declared `:: Character`;
- an element of a collection, or a block parameter;
- the answer of a method of your own, also with `-> Character`;
- a conditional with one block and a condition that isn't a literal, `c ifTrue: [$A]`.

An interpolation is no exception: with `x := $a`, `"{x}"` is `"97"`.

`Character value:` gives the character back:

```beamtalk
x := $a
x class                          // => Integer
x printString                    // => "97"
"{$a}{$b uppercase}{x}"           // => "aB97"
(Character value: x) printString // => "$a"
#($a) first printString          // => "97"
(Character value: #($a) first) printString // => "$a"
"abc" first class                // => String
(true and: [$A]) printString     // => "$A"
(false ifTrue: [$A]) class       // => False
```

See also [Known Limitations](known-limitations.md#a-character-is-an-integer-once-its-type-is-out-of-sight).

## Number Literals

```beamtalk
16rFF             // => 255
2r1010            // => 10
36rZZ             // => 1295
-16rFF            // => -255
2.5e3 == 2500.0   // => true
1e-3 == 0.001     // => true
1e3 class         // => Float
1e2               // => 100.0
1000.0            // => 1.0e3
```

- **Radix:** `<radix>r<digits>`, with a radix from 2 to 36 and the digits `0`-`9`, `A`-`Z` in either case. A `-` directly in front belongs to the number. A wrong radix (`37r1`), a wrong digit (`16rG`) or a missing one (`16r`) is a compile error.
- **Integers have no size limit.** A literal may have up to 10,000 characters.
- **Exponent:** `e` or `E`, an optional sign, and at least one digit. The number is always a `Float`.
- A `Float` prints in the shortest form that reads back as the same number.
- **There is no NaN and no infinity.** Arithmetic that overflows or is undefined raises an error, and a literal such as `1e309` is a compile error ("Float literal out of range"). So `Float` has no `isNaN` and no `isInfinite`. Where an API takes an unbounded limit, such as a supervisor's `shutdown`, use the Symbol `#infinity`.
- `beamtalk fmt` keeps the form that you wrote.

## Binaries

A `Binary` is a collection of bytes. `at:` counts from 1 like every collection, `byteAt:` and `part:size:` from 0 like Erlang.

```beamtalk
bin := Binary fromBytes: #(1, 2, 3, 4, 5)
bin size                                 // => 5
bin at: 1                                // => 1
bin byteAt: 0                            // => 1
(bin part: 1 size: 3) toBytes            // => #(2, 3, 4)   // copies nothing
(bin concat: <<6, 7>>) toBytes           // => #(1, 2, 3, 4, 5, 6, 7)
(bin select: [:b | b > 3]) toBytes       // => #(4, 5)      // select: answers a Binary
bin inject: 0 into: [:acc :b | acc + b]  // => 15
bin includes: 3                          // => true
bin includesSubstring: <<3, 4>>          // => true
bin indexOf: <<3, 4>>                    // => 3    // from 1, or nil
bin indexOf: <<9, 9>>                    // => nil
```

**Making one:** `Binary fromBytes:` from a list of bytes, `Binary fromIolist: #("hello", " ", "world")`, `Binary empty`, or [`<<…>>`](guide-pattern-matching.md#match), which also takes binaries apart. `Binary serialize: value` and `Binary deserialize: bin` use Erlang's external term format; `deserializeWithUsed:` answers `{value, number of bytes read}`.

### From Bytes to Text

```beamtalk
(Binary fromBytes: #(104, 105)) asString unwrap       // => "hi"
(Binary fromBytes: #(255, 254)) asString isError      // => true
(Binary fromBytes: #(255, 254)) asString error message   // => "Invalid UTF-8 at byte offset 0"
(Binary fromBytes: #(97, 255, 98)) asStringLossy size    // => 3
```

| Message | Answers |
|---|---|
| `asString` | a `Result`, with an error if the bytes aren't UTF-8 |
| `asStringLossy` | always a `String`, with U+FFFD for each invalid sequence |
| `asStringUnchecked` | a `String` without a check. Only for bytes that you know are text |

Bytes stay bytes: a `Binary` is one even if it holds valid text. It prints as text if the bytes are valid UTF-8, and else as hex, `<<FF FE FD>>`; `class` tells which it is.

```beamtalk
text := Binary fromBytes: #(104, 105)
text class          // => Binary
text at: 1          // => 104   // not "h"
(Binary fromBytes: #(255, 254, 253)) printString   // => "<<FF FE FD>>"
```

Erlang calls and `File readBinary:` answer a `Binary` for bytes. String literals, `File readAll:` and strings in JSON are `String`s.

### A String Never Equals a Binary

That holds with the same bytes too, in either order and for both `==` and `=:=`. The hashes differ, so a `Dictionary` with `String` keys doesn't find a `Binary` key. Convert first.

```beamtalk
"abc" == (Binary fromBytes: #(97, 98, 99))        // => false
"abc" == (Binary fromBytes: #(97, 98, 99)) asStringUnchecked   // => true
```

The hint `binary-string-compare` points at a comparison (`==`, `/=`, `=:=`, `=/=`), a key of a `Dictionary(String, V)` or an element of a `Set(String)` that is certainly a raw `Binary`: one made by `Binary fromBytes:`, `fromIolist:`, `withAll:`, `serialize:` or `empty`, by `<<…>>`, a `Digest` hash or a binary file read, a `concat:` or `part:size:` of one, or a local last assigned from one. A value that is only *typed* `Binary` may be a `String`, so it gets no hint, and neither does a `String` key looked up in a `Dictionary(Binary, V)`. Silence it with `@expect binary_string_compare`, or `binary-string-compare = "off"` under `[diagnostics]` in `beamtalk.toml`.

### Binary and String Compared

| Message | On a Binary | On a String |
|--------|-----------|-----------|
| `at:` | byte (from 1) | grapheme (from 1) |
| `size` | bytes | graphemes |
| `do:`, `includes:`, `detect:`, `anySatisfy:`, `allSatisfy:` | bytes | graphemes |
| `collect:`, `select:`, `reject:` | bytes, answer a `Binary` | graphemes, answer a `String` |
| `includesSubstring:` | compares bytes | the same |
| `indexOf:` | byte index (from 1) or `nil` | grapheme index (from 1) or `nil` |
| `byteAt:` | byte (from 0) | the same |
| `part:size:`, `concat:` | bytes, answer a `Binary` | the same |
| `asString`, `asStringUnchecked` | convert | answer the receiver |

## Bitstrings

A `Bitstring` is a sequence of bits that doesn't fill whole bytes. It comes from `<<…>>` or from a `/bitstring` (or `/bits`) segment in a pattern, which takes the bits that are left:

```beamtalk
tail := <<234>> match: [<<_:3, rest/bitstring>> -> rest]
tail class                // => Bitstring
tail bitSize              // => 5
tail toBits               // => #(0, 1, 0, 1, 0)  // most significant bit first
tail printString          // => "<<10:5>>"
tail asBinary isError     // => true
<<1, 2>> bitSize          // => 16                 // a Binary has bitSize too
tail size                 // => ERROR: a Bitstring is not byte-aligned (5 bits)
```

- `concat:` joins the bits. The answer is a `Binary` if they fill whole bytes, else a `Bitstring`. A `String` joins by its bytes. The other way round, `aBinary concat: aBitstring`, is a `type_error`.
- `asBinary` always answers a `Result error:` of the kind `#unaligned_bitstring`. Nothing is padded or cut.
- `==`, `=:=` and `hash` go by the content.
- The messages of `Binary` and `Collection` that work on bytes (`size`, `do:`, `at:`, `asString`, `collect:`, …) raise `does_not_understand`.
- If the bits fill whole bytes, the value is a `Binary`. `isKindOf: Binary` and `:: Binary` are false for a `Bitstring`.

## Limits of the Source Text

- A source file is UTF-8. A byte-order mark at the start is ignored, and line ends may be CRLF.
- Comments start with `//`. There are no block comments: `/*` is a compile error.
- Brackets and other nested forms (`( )`, `[ ]`, `{ }`, `#( )`, `#[ ]`, `#{ }`, `<< >>`, interpolation, type annotations, patterns, chains of `**`) nest at most 64 levels deep, the statement included. The error is `Expression nesting is too deep (maximum 64 levels)`.
- One expression may be 512 levels deep. That also limits a flat chain, `a + b + c …`.

## What It Is in Erlang

| Beamtalk | Erlang |
|----------|--------|
| `"世界"` | `{beamtalk_string, <<228,184,150,231,149,140>>}`: a tagged UTF-8 binary, no charlist |
| `$a` | `97` |
| a `Binary` | a binary, `<<1, 2>>` |
| a `Bitstring` | a bitstring, `<<2:3>>` |
| messages that count graphemes | the module `string` |

What happens to strings and charlists in a call to Erlang is in [Strings at the FFI boundary](beamtalk-native-erlang.md#strings-at-the-ffi-boundary). A charlist that is the whole answer of a call becomes a `String`. To pass one, use a list of code points: for ASCII text `"42" toBytes` is one.
