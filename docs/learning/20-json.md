## JSON

Beamtalk's `Json` class handles parsing and generation of JSON data.

## Parsing primitives

`Json parse:` returns a `Result` — unwrap it to get the value:

```beamtalk
(Json parse: "42") unwrap     // => 42
(Json parse: "3.14") unwrap   // => 3.14
(Json parse: "true") unwrap   // => true
(Json parse: "false") unwrap  // => false
(Json parse: "null") unwrap   // => nil
```

## Type mapping

JSON types map to Beamtalk types:

| JSON | Beamtalk |
|------|----------|
| `42` | Integer |
| `3.14` | Float |
| `true` / `false` | Boolean |
| `null` | nil |
| `"text"` | String |
| `[1, 2]` | List |
| `{"k": "v"}` | Dictionary |

```beamtalk
(Json parse: "42") unwrap class    // => Integer
(Json parse: "3.14") unwrap class  // => Float
```

## Arrays

JSON arrays become Lists:

```beamtalk
list := (Json parse: "[1, 2, 3]") unwrap  // => _
list size                                  // => 3
list at: 1                                 // => 1
list at: 3                                 // => 3
```

```beamtalk
(Json parse: "[]") unwrap size  // => 0
```

## Objects and nested structures

JSON objects become Dictionaries with string keys. Since Beamtalk uses
`{...}` for string interpolation, build JSON objects using `Json generate:`
from a Dictionary:

```beamtalk
json := Json generate: #{"name" => "Alice", "age" => 30}  // => _
json class                                                  // => String
obj := (Json parse: json) unwrap                            // => _
obj at: "name"                                              // => "Alice"
obj at: "age"                                               // => 30
obj size                                                    // => 2
```

Nested structures work naturally:

```beamtalk
inner := #{"name" => "Bob", "scores" => #(10, 20, 30)}  // => _
json := Json generate: #{"user" => inner}                 // => _
data := (Json parse: json) unwrap                         // => _
user := data at: "user"                                    // => _
user at: "name"                                            // => "Bob"
scores := user at: "scores"                                // => _
scores size                                                // => 3
scores at: 2                                               // => 20
```

## Generating JSON

`Json generate:` converts Beamtalk values to JSON strings:

```beamtalk
Json generate: 42       // => "42"
Json generate: "hello"  // => """hello"""
Json generate: true     // => "true"
Json generate: nil      // => "null"
```

Collections:

```beamtalk
Json generate: #(1, 2, 3)  // => "[1,2,3]"
Json generate: #()         // => "[]"
```

Every other collection except a Dictionary becomes an array of its elements too.
A Set and a Bag have no promised order:

```beamtalk
Json generate: #[1, #[2, 3]]                  // => "[1,[2,3]]"
Json generate: (1 to: 3)                      // => "[1,2,3]"
Json generate: (Bag withAll: #("a", "a"))     // => "[""a"",""a""]"
```

All elements are written out, so a large Interval or Bag gives a long array.
Write the short form yourself where you want it:

```beamtalk
Json generate: (Bag withAll: #("a", "a")) counts  // => "\{""a"":2}"
```

## Custom classes: `asJson` and `JsonMappable`

`Json generate:` converts your own classes by sending them `asJson`. Write it
by hand, or declare the wire schema and let `JsonMappable` provide it:

```beamtalk
Value subclass: Issue
  uses: JsonMappable
  field: issueId = ""
  field: title = ""
  field: secret = "x"

  class jsonMapping -> JsonMapping =>
    JsonMapping new
      |> mapField: #issueId to: "issue_id"
      |> mapField: #title
```

`mapField:to:using:` also takes a converter block. Unmapped fields (`secret`)
are omitted. Chain the entries with `|>`, not a cascade: `JsonMapping` is a
Value, and a cascade drops every update but the last. A hand-written `asJson`
in the class body still wins over the provided one.

A few rules worth knowing:

- `class jsonMapping` runs once per class. The mapping is cached until a
  class is loaded, reloaded or removed, so it must answer the same mapping
  every time.
- A `nil` field is emitted as `null`. Append `|> omittingNil` to the mapping
  to leave such keys out instead.
- A subclass inherits its parent's mapping. If it declares fields of its own,
  `asJson` raises until it overrides `class jsonMapping`, usually as
  `super jsonMapping |> mapField: #extra`.
- On an actor, a mapped `secretState` slot is emitted as `"[redacted]"`
  unless its entry has a converter, which then sees the real value (so
  any converter on a secret slot puts the secret on the wire).
- A converter's error is re-signalled (same class) naming the field, and an object that
  reappears inside its own JSON (a cycle) makes `Json generate:` raise.

## Pretty printing

`Json prettyPrint:` adds indentation for readability:

```beamtalk
pretty := Json prettyPrint: #(1, 2, 3)  // => _
pretty class                             // => String
```

## Round-tripping

Parse and generate are inverses for simple values:

```beamtalk
(Json parse: (Json generate: 42)) unwrap              // => 42
(Json parse: (Json generate: "hello")) unwrap          // => "hello"
(Json parse: (Json generate: #(1, 2, 3))) unwrap size  // => 3
```

## Error handling

Invalid JSON returns an error Result:

```beamtalk
result := Json parse: "not valid json"  // => _
result isError                          // => true
result isOk                             // => false
```

```beamtalk
(Json parse: "42") isOk  // => true
```

## Summary

**Parsing:**

```text
Json parse: jsonString   → Result<value>
result unwrap            → parsed value (raises on error)
result isOk / isError    → Boolean
```

**Generating:**

```text
Json generate: value       → JSON String
Json prettyPrint: value    → pretty-printed JSON String
```

**Type mapping:** Integer, Float, Boolean, nil, String, List, Dictionary.

## Exercises

**1. Round-trip a dictionary.** Create a dictionary `#{"language" => "Beamtalk", "year" => 2026}`,
convert it to JSON with `Json generate:`, parse it back, and verify both keys
are preserved.

<details>
<summary>Hint</summary>

```text
original := #{"language" => "Beamtalk", "year" => 2026}
json := Json generate: original
parsed := (Json parse: json) unwrap
parsed at: "language"    // => "Beamtalk"
parsed at: "year"        // => 2026
```
</details>

**2. Sum a JSON array.** Parse the JSON string `"[10, 20, 30, 40]"` and compute
the sum of all elements using `inject:into:`.

<details>
<summary>Hint</summary>

```text
nums := (Json parse: "[10, 20, 30, 40]") unwrap
nums inject: 0 into: [:sum :n | sum + n]    // => 100
```
</details>

**3. Handle invalid JSON.** Try parsing `"not valid json"` — what does the
Result contain? How would you provide a fallback value?

<details>
<summary>Hint</summary>

```text
result := Json parse: "not valid json"
result isError    // => true
result isOk       // => false

// Provide a fallback:
value := result isOk ifTrue: [result unwrap] ifFalse: [#{}]
// value => #{}  (empty dictionary as fallback)
```
</details>

Next: Chapter 21 — DateTime & Time
