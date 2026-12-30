# ADR 0173: A Map Pattern Inside a Map Pattern

## Status
Accepted (2026-12-28), BT-7309. Proposed the same day.

The owner agreed to the four recommendations under "Open Questions": only maps
as a value, `?` only at the top level, `:=` stays as it is, and the library gets
a path reader. BT-7319 (`nil`, `true` and `false` as a value) came first and is
done; then the path reader (BT-7323), then this ADR (BT-7324).

A follow-up to [ADR 0155](0155-optional-keys-in-map-patterns.md), which named
nested map patterns as a separate gap.

## Context

### The problem

JSON is nested, but a map pattern reads only one level. The value of a key may be
a variable, `_`, a literal or `x :: T`. A second map there is a syntax error:

```beamtalk
pull match: [
  #{"head" => #{"sha" => sha :: String}} -> sha;
  _ -> ""
]
// error: Map pattern value must be a variable, '_', or a literal
```

The other direction already works: a map pattern may stand inside a tuple, a
list or `Result ok:` in a `match:` arm, to any depth. Only a map directly inside
a map is refused.

beamtalk-factory reads GitHub, GitLab, Linear and two kinds of agent, and works
around this in three ways (commit `9de8ab48`, `src` and `cli/src`):

- **Helpers that walk.** The same step, "if it is a `Dictionary`, take the key, else
  nil", is written seven times. Four of them walk a whole path: `ForgeJson
  at:in:`, `JsonPath in:at:`, `Linear in:at:` and `RunEvent itemType:`. The first
  three, with the list forms of two of them, are called 25 times with a path of
  two or more keys. They answer an untyped value, which the caller has to test
  again.
- **A method per level.** `MessageText in:` matches the outer map and calls
  `inItem:`, which matches the inner one.
- **`at:ifAbsent:` and a `match:`** for each level.

### What happens today

Tried with 0.12.0-edge+d738e36:

- Required keys lower to a native Erlang map pattern. Nested `x :: T` tests are
  taken out and run after the shape has matched, in source order, before the
  `when:` guard.
- In `:=`, each key is one lookup. A missing required key raises `key not found`,
  and a value that isn't a map raises `expected a Dictionary but got a non-map
  value`. `x :: T` is a trusted annotation there (BT-5284).
- An optional key (`?"k" => v`) is allowed only in a map pattern that is the whole
  arm or the whole target of `:=`. "Optional" means absent, not nil: a present
  `nil` fails `?"k" => x :: T`.
- Type checking already follows a map pattern at any depth inside a tuple. A
  variable gets the type that the shape (ADR 0147) gives its place, and a key that
  a closed shape doesn't have draws "This pattern can never match".

### Constraints

- A pattern matches as a whole, but in the workaround each missing part is empty
  by itself. The rule has to say how to write the second.
- JSON says "nothing" with `null`, which is decoded as `nil`. GitHub sends
  `"repo": null` for a pull request whose fork was deleted. The key is present.
- `:=` is narrower than an arm already. A map that is the whole target takes only
  variables, `_` and `x :: T`, no literals, and a tuple there can't hold a map.

## Decision

**In a `match:` arm, the value of a required key in a map pattern may itself be a
map pattern, to any depth.**

```text
MapPatternPair := Key '=>' Value                        // required
                | '?' Key '=>' OptValue [ '=' Default ] // optional, unchanged
Value          := variable | '_' | literal | variable '::' Class | '_' '::' Class
                | MapPattern                            // new, in an arm only
```

(In an arm, BT-7319 adds `nil` to the literals and makes a bare `true` or `false`
an error, as it is for a whole arm. The tests are `_ :: True` and `_ :: False`. See
below.)

Nothing else changes. In particular:

- **Only maps are new.** Lists, tuples, arrays and `Result ok:` stay refused as a
  value. Bind the value and match it in the arm's body.
- **`?` stays at the top.** An optional key is refused inside a nested map, and
  the value of an optional key can't be a map pattern. An optional key beside a
  nested map is fine: `#{"head" => #{"sha" => sha}, ?"draft" => draft}`. The inner
  variables always have a value, because the outer key is required.
- **`:=` stays as it is.** Two statements say the same, and work today:

  ```beamtalk
  #{"head" => head} := pull
  #{"sha" => sha} := head
  ```

### Choosing by what is inside

This is where a nested pattern gains most. `MessageText`
(`src/run/message_text.bt:16-27`) today:

```beamtalk
class in: event :: Dictionary -> String | Nil =>
  (event at: "raw" ifAbsent: [nil]) match: [
    #{"type" => "result", "result" => text :: String} -> text;
    #{"method" => "item/completed", "params" => params :: Dictionary} -> self inItem: params;
    _ -> nil
  ]

class inItem: params :: Dictionary -> String | Nil =>
  (params at: "item" ifAbsent: [nil]) match: [
    #{"type" => "agentMessage", "text" => text :: String} -> text;
    _ -> nil
  ]
```

After, as one method, in the form the formatter gives it:

```beamtalk
class in: event :: Dictionary -> String | Nil =>
  event match: [
    #{"raw" => #{"type" => "result", "result" => text :: String}} -> text;
    #{
      "raw" => #{
        "method" => "item/completed",
        "params" => #{"item" => #{"type" => "agentMessage", "text" => text :: String}}
      }
    } -> text;
    _ -> nil
  ]
```

`RunEvent itemType:` (`src/run/run_event.bt`), a walk over four keys, becomes:

```beamtalk
event match: [
  #{"raw" => #{"params" => #{"item" => #{"type" => type}}}} -> type;
  _ -> nil
]
```

### Reading parts that may be missing

> What has to be there together goes into one pattern. What may be missing by
> itself gets a `match:` of its own.

This replaces the per-part `nil` handling of the workaround. `FoundPull from:`
(`src/push/found_pull.bt:16-43`) today:

```beamtalk
class from: pull :: Object -> FoundPull =>
  get := [:value :: Object :key :: String |
    value match: [
      d :: Dictionary -> d at: key ifAbsent: [nil];
      _ -> nil
    ]
  ]
  head := get value: pull value: "head"
  repository := get value: (get value: head value: "repo") value: "full_name"
  // ...
  #head => "{self text: repository}:{self text: (get value: head value: "ref")}",
  #commit => (self text: (get value: head value: "sha")),
```

With this ADR, and without `get` and `text:`:

```beamtalk
class from: pull :: Object -> FoundPull =>
  head := pull match: [
    #{"head" => #{"ref" => ref :: String, "repo" => #{"full_name" => name :: String}}} ->
      "{name}:{ref}";
    _ -> ""
  ]
  commit := pull match: [
    #{"head" => #{"sha" => sha :: String}} -> sha;
    _ -> ""
  ]
  // state, url and mergedAs read `pull` the same way, one level deep (possible today)
```

The pull request whose fork was deleted:

| `pull` | `head` today | `head` after | `commit`, today and after |
|---|---|---|---|
| complete | `"acme/app:fix"` | `"acme/app:fix"` | `"c1"` |
| `"repo" => nil` (fork deleted) | `":fix"` | `""` | `"c1"` |
| `"head" => nil`, or no `head` | `":"` | `""` | `""` |
| `ref` missing | `"acme/app:"` | `""` | `"c1"` |
| `sha` missing | `"acme/app:fix"` | `"acme/app:fix"` | `""` |
| not a dictionary | `":"` | `""` | `""` |

The commit survives the deleted fork, because it has its own `match:`. `head`
becomes `""` rather than half a name. The method gets typed and loses both
helpers, but it isn't shorter: 30 lines instead of 28. The only reader of `head`
compares it with `<owner>/<name>:<branch>`, so neither half a name nor `""` ever
matches.

### In the REPL (proposed)

```text
> pull := #{"head" => #{"sha" => "c1", "repo" => nil}}
> pull match: [#{"head" => #{"sha" => sha}} -> sha; _ -> "none"]
=> "c1"
> pull match: [#{"head" => #{"repo" => #{"full_name" => n}}} -> n; _ -> "none"]
=> "none"
```

### Semantics

- **Order.** The whole shape has to match first, at every level. Then the type
  tests run in source order, left to right and into nested maps, and then the
  `when:` guard, with every variable in scope.
- **A miss at any level goes to the next arm.** A value on the way that is `nil`
  or not a map is a miss, not an error.
- **Other keys are ignored** at every level. So `"a" => #{}` matches any map under
  `"a"`, not only an empty one, as `#{}` does for a whole arm today. (Since
  BT-7403 "any map" is any `Dictionary`: `#{}` matches no `Value`, and no map
  pattern matches an `Array`, a `Set` or a `Bag`, whose keys are the runtime's own.
  Since BT-7449 that holds for every value that the runtime builds: a map pattern
  reads only fields that a class declares.)
- **Tagged maps.** A nested map pattern also matches a `Value` that has those
  fields, as one inside a tuple does today. It looks at the stored keys only, so
  a field that a hot reload added later is not filled in, although it is for the
  outermost map (`patterns/old_values.rs`). With an optional key beside it, the
  outermost value must be a plain `Dictionary`; the nested one needn't be.
- **A name binds once** in the whole pattern. Two nested `"id" => id` are the
  existing error "Variable 'id' is bound multiple times in pattern". The same *key*
  may stand twice, as in a flat pattern today, and then both have to match.

### Types

No new rule. Each nested map is checked against the type at its place:

- Over `#{#head => #{#ref => String}}`, `#{#head => #{#ref => r}}` binds `r` as a
  `String`. Shapes have only symbol keys, so for JSON the type comes from
  `x :: T`; without it the variable is `Dynamic`.
- `#{#head => #{#reff => r}}` over that shape warns `` `#reff` is not a key of
  #{#ref => String} ``, "This pattern can never match. Did you mean `#ref`?".
- A map pattern over a type that isn't a map, such as `String`, draws no warning
  today at any level. That stays as it is.
- **`matchExhaustive:`** is unchanged. It refuses every scrutinee whose type is a
  shape, and a map pattern never covers a case by itself. `Result ok: #{...}`
  still needs a `Result ok: _` beside it.

### Mistakes

```beamtalk
#{"head" => #{?"sha" => sha}} -> sha
// error: optional keys are supported only in a top-level map pattern
//   hint: read a part that may be missing in a `match:` of its own

#{?"head" => #{"sha" => sha}} -> sha
// error: an optional key must bind a variable or a type pattern, not a map pattern
//   hint: make the key required, and let another arm handle its absence

#{"nodes" => #(first | _)} -> first
// error: Map pattern value must be a variable, '_', a literal or a map pattern
//   hint: bind the value and match it in the arm's body

#{"head" => #{"sha" => sha}} := pull
// error: a map pattern inside a map pattern is supported only in a `match:` arm
//   hint: bind the inner map first, then take it apart in a second `:=`
```

All four are errors today too, but with other words and mostly several at once,
because the parser stops in the middle of the value. Once it reads the nested
map, the first message comes from the check that exists and needs only the hint. The
second needs "not a map pattern" for "not a literal", and its own hint. For the
third, the parser should skip to the end of the entry, as it does for a bad
default. The fourth has to be reported
by the parser for every form of `:=`, also with `::` inside and for a map in a
`#(h | t)` target. Without that, `check` finds nothing and the code generator
refuses it, or it works in one form only. A wrong key (`#{sha => s}`) or a
missing brace is reported at the nested place with the messages that exist.

In `:=` the third message names what a map takes there instead: a variable, `_` or
`x :: T`. A nested map with `?` in a `:=` target gets the fourth message only,
because the hint of the first doesn't help there.

**`nil` as a value has to be fixed first (BT-7319).** `#{"repo" => nil}` matches
*any* value today, because `nil` is read as a variable's name; so are `true` and
`false`. Nobody is warned. The factory has two such arms, such as `Result ok:
#{"missions" => true}` (`cli/src/mission_command.bt:46`), which also accept
`false`. With nested patterns `#{"head" => #{"repo" => nil}} -> ...` is the obvious
way to ask for the deleted fork, and it would match every pull request that has a
`repo`.

### Formatting

No new rule. The formatter already breaks a nested map that doesn't fit into one
pair per line, as it does inside a tuple. The `MessageText` example above is its
output.

## Prior Art

| Language | Map in a map pattern | A part that may be missing |
|---|---|---|
| Erlang | Yes: `#{head := #{sha := S}}` | Another clause |
| Elixir | Yes: `%{"head" => %{"sha" => s}}` | Another clause, or `get_in` |
| Python (`match`) | Yes: `{"head": {"sha": s}}` | Another `case` |
| Gleam | No patterns over `Dict`; JSON goes through decoders | The decoder says so |
| Rust | No patterns over `HashMap`; struct patterns nest | `Option`: `Some(..)` and `None` patterns |
| Clojure | Yes, in `let`; doesn't fail by default | The variable is `nil`, or its `:or` default |
| JavaScript | Yes, in destructuring | `undefined`, or a default per level; `null` raises |
| Smalltalk | No patterns. NeoJSON has `atPath:` | `nil` |

We take the Erlang rule, which Elixir and Python share: a nested pattern matches
whole or not at all, and another arm says what to do instead. The Erlang, Elixir,
Python, Rust and JavaScript cells were run with the deleted fork, or its
equivalent, as the example; the others come from their documentation.

JavaScript shows what optional nested keys lead to.
`const {head: {sha} = {}} = pull` copes with a missing `head`, but raises for
`head: null`. The default fills an absent key, not a null one, and ADR 0155
decided the same for Beamtalk.

## User Impact

- **Newcomer.** The pattern looks like the data. That a map could hold a literal
  but not a map was the surprise.
- **Smalltalk developer.** `at:ifAbsent:` stays. A nested pattern replaces a chain
  of them, not a message.
- **Erlang or Elixir developer.** It does what they expect, except in `:=`, where
  it takes two statements. The generated Core Erlang is the nested map pattern
  they would write.
- **Operator.** No new runtime code. An arm that doesn't match costs one native
  match, not a walk per part.
- **Tooling.** The syntax tree doesn't change: a pair's value is already any
  `Pattern`.

## Steelman Analysis

### A path reader in the library instead (the strongest case against)

```beamtalk
sha := pull at: #("head", "sha") ifAbsent: [""]     // not a real method
```

- 🎩 **Smalltalk purist**: "It is a message. NeoJSON has had `atPath:` for years."
- 🧑‍💻 **Newcomer**: "One line for one value. The pattern takes four, with `_ -> ""`."
- 🏭 **Operator**: "Each part is empty by itself, which is what API data needs."
- **The evidence is partly on its side.** Every one of the 25 path calls reads one
  value. Most would stay calls, and one library method would remove the three
  helper classes' walks at once. `FoundPull from:` gets no shorter with patterns;
  of the code looked at, `MessageText` and `RunEvent itemType:` do.
- **Why not instead:** a path answers an untyped value, so `"sha" => 5` gets
  through unless the caller tests it. It can't choose between arms by what is
  inside, as `MessageText` does, nor bind two parts that belong together, as `ref`
  and `full_name` do. And the refusal is odd by itself, since a tuple in the same
  place may hold the map. The two don't compete: the path reader comes as well
  (BT-7323).

### Optional keys at every level

```beamtalk
#{?"head" => #{?"sha" => sha, ?"repo" => #{?"full_name" => name}}} := pull
```

- 🎨 **Language designer**: "`?` should mean the same everywhere. 'Top level only'
  is a wart."
- 🧑‍💻 **Newcomer**: "One statement reads everything, as in JavaScript or Clojure."
- **Why not now:** it wouldn't handle the example. With ADR 0155's rule a present
  `nil` is not absent, so `"repo" => nil` fails the whole pattern, and the commit
  is lost with it. It would only work if `nil` counted as absent here and nowhere
  else. It also needs answers to what the inner variables hold, and a lookup with
  its own test per level.

### Any pattern as a value

- ⚙️ **BEAM veteran**: "Erlang doesn't ask which pattern stands where. Lists and
  tuples would lower natively too."
- **Why not now:** nothing in the factory needs one. JSON has no tuples, and its
  lists are looped over. Arrays and binaries can't be nested in a native pattern at
  all, so the rule would still have exceptions. It can be added later without breaking
  code.

### Tension

Smalltalk developers and newcomers would rather have the path, BEAM developers
the pattern. The decision serves the cases with several values or several arms, and
leaves single values to messages.

## Alternatives Considered

### Leave it
Bind the value and match again. This works, and is today's advice:

```beamtalk
pull match: [
  #{"head" => head} ->
    head match: [
      #{"sha" => sha :: String} -> sha;
      _ -> ""
    ];
  _ -> ""
]
```

Rejected: the fallback is repeated at every level, and an inner miss can't go on
to the next outer arm. The factory wrote helpers rather than this.

### Also in `:=`

```beamtalk
#{"head" => #{"sha" => sha}} := pull
```

It would be nice to have, and a reader may expect it. Not now, for three reasons:

- No case in the factory needs it; all of them are arms.
- It is the larger half of the work: a new lowering, and a wider lookahead to
  recognise such a target.
- It needs decisions of its own. `#{"b" => _} := m` doesn't look at `b` today, and
  `#{} := 5` succeeds (both raise since BT-7403). Must `#{"head" => #{}} := pull` check that there is a
  `head`, and that it is a map? Which error names the level that failed?

It can be added later without breaking code.

### `nil` counts as absent for a nested optional map
It would make optional keys at every level fit JSON. Rejected here: it reverses
"optional means absent, not nil" (ADR 0155, ADR 0147) in one place. If that is
wanted, it should be decided for all optional keys.

## Consequences

### Positive
- Nested JSON is matched and type-tested in one step, and an inner miss tries the
  next arm.
- One exception less: in an arm, a map may stand in a map as it may in a tuple.
- No new syntax, type rule, formatting rule or runtime code.

### Negative
- Parts that may be missing one by one need a `match:` each. That is explicit, but
  not shorter than a helper.
- An arm takes a nested map and `:=` doesn't. `:=` already lacks literals in a map
  and maps in a tuple; this is one gap more.
- "Top level only" for `?` will be met more often, now that there is a level below.
- A pattern that doesn't match doesn't say which level failed.
- Deep patterns get hard to read. Nothing limits them but the formatter's lines
  and the parser's general nesting limit.

### Neutral
- The path helpers in the factory stay useful for single values.
- Lists, tuples and `Result ok:` as a value, optional keys below the top, and
  nested maps in `:=` can all be added later without breaking code.

## Implementation

Size S, one pull request with the label `ci:corpus`, after BT-7319.

To test the claims above, a throwaway build with one extra line in the parser was
run (0.12.0-dev at `3a18054`). `FoundPull`, `MessageText` and `RunEvent
itemType:`, rewritten as above, gave the results in this ADR, and the type checks
and the formatter needed no change. It also showed that step 2 does need work.

1. **Parser** (`parser/patterns.rs`): `parse_map_pattern_value` sends `#{` to
   `parse_pattern`, which has the nesting limit. The messages and hints above, and
   skipping to the end of a bad entry, with the wording for `:=`. The error for `:=` on all of its paths:
   `map_pairs_to_pattern` (`parser/expressions.rs`), and a check of a parsed target
   like `reject_nested_optional_keys`.
2. **Arms with an optional key** (`patterns/optional_map_keys.rs`).
   `hoist_nested_types` takes out the tests at every depth, but
   `generate_optional_map_arm` puts back only one per required pair, and only for a
   direct `x :: T`. In the throwaway build
   `#{"a" => #{"n" => n :: Integer}, ?"b" => b, "c" => c :: Integer}` matched
   `"c" => "s"`: a test was lost without an error. All tests have to be kept, in
   source order.
3. **Tests**: each row of the table above; an inner miss that reaches the next
   outer arm; types, warnings and duplicate names in a nested map; the case in
   step 2, also with the optional key first; a nested `Value`; the parser errors,
   with every form of `:=`; a formatter round trip.
4. **Docs**: `docs/beamtalk-language-features.md`, the table of patterns and
   "Optional Map Keys", with the sentence on parts that may be missing.

Arms without an optional key, and all other passes, already handle a map at any
depth, because a tuple may hold one.

## Migration Path

None. Every program that compiles today means the same. (BT-7319 does change arms
with `=> true`, `=> false` or `=> nil`; that is its own fix.)

## Open Questions for the Owner

Answered on 2026-12-28, each as recommended; see Status.

1. **Only maps as a value, or also lists, tuples and `Result ok:`?** Recommended:
   only maps, until real code needs more.
2. **May `?` stay at the top level only**, with a `match:` per part that may be
   missing? Recommended: yes. Otherwise, whether a `null` counts as absent has to
   be decided first, for all optional keys.
3. **Is it right to leave `:=` out?** Recommended: yes, until code asks for it. The
   two-statement form is short and works today.
4. **Should the library also get a path reader** for single values, such as
   `ForgeJson at:in:`? Recommended: yes, as an issue of its own, whatever is
   decided here. It would replace the walks in three of the factory's classes.

## References
- Related issues: BT-7309 (this), BT-7324 (builds it), BT-7323 (the path
  reader), BT-7292 (the audit, gap 2), BT-7319 (`nil` as a
  value matches anything), BT-7312 (flat JSON in the factory), BT-5344 (optional
  keys), BT-5361 (key warnings in nested patterns), BT-5284 (annotations in `:=`)
- Related ADRs: [0155](0155-optional-keys-in-map-patterns.md),
  [0147](0147-map-shape-types.md), [0107](0107-nil-and-type-patterns-in-match.md)
- Documentation: `docs/beamtalk-language-features.md` § Pattern Matching
- Prior art: [Elixir](https://hexdocs.pm/elixir/patterns-and-guards.html),
  [Clojure](https://clojure.org/guides/destructuring),
  [Gleam](https://tour.gleam.run/everything/),
  [NeoJSON](https://github.com/svenvc/NeoJSON)
