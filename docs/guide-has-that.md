# You Would Write This, Beamtalk Has That

Part of the [language guide](beamtalk-language-features.md): what is often written by hand, and what exists for it.

What was often written by hand in the Beamtalk packages we looked at, and what exists for it. The comment shows what one writes; the code below it is what to write instead.

**Values that may be nil**

```beamtalk
name := "Ada"
// name isNil ifTrue: [nil] ifFalse: [name size]
name ifNotNil: [:n | n size]                              // => 3
name ifNil: ["nobody"] ifNotNil: [:n | n uppercase]       // => "ADA"
```

**Decoded JSON.** A path is for one value. A map pattern is for values that belong together: it checks keys and types in one step, and `?` marks a key that may be missing.

```beamtalk
pull := #{"id" => 7, "head" => #{"sha" => "4a81"}}        // what Json parse: answers, unwrapped
// (pull at: "head" ifAbsent: [#{}]) at: "sha" ifAbsent: [""]
pull atPath: #("head", "sha") ifAbsent: [""]              // => "4a81"
pull match: [
  #{"id" => id :: Integer, ?"title" => title :: String = "untitled"} -> "{id}: {title}";
  _ -> "not a pull request"
]
// => "7: untitled"
```

**Lists**

```beamtalk
words := #("pear", "fig", "apple", "fig")
// all := #(). words do: [:w | w size > 3 ifTrue: [all := all add: w uppercase]]
words select: [:w | w size > 3] |> collect: [:w | w uppercase]    // => #("PEAR", "APPLE")
words withoutDuplicatesBy: [:w | w]                       // => #("pear", "fig", "apple")
(words groupBy: [:w | w size]) at: 3                      // => #("fig", "fig")
words join: ", "                                          // => "pear, fig, apple, fig"
```

**An error that ends the method.** To pass it on, write `[:e | ^Result error: e]`. A chain of steps that can each fail is `andThen:` and `map:`.

```beamtalk
Object subclass: Settings
  // text := File readAll: path. text isError ifTrue: [^"none"]. ... text unwrap size
  class describe: path :: String -> String =>
    text := (File readAll: path) valueOrDo: [:e | ^"none: {e message}"]
    "{text size} characters"
```

**Later, and when another actor ends.** A plain `Actor` is enough: no `handleInfo:`, no Erlang timer. For an answer that takes long, `(self ask: agent then: #answered:) run: prompt` brings it to `answered:` as a `Result`, and the actor goes on meanwhile.

```beamtalk
Actor subclass: Poller
  state: looks :: Integer = 0
  state: ends :: List(Symbol) = #()

  // Timer every: 1000 do: [...]
  look -> Timer =>
    self.looks := self.looks + 1
    (self after: 1000) look

  follow: job :: Actor -> Reference => self watch: job then: #ended:reason:

  ended: _job :: Actor reason: reason :: ExitReason =>
    self.ends := self.ends add: reason kind

  looks -> Integer => self.looks
```

**Catching only what you mean.** `ConcurrencyError` says that the other actor is gone or didn't answer in time. Where you do catch every `Error`, log it.

```beamtalk
gone := Poller spawn
gone stop
// [gone looks] on: Error do: [:_ | 0]     also hides a misspelt message
[gone looks] on: ConcurrencyError do: [:_ | 0]            // => 0
```

**One of a few names.** A case that is missing, now or after the `type` grows, doesn't compile. This works for `Result` and for a union of classes too.

```beamtalk
type Phase = #waiting | #running | #done

Object subclass: PhaseText
  // phase :: Symbol, and match: [...; _ -> "?"]
  class for: phase :: Phase -> String =>
    phase matchExhaustive: [#waiting -> "waits"; #running -> "runs"; #done -> "is done"]
```

**Waiting in a test.** Where the actor answers, call it and don't wait at all.

```beamtalk
TestCase subclass: WaitingTest
  // Timer sleep: 100, or a loop with a deadline
  testSomethingHappensSoon =>
    done := AtomicCounter new: #waitingExample
    Timer after: 10 do: [done increment]
    self waitUntil: [done value =:= 1]
```

**Parts of a tuple, kinds of a value, another try**

```beamtalk
// pair at: 1, pair at: 2
{front, back} := {"a", 2}
// (back isKindOf: Integer) ifTrue: [...] ifFalse: [...]
back match: [n :: Integer -> n + 1; s :: String -> s size; _ -> 0]    // => 3
// a loop with a counter and Timer sleep:
policy := RetryPolicy new: #{#initialInterval => 10, #maximumAttempts => 3}
(policy do: [:attempt | 6 / attempt]) unwrap              // => 6.0
```

**A slot that is set once** is `late state: socket :: Integer`, not `Integer | Nil = nil` with a nil test at each use. Keep `T | Nil` where nil is a state of its own, such as a slot that empties again.

**Before you call Erlang:** `File` reads, writes, renames, deletes and measures files; `System findExecutable:` finds a program; `Time monotonic: #millisecond` is a clock for measuring; `Random secureBytes:` makes secrets; `"\n"` is a new line.
