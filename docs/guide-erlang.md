# Calling Erlang

Part of the [language guide](beamtalk-language-features.md): calls to Erlang modules, what they answer, how they fail, and how they are typed.

| You want | Use |
|---|---|
| to call an Erlang function | `Erlang lists reverse: xs` |
| to handle `{ok, V}` and `{error, R}` | the call answers a [`Result`](#ok-and-error-become-a-result) |
| to handle an Erlang exception | [`on:do:`](#exceptions) |
| the Erlang term behind an error | [`e reason`](#reason-and-details) |
| better types than the module's `-spec` gives | [a stub file](#type-stub-files) in `stubs/` |
| a whole class or actor written in Erlang | [`native:`](beamtalk-native-erlang.md#native-stateless-objects--native-for-object) |

## Calls

`Erlang` followed by the name of a module, then a message:

```beamtalk
Erlang lists reverse: #(3, 2, 1)               // => #(1, 2, 3)
Erlang maps merge: #{#a => 1} with: #{#b => 2} // => #{#a => 1, #b => 2}
Erlang erlang node class                       // => Symbol

crypto := Erlang crypto                        // keep the module for several calls
(crypto strong_rand_bytes: 16) size            // => 16
```

- **The first keyword is the name of the function.** The values are its arguments in order, and the other keywords are free: `Erlang maps merge: a with: b` calls `maps:merge(A, B)`. A unary message calls a function without arguments.
- A function that doesn't exist raises `does_not_understand`, a wrong number of arguments `arity_mismatch`.
- Strings, charlists and sets change form on the way: see [Strings at the FFI boundary](beamtalk-native-erlang.md#strings-at-the-ffi-boundary).
- **`undefined` stays `#undefined`.** It doesn't become `nil`, so `ifNil:` doesn't catch it. Its type is `Symbol`, or `#undefined` in a union of at most 16 atoms.

It is good style to wrap such calls in class methods:

```beamtalk
typed Object subclass: TextFile
  class read: path :: String -> Result(Binary, Exception) =>
    Erlang file read_file: path

(TextFile read: "/nonexistent") isError   // => true
```

## Ok and Error Become a Result

```beamtalk
path := File tempDirectory ++ "/beamtalk_guide.txt"
Erlang file write_file: path with: "data"            // => Result ok: nil
content := Erlang file read_file: path
content value                                        // => "data"
content map: [:bytes | bytes size]                   // => Result ok: 4
Erlang file delete: path                             // => Result ok: nil

missing := Erlang file read_file: "/nonexistent"     // => Result error: enoent
missing isError                                      // => true
missing error reason                                 // => #enoent
missing ifOk: [:bytes | bytes size] ifError: [:e | 0]   // => 0
```

| Erlang returns | You get |
|---|---|
| `{ok, Value}` | `Result ok: Value` |
| `{error, Reason}` | a `Result error:` with an Exception. `r error reason` is `Reason` |
| `ok` | `Result ok: nil` |
| `error` | a `Result error:` with an Exception whose `reason` is `nil` |
| a charlist | a `String`, also as `Value` or `Reason` above |
| anything else, also `{ok, A, B}` | the value itself |

- **Compare `r error reason` with a Symbol, not `r error`.** `r error =:= #closed` is always false, since `r error` is an Exception. The compiler warns about it, for `==`, `=:=`, `/=` and `=/=` with any Exception. Silence it with `@expect type`. In a `Result error: #closed` that Beamtalk code made, `r error` is the Symbol itself.
- **Only the answer of a call is converted.** A message from an Erlang process stays a tuple: use `Result fromTuple: aTuple`.
- **The type** is `Result(T, Exception)`, whatever the `-spec` says about the reason, or `Result(T, Error)` if it is a `#beamtalk_error{}`. `ok` alone gives `Result(Nil, Exception)`, `error` alone `Result(Dynamic, Exception)`.
- **Enumerations with `ok` or `error` in them are typed wrongly.** `text | json | xml` in a `-spec` gives the type `#text | #json | #xml`, as it should. But `ok | error | pending` gives `#ok | #error | #pending`, while a returned `ok` still arrives as `Result ok: nil` and `error` as a `Result error:`. Code that compares with `#ok` passes the type checker and never matches. Handle these two as a `Result`.

```beamtalk
Result fromTuple: {#ok, 3}          // => Result ok: 3
```

## Exceptions

A function either returns or raises, and you handle the two in different ways:

| The function | You get | Handle it with |
|---|---|---|
| returns `{ok, V}` or `{error, R}` | a `Result` | `isOk`, `value`, `andThen:`, `ifOk:ifError:` |
| raises `error:Reason` | an exception: `TypeError` if the arguments don't fit (`badarg`, `badarith`, no clause of the function matches), `RuntimeError` for others | `on:do:`, `ensure:` |
| raises `exit:Reason` | the exit, unchanged. `on:do:` can catch it as `ExitError` | a supervisor, or `on:do:` |
| raises `throw:Term` | the throw, unchanged. `on:do:` can catch it as `ThrowError` | `on:do:` |

```beamtalk
[Erlang erlang atom_to_list: 3] on: TypeError do: [:e | e message]
// => "Type error in 'atom_to_list' on ErlangModule"
[Erlang erlang exit: #foo] on: ExitError do: [:e | e reason]     // => #foo
[Erlang erlang throw: #foo] on: ThrowError do: [:e | e reason]   // => #foo
```

- `ExitError` and `ThrowError` are subclasses of `BEAMError`. An exit has the `kind` `#erlang_exit`.
- `Erlang erlang exit: #killed` really ends the process, unless it is caught.
- `e` has the type of the class after `on:`, here `TypeError`.
- **The same function can do both.** `File readAll:` answers a `Result error:` for a missing file and raises for a path that is no String. An exception isn't part of a method's type, a `Result` is.
- **The message names `ErlangModule`** and the function, since the call doesn't know your class. An error from a [`native:`](beamtalk-native-erlang.md#error-context-class--selector-vs-erlang-mfa) method names the method and says what came: `` `take:` got -1. … ``.

### Reason and Details

`message` is text for people. For code there are `reason`, the Erlang term behind the error, and `details`, a Dictionary with Symbols as keys:

```beamtalk
(Erlang string to_integer: "abc") ifError: [:e | e reason]           // => #no_integer
[Erlang erlang error: #econnreset] on: Exception do: [:e | e reason] // => #econnreset
[#(1, "x") sum] on: TypeError do: [:e | e reason]                    // => #badarith
(File readAll: "missing.txt") error reason                           // => #enoent
(File readAll: "missing.txt") error details at: #path                // => "missing.txt"
(Binary fromBytes: #(104, 101, 255)) asString error details at: #offset   // => 2
[Error signal: "boom"] on: Error do: [:e | {e reason, e details}]    // => {nil, #{}}
[Error signal: "closed" reason: #econnreset] on: Error do: [:e | e reason]   // => #econnreset
```

- **`reason`** is an atom, a tuple or another term, and `nil` if there is none, as after `Error signal:` and `self error:`. A charlist arrives as a `String` (inside a tuple it stays a `List`).
- The standard library keeps it too when it gives an error a `kind` of its own: a failed `File readAll:` has the kind `#file_not_found` and the reason `#enoent`. The reason of a failed `Json parse:` is the parser's term, that of a wrong `Regex from:` is `{message, position}`. After `unwrap` of a `Result error: #sym`, it is `#sym`.
- **`signal: message reason: term`**, sent to an exception class, attaches any value to your own error. It survives the way to another process, and reports print it as `Reason:`. Its type is `Object | Nil`, so test it before use. There is no `error:reason:`.
- **`details`** is empty if nothing was recorded. Texts in it are `String`s, an absent value is `nil`, a nested Beamtalk error an Exception. Other values are the Erlang terms as they are.

### Raising Again

- `e pass` raises the same failure again, as the same kind (`error`, `exit` or `throw`), with its reason and stack trace. So `exit: #normal` still ends the process normally. The stack trace has the number of arguments instead of their values.
- `e signal` raises a new error with a new stack trace. An exit or throw keeps its class, `ExitError` or `ThrowError`, but a process that it ends has crashed, also with `exit: #normal`.
- `pass` on an exception that was never caught acts like `signal`.

```beamtalk
again := [[Erlang erlang exit: #shutdown] on: Exception do: [:e | e pass]]
again on: ExitError do: [:e | e reason]   // => #shutdown
```

**In an actor:** in a cast, in `handleInfo:` and in a `continueWith:` step, an exit with `#normal` or `#shutdown` stops the actor with that reason, and `onExit:` gets it. Every other failure, also an exit with `{#shutdown, term}`, is a crash with the exception and its stack trace. A [`native:`](beamtalk-native-erlang.md#native-actors--native-and-self-delegate) actor stops with the reason of the exit as it is, like every `gen_server`.

## Types of Erlang Calls

The compiler reads the `-spec` of the function, with the types of the elements of lists and tuples:

| Erlang spec | Beamtalk type |
|-------------|------------------------|
| `[integer()]` | `List(Integer)` |
| `[{atom(), pos_integer(), atom()}]` | `List(Tuple(Symbol, Integer, Symbol))` |
| `{atom(), binary()}` | `Tuple(Symbol, Binary)` |
| `[term()]`, `tuple()` | `List`, `Tuple` |
| `undefined` | `Symbol` |
| `text \| json` | `#text \| #json` |

```beamtalk
typed Value subclass: Clock
  yearIn: now :: Tuple(Tuple(Integer, Integer, Integer), Tuple) -> Integer =>
    date := now at: 1        // Tuple(Integer, Integer, Integer)
    date at: 1               // Integer

  year -> Integer => self yearIn: Erlang calendar local_time

Clock new yearIn: {{2026, 5, 17}, {12, 0, 0}}   // => 2026
```

`at:` with an integer literal has the type of that element. With a variable, with a number that is out of range, or on a `Tuple` without element types it is `Dynamic`, and there is no warning.

### Type Stub Files

If the `-spec` of a function is missing or too vague, write its type in a `.bt` file in the directory `stubs/` of your project:

<!-- btskip: 'declare native:' is only valid in the stubs/ directory -->
```beamtalk
/// Type declarations for the Erlang module `lists`.
declare native: lists
  reverse: list :: List(T) -> List(T)
  seq: from :: Integer to: to :: Integer -> List(Integer)
  member: elem :: T in: list :: List(T) -> Boolean

declare native: erlang
  node -> Symbol
```

`beamtalk generate stubs lists maps string` writes a first version of such files to `stubs/` from the compiled modules.

- A signature looks as in a protocol: the types and the return type are optional, and there is no `=>`. The types may name your protocols and type aliases, also as `Engine & Named`. Arguments are checked as in a send to a method.
- `beamtalk build` and `beamtalk lint` read `stubs/` by themselves. A stub counts for this function with this number of arguments only; the others keep the type from the `-spec`.
- A stub for a function that the module doesn't export gives a warning in the stub file.
- Your project's stubs come first, then those of its dependencies, then those of the Beamtalk distribution.
- `declare native:` is a compile error outside `stubs/`. `declare` is an ordinary name everywhere else.

### Specs in Your Own Erlang Modules

For a function in `native/` that answers a `Result` or takes an exception, use these types in the `-spec` instead of `map()`:

| Type | Meaning |
|------|-------------|
| `beamtalk_result:t()` | any `Result` |
| `beamtalk_result:t(OkType, ErrType)` | a `Result` with known types |
| `beamtalk_error:t()` | an exception, as Beamtalk sees it |

```erlang
-module(mylib).
-export([readConfig/1]).
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-spec readConfig(binary()) -> beamtalk_result:t(binary(), beamtalk_error:t()).
readConfig(Path) ->
    case file:read_file(Path) of
        {ok, Bin} ->
            beamtalk_result:from_tagged_tuple({ok, Bin});
        {error, Reason} ->
            Err0 = beamtalk_error:new(io_error, 'MyLib', 'readConfig:'),
            Err1 = beamtalk_error:with_details(Err0, #{path => Path, reason => Reason}),
            beamtalk_result:from_tagged_tuple({error, Err1})
    end.
```

The compiler reads the first two as `Result` without the types in it, and an exception as a map with the key `#error`. So declare the full types in the Beamtalk method that wraps the call. Module names that start with `beamtalk_` are reserved.
