# Names and Visibility

Part of the [language guide](beamtalk-language-features.md): class names across packages, protected names and `internal`.

| You want | Do this |
|---|---|
| to use a class of your package | write its name. There is no `import` or `export` |
| to use a class of another package | add the package to `[dependencies]` in [`beamtalk.toml`](beamtalk-packages.md#dependencies-section), then write the name |
| to say which package a class is from | `json@Parser`, or `stdlib@Integer` |
| to hide a class, a method or a field from other packages | write `internal` in front of it |
| to change a class of the standard library | wrap the value in a class of your own |

## Class Names

All classes of a package see each other, and so do those of its dependencies. A running system has **one class per name**:

- In a package, and between a package and all its direct and indirect dependencies, a second class of the same name is a compile error, also if no code uses it. A qualified name doesn't help: rename one class, or remove a dependency. See [Collision Detection](beamtalk-packages.md#collision-detection).
- In a workspace, a class that is loaded under an existing name **replaces** the old one, and its actors run the new code from their next message. If the old one came from another package or from a loose file, `workspace.log` has a warning, and the next `:sync` shows it: `Class 'Counter' redefined (was bt@counter, now bt@other_pkg@counter)`.
- So choose names that others won't: `MyAppLogger`, not `Logger`.

How to load and reload classes is in [Loading Code into the Workspace](guide-live-code.md#loading-code-into-the-workspace).

### Protected Names

The classes of the standard library (`Integer`, `String`, `Array`, `Actor`, `Object` and all others) can't be redefined. The compiler warns "Class name `Integer` conflicts with a stdlib class", and loading the class fails with "Cannot redefine stdlib class 'Integer'". Most of them are sealed too, so wrap the value instead:

```beamtalk
Value subclass: SafeInteger
  field: n :: Integer = 0

  divSafe: divisor :: Integer -> Number =>
    divisor =:= 0 ifTrue: [^0]
    self.n / divisor

(SafeInteger n: 6) divSafe: 0     // => 0
```

### Qualified Names

`package@Class` says which package a class is from. It is the same class as the short name. You can use it wherever a class name is: in expressions, for the superclass, in every [type](guide-types.md) and in a [type pattern](guide-pattern-matching.md#type-patterns). There it names protocols and type aliases too:

```beamtalk
stdlib@Value subclass: Celsius
  degrees -> stdlib@Integer => 21

  class name: x :: stdlib@Object -> String =>
    x match: [n :: stdlib@Integer -> "a number"; _ -> "something else"]

Celsius new degrees               // => 21
Celsius name: 3                   // => "a number"
stdlib@Integer == Integer         // => true
```

- The package must be your own, `stdlib` or a declared dependency: otherwise "Unknown package 'json' in superclass reference 'json@Parser'". If the class is from another package, the error is "No class is called `json@Parser`". For a class that no package has, there is only the warning "Unknown superclass".
- In a type, a name that the package doesn't have is an error too. `json@Parser` gives no access to a class that is `internal` in `json`.
- If the compiler can't know the package of a superclass, as for one defined at the prompt, it is checked when the subclass is loaded, or when a superclass that is still missing arrives.
- A single file without a `beamtalk.toml` has no list of packages, so an unknown one isn't reported there.

More is in [Qualified Names](beamtalk-packages.md#qualified-names-packageclass).

## Visibility

Classes, methods and fields are public. `internal` limits one to the package that defines it. For fields see [Internal Fields](#internal-fields).

```beamtalk
// Everybody can use the class, but not the method buildHeaders:
Actor subclass: ApiClient
  state: token = ""

  get: url => {url, self buildHeaders: "text/html"}

  internal buildHeaders: accept => #{"accept" => accept, "token" => self.token}

// Only this package can use the class.
internal Actor subclass: ConnectionPool
  state: connections = #()

  release: conn => self.connections := self.connections add: conn
```

From another package:

| Code | Error |
|---|---|
| uses an internal class, also as superclass | Class 'ConnectionPool' is internal to package 'http' and cannot be referenced from 'my_app' |
| sends an internal method | Method 'buildHeaders:' is internal to package 'http' and cannot be called from 'my_app' |

And in the package itself:

| Code | Error |
|---|---|
| a public method of a public class has an internal class in its signature | Internal class 'TokenBuffer' appears in public signature of 'Parser >> tokenize:' |

- **`internal` is checked by the compiler only.** A send is an error if the compiler knows the type of the receiver: from an annotation, a class name or inference. With an unknown type, or `perform:`, it works at run time.
- **It limits use, not knowledge.** Browsing, reflection, `:help` and `Beamtalk help:` show internal classes and methods; help marks a class or a method with `[internal]` if it is declared so itself, and the methods made by an internal field. Completion doesn't offer them to other packages.
- All methods of an internal class are internal. The word in front of a method matters only in a public class.
- **In a union, one class is enough.** For `ApiClient | Nil`, sending `buildHeaders:` is an error too, and the message names the class: "Method 'buildHeaders:' of 'ApiClient' is internal to package 'http' …". After `isNil ifFalse:` or in a `match:` arm, only what is left counts.
- The check of signatures holds for a method defined with `>>`, and for a live edit, too. Make the class public, or change the type.
- **Files in `test/` are left out of that check,** since no other package can use them: a test class or fixture may name the package's own internal classes in signatures and fields. Those of another package are an error there too.
- **It goes with the other [modifiers](guide-classes-and-values.md#class-modifiers), in any order:** `internal sealed` can't be subclassed even in its package, `internal abstract` is a base class for the package, and `internal typed` needs type annotations.

### Internal Fields

`internal` in front of a `field:` or `state:` hides what a public class is made of:

```beamtalk
typed Value subclass: Template
  field: name :: String = "none"
  internal field: nodes :: List(String) = #()

  class parse: source :: String -> Template =>
    self name: "parsed" nodes: (source split: " ")

  size -> Integer => self.nodes size
```

```beamtalk
(Template name: "x") size         // => 0
(Template parse: "a b c") size    // => 3
```

These are errors in another package:

| Code | Error |
|---|---|
| `t nodes`, `t withNodes:`, `Template name:nodes:` | Method 'nodes' is internal to package 'templates' and cannot be called from 'my_app' |
| `self.nodes` in a subclass; `#nodes` in `new: #{...}`, `spawnWith: #{...}` or a map pattern; a field `nodes` in a subclass | Field 'nodes' is internal to package 'templates' and cannot be used from 'my_app', or a similar one |
| `Template new`, `new:` or a generated constructor, if an internal field has no default | 'Template' cannot be created from 'my_app' with 'name:': its field 'nodes' is internal to package 'templates' and has no default |

- **If all internal fields have a default,** the class also gets a constructor with only the public fields, such as `Template name: "x"`. If one has none, give it a default (`= nil` for a type such as `Node | Nil`), or offer a class method such as `parse:`.
- **Its type can be an internal class:** `internal field: nodes :: List(Node)`.
- **A method that you write wins:** with a method `nodes` in `Template`, `t nodes` is public and answers what the method answers.
- **It is no protection for a secret.** `printString`, the Inspector and `:help` show the field, and `perform:`, `fieldAt:`, a receiver of unknown type and the prompt aren't checked. Use [`secretState`](guide-actors.md#secrets-in-logs) or [`secretFields`](guide-classes-and-values.md#secret-fields) for that.
- A public field can't become internal in a subclass, not even in the same package.
- It goes with `late`: `internal late state:`.
- Beamtalk before 0.12.0 can't read it. A package that uses it sets `min-beamtalk = "0.12.0"` in `beamtalk.toml`.

### In a Typical Package

A typical package has a few public classes, such as `Parser`, and marks what they need, such as `ParserState` and `TokenBuffer`, as `internal`.

Special cases are in the design record ([ADR 0071](ADR/0071-class-visibility-internal-modifier.md)).
