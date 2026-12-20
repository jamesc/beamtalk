# Code from SICP

These files are the code of *Structure and Interpretation of Computer
Programs*, second edition, by Harold Abelson and Gerald Jay Sussman with Julie
Sussman (MIT Press, 1996), as MIT Press publishes it at
<https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/6515/sicp.zip/code/index.html>.
They were downloaded on 2026-12-20 and are **unmodified**.

They are licensed under the
[Creative Commons Attribution-ShareAlike 4.0 International License](https://creativecommons.org/licenses/by-sa/4.0/)
(CC BY-SA 4.0), the license of the book. They are **not** covered by the
Apache-2.0 license of the rest of this repository. The files themselves
carry no license notice; this one applies to all of them.

## What runs

Every file here loads and runs on the interpreter in `src/` as published.
`test/main_test.bt` exercises each one.

| File | Book section | Start it with |
|------|--------------|---------------|
| `ch4-mceval.scm` | 4.1 the metacircular evaluator | `(define the-global-environment (setup-environment))`, then `(driver-loop)` |
| `ch4-analyzingmceval.scm` | 4.1.7 separating analysis from execution | as above |
| `ch4-leval.scm` | 4.2 lazy evaluation | as above |
| `ch4-ambeval.scm` | 4.3 nondeterministic computing | as above |
| `ch4-query.scm` | 4.4 logic programming | `(initialize-data-base microshaft-data-base)`, then `(query-driver-loop)` |
| `load-eceval.scm` | 5.4 the explicit-control evaluator (with `ch5-regsim.scm`, `ch5-eceval-support.scm`, `ch5-syntax.scm`, `ch5-eceval.scm`) | `(define the-global-environment (setup-environment))`, then `(start eceval)` |
| `load-eceval-compiler.scm` with `ch5-compiler.scm` | 5.5 compilation | as above, then `(compile-and-go '<definition>)` |

For example:

```beamtalk
scheme := Main start
scheme load: "scheme/book/ch4-mceval.scm"
scheme eval: "(define the-global-environment (setup-environment))"
scheme input: "(define (twice x) (cons x (cons x '()))) (twice 12)"
[scheme eval: "(driver-loop)"] on: Error do: [:e | e message]
scheme output   // ends with ";;; M-Eval value:\n(12 12)\n…"
```

The driver loops read from the session's input (`Main input:`) and print to
its output (`Main output`). They expect a person typing, so they never stop on
their own: at the end of the input they raise an error about `#<eof>`.

Section 4.1's evaluator starts with only `car`, `cdr`, `cons` and `null?` as
primitives, as the book does; add more with its own
`(define-variable! '+ (list 'primitive +) the-global-environment)`.
