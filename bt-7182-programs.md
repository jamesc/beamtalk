# BT-7182: random programs that end the compiler port in a debug build

16 programs, found while testing BT-7110. Each fails the same way on main 4c8fe11. Every exit is the
`debug_assert!` in `report_threaded_ir_verify_errors` (`threaded_ir/verify.rs:2651`).

## Programs of the generator on `claude/random-programs` (82535c2)

Put the numbers in a file, one a line, and run `run.py --ids FILE`.

| Program | Verifier message |
|---|---|
| 100879, 102111, 104024, 105161, 105478, 106958, 108333, 108970, 109786 | "a conditional branch arm ThreadedIr must be well-formed": `NonLinearVersion` and `UnboundVersion` on `Bindings` |
| 100554, 105235, 105373 | "a REPL input whose value is marked as a construct tuple and is not one": `ConstructCarrierInPlace` |
| 109923 | "a cascade operand state rebind trapped in a closed cascade expression": `StateEffectEscapesExpression` on `Bindings` |

104024 reduces to `[(true or: [w := "ab". true]) ifTrue: [0]] value`. The programs with the other two messages are not reduced.

## Programs of an extended generator that is not pushed

A program number does not rebuild these. All three give the first message (`NonLinearVersion` and
`UnboundVersion`). They read the inputs
`a := 3. b := 0. o := nil. q := #(1, 2, 3). d := #{"k" => 1, "é" => 7}. t := "né"`.

### 100038

```
x := 5. y := 1. z := 1. p := false. s := "". l := #(1, 2). n := nil. f11_100038 := [w1_100038 := 0. w2_100038 := #(1, 2). f5_100038 := [w3_100038 := 1. w4_100038 := #(1, 2). w3_100038 := b. 2. w3_100038 + (10 * (w4_100038 size))]. Result tryDo: [y. (true ifTrue: [w6_100038 := b. p] ifFalse: [w7_100038 := l. w8_100038 := q. p]) ifTrue: [Error signal: "m"]]. l inject: w1_100038 into: [:u9_100038 :e10_100038 | w2_100038 := l. a]. w1_100038 + (10 * (w2_100038 size))]. f18_100038 := [q eachWithIndex: [:e12_100038 :e13_100038 | w14_100038 := y. 0]. (Result error: b) match: [Result ok: v15_100038 -> x; Result ok: v16_100038 when: [x =:= 1] -> a; Result ok: v17_100038 when: [v17_100038 =/= 1] -> y; _ -> 3]]. ((d match: [#{"k" => v19_100038, "m" => v20_100038} when: [z < 5] -> z; _ -> y]) =/= (y + a)) ifFalse: f11_100038. #[x, y, z, p, s, l, n]
```

### 101079

```
x := 0. y := 0. z := 1. p := false. s := "". l := #(). n := 4. i1_101079 := 0. [i1_101079 >= 2] whileFalse: [p ifFalse: [y := 1. ^q]. i2_101079 := 0. [i2_101079 >= 1] whileFalse: [i2_101079 := i2_101079 + 1. p := p. z]. i1_101079 := i1_101079 + 1. nil ifNotNil: [:e3_101079 | w4_101079 := t. w4_101079 := t. ^w4_101079] ifNil: [p := false. y := z. ^a]]. Result tryDo: [true ifFalse: [s := s. 0]. y := y match: [3 when: [b =/= a] -> (z := x); _ -> 2]. (p or: [w8_101079 := s. w8_101079 := s. p]) ifTrue: [Error signal: "m"]. l match: [#(v5_101079) -> z; #(v6_101079 :: Integer | r7_101079) -> y; #(1) -> 0; _ -> a]]. #[x, y, z, p, s, l, n]
```

### 105461

```
x := 1. y := 0. z := 0. p := true. s := "". l := #(1, 2). n := nil. p ifFalse: [s := s. z]. (l isEmpty) ifTrue: [(p or: [w1_105461 := -2. p]) ifFalse: [d size]. (q isEmpty) ifFalse: [i2_105461 := 0. [p := p. i2_105461 < 2] whileTrue: [a. i2_105461 := i2_105461 + 1]. q do: [:e3_105461 | ^z]. x % z]. "é" match: ["ac" -> 1; "ab" when: [x >= 0] -> 2; <<v6_105461:8, _:v6_105461>> when: [5 < 3] -> 3; <<$a, "c">> -> ((Result ok: "a") match: [Result error: "ab" when: [5 > 3] -> 1; Result ok: "a" when: [5 < 3] -> z; Result ok: "ab" when: [y =/= 0] -> 3; Result ok: "a" -> 4; _ -> x]); "a" -> (p ifFalse: [w12_105461 := y. x] ifTrue: [x]); _ -> (-2)]]. ("a" match: ["ab" -> (a == x); "a" -> (q allSatisfy: [:e15_105461 | w16_105461 := q. true]); <<$a, _>> -> p; _ -> ([w17_105461 := q. p] value)]) ifTrue: [(x /= y) ifFalse: [^l]. (p := p) ifTrue: [i18_105461 := 0. [i18_105461 < 3] whileTrue: [i18_105461 := i18_105461 + 1. y := x. b]. y] ifFalse: [d keysAndValuesDo: [:e19_105461 :e20_105461 | l := l. z]. a]. a]. 0 to: 3 do: [:e21_105461 | #(v22_105461 | _) := (l := #(b, 9223372036854775808, a)). 5 ifNotNil: [:e24_105461 | y := y. 3]. [w25_105461 := y. 10] ensure: [^nil]]. #[x, y, z, p, s, l, n]
```
