# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Writes one random program: a list of statements over the parameters in PARAMS (BT-7135)."""
import random
from lang import Sym, Arr, Tup, Res

LOCALS = {"x": "int", "y": "int", "z": "int", "p": "bool", "s": "str", "l": "list", "n": "opt"}
PARAMS = {"a": "int", "b": "int", "o": "opt", "q": "list", "d": "dict", "t": "str"}
TYPES = {"a": "Integer", "b": "Integer", "o": "Integer | Nil", "q": "List(Integer)", "d": "Dictionary(String, Integer)", "t": "String"}
INTS = [0, 1, 2, 3, 5, 7, -1, -2, 10, 255, 2**59, 2**60, -2**59 - 1, 2**63, 2**64]
FLOATS = [0.5, 1.5, 2.0, -2.5, 1.0e10, 0.1, 9007199254740993.0]
STRS = ["", "a", "é", "日本", "ab", "x😀", "Zz ", "a\"b"]
KEYS = ["k", "é", "m"]
L = lambda v: ("lit", v)
V = lambda n: ("var", n)


class Ctx:
    """What a place in the program may do: names in scope, names it may assign, and whether `^` is allowed."""
    def __init__(s, scope, wr, ret=True, loop=0, whole=False):
        s.scope, s.wr, s.ret, s.loop, s.whole = scope, wr, ret, loop, whole
    def sub(s, new=None, **k):
        c = Ctx({**s.scope, **(new or {})}, s.wr, s.ret, s.loop, s.whole)
        for a, b in k.items(): setattr(c, a, b)
        return c
    kept_writes = False  # in an actor a kept block may write the fields
    def kept(s):  # a block that isn't run where it is written: assigns no local of its method
        return s.sub(wr=s.wr & frozenset(LOCALS) if s.kept_writes else frozenset())
    def names(s, ty): return [n for n, t in s.scope.items() if t == ty]


class Gen:
    def __init__(s, seed, size=3, fields=False, has_self=True):
        s.seed, s.R, s.n, s.size, s.has_self = seed, random.Random(seed), 0, size, has_self
        s.floats = s.R.random() < .25
        s.wrong = s.R.random() < .15
        s.fields = fields
        s.selfs = has_self and s.R.random() < .4
        s.kept_blocks = s.R.random() < .6

    def new(s, p):
        s.n += 1  # the prompt keeps its variables, so each program has names of its own
        return f"{p}{s.n}_{s.seed}"

    def pick(s, *opts):
        """opts: (weight, function)"""
        opts = [o for o in opts if o[0] > 0]
        return s.R.choices([o[1] for o in opts], [o[0] for o in opts])[0]()

    def ex(s, ty, d, c, whole=False):
        """`whole`: the value of a statement, an assignment or a block. An operand there may hold no
        construct that writes a local of the method in most places, so it mostly writes none."""
        if whole != c.whole: c = c.sub(whole=whole)
        return getattr(s, "e_" + ty)(d, c)

    def var(s, ty, c):
        ns = c.names(ty)
        return V(s.R.choice(ns)) if ns else None

    # -------------------------------------------------------- blocks
    def block(s, params, ty, d, c, new=None, stmts=None):
        """A literal block: 0-2 statements, then a value of type `ty`."""
        c = c.sub(dict(new or {}))
        if not c.whole and s.R.random() < .8 and not c.kept_writes: c.wr = frozenset()
        c.wr = c.wr | frozenset(new or {}) - set(params)
        body = []
        for _ in range(s.R.choice([0, 1, 1, 2]) if stmts is None else stmts): body += s.stmt(d - 1, c)
        if s.R.random() < .08 and c.ret:
            body.append(("ret", s.e_any(d - 1, c)))
        else:
            body.append(s.ex(ty, d - 1, c, True))
        return ("blk", tuple(params), body)

    def arm(s, ty, d, c, params=0):
        """An argument of a control message: nearly always a block literal, sometimes another block value."""
        fs = c.names("f")
        if not params and fs and ty == "int" and s.R.random() < (.3 if c.whole else .1): return V(s.R.choice(fs))
        gs = c.names("g")
        if params == 1 and gs and ty == "int" and s.R.random() < (.3 if c.whole else .1): return V(s.R.choice(gs))
        ps = [s.new("e") for _ in range(params)]
        return s.block(ps, ty, d, c, {p: "int" for p in ps})

    def cond(s, ty, d, c):
        """A value of type `ty` by one of the two-armed messages."""
        def tf():
            k = s.R.choice([["ifTrue", "ifFalse"], ["ifFalse", "ifTrue"]])
            return ("kw", k, s.ex("bool", d - 1, c), [s.arm(ty, d, c), s.arm(ty, d, c)])
        def nn():
            a, b = s.arm(ty, d, c), s.arm(ty, d, c, 1)
            if s.R.random() < .5: return ("kw", ["ifNil", "ifNotNil"], s.ex("opt", d - 1, c), [a, b])
            return ("kw", ["ifNotNil", "ifNil"], s.ex("opt", d - 1, c), [b, a])
        def od():
            e = s.new("e")
            h = s.block([e], ty, d, c, {e: "exc"})
            return ("kw", ["on", "do"], s.risky(ty, d, c), [("cls", s.R.choice(["Error", "Exception"])), h])
        def en(): return ("kw", ["ensure"], s.arm(ty, d, c), [s.arm("int", d, c)])
        def va(): return ("un", "value", s.block([], ty, d, c))
        def v1():
            e = s.new("e")
            return ("kw", ["value"], s.block([e], ty, d, c, {e: "int"}), [s.ex("int", d - 1, c)])
        def dl():
            e = s.new("e")
            return ("kw", ["at", "ifPresent", "ifAbsent"], s.ex("dict", d - 1, c), [L(s.R.choice(KEYS)), s.block([e], ty, d, c, {e: "int"}), s.arm(ty, d, c)])
        def sf():
            k = c.kept()
            return ("kw", ["ap"], ("self",), [s.block([], ty, d, k)])
        def th():
            e = s.new("e")
            return ("kw", ["then"], s.ex("int", d - 1, c), [s.block([e], ty, d, c.kept(), {e: "int"})])
        return s.pick((5, tf), (3, nn), (2, od), (1.5, en), (1, va), (1, v1), (1, dl), (1 if s.selfs else 0, sf), (3, lambda: s.match(ty, d, c)), (.3, th))

    def risky(s, ty, d, c):
        b = s.block([], ty, d, c)
        if s.R.random() < .6:
            b[2].insert(s.R.randrange(len(b[2]) + 1), s.fail(d, c))
        return b

    def fail(s, d, c):
        g = lambda: s.ex("int", 1, c)
        return s.pick((2, lambda: ("kw", ["signal"], ("cls", "Error"), [s.ex("str", 1, c)])),
                      (2, lambda: ("bin", "/", g(), L(0))),
                      (1, lambda: ("kw", ["at"], s.ex("list", 1, c), [L(99)])),
                      (1, lambda: ("kw", ["at"], s.ex("dict", 1, c), [L("zz")])),
                      (1, lambda: ("bin", s.R.choice("+-*"), s.ex("opt", 1, c), g())),
                      (1, lambda: ("kw", ["ifTrue"], s.ex("bool", 1, c), [("blk", (), [("kw", ["signal"], ("cls", "Error"), [L("m")])])])))

    # -------------------------------------------------------- patterns
    def match(s, ty, d, c):
        k = s.R.choice(["int", "str", "bin", "opt", "list", "arr", "map", "map", "tup", "res"])
        R = s.R
        I = lambda: s.ex("int", d - 1, c)
        subj = {"int": I, "str": lambda: s.ex("str", d - 1, c), "bin": lambda: s.ex("str", d - 1, c), "opt": lambda: s.ex("opt", d - 1, c), "list": lambda: s.ex("list", d - 1, c),
                "arr": lambda: ("arr", [I() for _ in range(R.randrange(1, 4))]),
                "map": lambda: s.ex("dict", d - 1, c), "tup": lambda: ("tup", [L(R.choice([Sym("ok"), Sym("no")])), I()]),
                "res": lambda: ("kw", [R.choice(["ok", "error"])], ("cls", "Result"), [I()])}[k]()
        arms = []
        for _ in range(R.randrange(1, 4)):
            names = {}
            def pv(t="int", typed=.3):
                if R.random() < .2: return ("pv", "_", None)
                if t == "int" and R.random() < .15: return ("pl", R.choice([0, 1, 2, 3]))
                if t == "int" and names and R.random() < .02: return ("pv", R.choice(sorted(names)), None)
                n = s.new("v"); names[n] = t
                return ("pv", n, "Integer" if t == "int" and R.random() < typed else None)
            if k == "int": p = pv()
            elif k == "str": p = ("pl", R.choice(STRS)) if R.random() < .6 else pv("str")
            elif k == "bin":
                n, r = R.choice(["_", s.new("v")]), R.choice(["_", s.new("r")])
                if n != "_": names[n] = "int"
                if r != "_": names[r] = "bytes"
                p = ("pbin", None, n, r)
            elif k == "opt": p = R.choice([("pl", None), ("pl", 2)]) if R.random() < .4 else pv("int", 1)
            elif k == "list": p = ("plist", [pv() for _ in range(R.randrange(0, 3))], None)
            elif k == "arr": p = ("parr", [pv() for _ in range(R.randrange(1, 4))], None)
            elif k == "map":
                ks = R.sample(KEYS, R.randrange(1, 3)); es = []
                for x in ks:
                    o = R.random() < .5
                    if o:
                        n = s.new("v"); names[n] = "opt"
                        es.append((x, True, ("pv", n, "Integer" if R.random() < .5 else None)))
                    else: es.append((x, False, pv()))
                p = ("pmap", es)
            elif k == "tup": p = ("ptup", [("pl", Sym(R.choice(["ok", "no"]))) if R.random() < .7 else ("pv", "_", None), pv()])
            else: p = ("pres", R.random() < .5, pv())
            if k == "list" and p[1] and R.random() < .6:
                r = R.choice(["_", s.new("r")])
                if r != "_" : names[r] = "list"
                p = (p[0], p[1], r)
            g = None
            if R.random() < .4:
                g = s.guard(c.sub(names), names)
            use = {n: t for n, t in names.items() if R.random() < .6}
            hide = {n: "hidden" for n in names if n not in use}
            k = c.sub({**use, **hide})
            body = R.choices([lambda: s.ex(ty, d - 1, k), lambda: s.assign_expr(ty, d, k), lambda: s.cond(ty, d - 1, k)], [.55, .25, .2])[0]()
            arms.append((p, g, body))
        if R.random() < .93: arms.append((("pv", "_", None), None, s.ex(ty, d - 1, c)))
        return ("match", subj, arms)

    def guard(s, c, names):
        R = s.R
        ns = [n for n, t in names.items() if t in ("int", "opt")] * 3 + c.names("int")
        if s.fields: ns = [n for n in ns if n not in LOCALS]
        a = V(R.choice(ns)) if ns else L(1)
        if names.get(a[1]) == "opt" and R.random() < .5: return ("bin", R.choice(["=:=", "=/="]), a, L(None))
        b = V(R.choice(ns)) if ns and R.random() < .3 else L(R.choice([0, 1, 2, 5]))
        return ("bin", R.choice(["=:=", "=/=", ">", "<", ">=", "<="]), a, b)

    def assign_expr(s, ty, d, c):
        ns = [n for n in c.names(ty) if n in c.wr]
        return ("asg", s.R.choice(ns), s.ex(ty, d - 1, c)) if ns else s.ex(ty, d - 1, c)

    # -------------------------------------------------------- values
    def common(s, ty, d, c):
        """Ways to write a value that work for each type, or None."""
        if d <= 0: return None
        r = s.R.random()
        if r < .16: return s.cond(ty, d, c)
        if r < .24: return s.assign_expr(ty, d, c)
        if r < .29: return s.match(ty, d, c)
        return None

    def e_int(s, d, c):
        R = s.R
        if s.wrong and R.random() < .03: return R.choice([L(None), L("w"), L(True)])
        if s.floats and R.random() < .08: return L(R.choice(FLOATS))
        e = s.common("int", d, c)
        if e: return e
        def lit(): return L(R.choice(INTS[:9] if R.random() < .85 else INTS))
        var = lambda: s.var("int", c) or lit()
        if d <= 0: return s.pick((1, lit), (3, var))
        I = lambda: s.ex("int", d - 1, c)
        C = lambda n: s.arm("int", d, c, n)
        fs, gs, bs = c.names("f"), c.names("g"), c.names("bytes")
        def inj():
            u, e = s.new("u"), s.new("e")
            return ("kw", ["inject", "into"], s.ex("list", d - 1, c), [I(), s.block([u, e], "int", d, c.sub(loop=1), {u: "int", e: "int"})])
        def det():
            return ("kw", ["detect", "ifNone"], s.ex("list", d - 1, c), [s.pred(d, c), s.arm("int", d, c)])
        def casc():
            return ("casc", I(), [(["max"], [I()]), (["min"], [I()])] if R.random() < .5 else [("negated", []), (["max"], [I()])])
        return s.pick(
            (1, lit), (4, var),
            (4, lambda: ("bin", R.choice("++--*%"), I(), I())),
            (.3, lambda: ("bin", "/", I(), I()) if s.floats else I()),
            (1, lambda: ("kw", [R.choice(["max", "min", "bitAnd", "bitXor", "bitOr"])], I(), [I()])),
            (.7, lambda: ("un", R.choice(["abs", "negated"]), I())),
            (1, lambda: ("un", "size", s.ex(R.choice(["list", "str", "dict"]), d - 1, c))),
            (3 if bs else 0, lambda: ("un", "size", V(R.choice(bs)))),
            (1.5, inj), (1, det), (.4, casc),
            (.7, lambda: ("kw", ["count"], s.ex("list", d - 1, c), [s.pred(d, c)])),
            (.7, lambda: ("kw", ["at", "ifAbsent"], s.ex("dict", d - 1, c), [L(R.choice(KEYS)), C(0)])),
            (.4, lambda: ("kw", ["at"], s.ex("list", d - 1, c), [L(R.choice([1, 1, 2, 3]))])),
            (.6, lambda: ("kw", ["ifNil"], s.ex("opt", d - 1, c), [C(0)])),
            (1 if fs else 0, lambda: ("un", "value", V(R.choice(fs)))),
            (1 if gs else 0, lambda: ("kw", ["value"], V(R.choice(gs)), [I()])),
            (1 if s.selfs else 0, lambda: ("kw", ["inc"], ("self",), [I()])),
            (.7 if s.selfs else 0, lambda: ("kw", ["ap", "with"], ("self",), [s.arm("int", d, c.kept(), 1), I()])),
            (.5 if s.selfs else 0, lambda: ("kw", ["twice"], ("self",), [s.arm("int", d, c.kept())])))

    def pred(s, d, c, ty="int"):
        e = s.new("e")
        return s.block([e], "bool", d, c.sub(loop=1), {e: ty})

    def e_bool(s, d, c):
        R = s.R
        e = s.common("bool", d, c)
        if e: return e
        var = lambda: s.var("bool", c) or L(True)
        if d <= 0: return s.pick((1, lambda: L(R.random() < .5)), (3, var))
        I = lambda: s.ex("int", d - 1, c)
        return s.pick(
            (6, lambda: ("bin", R.choice(["<", ">", "<=", ">=", "=:=", "=/=", "==", "/="]), I(), I())),
            (1, var), (.3, lambda: L(R.random() < .5)),
            (2, lambda: ("kw", [R.choice(["and", "or"])], s.ex("bool", d - 1, c), [s.block([], "bool", d, c)])),
            (.7, lambda: ("un", "not", s.ex("bool", d - 1, c))),
            (.7, lambda: ("un", R.choice(["isNil", "notNil"]), s.ex("opt", d - 1, c))),
            (1, lambda: ("kw", [R.choice(["anySatisfy", "allSatisfy"])], s.ex("list", d - 1, c), [s.pred(d, c)])),
            (.7, lambda: ("bin", R.choice(["=:=", "<", "/="]), s.ex("str", d - 1, c), s.ex("str", d - 1, c))),
            (.5, lambda: ("kw", ["includes"], s.ex("list", d - 1, c), [I()])),
            (.5, lambda: ("un", "isEmpty", s.ex("list", d - 1, c))),
            (.4, lambda: ("un", R.choice(["isEven", "isOdd"]), I())),
            (.4, lambda: ("kw", ["between", "and"], I(), [I(), I()])))

    def e_opt(s, d, c):
        r = s.R.random()
        if r < .25: return L(None)
        if r < .6: return s.var("opt", c) or L(None)
        if r < .7 and d > 0:
            e = s.new("e")
            return ("kw", ["at", "ifPresent"], s.ex("dict", d - 1, c), [L(s.R.choice(KEYS)), s.block([e], "int", d, c, {e: "int"})])
        if r < .78 and d > 0:
            e = s.new("e")
            return ("kw", ["ifNotNil"], s.ex("opt", d - 1, c), [s.block([e], "int", d, c, {e: "int"})])
        return s.ex("int", d - 1, c)

    def e_str(s, d, c):
        R = s.R
        e = s.common("str", d, c)
        if e: return e
        lit = lambda: L(R.choice(STRS))
        var = lambda: s.var("str", c) or lit()
        if d <= 0: return s.pick((1, lit), (2, var))
        S = lambda: s.ex("str", d - 1, c)
        def col():
            e = s.new("e")
            return ("kw", ["collect"], S(), [s.block([e], "str", d, c.sub(loop=1), {e: "str"})])
        return s.pick(
            (1, lit), (2, var), (2, lambda: ("bin", "++", S(), S())),
            (1.5, lambda: ("interp", [R.choice(["", "é", "<"]), s.ex(R.choice(["int", "str", "opt"]), d - 1, c), R.choice(["", ">", "日"])])),
            (1, lambda: ("un", "printString", s.ex(R.choice(["int", "list", "str", "opt"]), d - 1, c))),
            (.7, lambda: ("un", R.choice(["reversed", "uppercase"]), S())),
            (.6, lambda: ("kw", ["take"], S(), [L(R.randrange(3))])), (.6, col),
            (.6 if c.names("exc") else 0, lambda: ("un", "message", s.var("exc", c))))

    def e_list(s, d, c):
        R = s.R
        e = s.common("list", d, c)
        if e: return e
        def lit(): return ("list", [s.ex("int", d - 1, c) for _ in range(R.randrange(4))])
        var = lambda: s.var("list", c) or lit()
        if d <= 0: return var()
        X = lambda: s.ex("list", d - 1, c)
        def col():
            e = s.new("e")
            return ("kw", ["collect"], X(), [s.block([e], "int", d, c.sub(loop=1), {e: "int"})])
        def fm():
            e = s.new("e")
            return ("kw", ["flatMap"], X(), [s.block([e], "list", d - 1, c.sub(loop=1), {e: "int"})])
        def srt():
            e, f = s.new("e"), s.new("e")
            return ("kw", ["sort"], X(), [("blk", (e, f), [("bin", R.choice("<>"), V(e), V(f))])])
        return s.pick(
            (1.5, lit), (4, var), (2, col), (.6, fm), (.4, srt),
            (1.5, lambda: ("kw", [R.choice(["select", "reject", "takeWhile", "dropWhile"])], X(), [s.pred(d, c)])),
            (.7, lambda: ("bin", "++", X(), X())), (.5, lambda: ("un", "reversed", X())),
            (.5, lambda: ("kw", ["add"], X(), [s.ex("int", d - 1, c)])),
            (.5, lambda: ("cons", s.ex("int", d - 1, c), X())))

    def e_dict(s, d, c):
        R = s.R
        r = R.random()
        if r < .6 or d <= 0: return s.var("dict", c) or L({"k": 1})
        if r < .8: return ("dict", [(k, s.ex("int", d - 1, c)) for k in R.sample(KEYS, R.randrange(3))])
        return ("kw", ["at", "put"], s.ex("dict", d - 1, c), [L(R.choice(KEYS)), s.ex("int", d - 1, c)])

    def src(s, d, c):
        """What a loop runs over."""
        r = s.R.random()
        if r < .75: return s.ex("list", d, c)
        if r < .87: return ("un", "asArray", s.ex("list", d, c))
        return ("kw", ["to"], L(s.R.randrange(3)), [L(s.R.randrange(5))])

    def e_any(s, d, c): return s.ex(s.R.choice(["int", "int", "bool", "str", "list", "opt"]), d, c)

    # -------------------------------------------------------- statements
    def assign(s, d, c):
        ns = [n for n in c.scope if n in c.wr and c.scope[n] in LOCALS.values()]
        if not ns or s.R.random() < .12:
            n = s.new("w"); ty = s.R.choice(["int", "int", "str", "list"])
            e = s.ex(ty, d, c, True)
            c.scope[n] = ty; c.wr = c.wr | {n}
            return ("asg", n, e)
        n = s.R.choice(ns)
        e = s.ex(c.scope[n], d, c, True)
        if s.R.random() < .15:  # `a := b := ...`
            e = ("asg", s.R.choice([m for m in ns if c.scope[m] == c.scope[n]]), e)
        return ("asg", n, e)

    def stmt(s, d, c):
        """One statement, as a list (a loop brings its counter)."""
        c.whole = True
        R = s.R
        if d <= 0: return [s.assign(0, c)]
        B = lambda ps=(), new=None: s.block(ps, "int", d, c.sub(loop=1), new)
        def one(f): return lambda: [f()]
        def iff(): return ("kw", [R.choice(["ifTrue", "ifFalse"])], s.ex("bool", d - 1, c), [s.arm("int", d, c)])
        def ifn():
            if R.random() < .5: return ("kw", ["ifNil"], s.ex("opt", d - 1, c), [s.arm("int", d, c)])
            return ("kw", ["ifNotNil"], s.ex("opt", d - 1, c), [s.arm("int", d, c, 1)])
        def ret():
            return ("kw", [R.choice(["ifTrue", "ifFalse"])], s.ex("bool", d - 1, c), [("blk", (), [("ret", s.e_any(d - 1, c))])])
        def whl():
            i = s.new("i"); n = R.randrange(1, 4)
            c.scope[i] = "cnt"
            inc = ("asg", i, ("bin", "+", V(i), L(1)))
            k = c.sub(loop=1); k.wr = k.wr - {i}
            un = R.random() < .3
            neg = R.random() < .4
            test = ("bin", ">=" if neg else "<", V(i), L(n))
            sel = "whileFalse" if neg else "whileTrue"
            body = s.block([], "int", d, k)
            pre = s.stmt(d - 1, k.sub()) if R.random() < .3 else []
            if un: return [("asg", i, L(0)), ("un", sel, ("blk", (), body[2][:-1] + [inc, test]))]
            body[2].insert(R.randrange(len(body[2]) + 1), inc)
            return [("asg", i, L(0)), ("kw", [sel], ("blk", (), pre + [test]), [body])]
        def rep():
            i = s.new("i"); c.scope[i] = "cnt"
            k = c.sub(loop=1); k.wr = k.wr - {i}
            b = s.block([], "int", d, k)
            out = ("kw", ["ifTrue"], ("bin", ">=", V(i), L(R.randrange(1, 4))), [("blk", (), [("ret", s.e_any(d - 1, k))])])
            return [("asg", i, L(0)), ("un", "repeat", ("blk", (), b[2] + [("asg", i, ("bin", "+", V(i), L(1))), out]))]
        def iter1(sel, recv, extra=()):
            def f():
                e = s.new("e")
                return ("kw", sel, recv(), [x() for x in extra] + [B((e,), {e: "int"})])
            return one(f)
        X = lambda: s.src(d - 1, c)
        def sep():
            e = s.new("e")
            return ("kw", ["do", "separatedBy"], X(), [B((e,), {e: "int"}), s.arm("int", d, c)])
        def ewi():
            e, i = s.new("e"), s.new("e")
            return ("kw", ["eachWithIndex"], X(), [B((e, i), {e: "int", i: "int"})])
        def kv():
            e, i = s.new("e"), s.new("e")
            return ("kw", [R.choice(["keysAndValuesDo", "doWithKey"])], s.ex("dict", d - 1, c), [B((e, i), {e: "str", i: "int"})])
        def destr():
            k = R.choice(["parr", "plist", "ptup", "pmap"])
            m = R.randrange(1, 4)
            ns = [s.new("v") for _ in range(m)]
            ps = [("pv", "_" if R.random() < .2 else n, None) for n in ns]
            vs = [s.assign_expr("int", max(d, 1), c) if R.random() < .25 else s.ex("int", d - 1, c) for _ in ns]
            rest = None
            if k == "pmap":
                m = min(m, 3)
                p, e = ("pmap", [(KEYS[i], False, ps[i]) for i in range(m)]), ("dict", [(KEYS[i], vs[i]) for i in range(m)])
            else:
                if k != "ptup" and R.random() < .7:
                    rest = R.choice(["_", s.new("r")])
                    vs += [s.ex("int", d - 1, c) for _ in range(R.randrange(3))]
                p, e = (k, ps, rest) if k != "ptup" else (k, ps), ({"parr": "arr", "plist": "list", "ptup": "tup"}[k], vs)
                if k == "plist" and R.random() < .4: e = s.ex("list", d - 1, c)
            for q in ps:
                if q[1] != "_" and R.random() < .6: c.scope[q[1]] = "int"
            if rest and rest != "_" and k == "plist" and R.random() < .6: c.scope[rest] = "list"
            if R.random() < .3:  # the value is an assignment itself: `{v, w} := (n := {1, 2})`
                ls = [n for n in c.names("list") if n in c.wr]
                if k == "plist" and ls and R.random() < .7: n = R.choice(ls)
                else:
                    n = s.new("w"); c.wr = c.wr | {n}
                    c.scope[n] = "list" if k == "plist" else k
                e = ("asg", n, e)
            return ("destr", p, e)
        top = not c.loop
        return s.pick(
            (6, one(lambda: s.assign(d, c))), (3, one(iff)), (1.5, one(ifn)), (3, one(lambda: s.cond("int", d, c.sub(whole=True)))),
            (1 if c.ret else 0, one(ret)), (2, whl), (.3 if c.ret else 0, rep),
            (1, iter1(["timesRepeat"], lambda: L(R.randrange(4))) if False else one(lambda: ("kw", ["timesRepeat"], L(R.randrange(4)), [B()]))),
            (1, iter1(["to", "do"], lambda: L(R.randrange(3)), [lambda: L(R.randrange(5))])),
            (.6, iter1(["to", "by", "do"], lambda: L(R.randrange(6)), [lambda: L(R.randrange(6)), lambda: L(R.choice([1, 2, -1, -2]))])),
            (2.5, iter1(["do"], X)), (.8, one(sep)), (.8, one(ewi)), (.7, one(kv)),
            (.5, one(lambda: ("kw", ["tryDo"], ("cls", "Result"), [s.risky("int", d, c)]))),
            (.8, one(lambda: ("kw", ["at", "ifAbsent"], s.ex("dict", d - 1, c), [L(R.choice(KEYS)), s.arm("int", d, c)]))),
            (1.5, one(destr)), (1.5 if s.kept_blocks else 0, one(lambda: s.keep(d, c))),
            (.3 if s.wrong else 0, one(lambda: s.fail(d, c))))

    def keep(s, d, c):
        """A block held in a variable."""
        k, R = c.kept(), s.R
        ps = [s.new("e")] if R.random() < .5 else []
        new, own = {p: "int" for p in ps}, {}
        if R.random() < .6:  # locals of its own, read at the end, so that a lost write shows
            own = {s.new("w"): "int", s.new("w"): "list"}
        b = s.block(ps, "int", d + R.randrange(2), k, {**new, **own}, R.choice([1, 2]) if own else None)
        if own:
            i, l = own
            b[2][:0] = [("asg", i, L(R.randrange(3))), ("asg", l, L([1, 2]))]
            if b[2][-1][0] != "ret": b[2].append(("bin", "+", V(i), ("bin", "*", L(10), ("un", "size", V(l)))))
        n = s.new("g" if ps else "f"); c.scope[n] = n[0]
        return ("asg", n, b)

    def program(s):
        c = Ctx({**PARAMS}, frozenset())
        Ctx.kept_writes = s.fields
        init = {"int": [0, 1, 5], "bool": [True, False], "str": ["", "é"], "list": [[], [1, 2]], "opt": [None, 4]}
        body = []
        for n, ty in LOCALS.items():
            body.append(("asg", n, L(s.R.choice(init[ty]))))
            c.scope[n] = ty; c.wr = c.wr | {n}
        if s.kept_blocks:  # early, so that later statements use them beside literal blocks
            for _ in range(s.R.randrange(1, 3)): body.append(s.keep(2, c))
        for _ in range(s.R.randrange(1, 5)): body += s.stmt(s.R.randrange(1, s.size + 1), c)
        end = ("arr", [V(n) for n in LOCALS])
        if s.R.random() < .3: end = ("arr", [s.e_any(s.size - 1, c)] + end[1])
        return body + [end]


INPUTS = [
    {"a": 3, "b": 0, "o": None, "q": [1, 2, 3], "d": {"k": 1, "é": 7}, "t": "né"},
    {"a": -2, "b": 5, "o": 2, "q": [], "d": {}, "t": ""},
    {"a": 2**60, "b": 1, "o": 0, "q": [4, 0, 4, 9], "d": {"k": 3, "m": 2}, "t": "日a😀"},
]
