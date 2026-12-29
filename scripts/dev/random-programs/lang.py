# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""The small language of the random programs: its source text and a reference interpreter (BT-7135).

A node is a tuple whose first element names it. `render` writes it as Beamtalk, `Interp` runs it.
The interpreter follows docs/beamtalk-language-features.md, not the compiler, so it also sees a
result that is wrong in every way of running a program.
"""
import math, re


class Sym(str):
    pass


class Arr(tuple):
    pass


class Tup(tuple):
    pass


class Res(tuple):  # (ok?, value)
    pass


class Exc:
    def __init__(s, kind, msg):
        s.kind, s.msg = kind, msg


class BtError(Exception):
    def __init__(s, kind, msg=None):
        s.kind, s.msg = kind, msg


class Ret(Exception):
    def __init__(s, v):
        s.v = v


class Unknown(Exception):
    """The interpreter doesn't model this: compare the ways of running only with each other."""


class TooBig(Exception):
    """Not a program worth running (too many steps, or numbers without end)."""


# ---------------------------------------------------------------- source text
def lit(v):
    if v is None: return "nil"
    if v is True: return "true"
    if v is False: return "false"
    if isinstance(v, Sym): return "#" + v
    if isinstance(v, str): return '"' + v.replace('"', '""').replace("{", "\\{") + '"'
    if isinstance(v, float):
        r = repr(v)
        return re.sub(r"^(-?\d+)e\+?(-?\d+)$", r"\1.0e\2", r).replace("e+", "e")
    if isinstance(v, Arr): return "#[" + ", ".join(map(lit, v)) + "]"
    if isinstance(v, Tup): return "{" + ", ".join(map(lit, v)) + "}"
    if isinstance(v, list): return "#(" + ", ".join(map(lit, v)) + ")"
    if isinstance(v, dict): return "#{" + ", ".join(lit(k) + " => " + lit(x) for k, x in v.items()) + "}"
    if isinstance(v, Res): return "(Result " + ("ok: " if v[0] else "error: ") + lit(v[1]) + ")"
    return str(v)


ATOMIC = {"lit", "var", "blk", "arr", "list", "tup", "dict", "interp", "cls", "self", "cons"}


def pat(p, F=()):
    k = p[0]
    if k == "pv": return p[1] + (" :: " + p[2] if len(p) > 2 and p[2] else "")
    if k == "pl": return lit(p[1])
    if k == "parr": return "#[" + ", ".join([pat(q) for q in p[1]] + (["..." + p[2]] if p[2] else [])) + "]"
    if k == "ptup": return "{" + ", ".join(pat(q) for q in p[1]) + "}"
    if k == "plist": return "#(" + ", ".join(pat(q) for q in p[1]) + (" | " + p[2] if p[2] else "") + ")"
    if k == "pmap": return "#{" + ", ".join(("?" if o else "") + lit(key) + " => " + pat(q) for key, o, q in p[1]) + "}"
    if k == "pres": return "Result " + ("ok: " if p[1] else "error: ") + pat(p[2])
    if k == "pbin": return f"<<{p[2]}:8, {p[3]}/binary>>"
    raise ValueError(p)


def render(n, F=()):
    """Source text of node `n`; the names in F are fields (`self.x`)."""
    r = lambda m: render(m, F)
    def a(m):  # as an operand
        t = r(m)
        return t if m[0] in ATOMIC and not t.startswith("-") else "(" + t + ")"
    k = n[0]
    if k == "lit": return lit(n[1])
    if k == "var": return "self." + n[1] if n[1] in F else n[1]
    if k == "cls": return n[1]
    if k == "self": return "self"
    if k == "asg": return ("self." if n[1] in F else "") + n[1] + " := " + r(n[2])
    if k == "ret": return "^" + r(n[1])
    if k == "bin": return a(n[2]) + " " + n[1] + " " + a(n[3])
    if k == "un": return a(n[2]) + " " + n[1]
    if k == "kw": return a(n[2]) + " " + " ".join(s + ": " + a(x) for s, x in zip(n[1], n[3]))
    if k == "casc":
        return a(n[1]) + " " + "; ".join(" ".join(s + ": " + a(x) for s, x in zip(m[0], m[1])) if m[1] else m[0] for m in n[2])
    if k == "blk":
        h = " ".join(":" + p for p in n[1]) + " | " if n[1] else ""
        return "[" + h + ". ".join(r(s) for s in n[2]) + "]"
    if k == "arr": return "#[" + ", ".join(map(a, n[1])) + "]"
    if k == "tup": return "{" + ", ".join(map(a, n[1])) + "}"
    if k == "list": return "#(" + ", ".join(map(a, n[1])) + ")"
    if k == "cons": return "#(" + a(n[1]) + " | " + a(n[2]) + ")"
    if k == "dict": return "#{" + ", ".join(lit(x) + " => " + a(y) for x, y in n[1]) + "}"
    if k == "interp": return '"' + "".join(x if isinstance(x, str) else "{ " + (a(x) if x[0] in ("asg", "casc") else r(x)) + " }" for x in n[1]) + '"'
    if k == "destr": return pat(n[1]) + " := " + (f"({r(n[2])})" if n[2][0] == "asg" else r(n[2]))
    if k == "match":
        return a(n[1]) + " match: [" + "; ".join(
            pat(p) + (" when: [" + r(g) + "]" if g else "") + " -> " + a(b) for p, g, b in n[2]) + "]"
    raise ValueError(n)


# ---------------------------------------------------------------- values
def cname(v):
    if v is None: return "UndefinedObject"
    if isinstance(v, bool): return "True" if v else "False"
    for t, s in ((int, "Integer"), (float, "Float"), (Sym, "Symbol"), (str, "String"), (Arr, "Array"),
                 (Tup, "Tuple"), (Res, "Result"), (list, "List"), (dict, "Dictionary"), (Clo, "Block")):
        if isinstance(v, t): return s
    raise Unknown(v)


def show(v):
    if v is None: return "nil"
    if isinstance(v, bool): return "true" if v else "false"
    if isinstance(v, float): return repr(v)
    if isinstance(v, Sym): return "#" + v
    if isinstance(v, str): return '"' + v.replace('"', '""') + '"'
    if isinstance(v, Arr): return "#[" + ", ".join(map(show, v)) + "]"
    if isinstance(v, Tup): return "{" + ", ".join(map(show, v)) + "}"
    if isinstance(v, list): return "#(" + ", ".join(map(show, v)) + ")"
    if isinstance(v, int): return str(v)
    raise Unknown(v)


def key(v):
    """Strict equality (`=:=`): the type counts."""
    if isinstance(v, (Clo, Exc, dict)): raise Unknown(v)
    if isinstance(v, (tuple, list)): return (type(v).__name__,) + tuple(key(x) for x in v)
    return (type(v).__name__, repr(v))


def isnum(v): return isinstance(v, (int, float)) and not isinstance(v, bool)
def isint(v): return isinstance(v, int) and not isinstance(v, bool)


def dnu(v, sel):
    who = "nil" if v is None else cname(v)
    return BtError("does_not_understand", f"{who} has no `{sel}`.")


class Env:
    __slots__ = ("vars", "up")
    def __init__(s, vars, up): s.vars, s.up = vars, up
    def find(s, n):
        e = s
        while e:
            if n in e.vars: return e
            e = e.up
        return None
    def copy(s): return Env(dict(s.vars), s.up and s.up.copy())
    def save(s): return (dict(s.vars), s.up and s.up.save())
    def load(s, t):
        s.vars = dict(t[0])
        if s.up: s.up.load(t[1])


class Clo:
    def __init__(s, params, body, env): s.params, s.body, s.env = params, body, env


HELPERS = {"inc", "ap", "ap with", "twice"}


class Interp:
    """fields: the names that are an actor's fields; a stored block sees those live."""
    def __init__(s, fields=(), limit=6000):
        s.fields, s.steps, s.limit, s.state = set(fields), 0, limit, Env({}, None)

    def run(s, stmts, args):
        env = Env({k: v for k, v in args.items() if k not in s.fields}, s.state)
        s.state.vars.update({k: args.get(k) for k in s.fields})
        try: return s.seq(stmts, env)
        except Ret as r: return r.v

    def seq(s, stmts, env):
        v = None
        for t in stmts: v = s.ev(t, env)
        return v

    def call(s, c, *args):
        if not isinstance(c, Clo): raise Unknown("not a block")
        if len(args) != len(c.params): raise Unknown("arity")
        return s.seq(c.body, Env(dict(zip(c.params, args)), c.env))

    def blk(s, n, env):  # a block written in place shares its variables with the method
        return Clo(n[1], n[2], env) if n[0] == "blk" else s.ev(n, env)

    def num(s, v):
        if isinstance(v, float) and (math.isinf(v) or math.isnan(v)): raise BtError("type_error", "bad arithmetic operation")
        if isint(v) and abs(v) > 10**60: raise TooBig()
        return v

    def truth(s, v):
        if not isinstance(v, bool): raise Unknown("condition")
        return v

    def ev(s, n, env):
        s.steps += 1
        if s.steps > s.limit: raise TooBig()
        k = n[0]
        if k == "lit": return n[1]
        if k == "var":
            e = env.find(n[1])
            if not e: raise KeyError(n[1])
            return e.vars[n[1]]
        if k == "asg":
            v = s.ev(n[2], env)
            (env.find(n[1]) or env).vars[n[1]] = v
            return v
        if k == "ret": raise Ret(s.ev(n[1], env))
        if k == "bin": return s.binary(n[1], s.ev(n[2], env), s.ev(n[3], env))
        if k == "un": return s.unary(n, env)
        if k == "kw": return s.keyword(n, env)
        if k == "blk":  # kept: it has the locals of now, and the fields of when it runs
            e, top = env, []
            while e is not s.state: top.append(dict(e.vars)); e = e.up
            c = s.state
            for v in reversed(top): c = Env(v, c)
            return Clo(n[1], n[2], c)
        if k == "arr": return Arr([s.ev(x, env) for x in n[1]])
        if k == "tup": return Tup([s.ev(x, env) for x in n[1]])
        if k == "list": return [s.ev(x, env) for x in n[1]]
        if k == "cons":
            h = s.ev(n[1], env); t = s.ev(n[2], env)
            if type(t) is not list: raise Unknown("cons")
            return [h] + t
        if k == "dict": return {x: s.ev(y, env) for x, y in n[1]}
        if k == "interp":
            o = ""
            for x in n[1]:
                if isinstance(x, str): o += x; continue
                v = s.ev(x, env)
                o += str.__str__(v) if isinstance(v, str) and not isinstance(v, Sym) else show(v) if not isinstance(v, (float, Sym)) else s.unk()
            return o
        if k == "destr":
            v = s.ev(n[2], env); b = s.pmatch(n[1], v)
            if b is None: raise BtError("pattern_mismatch") if n[1][0] != "pmap" else BtError("key_error")
            for x, y in b.items(): (env.find(x) or env).vars[x] = y
            return v
        if k == "match":
            v = s.ev(n[1], env)
            for p, g, body in n[2]:
                b = s.pmatch(p, v)
                if b is None: continue
                e = Env(b, env)
                if g:
                    try: ok = s.ev(g, e)
                    except BtError: ok = False
                    if ok is not True: continue
                return s.ev(body, e)
            raise BtError("pattern_mismatch")
        if k == "casc":
            r = s.ev(n[1], env); v = None
            for sel, args in n[2]:
                v = s.keyword(("kw", sel, ("lit", r), args), env) if args else s.unary(("un", sel, ("lit", r)), env)
            return v
        raise ValueError(n)

    def unk(s): raise Unknown()

    def pmatch(s, p, v):
        k = p[0]
        if k == "pv":
            if len(p) > 2 and p[2]:
                ok = {"Integer": isint(v), "String": isinstance(v, str) and not isinstance(v, Sym), "Float": isinstance(v, float)}[p[2]]
                if not ok: return None
            return {} if p[1] == "_" else {p[1]: v}
        if k == "pl":
            if isinstance(p[1], float) or isinstance(v, float): raise Unknown("float pattern")
            return {} if type(p[1]) is type(v) and p[1] == v else None
        def many(ps, vs):
            b = {}
            for q, w in zip(ps, vs):
                c = s.pmatch(q, w)
                if c is None: return None
                for x, y in c.items():
                    if x in b and key(b[x]) != key(y): return None
                    b[x] = y
            return b
        if k in ("parr", "plist"):
            if type(v) is not (Arr if k == "parr" else list): return None
            if len(v) < len(p[1]) or (len(v) > len(p[1]) and not p[2]): return None
            b = many(p[1], v)
            if b is not None and p[2] and p[2] != "_":
                b[p[2]] = type(v)(v[len(p[1]):])
            return b
        if k == "ptup": return many(p[1], v) if type(v) is Tup and len(v) == len(p[1]) else None
        if k == "pmap":
            if type(v) is not dict: return None
            b = {}
            for ky, opt, q in p[1]:
                if ky in v: c = s.pmatch(q, v[ky])
                elif opt: c = {q[1]: None} if q[1] != "_" else {}
                else: return None
                if c is None: return None
                b.update(c)
            return b
        if k == "pres": return s.pmatch(p[2], v[1]) if type(v) is Res and v[0] == p[1] else None
        if k == "pbin":  # <<n:8, r/binary>>
            if type(v) is not str: raise Unknown("pbin")
            b = v.encode()
            if not b: return None
            c = {p[2]: b[0]} if p[2] != "_" else {}
            if p[3] != "_": c[p[3]] = b[1:]
            return c
        raise Unknown(k)

    def binary(s, op, a, b):
        if op in ("=:=", "=/="):
            return (key(a) == key(b)) == (op == "=:=")
        if op in ("==", "/="):
            if isnum(a) and isnum(b): e = a == b
            elif isinstance(a, (float, list, tuple)) or isinstance(b, (float, list, tuple)): raise Unknown("loose ==")
            else: e = key(a) == key(b)
            return e == (op == "==")
        if op == "++":
            if type(a) is str and type(b) is str:
                if len(a + b) > 5000: raise TooBig()
                return a + b
            if type(a) is list and type(b) is list:
                if len(a + b) > 500: raise TooBig()
                return a + b
            raise Unknown("++")
        if op in ("<", ">", "<=", ">="):
            if not (isnum(a) and isnum(b) or type(a) is str and type(b) is str):
                raise Unknown("mixed comparison")
            return {"<": a < b, ">": a > b, "<=": a <= b, ">=": a >= b}[op]
        if not isnum(a) or op == "%" and not isint(a): raise dnu(a, op)
        if not isnum(b): raise BtError("does_not_understand" if op != "%" else "type_error")
        try:
            if op == "+": return s.num(a + b)
            if op == "-": return s.num(a - b)
            if op == "*": return s.num(a * b)
            if op == "/": return s.num(float(a) / float(b))
            if op == "%":
                if not (isint(a) and isint(b)): raise BtError("type_error")
                return int(math.copysign(1, a)) * (abs(a) % abs(b))
        except (ZeroDivisionError, OverflowError):
            raise BtError("type_error", "bad arithmetic operation")
        raise ValueError(op)

    def cond(s, b):
        def f(*a): return s.truth(s.call(b, *a))
        return f

    def unary(s, n, env):
        sel = n[1]
        if sel in ("whileTrue", "whileFalse"):
            b = s.blk(n[2], env)
            while s.truth(s.call(b)) is (sel == "whileTrue"): pass
            return None
        if sel == "repeat":
            b = s.blk(n[2], env)
            while True: s.call(b)
        if sel == "value":
            b = s.blk(n[2], env)
            return s.call(b)
        r = s.ev(n[2], env)
        if sel == "isNil": return r is None
        if sel == "notNil": return r is not None
        if sel == "printString":
            if isinstance(r, float): raise Unknown("float text")
            return show(r)
        if isinstance(r, Exc):
            if sel == "message":
                if r.msg is None: raise Unknown("message")
                return r.msg
            if sel == "kind": return Sym(r.kind)
        if isinstance(r, Res):
            if sel == "isOk": return r[0]
            if sel == "isError": return not r[0]
        if isinstance(r, bool) and sel == "not": return not r
        if isnum(r):
            if sel == "abs": return abs(r)
            if sel == "negated": return -r
            if sel == "isEven" and isint(r): return r % 2 == 0
            if sel == "isOdd" and isint(r): return r % 2 == 1
            if sel == "isZero": return r == 0
            if sel == "rounded": return r if isint(r) else int(math.copysign(math.floor(abs(r) + 0.5), r)) if abs(r) < 2**52 else int(r)
            if sel == "truncated": return int(r)
            if sel == "floor": return math.floor(r)
            if sel == "ceiling": return math.ceil(r)
            if sel == "asFloat":
                return s.num(float(r))
        if type(r) in (str, list, Arr, bytes):
            if sel == "size": return len(r)
            if sel == "isEmpty": return len(r) == 0
            if sel == "reversed": return r[::-1] if type(r) is not Arr else Arr(r[::-1])
            if sel == "first" and len(r): return r[0]
            if sel == "last" and len(r): return r[-1]
            if sel == "asArray": return Arr(r)
            if sel == "asList": return list(r)
            if type(r) is str:
                if sel == "uppercase": return r.upper()
                if sel == "asInteger": raise Unknown()
        if type(r) is dict and sel == "size": return len(r)
        if type(r) is dict and sel == "values": return [r[x] for x in s.keys(r)]
        raise Unknown(sel) if sel in ("first", "last", "size", "message", "kind", "isEmpty") else dnu(r, sel)

    def keys(s, d):
        if len(d) > 30 or any(isinstance(x, Sym) for x in d): raise Unknown("key order")
        return sorted(d, key=lambda x: (type(x) is str, x))

    def keyword(s, n, env):
        sel, recv, args = n[1], n[2], n[3]
        name = " ".join(sel)
        lits = [a[0] == "blk" for a in args]
        if name in ("whileTrue", "whileFalse"):
            c = s.blk(recv, env); b = s.blk(args[0], env)
            while s.truth(s.call(c)) is (name == "whileTrue"): s.call(b)
            return None
        if name == "repeat": raise ValueError(name)
        if name == "on do":
            if recv[0] == "blk" and lits[1]:
                b = s.blk(recv, env); h = s.blk(args[1], env)
            else:
                b, h = s.ev(recv, env), s.ev(args[1], env)
            save = env.save()
            try: return s.call(b)
            except BtError as e:
                env.load(save)
                if args[0][1] not in ("Error", "Exception"): raise Unknown("class")
                return s.call(h, Exc(e.kind, e.msg))
        if name == "ensure":
            b = s.blk(recv, env); c = s.blk(args[0], env)
            try: v = s.call(b)
            except (BtError, Ret):
                s.call(c)
                raise
            s.call(c)
            return v
        if name == "tryDo":
            save = env.save()
            b = s.blk(args[0], env)
            try: return Res((True, s.call(b)))
            except BtError as e:
                env.load(save)
                return Res((False, Exc(e.kind, e.msg)))
        if recv == ("self",):
            a = [s.ev(x, env) for x in args]
            if name == "inc": return s.binary("+", a[0], 1)
            if name == "ap": return s.call(a[0])
            if name == "ap with": return s.call(a[0], a[1])
            if name == "twice": s.call(a[0]); return s.call(a[0])
            raise ValueError(name)
        if name in ("signal",) and recv[0] == "cls":
            raise BtError("signal", s.ev(args[0], env))
        if name in ("ok", "error") and recv[0] == "cls": return Res((name == "ok", s.ev(args[0], env)))
        if recv[0] == "blk" and sel[0] == "value":
            a = [s.ev(x, env) for x in args]
            return s.call(Clo(recv[1], recv[2], env), *a)
        r = s.ev(recv, env)
        # A literal block shares the method's variables; other arguments are evaluated first, in order.
        a = [Clo(x[1], x[2], env) if x[0] == "blk" else s.ev(x, env) for x in args]
        c = a[-1] if a else None
        if isinstance(r, Clo) and sel[0] == "value": return s.call(r, *a)
        if isinstance(r, bool):
            if name == "ifTrue": return s.call(c) if r else r
            if name == "ifFalse": return r if r else s.call(c)
            if name == "ifTrue ifFalse": return s.call(a[0] if r else a[1])
            if name == "ifFalse ifTrue": return s.call(a[1] if r else a[0])
            if name == "and": return s.call(c) if r else False
            if name == "or": return True if r else s.call(c)
        elif sel[0] in ("ifTrue", "ifFalse", "and", "or"): raise dnu(r, name.replace(" ", ":") + ":")
        some = lambda b: s.call(b, r) if len(b.params) else s.call(b)
        if name == "ifNil": return s.call(c) if r is None else r
        if name == "ifNotNil": return None if r is None else some(c)
        if name == "ifNil ifNotNil": return s.call(a[0]) if r is None else some(a[1])
        if name == "ifNotNil ifNil": return s.call(a[1]) if r is None else some(a[0])
        if name == "then": return s.call(c, r)
        if name in ("max", "min"):
            if not (isnum(r) and isnum(a[0])): raise Unknown()
            if type(r) is not type(a[0]) and r == a[0]: raise Unknown()
            return (max if name == "max" else min)(r, a[0])
        if isint(r):
            if name == "timesRepeat":
                for _ in range(r): s.call(c)
                return None
            if name == "to do":
                if not isint(a[0]): raise Unknown()
                for i in range(r, a[0] + 1): s.call(c, i)
                return None
            if name == "to" and isint(a[0]): return list(range(r, a[0] + 1))
            if name == "between and" and isint(a[0]) and isint(a[1]): return a[0] <= r <= a[1]
            if name == "to by do":
                if not (isint(a[0]) and isint(a[1])) or a[1] == 0: raise Unknown()
                for i in range(r, a[0] + (1 if a[1] > 0 else -1), a[1]): s.call(c, i)
                return None
            if name in ("bitAnd", "bitOr", "bitXor") and isint(a[0]):
                return {"bitAnd": r & a[0], "bitOr": r | a[0], "bitXor": r ^ a[0]}[name]
        if type(r) is dict:
            if name == "at":
                if a[0] in r: return r[a[0]]
                raise BtError("key_error")
            if name == "at ifAbsent": return r[a[0]] if a[0] in r else s.call(c)
            if name == "at ifPresent": return s.call(c, r[a[0]]) if a[0] in r else None
            if name == "at ifPresent ifAbsent": return s.call(a[1], r[a[0]]) if a[0] in r else s.call(a[2])
            if name == "at put": return {**r, a[0]: a[1]}
            if name == "includesKey": return a[0] in r
            if name in ("keysAndValuesDo", "doWithKey"):
                for x in s.keys(r): s.call(c, x, r[x])
                return None
            raise Unknown(name)
        if type(r) in (list, Arr, str): return s.coll(name, r, a, c)
        raise Unknown(name)

    def coll(s, name, r, a, c):
        T = type(r) if type(r) is not str else None
        mk = lambda l: "".join(l) if T is None else T(l)
        if name == "at":
            if not isint(a[0]): raise Unknown()
            if 1 <= a[0] <= len(r): return r[a[0] - 1]
            raise BtError("index_out_of_bounds" if len(r) or T is not list else "empty_collection")
        if name == "take" and isint(a[0]) and a[0] >= 0: return r[:a[0]] if T is not Arr else Arr(r[:a[0]])
        if name == "drop" and isint(a[0]) and a[0] >= 0: return r[a[0]:] if T is not Arr else Arr(r[a[0]:])
        if name == "includes": return any(key(x) == key(a[0]) for x in r)
        if name == "add" and T is list: return r + [a[0]]
        if name == "do":
            for x in r: s.call(c, x)
            return None
        if name == "do separatedBy":
            for i, x in enumerate(r):
                if i: s.call(a[1])
                s.call(a[0], x)
            return None
        if name == "eachWithIndex":
            for i, x in enumerate(r): s.call(c, x, i + 1)
            return None
        if name == "collect":
            o = [s.call(c, x) for x in r]
            if T is None and not all(type(x) is str for x in o): raise Unknown("string collect:")
            return mk(o)
        if name == "inject into":
            v = a[0]
            for x in r: v = s.call(c, v, x)
            return v
        if name == "detect ifNone":
            for x in r:
                if s.truth(s.call(a[0], x)): return x
            return s.call(a[1])
        if name == "anySatisfy":
            for x in r:
                if s.truth(s.call(c, x)): return True
            return False
        if name == "allSatisfy":
            for x in r:
                if not s.truth(s.call(c, x)): return False
            return True
        if name == "sort":
            if any(type(x) is not type(r[0]) for x in r): raise Unknown()
            import functools
            return mk(sorted(r, key=functools.cmp_to_key(lambda x, y: -1 if s.truth(s.call(c, x, y)) else 1)))
        if name in ("select", "reject"):
            return mk([x for x in r if s.truth(s.call(c, x)) is (name == "select")])
        if name == "count": return sum([1 for x in r if s.truth(s.call(c, x))])
        if name == "flatMap":
            o = []
            for x in r:
                l = s.call(c, x)
                if type(l) is not list: raise Unknown()
                o += l
            return o
        if name in ("takeWhile", "dropWhile"):
            i = 0
            while i < len(r) and s.truth(s.call(c, r[i])): i += 1
            return r[:i] if name == "takeWhile" else r[i:]
        raise Unknown(name)
