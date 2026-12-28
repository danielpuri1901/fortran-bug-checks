#!/usr/bin/env python3
"""Write one patch per planted bug into bugs/. Mechanical: every rule, every site."""
import difflib, pathlib, re

ROOT = pathlib.Path(__file__).resolve().parent.parent
FILES = ["extended_range", "bsplines", "log_gamma", "error_state"]
# neighbours of the same type in the former COMMON blocks DXBLK2 and DXBLK3
NEIGHBOURS = [("radix", "radixl"), ("radixl", "rad2l"), ("rad2l", "dlg10r"),
              ("l", "l2"), ("l2", "kmax"), ("nlg102", "mlg102")]
DECL = re.compile(r"^(\s*)(integer|real\(dp\)|logical)((?:\s*,\s*(?:save|parameter|intent\(\w+\)))*)\s*::\s*(.*)$")
HEAD = re.compile(r"^\s*(?:subroutine|integer function|real\(dp\) function)\s+(\w+)\((.*)\)\s*$")
END = re.compile(r"^\s*end (?:subroutine|function)\b")
LITERAL = r"-?\d+(?:\.\d+)?(?:_dp)?"


def code(line):
    """The line without its comment (no string in modern/ contains '!')."""
    return line.split("!")[0]


def split_items(text):
    items, depth, start = [], 0, 0
    for i, c in enumerate(text):
        depth += (c in "([") - (c in ")]")
        if c == "," and depth == 0:
            items.append(text[start:i].strip())
            start = i + 1
    return items + [text[start:].strip()]


def statements(lines):
    """(first line, last line + 1, joined code) for every statement."""
    i = 0
    while i < len(lines):
        j, text = i, code(lines[i]).rstrip()
        while text.endswith("&"):
            j += 1
            text = text[:-1] + code(lines[j]).strip()
        yield i, j + 1, text
        i = j + 1


class Var:
    def __init__(self, name, item, line, match, unit):
        self.name, self.item, self.line, self.unit = name, item, line, unit
        self.indent, self.type, attrs, items = match.groups()
        self.param = "parameter" in attrs
        self.attrs, self.siblings = attrs, split_items(items)


def parse(lines):
    """Module variables, and for each procedure its range, dummies and variables."""
    module, procs, current = {}, [], None
    for a, b, text in statements(lines):
        if head := HEAD.match(text):
            current = dict(name=head[1], start=a, dummies=[d.strip() for d in head[2].split(",")], vars={})
        elif END.match(text) and current:
            current["end"] = b
            procs.append(current)
            current = None
        elif decl := DECL.match(text):
            for item in split_items(decl[4]):
                name = re.match(r"\w+", item)[0]
                var = Var(name, item, a, decl, current["name"] if current else "module")
                (current["vars"] if current else module)[name] = var
    return module, procs


def uses(name, text):
    return re.search(rf"(?<![\w.'])%s(?![\w'])" % name, text) is not None


def without(lines, var):
    """The lines with var taken out of its declaration, and the index after it."""
    end = next(b for a, b, _ in statements(lines) if a == var.line)
    rest = [i for i in var.siblings if i != var.item]
    new = [f"{var.indent}{var.type}{var.attrs} :: {', '.join(rest)}"] if rest else []
    return lines[:var.line] + new + lines[end:], var.line + len(new)


def redeclare(lines, var, type_, item=None):
    new, at = without(lines, var)
    return new[:at] + [f"{var.indent}{type_}{var.attrs} :: {item or var.item}"] + new[at:]


def bugs_in(lines):
    """Yield (kind, routine, description, changed lines)."""
    module, procs = parse(lines)
    everyone = list(module.values()) + [v for p in procs for v in p["vars"].values()]

    # 1. wrong type: integers that take part in *, / or mod
    for v in everyone:
        proc = next((p for p in procs if p["name"] == v.unit), None)
        if v.type != "integer" or v.param or (proc and v.name in proc["dummies"]):
            continue
        scope = lines[proc["start"]:proc["end"]] if proc else lines
        if any(uses(v.name, t) and "::" not in t and re.search(r"\*|/(?!=)|\bmod\(", t)
               for _, _, t in statements(scope)):
            for type_ in ("real", "integer(2)"):
                yield "wrong_type", v.unit, f"{v.name}: integer -> {type_}", redeclare(lines, v, type_)

    # 2. implicit typing: the I-N rule would give another type or kind
    for v in everyone:
        if v.param or (v.type == "integer" and v.name[0] in "ijklmn"):
            continue
        new, _ = without(lines, v)
        new = [x for x in new if x.strip() != "implicit none"]
        yield "implicit_typing", v.unit, f"{v.name}: declaration and implicit none removed", new

    # 3. shared memory
    for p in procs:
        a, b = p["start"], p["end"]
        body = "\n".join(code(x) for x in lines[a:b])
        for x, y in NEIGHBOURS:
            if x in module and y in module and (uses(x, body) or uses(y, body)):
                swap = lambda m: y if m[0] == x else x
                new = [re.sub(rf"(?<![\w.'])(?:{x}|{y})(?![\w'])", swap, s.split("!")[0]) +
                       ("!" + s.split("!", 1)[1] if "!" in s else "") for s in lines[a:b]]
                yield "shared_memory", p["name"], f"{x} and {y} swapped", lines[:a] + new + lines[b:]
        for name, v in module.items():
            if uses(name, body) and name not in p["vars"] and name not in p["dummies"]:
                at = max([q.line for q in p["vars"].values()], default=a)
                at = next(e for s, e, _ in statements(lines) if s == at)
                local = f"    {v.type} :: {v.item.split('=')[0].strip()}"
                yield "shared_memory", p["name"], f"local copy of {name}", lines[:at] + [local] + lines[at:]

    # 4. SAVE: lose a needed one, or turn a reset into an initial value
    for p in procs:
        for v in p["vars"].values():
            if "save" in v.attrs:
                name, init = (s.strip() for s in v.item.split("=", 1))
                bare = name.split("(")[0]
                new = redeclare(lines, v, v.type, name)
                new = [x.replace(", save ::", " ::") if re.search(rf":: {re.escape(name)}$", x) else x for x in new]
                decls = [e for s_, e, t in statements(new) if "::" in t and p["start"] < s_ < p["end"]]
                at = max(decls)
                yield "save", p["name"], f"{bare}: SAVE lost", new[:at] + [f"    {bare} = {init}"] + new[at:]
        for a, b, text in statements(lines[p["start"]:p["end"]]):
            m = re.match(rf"^\s*(\w+)\s*=\s*({LITERAL})\s*$", text)
            v = m and p["vars"].get(m[1])
            if not v or v.param or v.name in p["dummies"] or "=" in v.item:
                continue
            at = p["start"] + a
            new = lines[:at] + lines[at + b - a:]
            new = redeclare(new, v, v.type, f"{v.item} = {m[2]}")
            yield "save", p["name"], f"{v.name} = {m[2]} becomes an initial value", new

    # 5. single precision: one statement loses _dp
    for a, b, text in statements(lines):
        if re.search(r"\d_dp\b", text):
            new = [re.sub(r"(?<=\d)_dp\b", "", x) for x in lines[a:b]]
            yield "single_precision", unit_of(procs, a), f"_dp lost: {text.strip()[:60]}", lines[:a] + new + lines[b:]

    # 6. limits
    for i, line in enumerate(lines):
        s = code(line)
        if loop := re.match(r"^(\s*do \w+ = [^,]+, )([^,]+?)(, .+)?\s*$", s):
            for delta in ("- 1", "+ 1"):
                new = f"{loop[1]}{loop[2]} {delta}{loop[3] or ''}"
                yield "limit", unit_of(procs, i), new.strip(), lines[:i] + [new] + lines[i + 1:]
        elif re.match(r"^\s*(if|else if|do while)\b", s):
            for m in re.finditer(r"<=|>=|<|>", s):
                op = {"<": "<=", "<=": "<", ">": ">=", ">=": ">"}[m[0]]
                new = line[:m.start()] + op + line[m.end():]
                yield "limit", unit_of(procs, i), new.strip(), lines[:i] + [new] + lines[i + 1:]


def unit_of(procs, i):
    return next((p["name"] for p in procs if p["start"] <= i < p["end"]), "module")


def main():
    out = ROOT / "bugs"
    out.mkdir(exist_ok=True)
    for old in out.glob("*.patch"):
        old.unlink()
    n = 0
    for name in FILES:
        lines = (ROOT / "modern" / f"{name}.f90").read_text().splitlines()
        for kind, routine, what, new in bugs_in(lines):
            diff = list(difflib.unified_diff(lines, new, f"a/{name}.f90", f"b/{name}.f90", lineterm=""))
            assert diff, f"generator error, no change: {kind} {routine} {what}"
            n += 1
            head = f"kind: {kind}\nroutine: {routine}\nchange: {what}\n"
            (out / f"{n:03}-{kind}-{routine}.patch").write_text(head + "\n".join(diff) + "\n")
    print(n, "patches")


if __name__ == "__main__":
    main()
