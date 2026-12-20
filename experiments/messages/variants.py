"""Isolated, unshipped rendering experiments; never use oracle information."""

import copy
import difflib
import json
import re

VARIANTS = (
    "ours_text",
    "ours_json",
    "official_text",
    "names",
    "type_path",
    "argument",
    "causes",
    "limit",
    "cases",
    "replacement",
)


def declarations(files):
    result = {}
    for path, source in files.items():
        module = re.search(r"module\s+(\w+)\s+exposing", source)
        imports = re.findall(r"import\s+(\w+)(?:\s+as\s+(\w+))?", source)
        names = re.findall(r"^(\w+)\s*(?::|(?:[^\n=]*)=)", source, re.M)
        names += re.findall(r"(?:=|\|)\s*([A-Z]\w*)", source)
        result[path] = (module.group(1) if module else "", imports, sorted(set(names)))
    return result


def in_scope(files, path):
    info = declarations(files)
    if path not in info:
        return []
    _, imports, local = info[path]
    candidates = list(local)
    source = files[path]
    # The corpus uses exposing (..) for modules, and explicit imported constructors.
    # Do not suggest another module's private or unimported symbols.
    for module, alias in imports:
        for other, (name, _, names) in info.items():
            if name == module:
                exposure = re.search(
                    r"module\s+\w+\s+exposing\s*\((.*?)\)\s*\n", files[other]
                )
                public = exposure.group(1) if exposure else ""
                for name in names:
                    if (
                        public == ".."
                        or re.search(r"\b" + re.escape(name) + r"\b", public)
                        or name[0].isupper()
                    ):
                        candidates.append((alias or module) + "." + name)
                        if re.search(r"import\s+" + module + r"[^\n]*exposing", source):
                            candidates.append(name)
    # Record labels are structural, not values in scope.
    return sorted(set(candidates))


def nearest(found, candidates):
    # Resolvers sometimes describe the name instead of emitting only the identifier.
    quoted = re.search(r"'([^']+)'", found)
    words = [quoted.group(1)] if quoted else re.findall(r"[A-Za-z_][\w.]*", found)
    scored = []
    for candidate in candidates:
        score = max(
            (difflib.SequenceMatcher(None, word, candidate).ratio() for word in words),
            default=0,
        )
        if score >= 0.6 and candidate not in words:
            scored.append((score, candidate))
    scored.sort(key=lambda pair: (-pair[0], pair[1]))
    return [name for _, name in scored[:3]]


def distance(left, right):
    row = list(range(len(right) + 1))
    for i, a in enumerate(left, 1):
        following = [i]
        for j, b in enumerate(right, 1):
            following.append(min(following[-1] + 1, row[j] + 1, row[j - 1] + (a != b)))
        row = following
    return row[-1]


def argument_number(prefix):
    depth, complete, active = 0, 0, False
    for char in prefix:
        if char.isspace() and depth == 0:
            if active:
                complete += 1
                active = False
        else:
            active = True
            if char in "({[":
                depth += 1
            elif char in ")}]":
                depth -= 1
    return complete + 1


def type_difference(expected, found):
    # Compare balanced structural components, retaining the original types too.
    def parts(text):
        stack, current, result = [], "", []
        for char in text:
            if char in "{([":
                stack.append(char)
            elif char in "})]":
                if stack:
                    stack.pop()
            if char == "," and not stack:
                result.append(current.strip())
                current = ""
            else:
                current += char
        result.append(current.strip())
        return result

    def walk(a, b, path):
        if a == b:
            return []
        if (
            a.startswith("{")
            and b.startswith("{")
            and a.endswith("}")
            and b.endswith("}")
        ):

            def fields(text):
                return dict(
                    (p.split(":", 1)[0].strip(), p.split(":", 1)[1].strip())
                    for p in parts(text[1:-1])
                    if ":" in p
                )

            left, right = fields(a), fields(b)
            return [
                entry
                for key in sorted(left.keys() | right.keys())
                for entry in walk(
                    left.get(key, "<absent>"),
                    right.get(key, "<absent>"),
                    path + "." + key,
                )
            ]
        return [{"path": path, "expected": a, "found": b}]

    return walk(expected, found, "$")


def render(variant, base, files, limit=3):
    if variant == "ours_text":
        return base["text"]
    if variant == "official_text":
        return base["official"]
    data = copy.deepcopy(json.loads(base["json"]))
    diagnostics = data["diagnostics"]
    if variant == "limit":
        data["diagnostics"] = diagnostics[:limit]
        if len(diagnostics) > limit:
            data["omitted"] = len(diagnostics) - limit
    for diagnostic in diagnostics:
        path = diagnostic["path"].removeprefix("src/")
        source = files.get(path, "")
        code = diagnostic["code"]
        if variant in ("names", "replacement") and code in ("R001", "R002"):
            choices = nearest(diagnostic["found"], in_scope(files, path))
            if variant == "names" and choices:
                diagnostic["nearest"] = choices
            quoted = re.search(r"'([^']+)'", diagnostic["found"])
            target = quoted.group(1) if quoted else diagnostic["found"]
            unique = [
                name for name in in_scope(files, path) if distance(target, name) == 1
            ]
            if variant == "replacement" and len(unique) == 1:
                diagnostic["replacement"] = unique[0]
        if variant == "type_path" and code in ("T001", "T003"):
            difference = type_difference(diagnostic["expected"], diagnostic["found"])
            if difference and any(entry["path"] != "$" for entry in difference):
                diagnostic["difference"] = difference
                diagnostic.pop("expected")
                diagnostic.pop("found")
        if variant == "argument" and code.startswith("T"):
            line = diagnostic["range"]["start"]["line"]
            lines = source.splitlines()
            text = lines[line - 1] if 0 < line <= len(lines) else ""
            for qualifier, name in re.findall(r"\b([A-Z]\w*)\.(\w+)\b", text):
                for other, contents in files.items():
                    header = re.search(r"module\s+(\w+)", contents)
                    if not header or header.group(1) != qualifier:
                        continue
                    signature = re.search(r"^" + name + r"\s*:\s*(.+)$", contents, re.M)
                    if signature:
                        prefix = text[
                            : max(0, diagnostic["range"]["start"]["column"] - 1)
                        ]
                        call = prefix.split(qualifier + "." + name, 1)
                        diagnostic["call"] = {
                            "function": qualifier + "." + name,
                            "signature": signature.group(1),
                            "defined": "src/" + other,
                            "line": contents[: signature.start()].count("\n") + 1,
                            "argument": argument_number(call[-1])
                            if len(call) == 2
                            else 1,
                        }
        if variant == "cases" and code == "C001":
            # Case witnesses come from visible constructors; mirror branches in the
            # domain's independent code table, never the saved good program.
            constructors = []
            for contents in files.values():
                for declaration in re.findall(
                    r"^type\s+\w+\s*=\s*(.+)$", contents, re.M
                ):
                    constructors += [part.strip() for part in declaration.split("|")]
            branches = set(re.findall(r"^\s+([A-Z]\w*)\s*->", source, re.M))
            missing = [
                name
                for name in constructors
                if name not in branches and re.fullmatch(r"[A-Z]\w*", name)
            ]
            if missing:
                diagnostic["missingCases"] = missing
    if variant == "causes":
        # Related origins preceding consequences; retain every independent error.
        by_place = {(d["path"], d["range"]["start"]["line"]): d for d in diagnostics}
        ordered, visited = [], set()

        def visit(d):
            if d["id"] in visited:
                return
            visited.add(d["id"])
            for related in d.get("related", []):
                origin = by_place.get(
                    (related["path"], related["range"]["start"]["line"])
                )
                if origin:
                    visit(origin)
            ordered.append(d)

        for d in diagnostics:
            visit(d)
        data["diagnostics"] = ordered
    return json.dumps(data, separators=(",", ":"), ensure_ascii=False)
