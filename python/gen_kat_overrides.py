"""Regenerate kat_overrides.json from parse-kat.lisp.

lookup-morphology :kat has hard-coded readings for a number of words which
take precedence over the transducers.  parse-kat.lisp stays their source:
rerun this script after changing them.

    python3 gen_kat_overrides.py

The result maps word -> {variety or "*": [[lemma, features], ...]}.
"""

import json
import re
from pathlib import Path

HERE = Path(__file__).resolve().parent

_TOKEN = re.compile(r'''
    \s+ | ;[^\n]* | \#\|.*?\|\#              # skipped
  | (?P<open>\() | (?P<close>\))
  | "(?P<string>(?:\\.|[^"\\])*)"
  | (?P<feature>\#[+-])
  | (?P<atom>\#\\. [^\s()]* | [^\s()";]+)
''', re.VERBOSE | re.DOTALL)


class Symbol(str):
    """A Lisp symbol, to tell it apart from a string."""


def _tokens(text):
    for match in _TOKEN.finditer(text):
        kind = match.lastgroup
        if kind:
            yield kind, match.group(kind)


def _read(tokens):
    """The next form; None for a closing paren."""
    kind, value = next(tokens)
    if kind == "close":
        return None
    if kind == "open":
        items = []
        while True:
            item = _read(tokens)
            if item is None:
                return items
            items.append(item)
    if kind == "string":
        return re.sub(r"\\(.)", r"\1", value)
    if kind == "feature":
        feature, form = _read(tokens), _read(tokens)
        # only forms switched off for good are expected
        if value != "#+" or feature not in ("test", "ignore", "orig"):
            raise ValueError("unexpected reader conditional %s%s" % (value, feature))
        return _read(tokens)
    return Symbol(value.lower())


def _readings(form):
    """(list (list lemma features nil nil) ...) -> [[lemma, features], ...]"""
    if form[0] != "list" or any(r[0] != "list" for r in form[1:]):
        raise ValueError("unexpected readings: %r" % form)
    return [[r[1], r[2]] for r in form[1:]]


def extract(source):
    start = source.index("(defmethod lookup-morphology ((language (eql :kat))")
    method = _read(_tokens(source[start:]))
    cond = next(f for f in method if isinstance(f, list) and f[0] == "cond")

    table = {}
    for clause in cond[1:]:
        test, body = clause[0], clause[1]
        if test == "t":
            break
        variety = "*"
        if test[0] == "and":
            _, test, (eq, var, keyword) = test
            if eq != "eq" or var != "variety":
                raise ValueError("unexpected condition in clause: %r" % clause)
            variety = keyword.lstrip(":")
        if test[0] != "string=" or test[1] != "word":
            raise ValueError("unexpected test: %r" % test)
        entry = table.setdefault(test[2], {})
        if "*" in entry:
            continue  # shadowed by an earlier clause, as in cond
        if body[0] == "case" and body[1] == "variety":
            for key, form in body[2:]:
                key = "*" if key == "otherwise" else key.lstrip(":")
                entry.setdefault(key, _readings(form))
        else:
            entry.setdefault(variety, _readings(body))
    return table


def main():
    source = (HERE.parent / "parse-kat.lisp").read_text(encoding="utf-8")
    table = extract(source)
    with open(HERE / "kat_overrides.json", "w", encoding="utf-8") as stream:
        json.dump(table, stream, ensure_ascii=False, indent=1)
        stream.write("\n")
    print("%d words written to kat_overrides.json" % len(table))


if __name__ == "__main__":
    main()
