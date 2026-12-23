"""Georgian morphological lookup: a Python port of lookup-morphology :kat.

The reference implementation is parse-kat.lisp (with the Xerox backend);
keep the two in step.  Transducers are the foma builds in ../regex/kat/.  The
networks are large: libfoma needs foma-large-net.patch.

Usage:
    python3 lookup_kat.py სახლი დიდია           # New Georgian
    python3 lookup_kat.py -v og სახლი
    echo სახლი | python3 lookup_kat.py         # one word per line

    from lookup_kat import GeorgianAnalyzer
    analyzer = GeorgianAnalyzer(varieties=("ng",))
    for lemma, features in analyzer.lookup("სახლი"):
        ...

Not ported: the guess tables of the two-pass file parser (guess-table), whose
contents come from a CG3 run.
"""

import argparse
import json
import re
import sys
import time
from pathlib import Path

from lookup_abk import Transducer

HERE = Path(__file__).resolve().parent
DEFAULT_REGEX_DIR = HERE.parent / "regex" / "kat"

VARIETIES = ("og", "oge", "xm", "hm", "mg", "ng", "jg")

# Transducers per variety, in order of priority: the first one that has an
# analysis wins.  As in init-transducers, "kat" is handled as "ng".
_OG = ("georgian-morph-og", "georgian-morph-ng")
_NG = ("georgian-morph-ng", "georgian-redup-ng", "georgian-morph-ng-pv",
       "ng-prefix-noun-adj", "anthr-coll", "foreign-morph", "georgian-guessed")
_CASCADES = {
    "og": _OG,
    "oge": _OG,
    "xm": ("georgian-morph-xanmeti", "georgian-morph-haemeti", "georgian-morph-og"),
    "hm": ("georgian-morph-haemeti", "georgian-morph-xanmeti", "georgian-morph-og"),
    "mg": ("georgian-morph-mg", "georgian-morph-ng", "georgian-morph-og"),
    "ng": _NG,
    "jg": _NG,
}
# the Lisp code only warns if one of these is missing
_OPTIONAL = {"georgian-morph-mg", "georgian-redup-ng", "georgian-morph-ng-pv",
             "ng-prefix-noun-adj", "anthr-coll", "foreign-morph",
             "georgian-guessed"}

_STRIPPED_CHARS = str.maketrans("", "", "ՙ‹›{}\\|")

# reduplication: 0/1=2/3+4
_REDUPLICATION = re.compile(r"^([^/=+]+)/([^/=+]+)=([^/=+]+)/([^/=+]+)\+(.*)$")


def _normalize_reduplication(reading):
    """Move the two roots of a reduplicated form behind the two lemmas."""
    match = _REDUPLICATION.match(reading)
    if not match:
        return reading
    lemma1, root1, lemma2, root2, features = match.groups()
    roots = root1 if root1 == root2 else root1 + "=" + root2
    return "%s=%s/%s+%s" % (lemma1, lemma2, roots, features)


def _remove_subsumed_preverbs(readings):
    """Drop readings with a specific preverb if the wildcard "*" one exists."""
    wildcards = [r for r in readings if r.startswith("*")]
    if not wildcards:
        return readings
    return [r for r in readings
            if r.startswith("*")
            or all(w[2:] != r[r.find("·") + 1:] for w in wildcards)]


def _split_reading(reading):
    """'lemma+F1+F2' -> (lemma, "F1 F2").

    Features start at the first "+" followed by an upper case Latin letter,
    since lemmas may contain "+" themselves.
    """
    start = None
    for i, c in enumerate(reading):
        if c == "+":
            start = i
        if start is not None and i == start + 1 and "A" <= c <= "Z":
            break
    if start is None:
        return reading, ""
    return reading[:start], reading[start:].replace("+", " ")[1:]


def _append_readings(collected, word, readings, variety, net=None,
                     og_readings="", tmesis_segment=None, prev=""):
    """Add raw transducer output to collected, newest first.

    Returns prev, the last raw reading, so that a "+NonStand" variant of it
    in the next call is dropped as well.
    """
    for reading in _remove_subsumed_preverbs(sorted(readings)):
        if net == "georgian-redup-ng":
            reading = _normalize_reduplication(reading)
        if not (reading.startswith(prev) and reading[len(prev):] == "+NonStand"):
            lemma, features = _split_reading(reading)
            # xanmeti/haemeti forms which the OG transducer does not know
            if variety in ("xm", "hm"):
                if ("ხ" in word and net == "georgian-morph-xanmeti"
                        and reading not in og_readings):
                    features += " Xan"
                elif ("ჰ" in word and net == "georgian-morph-haemeti"
                        and reading not in og_readings):
                    features += " Hae"
            if not (tmesis_segment == "infix" and "N " in features):
                if tmesis_segment == "infix":
                    features += " <TmInfix>"
                elif tmesis_segment == "verb":
                    features += " <TmV>"
                if (lemma, features) not in collected:
                    collected.insert(0, (lemma, features))
        prev = reading
    return prev


class GeorgianAnalyzer:
    """Morphological analyzer for single Georgian words.

    Only the transducers needed for the given varieties are loaded.  Loading
    takes a while, so progress is reported on stderr unless progress=False.
    """

    def __init__(self, varieties=("ng",), regex_dir=DEFAULT_REGEX_DIR, progress=True):
        regex_dir = Path(regex_dir)
        self.varieties = tuple("ng" if v == "kat" else v for v in varieties)
        for variety in self.varieties:
            if variety not in VARIETIES:
                raise ValueError("unknown variety: %s" % variety)

        def report(text, end="\n"):
            # stderr keeps the readings on stdout clean
            if progress:
                print(text, end=end, file=sys.stderr, flush=True)

        names = []
        for variety in self.varieties:
            names += _CASCADES[variety]
            if variety in ("xm", "hm"):
                names += _OG  # to recognize forms specific to xanmeti/haemeti
        guesser = "ng" in self.varieties
        if guesser:
            names.append("guessed-verb")
        names = list(dict.fromkeys(names))  # each one once, keeping the order

        self.nets = {}
        start = time.monotonic()
        for number, name in enumerate(names, 1):
            path = regex_dir / (name + ".foma")
            if not path.is_file() and name in _OPTIONAL:
                print("Warning: file not found: %s" % path, file=sys.stderr)
                continue
            size = path.stat().st_size / 1e6
            report("Loading %d/%d %s (%.0f MB) ... " % (number, len(names), name, size),
                   end="")
            before = time.monotonic()
            self.nets[name] = Transducer(path)
            report("%.0f s" % (time.monotonic() - before))
        report("Transducers loaded in %.0f s" % (time.monotonic() - start))

        with open(HERE / "kat_overrides.json", encoding="utf-8") as stream:
            self.overrides = json.load(stream)

    def lookup(self, word, variety=None, tmesis_segment=None):
        """Readings of word as a list of (lemma, "Feat Feat ...") tuples.

        variety defaults to the first one loaded.  tmesis_segment is "infix"
        or "verb" for the parts of an Old Georgian word split by tmesis.
        """
        variety = variety or self.varieties[0]
        variety = "ng" if variety == "kat" else variety
        entry = self.overrides.get(word, {})
        override = entry.get(variety, entry.get("*"))
        if override:
            return [tuple(reading) for reading in override]
        if variety not in VARIETIES:
            return [("-", "Foreign %s" % variety.upper())]
        if variety not in self.varieties:
            raise ValueError("transducers for %s are not loaded" % variety)

        stripped = word.translate(_STRIPPED_CHARS)
        cascade = _CASCADES[variety]
        if " " in stripped:
            # two- and three-word expressions: the Xerox pattern nets do not
            # match a space, the foma ones would accept any word sequence
            cascade = tuple(name for name in cascade
                            if name not in ("georgian-guessed", "foreign-morph"))
        net, readings = self._first_analysis(cascade, stripped)
        og_readings = ""
        if variety in ("xm", "hm"):
            og_readings = "\n".join(self._first_analysis(_OG, stripped)[1])

        collected = []
        _append_readings(collected, stripped, readings, variety, net=net,
                         og_readings=og_readings, tmesis_segment=tmesis_segment)
        if (variety == "ng" and " " not in stripped
                and (not collected or "Guess" in collected[0][1])):
            collected += self._guess_verb(stripped)
        return collected

    def _first_analysis(self, cascade, word):
        for name in cascade:
            net = self.nets.get(name)
            readings = net.apply(word) if net else []
            if readings:
                return name, readings
        return None, []

    def _guess_verb(self, word):
        """Guess unknown NG verbs.

        The guesser transducer knows the affixes but no roots: every possible
        root substring is replaced by "$", looked up, and put back.
        """
        net = self.nets["guessed-verb"]
        collected, prev = [], ""
        for start in range(len(word) - 1):
            for end in range(start + 1, len(word) - 1):
                root = word[start:end]
                readings = net.apply(word[:start] + "$" + word[end:])
                if readings:
                    readings = [r.replace("$", root) + " GuessV Guess" for r in readings]
                    prev = _append_readings(collected, word, readings, "ng", prev=prev)
        return collected


def main(argv=None):
    parser = argparse.ArgumentParser(description="Georgian morphological lookup")
    parser.add_argument("words", nargs="*", help="default: one word per line on stdin")
    parser.add_argument("-v", "--variety", default="ng",
                        choices=VARIETIES + ("kat",), help="default: ng")
    parser.add_argument("--regex-dir", default=DEFAULT_REGEX_DIR)
    parser.add_argument("-q", "--quiet", action="store_true",
                        help="no progress output while loading")
    args = parser.parse_args(argv)

    analyzer = GeorgianAnalyzer((args.variety,), args.regex_dir,
                                progress=not args.quiet)
    for word in args.words or (line.strip() for line in sys.stdin):
        if not word:
            continue
        for lemma, features in analyzer.lookup(word) or [("?", "")]:
            print(word, lemma, features, sep="\t")


if __name__ == "__main__":
    main()
