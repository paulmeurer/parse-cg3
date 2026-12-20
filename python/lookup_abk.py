"""Abkhaz morphological lookup: a Python port of lookup-morphology :abk.

The reference implementation is parse-abk.lisp; keep the two in step.
Transducers are the foma builds in ../regex/abk/, read through libfoma, so no
Xerox software is needed.  The feature order comes from
../sorted-features-abk.txt.  The verb networks are larger than 2 GB
uncompressed, which libfoma 0.9.18 cannot read: apply foma-large-net.patch
to foma, or point LIBFOMA to a patched build.

Usage:
    python3 lookup_abk.py ашкол иҟоуп        # readings for the given words
    echo ашкол | python3 lookup_abk.py       # one word per line

    from lookup_abk import AbkhazAnalyzer
    analyzer = AbkhazAnalyzer()
    for lemma, features in analyzer.lookup("ашкол"):
        ...
"""

import argparse
import ctypes
import ctypes.util
import os
import sys
import time
from pathlib import Path

DEFAULT_REGEX_DIR = Path(__file__).resolve().parents[1] / "regex" / "abk"
# shared with parse-abk.lisp
FEATURE_ORDER_FILE = Path(__file__).resolve().parents[1] / "sorted-features-abk.txt"

# an export of the Lisp dictionary table (abnc/dictionary.lisp), if there is one
_DICTIONARY_FILE = Path(__file__).resolve().parents[1] / "abk-dictionary.tsv"
DEFAULT_DICTIONARY = _DICTIONARY_FILE if _DICTIONARY_FILE.is_file() else None

ACUTE = "\u0301"
_STRIPPED_CHARS = str.maketrans("", "", "ՙ‹›{}\\|")
_WRONG_TO_CORRECT = str.maketrans("ԥԤӷӶӌӋ", "ҧҦҕҔҷҶ")


def normalize_characters(text):
    """Replace newer Abkhaz letter variants by the ones the transducers use.

    parse-text does this before tokenizing; lookup() itself does not.
    """
    return text.translate(_WRONG_TO_CORRECT)


# ----------------------------------------------------------------------
# libfoma
# ----------------------------------------------------------------------

def _load_libfoma():
    # find_library may return a bare soname from /usr/local/lib that the
    # dynamic loader does not search, hence the explicit path as last resort
    candidates = [os.environ.get("LIBFOMA"), ctypes.util.find_library("foma"),
                  "/usr/local/lib/libfoma.so"]
    for name in filter(None, candidates):
        try:
            lib = ctypes.CDLL(name)
            break
        except OSError:
            continue
    else:
        raise OSError("libfoma not found; set LIBFOMA to its path")
    lib.fsm_read_binary_file.argtypes = [ctypes.c_char_p]
    lib.fsm_read_binary_file.restype = ctypes.c_void_p
    lib.apply_init.argtypes = [ctypes.c_void_p]
    lib.apply_init.restype = ctypes.c_void_p
    lib.apply_up.argtypes = [ctypes.c_void_p, ctypes.c_char_p]
    lib.apply_up.restype = ctypes.c_char_p
    return lib


class Transducer:
    """One foma network, applied from the surface side.

    Not thread safe: the apply handle holds the state of the enumeration.
    """

    _lib = None

    def __init__(self, path):
        if Transducer._lib is None:
            Transducer._lib = _load_libfoma()
        path = Path(path)
        if not path.is_file():
            raise FileNotFoundError(path)
        net = self._lib.fsm_read_binary_file(os.fsencode(str(path)))
        if not net:
            raise OSError("not a foma binary: %s" % path)
        self._handle = self._lib.apply_init(net)

    def apply(self, word):
        """All analyses of word, in the order foma produces them."""
        results = []
        result = self._lib.apply_up(self._handle, word.encode("utf-8"))
        while result is not None:
            results.append(result.decode("utf-8"))
            result = self._lib.apply_up(self._handle, None)
        return results


# ----------------------------------------------------------------------
# Data files
# ----------------------------------------------------------------------

def load_feature_order(path):
    """Canonical feature order (sorted-features.txt) as feature -> rank."""
    order = {}
    with open(path, encoding="utf-8") as stream:
        for line in stream:
            line = line.strip()
            if line and not line.startswith("#"):
                order[line] = len(order)
    return order


def load_dictionary(path):
    """Dictionary lemmas from a TSV file: lemma [TAB "hunting-lang"].

    The Lisp system fills this table from a database; abnc/dictionary.lisp
    also writes the export to ../abk-dictionary.tsv.
    """
    table = {}
    with open(path, encoding="utf-8") as stream:
        for line in stream:
            fields = line.rstrip("\n").split("\t")
            if fields[0]:
                table[fields[0]] = fields[1] if len(fields) > 1 and fields[1] else True
    return table


# ----------------------------------------------------------------------
# Lemma and feature helpers
# ----------------------------------------------------------------------

def _word_equals_lemma(word, lemma):
    return word == "".join(c for c in lemma if c not in "-" + ACUTE + "·:")


def _split_reading(reading):
    """'prefixes*lemma+F1+F2' -> (lemma, [F1, F2, prefix features...])."""
    star = reading.find("*")
    f_start = reading.find("+", max(star, 1))
    if f_start < 0:
        f_start = len(reading)
    features = [f for f in reading[f_start:].split("+") if f]
    if star >= 0:
        features += [f for f in reading[:star].split("+") if f]
    return reading[star + 1:f_start], features


def _precedes(x, y):
    """The Lisp sort predicate: lemma, then number of features.

    For equal counts it is not a consistent order (both of two readings can
    precede each other), but it is what the original does.
    """
    if x[0] != y[0]:
        return x[0] < y[0]
    if len(x[1]) != len(y[1]):
        return len(x[1]) < len(y[1])
    return any(f1 < f2 for f1, f2 in zip(x[1], y[1]))


def _merge_sort(items, precedes):
    """CCL's list sort (bottom-up merge sort).

    Python's sorted() would order readings differently where the predicate
    is inconsistent, and the order decides what _mark_redundant folds.
    """
    runs = [[item] for item in items]
    while len(runs) > 1:
        merged = []
        for i in range(0, len(runs) - 1, 2):
            left, right = runs[i], runs[i + 1]
            run, l, r = [], 0, 0
            while l < len(left) and r < len(right):
                if precedes(right[r], left[l]):
                    run.append(right[r])
                    r += 1
                else:
                    run.append(left[l])
                    l += 1
            merged.append(run + left[l:] + right[r:])
        if len(runs) % 2:
            merged.append(runs[-1])
        runs = merged
    return runs[0] if runs else []


def _mark_redundant(readings):
    """Fold a reading that only adds Det (or LO:3SgNH) into its shorter twin.

    The longer reading is dropped and the shorter one gets "[Det]" resp.
    "[LO:3SgNH]".  Expects readings sorted by lemma and feature count.
    """
    kept = []
    prev_lemma, prev_features, prev_filtered = "", [], []
    for lemma, features in readings:
        filtered = [f for f in features if f != "<Relax>"]
        if lemma == prev_lemma and len(prev_filtered) == len(filtered) - 1:
            diff = [f for f in filtered if f not in prev_filtered]
        else:
            diff = []
        if diff == ["Det"]:
            prev_features.append("[Det]")
        elif diff == ["LO:3SgNH"]:
            prev_features.append("[LO:3SgNH]")
        else:
            kept.append((lemma, features))
        if lemma != prev_lemma or len(filtered) > len(prev_filtered) + 1:
            prev_lemma, prev_features, prev_filtered = lemma, features, filtered
    return kept


# ----------------------------------------------------------------------
# Analyzer
# ----------------------------------------------------------------------

class AbkhazAnalyzer:
    """Morphological analyzer for single Abkhaz words.

    relax=False skips the relaxed transducers, which are by far the largest;
    words with dropped schwas are then not recognized and results differ
    from the Lisp version.  Without a dictionary (dictionary=None), every
    lemma that differs from the wordform is tagged <NoLex>, which also changes
    what the grammar does.  Loading the large transducers takes
    a while, so progress is reported on stderr unless progress=False.
    """

    def __init__(self, dictionary=DEFAULT_DICTIONARY, relax=True,
                 old_orthography=False, progress=True,
                 regex_dir=DEFAULT_REGEX_DIR):
        regex_dir = Path(regex_dir)
        base = ["abkhaz-verb", "abkhaz-noun"]
        relaxed = ["abkhaz-verb-relax", "abkhaz-noun-relax",
                   "abkhaz-redup"] if relax else []
        orthography = ["abkhaz-old-to-new-orth"] if old_orthography else []
        names = base + relaxed + orthography

        def report(text, end="\n"):
            # stderr keeps the readings on stdout clean
            if progress:
                print(text, end=end, file=sys.stderr, flush=True)

        nets = {}
        start = time.monotonic()
        for number, name in enumerate(names, 1):
            path = regex_dir / (name + ".foma")
            size = path.stat().st_size / 1e6
            report("Loading %d/%d %s (%.0f MB) ... " % (number, len(names), name, size),
                   end="")
            before = time.monotonic()
            nets[name] = Transducer(path)
            report("%.0f s" % (time.monotonic() - before))
        report("Transducers loaded in %.0f s" % (time.monotonic() - start))

        self.base = [nets[name] for name in base]
        self.relaxed = [nets[name] for name in relaxed]
        self.old_to_new = nets[orthography[0]] if orthography else None
        self.feature_order = load_feature_order(FEATURE_ORDER_FILE)
        self.dictionary = load_dictionary(dictionary) if dictionary else {}
        if not dictionary:
            report("No dictionary: lemmas are tagged <NoLex>")

    def lookup(self, word):
        """Readings of word as a list of (lemma, "Feat Feat ...") tuples."""
        if word.lower() == "иа":
            return [("иа́", "Pron Pers 3SgM"), ("иа́", "Cj Coord"), ("иа́", "Interj")]
        readings = self._analyze(word, coord=False)
        if not readings:
            readings = self._coord_compound(word)
        return [(lemma, " ".join(features)) for lemma, features in readings]

    def _analyze(self, word, coord):
        """Readings with feature lists; coord marks a compound half."""
        if word.lower() == "иа":
            # the Lisp code returns these with a feature string, which the
            # compound matcher cannot use
            return []
        stripped = word.translate(_STRIPPED_CHARS)
        if self.old_to_new:
            stripped = "\n".join(self.old_to_new.apply(stripped)).strip()

        # raw analysis -> found only by the relaxed transducers?
        raw = {}
        for nets, relaxed in ((self.relaxed, True), (self.base, False)):
            for net in nets:
                for reading in net.apply(stripped):
                    if "+" in reading:
                        raw[reading] = relaxed

        readings = []
        seen = set()
        for reading in sorted(raw):
            lemma, features = _split_reading(reading)
            if raw[reading]:
                features.append("<Relax>")
            if not coord and "Punct" not in features:
                features += self._lemma_marker(word, lemma)
            features.sort(key=lambda f: self.feature_order.get(f, 1000))
            key = (lemma, tuple(features))
            if key not in seen:
                seen.add(key)
                readings.append((lemma, features))
        # the Lisp code collects with pushnew, i.e. in reverse order
        readings.reverse()
        return _mark_redundant(_merge_sort(readings, _precedes))

    def _lemma_marker(self, word, lemma):
        in_dictionary = self._in_dictionary(lemma)
        if _word_equals_lemma(word, lemma):
            return ["<Lemma>"]
        if _word_equals_lemma(word.lower(), lemma):
            return ["<LemmaLC>"]
        if not in_dictionary:
            return ["<NoLex>"]
        if in_dictionary == "hunting-lang":
            return ["<HuntingLang>"]
        return []

    def _in_dictionary(self, lemma):
        """Look up lemma after normalizing it to dictionary form."""
        hyphen = lemma.rfind("-")
        if ((hyphen >= 3 or lemma == "аа-ра" + ACUTE)
                and lemma.endswith(("ра", "ра" + ACUTE))):
            lemma = lemma[:hyphen] + lemma[hyphen + 1:]
        # drop the hyphen of the stative ending, and segmentation marks
        for old, new in (("-заара", "заара"), ("-заара" + ACUTE, "заара" + ACUTE),
                         ("·", ""), (":", "")):
            lemma = lemma.replace(old, new)
        found = self.dictionary.get(lemma)
        if not found and sum(c in "аыеоу" for c in lemma) == 1:
            # one-syllable words may have no accent in the dictionary
            found = self.dictionary.get(lemma.replace(ACUTE, ""))
        return found

    def _coord_compound(self, word):
        """Hyphenated coordination such as "ишнеи-шнеиуа".

        Both halves are analyzed separately and readings with compatible
        features are paired into one reading with lemma "X=Y" and tag CC.
        """
        hyphen = word.find("-")
        if hyphen < 0:
            return []
        first = self._analyze(word[:hyphen + 1], coord=True)
        without_hyphen = False
        if not first:
            without_hyphen = True
            first = self._analyze(word[:hyphen], coord=True)
        second = self._analyze(word[hyphen + 1:], coord=True)

        results = []
        for lemma1, features1 in first:
            for lemma2, features2 in second:
                if not self._compatible(lemma1, features1, lemma2, features2):
                    continue
                poss_or_det = next(
                    (f for f in features1 if f == "Det" or "Poss:" in f), None)
                head = lemma1 if without_hyphen else lemma1[:-1]
                tail = lemma2
                if (poss_or_det not in features2 and len(lemma2) > 3
                        and "-" in lemma2[:3]):
                    tail = lemma2[lemma2.index("-") + 1:]
                extra = next(([f] for f in ("DO:Ad", "S:Ad") if f in features1), [])
                results.append((head + "=" + tail, features2 + extra + ["CC"]))
        # like remove-duplicates: the last of equal readings survives
        return [r for i, r in enumerate(results) if r not in results[i + 1:]]

    @staticmethod
    def _compatible(lemma1, features1, lemma2, features2):
        if "VCoord" in features1:
            # first half is only prefixes and root of the second verb
            return ("V" in features2
                    and lemma1 == lemma2[:lemma2.rfind("-") + 1]
                    and all(f == "VCoord" or f in features2
                            or (f == "FPv:аа" and "FPv:на" in features2)
                            for f in features1))
        ignorable = ("CC", "<Relax>", "<Deriv>", "[Det]", "Det", "DO:Ad", "S:Ad")
        return (all(f in ignorable or f in features2 for f in features1)
                and all(f not in ("Poss:Rel", "Why") or f in features1
                        for f in features2))


def main(argv=None):
    parser = argparse.ArgumentParser(description="Abkhaz morphological lookup")
    parser.add_argument("words", nargs="*", help="default: one word per line on stdin")
    parser.add_argument("--regex-dir", default=DEFAULT_REGEX_DIR,
                        help="directory of the foma transducers")
    parser.add_argument("--dictionary", default=DEFAULT_DICTIONARY,
                        help="TSV file of dictionary lemmas; '' for none")
    parser.add_argument("--no-relax", action="store_true",
                        help="skip the relaxed transducers (faster to load)")
    parser.add_argument("--old-orthography", action="store_true")
    parser.add_argument("-q", "--quiet", action="store_true",
                        help="no progress output while loading")
    args = parser.parse_args(argv)

    analyzer = AbkhazAnalyzer(args.dictionary,
                              relax=not args.no_relax,
                              old_orthography=args.old_orthography,
                              progress=not args.quiet,
                              regex_dir=args.regex_dir)
    for word in args.words or (line.strip() for line in sys.stdin):
        if not word:
            continue
        word = normalize_characters(word)
        for lemma, features in analyzer.lookup(word) or [("?", "")]:
            print(word, lemma, features, sep="\t")


if __name__ == "__main__":
    main()
