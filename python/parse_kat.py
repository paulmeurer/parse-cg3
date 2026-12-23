"""Georgian parsing: tokenizing, lookup and CG3 disambiguation in Python.

A port of (parse-text ... :variety :ng) and the other Georgian varieties; the
reference implementation is parse-text.lisp, cg3-disambiguate.lisp and
parse-kat.lisp.  Lookup is lookup_kat.py, the grammars are
../cg3/geo-{og,mg,ng}-dis.cg3, which are generated from geo-dis.cg3 and
geo-dep.cg3 (split_grammar_files does what split-grammar-file does).  Stored
manual readings (wid-table) and XML structure are not handled: input is plain
text.

Usage:
    python3 parse_kat.py "სახლი დიდია."
    python3 parse_kat.py -v og --dependencies < text.txt
    python3 parse_kat.py --conllu < text.txt > text.conllu

    from parse_kat import GeorgianParser
    parser = GeorgianParser(varieties=("ng",))
    for token in parser.parse("სახლი დიდია.", dependencies=True):
        print(token.word, token.head, token.label,
              [(r.lemma, r.features) for r in token.selected()])

Differences from the Lisp system:
 - CoNLL-U output is in conllu_kat.py;
 - the guess tables of the two-pass file parser are not supported (nor in
   lookup_kat.py);
 - the Lisp code takes the features of a disambiguated reading from the 4th
   tag on, which loses the part of speech unless the gnc system supplies
   a "<lemma:n>" frequency tag at the 3rd.  Here the features always start
   at the first tag after [n];
 - is-quote-verb, which gnc overrides to keep a sentence going after a dash
   before a quotation verb, is not ported: standalone Lisp does not have it.
"""

import argparse
import sys
from pathlib import Path

import cg3
import conllu_kat
import lookup_abk
from cg3_disambiguate import (Disambiguator, Reading, Token,
                              attach_commas, normalize_token, write_tokens)
from lookup_abk import Transducer
from lookup_kat import DEFAULT_REGEX_DIR, VARIETIES, GeorgianAnalyzer

HERE = Path(__file__).resolve().parent
GRAMMAR_DIR = HERE.parent / "cg3"
# optional: particles that can be infixed into Old Georgian verb forms
TMESIS_FILE = HERE.parents[1] / "gnc" / "morphology" / "fst" / "tmesis.txt"

# one grammar per group of varieties, as in load-grammar
_GRAMMAR_OF = {"og": "og", "oge": "og", "xm": "og", "hm": "og", "mg": "mg",
               "ng": "ng", "jg": "ng", "kat": "ng"}
_NOT_WORD_START = ",;.:?!“”«»–"


# ----------------------------------------------------------------------
# Grammar files: split-grammar-file in cg3-disambiguate.lisp
# ----------------------------------------------------------------------

def split_grammar(kind, directory=GRAMMAR_DIR):
    """Variety files of geo-dis.cg3 or geo-dep.cg3 (kind "dis" or "dep").

    Returns {"og": text, "mg": text, "ng": text}.  Rules prefixed by o-, m-
    or n- (or a combination) stay in the files of those varieties only;
    excluded rules become blank lines, so line numbers in rule traces are the
    same in all files.
    """
    result = {"og": [], "mg": [], "ng": []}
    in_variety = dict.fromkeys(result, True)
    in_curly = in_rule = False

    def write(line):
        for variety, lines in result.items():
            lines.append(line if in_variety[variety] else "")

    with open(Path(directory) / ("geo-%s.cg3" % kind), encoding="utf-8") as f:
        for line in f.read().split("\n")[:-1]:
            if in_rule:
                write(line)
                if "{" in line:
                    in_curly = True
                if "}" in line:
                    in_curly = False
                comment = line.find("#")
                if ";" in (line if comment < 0 else line[:comment]) and not in_curly:
                    in_rule = False
                    in_variety = dict.fromkeys(result, True)
            elif (not line.strip(" \t").startswith("#")
                  and any(prefix in line[:4] for prefix in ("o-", "m-", "n-"))):
                in_rule = ";" not in line or in_curly
                in_curly = "{" in line
                end = line.find("-", 0, 4)
                in_variety = {"og": "o" in line[:end], "mg": "m" in line[:end],
                              "ng": "n" in line[:end]}
                line = line[end + 1:]
                write(line)
            else:
                if "{" in line:
                    in_curly = True
                if "}" in line:
                    in_curly = False
                in_variety = dict.fromkeys(result, True)
                write(line)
    return {variety: "".join(line + "\n" for line in lines)
            for variety, lines in result.items()}


def split_grammar_files(directory=GRAMMAR_DIR):
    """Write the variety files that are missing or differ; returns their names."""
    written = []
    for kind in ("dis", "dep"):
        for variety, text in split_grammar(kind, directory).items():
            path = Path(directory) / ("geo-%s-%s.cg3" % (variety, kind))
            if not path.is_file() or path.read_text(encoding="utf-8") != text:
                path.write_text(text, encoding="utf-8")
                written.append(path.name)
    return written


# ----------------------------------------------------------------------
# Parser
# ----------------------------------------------------------------------

def computed_norm(word):
    """Normalized stuttering, e.g. არაფ…ფფერი -> არაფერი; None if unchanged."""
    ellipsis = (word.find("…", 1, len(word) - 1) if len(word) > 3 else -1)
    if ellipsis >= 0:
        c = word[ellipsis - 1]
        if c == word[ellipsis + 1]:
            if ellipsis > 1 and c == word[ellipsis - 2]:  # არაფფ…ფერი
                return word[:ellipsis - 1] + word[ellipsis + 2:]
            if ellipsis < len(word) - 2 and c == word[ellipsis + 2]:  # არაფ…ფფერი
                return word[:ellipsis] + word[ellipsis + 3:]
            return word[:ellipsis] + word[ellipsis + 2:]  # არაფ…ფერი
    if len(word) > 2 and "_" in word and word.strip("_"):
        return word.replace("_", "")
    return None


def load_infixes(path=TMESIS_FILE):
    path = Path(path) if path else None
    if path is None or not path.is_file():
        return set()
    return {line.rstrip("\n") for line in path.read_text(encoding="utf-8").split("\n")}


def split_tmesis(word, infixes):
    """Infixed particles and the verb they were infixed into, or None.

    "წარ-მცა-ვიდა" gives ["მცა", "წარვიდა"].
    """
    if "-" not in word:
        return None
    parts = word.split("-")
    if parts[-1] == "ა":
        parts[-1] = "-ა"
    if len(parts) > 2:
        prefix, rest = parts[0], parts[1:]
        found = []
        for n, infix in enumerate(rest):
            if n + 1 < len(rest) and infix in infixes:
                found.append(infix)
            else:
                break
        if found:
            return found + [prefix + "".join(rest[len(found):])]
    return None


class GeorgianParser(Disambiguator):
    """Parser for the given varieties (og, oge, xm, hm, mg, ng, jg).

    Loading the transducers takes a while; progress is reported on stderr.
    """

    features_from_cg3 = True

    def __init__(self, varieties=("ng",), regex_dir=DEFAULT_REGEX_DIR,
                 grammar_dir=GRAMMAR_DIR, tmesis=TMESIS_FILE, progress=True):
        self.varieties = tuple("ng" if v == "kat" else v for v in varieties)
        self.grammar_dir = Path(grammar_dir)
        written = split_grammar_files(self.grammar_dir)
        if written and progress:
            print("Rewrote %s" % ", ".join(written), file=sys.stderr)
        self.grammars = {}
        for variety in self.varieties:  # first: it is quick to fail
            self._load_grammar(variety)
        self.infixes = load_infixes(tmesis)
        self.tokenizer = Transducer(Path(regex_dir) / "georgian-tokenize-ng.foma")
        self.analyzer = GeorgianAnalyzer(self.varieties, regex_dir, progress)

    def _load_grammar(self, variety):
        name = _GRAMMAR_OF[variety]
        if name not in self.grammars:
            self.grammars[name] = cg3.Grammar(
                str(self.grammar_dir / ("geo-%s-dis.cg3" % name)))
        return self.grammars[name]

    def grammar_for(self, variety):
        return self._load_grammar(variety)

    def parse(self, text, variety=None, dependencies=False, postprocessing=True):
        """Tokenize, analyze and disambiguate text; returns a list of Token."""
        variety = self._variety(variety)
        tokens = self.analyze(self.tokenize(text), variety)
        self.disambiguate(tokens, dependencies, postprocessing, variety)
        return tokens

    def _variety(self, variety):
        variety = variety or self.varieties[0]
        variety = "ng" if variety == "kat" else variety
        if variety not in VARIETIES:
            raise ValueError("unknown variety: %s" % variety)
        return variety

    def tokenize(self, text):
        # As for Abkhaz: the foma tokenizer does not treat line breaks and
        # tabs as the Xerox one does, so lines are tokenized separately and
        # tabs count as spaces.  Its token boundary is the literal \n.
        words = []
        for line in text.replace("\r", "").split("\n"):
            with cg3.lock:  # the foma handle is stateful as well
                results = self.tokenizer.apply(line.replace("\t", " "))
            if results:
                words += [normalize_token(w) for w in results[0].split(r"\n")
                          if w != "@@@"]
        return [w for w in words if w]

    def _lookup(self, word, variety, tmesis_segment=None):
        return [Reading(lemma, features) for lemma, features in
                self.analyzer.lookup(word, variety, tmesis_segment)]

    def analyze(self, words, variety=None):
        """Morphological readings, with two- and three-word expressions."""
        variety = self._variety(variety)
        norms = [computed_norm(word) or word for word in words]
        tokens = []
        inside_mwe = set()
        with cg3.lock:
            for i, word in enumerate(words):
                token = Token(word)
                tokens.append(token)
                norm = norms[i]
                normalized = norm
                if len(norm) > 1:
                    normalized = norm.translate(str.maketrans("", "", "()[]/\\"))
                readings = self._lookup(normalized, variety)
                segments = None if readings else split_tmesis(norm, self.infixes)

                following = norms[i + 1:i + 3]
                if (following and norm[0] not in _NOT_WORD_START
                        and following[0][0] not in _NOT_WORD_START[:-1]):
                    expression = self._lookup(norm + " " + following[0], variety)
                    length = 2
                    if (not expression and len(following) == 2
                            and following[0][0] not in _NOT_WORD_START
                            and following[1][0] not in _NOT_WORD_START):
                        expression = self._lookup(" ".join([norm] + following),
                                                  variety)
                        length = 3
                    if expression:
                        readings = expression
                        token.mwe = length
                        inside_mwe.update(range(i + 1, i + length))
                if i in inside_mwe:
                    token.readings = [Reading("", "<MWE>")]
                elif readings:
                    token.readings = readings
                elif variety in ("og", "xm", "hm", "mg") and segments:
                    token.segments = [
                        (segment, self._lookup(segment, variety,
                                               "infix" if n + 1 < len(segments)
                                               else "verb"))
                        for n, segment in enumerate(segments)]
        return tokens

    # process-text :after is defined for gnc-text, which only some of the
    # varieties have as their text class
    def postprocess(self, tokens, variety):
        if variety in ("og", "mg", "ng"):
            _raise_complements(tokens)
            attach_commas(tokens)


# ----------------------------------------------------------------------
# Post-processing (process-text :after in parse-kat.lisp)
# ----------------------------------------------------------------------
#
# UD wants function words as dependents of content words, whereas the
# grammar attaches XCOMP/CCOMP under the copula or auxiliary.  Where the
# head's lemma is one of those listed, head and dependent are swapped and the
# old head is relabelled COP or AUX.

_AUXILIARIES = {
    "XCOMP": {"ყოფნ[ა]/ყ[ავ]", "ყოფნ[ა]/არ", "ყოფნ[ა]/ყოფნ", "ყოფნ[ა]/ქნ",
              "ყოფნ[ა]/ყოფ",
              # OG
              "ყოფ[ა]/არ", "ყოფ[ა]/ყ[ავ]"},
    "XCOMP:AUX": {"ქონ[ა]/ქვ", "ქონ[ა]/ქონ", "ყოლ[ა]/ყავ", "ყოლ[ა]/ყოლ",
                  "ქმნ[ა]/ქ[ე]ნ", "ქმნ[ა]/ქმ[ე]ნ", "ნდომ[ა]/ნ",
                  "შე·ძლებ[ა]/ძლ"},
    "CCOMP": {"შე·ძლებ[ა]/ძლ"},
}
_COPULAS = _AUXILIARIES["XCOMP"]
_AUXILIARIES["XCOMP:AUX"] |= _COPULAS
_AUXILIARIES["CCOMP"] |= _COPULAS


def _raise_complements(tokens):
    nodes = {node.id: node for token in tokens
             for node in [token] + token.subtokens if node.id is not None}
    # Like the Lisp code, which does not update these lists when it moves a
    # node: the dependents of each node as the grammar left them.
    children = {}
    for node in nodes.values():
        if node.head is not None and node.head != -1:
            children.setdefault(node.head, []).append(node.id)
    for token in tokens:
        if token.label not in _AUXILIARIES or token.head is None or token.head < 0:
            continue
        head = nodes.get(token.head)
        if head is None or not any(r.lemma in _AUXILIARIES[token.label]
                                   for r in head.readings):
            continue
        # the head's dependents, the complement among them, move over
        for child in children.get(head.id, []):
            nodes[child].head = token.id
        label, old_head = token.label, token.head
        token.head, token.label = head.head, head.label
        head.head = old_head
        head.label = "COP" if label == "XCOMP" else "AUX"


# ----------------------------------------------------------------------
# Command line
# ----------------------------------------------------------------------

def main(argv=None):
    parser = argparse.ArgumentParser(description="Parse Georgian text")
    parser.add_argument("text", nargs="*", help="default: stdin")
    parser.add_argument("-v", "--variety", default="ng",
                        choices=VARIETIES + ("kat",), help="default: ng")
    parser.add_argument("-d", "--dependencies", action="store_true")
    parser.add_argument("-a", "--all", action="store_true",
                        help="also show the removed readings")
    parser.add_argument("-s", "--split", action="store_true",
                        help="write added clitics as cohorts of their own")
    parser.add_argument("-c", "--conllu", action="store_true",
                        help="CoNLL-U output with UD features (implies -d)")
    parser.add_argument("--xpos", action="store_true",
                        help="with --conllu: fill the XPOS column")
    parser.add_argument("--no-postprocessing", action="store_true",
                        help="keep the trees as the grammar built them")
    parser.add_argument("--regex-dir", default=DEFAULT_REGEX_DIR,
                        help="directory of the foma transducers")
    parser.add_argument("--tmesis", default=TMESIS_FILE,
                        help="file of infixable particles (Old Georgian)")
    parser.add_argument("-q", "--quiet", action="store_true",
                        help="no progress output while loading")
    args = parser.parse_args(argv)

    georgian = GeorgianParser((args.variety,), regex_dir=args.regex_dir,
                              tmesis=args.tmesis, progress=not args.quiet)
    text = " ".join(args.text) if args.text else sys.stdin.read()
    tokens = georgian.parse(text, args.variety, args.dependencies or args.conllu,
                            not args.no_postprocessing)
    if args.conllu:
        conllu_kat.write_conllu(tokens, sys.stdout, xpos=args.xpos)
    else:
        write_tokens(tokens, sys.stdout, args.dependencies, args.all, args.split)


if __name__ == "__main__":
    main()
