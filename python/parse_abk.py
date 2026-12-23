"""Abkhaz parsing: tokenizing, lookup and CG3 disambiguation in Python.

A port of (parse-text ... :variety :abk); the reference implementation is
parse-text.lisp and cg3-disambiguate.lisp.  Lookup is lookup_abk.py, the
grammar is ../cg3/abk-dis.cg3.  Stored manual readings (wid-table) and
XML structure are not handled: input is plain text.

Usage:
    python3 parse_abk.py "Дара ашкол аҟны иҟоуп."
    python3 parse_abk.py --dependencies < text.txt
    python3 parse_abk.py --conllu < text.txt > text.conllu

    from parse_abk import AbkhazParser
    parser = AbkhazParser()
    for token in parser.parse("Дара ашкол аҟны иҟоуп.", dependencies=True):
        print(token.word, token.head, token.label,
              [(r.lemma, r.features) for r in token.selected()])

CoNLL-U output is in conllu_abk.py.
"""

import argparse
import sys
from pathlib import Path

import cg3
import conllu_abk
import lookup_abk
from cg3_disambiguate import (Disambiguator, Reading, Token,  # noqa: F401
                              attach_commas, normalize_token, write_tokens)
from lookup_abk import AbkhazAnalyzer, Transducer, normalize_characters

GRAMMAR_FILE = Path(__file__).resolve().parents[1] / "cg3" / "abk-dis.cg3"


class AbkhazParser(Disambiguator):
    """Keyword arguments are passed on to AbkhazAnalyzer."""

    sentence_start_is_uppercase = True

    def __init__(self, grammar=GRAMMAR_FILE, **analyzer_options):
        regex_dir = Path(analyzer_options.get("regex_dir",
                                              lookup_abk.DEFAULT_REGEX_DIR))
        self.grammar = cg3.Grammar(grammar)  # first: it is quick to fail
        self.tokenizer = Transducer(regex_dir / "abk-tokenize.foma")
        self.analyzer = AbkhazAnalyzer(**analyzer_options)

    def parse(self, text, dependencies=False, postprocessing=True):
        """Tokenize, analyze and disambiguate text; returns a list of Token."""
        tokens = self.analyze(self.tokenize(text))
        self.disambiguate(tokens, dependencies, postprocessing)
        return tokens

    def tokenize(self, text):
        # The foma build of the tokenizer treats neither line breaks nor tabs
        # as the Xerox one does, so lines are tokenized separately (a full
        # stop is then split off at a line end) and tabs count as spaces.  Its
        # token boundary is the literal two characters \n.
        words = []
        for line in normalize_characters(text).replace("\r", "").split("\n"):
            with cg3.lock:  # the foma handle is stateful as well
                results = self.tokenizer.apply(line.replace("\t", " "))
            if results:
                words += [normalize_token(w) for w in results[0].split(r"\n")
                          if w != "@@@"]
        return [w for w in words if w]

    def _lookup(self, word):
        return [Reading(lemma, features)
                for lemma, features in self.analyzer.lookup(word)]

    def analyze(self, words):
        """Morphological readings, including three-word expressions."""
        tokens = []
        inside_mwe = set()
        for i, word in enumerate(words):
            token = Token(word)
            tokens.append(token)
            normalized = word
            if len(word) > 1:
                normalized = word.translate(str.maketrans("", "", "()[]/\\"))
            with cg3.lock:
                readings = self._lookup(normalized)
                # Abkhaz has no two-word expressions, only three-word ones
                following = words[i + 1:i + 3]
                if (len(following) == 2
                        and word[0] not in ",;.:?!“”«»–"
                        and following[0][0] not in ",;.:?!“”«»–"
                        and following[1][0] not in ",;.:?!“”«»–"):
                    expression = self._lookup(" ".join([word] + following))
                    if expression:
                        readings = expression
                        token.mwe = 3
                        inside_mwe.update((i + 1, i + 2))
            token.readings = ([Reading("", "<MWE>")] if i in inside_mwe
                              else readings)
        return tokens

    def grammar_for(self, variety):
        return self.grammar

    def postprocess(self, tokens, variety):
        _raise_copula_complements(tokens)
        attach_commas(tokens)


# ----------------------------------------------------------------------
# Post-processing (process-text :after in parse-abk.lisp)
# ----------------------------------------------------------------------

def _raise_copula_complements(tokens):
    """Make the XCOMP of а́кә-заа-ра the head, and the copula its COP."""
    nodes = {node.id: node for token in tokens if token.id is not None
             for node in [token] + token.subtokens}
    for token in tokens:
        if token.label != "XCOMP":
            continue
        copula = nodes.get(token.head)
        if copula is None or all(r.lemma != "а\u0301кә-заа-ра"
                                 for r in copula.readings):
            continue
        # the copula's dependents, the complement among them, move over
        for node in nodes.values():
            if node.head == copula.id:
                node.head = token.id
        token.head, copula.head = copula.head, token.id
        token.label, copula.label = copula.label, "COP"


# ----------------------------------------------------------------------
# Command line
# ----------------------------------------------------------------------

def main(argv=None):
    parser = argparse.ArgumentParser(description="Parse Abkhaz text")
    parser.add_argument("text", nargs="*", help="default: stdin")
    parser.add_argument("-d", "--dependencies", action="store_true")
    parser.add_argument("-a", "--all", action="store_true",
                        help="also show the removed readings")
    parser.add_argument("-s", "--split", action="store_true",
                        help="CG output: write added clitics as cohorts of "
                             "their own (CoNLL-U always splits)")
    parser.add_argument("-c", "--conllu", action="store_true",
                        help="CoNLL-U output with UD features (implies -d)")
    parser.add_argument("--xpos", action="store_true",
                        help="with --conllu: fill the XPOS column")
    parser.add_argument("--regex-dir", default=lookup_abk.DEFAULT_REGEX_DIR,
                        help="directory of the foma transducers")
    parser.add_argument("--grammar", default=GRAMMAR_FILE)
    parser.add_argument("--dictionary", default=lookup_abk.DEFAULT_DICTIONARY,
                        help="TSV file of dictionary lemmas; '' for none")
    parser.add_argument("--no-relax", action="store_true",
                        help="skip the relaxed transducers (faster to load)")
    parser.add_argument("--old-orthography", action="store_true")
    parser.add_argument("-q", "--quiet", action="store_true",
                        help="no progress output while loading")
    args = parser.parse_args(argv)

    abkhaz = AbkhazParser(args.grammar,
                          dictionary=args.dictionary,
                          relax=not args.no_relax,
                          old_orthography=args.old_orthography,
                          progress=not args.quiet,
                          regex_dir=args.regex_dir)
    text = " ".join(args.text) if args.text else sys.stdin.read()
    tokens = abkhaz.parse(text, args.dependencies or args.conllu)
    if args.conllu:
        conllu_abk.write_conllu(tokens, sys.stdout, xpos=args.xpos)
    else:
        write_tokens(tokens, sys.stdout, args.dependencies, args.all,
                     args.split)


if __name__ == "__main__":
    main()
