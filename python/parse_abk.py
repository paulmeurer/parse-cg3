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
from dataclasses import dataclass, field
from pathlib import Path
from typing import List, Optional

import cg3
import conllu_abk
import lookup_abk
from lookup_abk import AbkhazAnalyzer, Transducer, normalize_characters

GRAMMAR_FILE = Path(__file__).resolve().parents[1] / "cg3" / "abk-dis.cg3"

SENTENCE_END = {".", "?", "!", "…", ";"}
# a sentence does not end before one of these; it takes one of them along
_RIGHT_PUNCT = {"”", "»", ")", "]", "?", "!", "…"}
# skipped when looking for a lowercase word after a full stop
_SKIP_FOR_CASE = {"”", "»", "–", ")", "]", "!", "?"}
MAX_SENTENCE = 100


@dataclass
class Reading:
    lemma: str
    features: str              # space separated; includes >LABEL and @tags
    discarded: bool = False
    trace: List[str] = field(default_factory=list)  # CG3 rules, "type:line"


@dataclass
class Token:
    word: str
    readings: List[Reading] = field(default_factory=list)
    mwe: int = 0               # number of words, on the first of an expression
    # ids count tokens and subtokens in text order from 1; head -1 means no
    # head (a root, or unattached).  Only set with dependencies.
    id: Optional[int] = None
    head: Optional[int] = None
    label: Optional[str] = None
    # cohorts added by ADDCOHORT (enclitic copula)
    subtokens: List["Token"] = field(default_factory=list)

    def selected(self):
        return [r for r in self.readings if not r.discarded]


def normalize_token(token):
    """Unify dashes: free-standing to en dash, inside a word to hyphen."""
    token = token.strip(" \t")
    if token in ("-", "—"):
        return "–"
    if len(token) > 1:
        return token.replace("–", "-").replace("—", "-")
    return token


class AbkhazParser:
    """Keyword arguments are passed on to AbkhazAnalyzer."""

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

    # ------------------------------------------------------------------
    # Disambiguation
    # ------------------------------------------------------------------

    def disambiguate(self, tokens, dependencies=False, postprocessing=True):
        """Run the grammar over tokens, sentence by sentence, in place.

        postprocessing=False keeps the dependency trees as the grammar
        built them (:no-postprocessing in Lisp).
        """
        ids = {}  # id(Token) -> (cg3 self, cg3 parent)
        with cg3.lock, self.grammar.applicator() as applicator:
            start = 0
            while start < len(tokens):
                with applicator.sentence() as sentence:
                    end = self._fill_sentence(sentence, tokens, start)
                    sentence.run()
                    self._read_back(sentence, tokens, start, end,
                                    dependencies, ids)
                start = end + 1
        _renumber(tokens, ids)
        if dependencies:
            for token in tokens:
                for node in [token] + token.subtokens:
                    node.label = _dependency_label(node.readings)
            if postprocessing:
                _raise_copula_complements(tokens)
                _attach_commas(tokens)

    def _fill_sentence(self, sentence, tokens, start):
        """Add one sentence's cohorts; returns the index of its last token."""
        mwe_length = 0
        word_seen = None
        end_punct_found = False
        end = start
        for i in range(start, len(tokens)):
            end = i
            token = tokens[i]
            if mwe_length > 1:
                mwe_length -= 1
            else:
                if token.mwe:
                    mwe_length = token.mwe
                # an expression cannot end a sentence
                word_seen = None if token.mwe else token.word
                if not token.readings:
                    token.readings = [Reading("??", "Unrecognized")]
                sentence.add_cohort(
                    token.word,
                    [['"%s"' % r.lemma, "[%d]" % n]
                     + [t for t in r.features.split(" ") if t]
                     for n, r in enumerate(token.readings)])
            if end_punct_found:
                break
            if word_seen is None:
                continue
            if i - start > MAX_SENTENCE:
                print("%d word limit reached!" % MAX_SENTENCE, file=sys.stderr)
                break
            if word_seen in SENTENCE_END and not _lowercase_follows(tokens, i):
                end_punct_found = True
                # go on only to take right punctuation along
                if i + 1 >= len(tokens) or tokens[i + 1].word not in _RIGHT_PUNCT:
                    break
        return end

    def _read_back(self, sentence, tokens, start, end, dependencies, ids):
        coh = 0
        mwe_count = 0
        added = 0  # added cohorts still to be attached to the current token
        i = start
        while i <= end and coh < len(sentence):
            token = tokens[i]
            if mwe_count > 1:
                mwe_count -= 1
            elif added:
                token.subtokens.append(_subtoken(sentence[coh], ids))
                coh += 1
                added -= 1
                if added:
                    continue
            else:
                mwe_count = token.mwe
                cohort = sentence[coh]
                if cohort.wordform == ">>>":  # CG-3's sentence start
                    coh += 1
                    cohort = sentence[coh]
                added = _set_disambiguation(cohort, token.readings)
                if dependencies:
                    ids[id(token)] = cohort.dependency()
                coh += 1
                if added:
                    continue  # same token again, for the added cohorts
            i += 1


def _lowercase_follows(tokens, i):
    for token in tokens[i + 1:]:
        if token.word not in _SKIP_FOR_CASE:
            return token.word[0].islower()
    return False


def _reading_number(tags):
    """The [n] tag says which of the readings we sent this one was."""
    return int(tags[2][1:-1])


def _set_disambiguation(cohort, readings):
    """Copy CG3's verdict to readings; returns the number of added cohorts."""
    count = len(readings)
    selected = {}
    added = 0
    for index, cg_reading in enumerate(cohort.readings()):
        tags = cg_reading.tags()
        appended = not tags[2].startswith("[")  # made by an APPEND rule
        number = count if appended else _reading_number(tags)
        labels = [t for t in tags[1:] if t[0] in ">@"]
        if index == 0:
            added = sum(t in ("$ADDED", "$ADDED_PP", "$ADDED_Ind")
                        for t in tags[1:])
        if labels and number < len(readings):
            readings[number].features += "".join(" " + t for t in labels)
        if appended:
            readings.append(Reading(tags[1][1:-1], " ".join(tags[2:])))
            count += 1
        selected[number] = cg_reading.trace()
    discarded = {_reading_number(r.tags()): r.trace(discarded=True)
                 for r in cohort.deleted_readings()}
    for number, reading in enumerate(readings):
        reading.discarded = number not in selected
        reading.trace = (selected[number] if number in selected
                         else discarded.get(number, []))
    return added


def _subtoken(cohort, ids):
    """A token for a cohort that the grammar created."""
    reading = cohort.readings()[0]
    tags = reading.tags()
    token = Token(tags[0][2:-2],
                  [Reading(tags[1][1:-1], " ".join(tags[3:]),
                           trace=reading.trace())])
    ids[id(token)] = cohort.dependency()
    return token


def _renumber(tokens, ids):
    """Replace CG3's cohort numbers by positions in text order."""
    order = {}
    for token in tokens:
        if id(token) in ids:
            for node in [token] + token.subtokens:
                order.setdefault(ids[id(node)][0], len(order) + 1)
    for token in tokens:
        if id(token) in ids:
            for node in [token] + token.subtokens:
                own, parent = ids[id(node)]
                node.id = order.get(own, 0)
                node.head = order.get(parent, -1)


def _dependency_label(readings):
    """The last >LABEL of the surviving readings."""
    alive = [r for r in readings if not r.discarded]
    with_label = [r for r in alive if " >" in r.features]
    for reading in (with_label or alive)[:1]:
        start = reading.features.rfind(" >")
        if start >= 0:
            return reading.features[start + 2:].split(" ")[0]
    return None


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


def _attach_commas(tokens):
    """Attach commas and dashes to what follows them; label roots ROOT."""
    heads = []  # heads of the preceding tokens that lie further to the right
    for i, token in enumerate(tokens):
        comma = token.label == "PUNCT" and token.word in (",", "–", ";xxx")
        if token.id is not None:
            heads = [h for h in heads if h >= token.id]
        if token.head == -1:
            token.label = "ROOT"
        if comma:
            for right in tokens[i + 1:]:
                if right.id is not None and right.id in heads:
                    token.head = right.id
                    break
                if right.head is not None and right.head < token.id:
                    token.head = right.id
                    break
        if token.head is not None:
            heads.append(token.head)


# ----------------------------------------------------------------------
# Command line
# ----------------------------------------------------------------------

def write_tokens(tokens, stream, dependencies=False, show_all=False,
                 split=False):
    """CG stream format; removed readings are prefixed by ";".

    By default every word is written as it stands in the text, with the
    readings of the host only.  With split=True the clitics that the grammar
    adds are cohorts of their own, and "_" marks on host and clitic show
    where the two were joined.
    """
    links = {}  # id(node) -> (id, head, label), where dependencies are shown
    if dependencies:
        links = _split_links(tokens) if split else _joined_links(tokens)
    for token in tokens:
        nodes = [token]
        words = [token.word]
        if split and token.subtokens:
            nodes += token.subtokens
            words = [conllu_abk.surface_forms(token)[0]]
            words += [s.word for s in token.subtokens]
        for node, word in zip(nodes, words):
            line = '"<%s>"' % word
            if id(node) in links:
                number, head, label = links[id(node)]
                line += " #%d->%d" % (number, head)
                if label:
                    line += " " + label
            print(line, file=stream)
            for reading in node.readings:
                if reading.discarded and not show_all:
                    continue
                print('%s\t"%s" %s' % (";" if reading.discarded else "",
                                       reading.lemma, reading.features),
                      file=stream)


def _split_links(tokens):
    return {id(node): (node.id, node.head, node.label)
            for token in tokens for node in [token] + token.subtokens
            if node.id is not None}


def _joined_links(tokens):
    """Dependencies between words, a clitic counting as part of its host.

    The word takes head and label from the node of the two that is attached
    outside them, and ids are renumbered.
    """
    groups = [[token] + token.subtokens for token in tokens
              if token.id is not None]
    number = {node.id: n for n, group in enumerate(groups, 1) for node in group}
    links = {}
    for n, group in enumerate(groups, 1):
        inside = {node.id for node in group}
        top = next((node for node in group if node.head not in inside),
                   group[0])
        links[id(group[0])] = (n, number.get(top.head, -1), top.label)
    return links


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
