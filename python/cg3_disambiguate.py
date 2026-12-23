"""CG3 disambiguation of tokenized, analyzed text, for Abkhaz and Georgian.

A port of cg3-disambiguate.lisp (cg3-disambiguate-text, msa-set-disambiguation)
and of the output and dependency handling in process-text :disambiguate of
parse-text.lisp; keep them in step.  parse_abk.py and parse_kat.py add the
parts that depend on the language: tokenizing, lookup, post-processing.
"""

import sys
from dataclasses import dataclass, field
from typing import List, Optional

import cg3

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
    # cohorts added by ADDCOHORT (enclitics)
    subtokens: List["Token"] = field(default_factory=list)
    # Old Georgian tmesis: (segment, readings) pairs, each a cohort of its own;
    # readings is then empty.  The dependency is that of the last segment.
    segments: List[tuple] = field(default_factory=list)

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


class Disambiguator:
    """Mixin for parsers whose analyze() has filled Token.readings.

    Subclasses say which grammar to use (grammar_for) and may post-process
    the trees (postprocess).
    """

    # a full stop followed by a lowercase word does not end the sentence
    sentence_start_is_uppercase = False
    # take the features of selected readings back from CG3 (MAP and SUBSTITUTE
    # rules change them), instead of only the labels
    features_from_cg3 = False

    def grammar_for(self, variety):
        raise NotImplementedError

    def postprocess(self, tokens, variety):
        """Called after labels are set, when dependencies are wanted."""

    def disambiguate(self, tokens, dependencies=False, postprocessing=True,
                     variety=None):
        """Run the grammar over tokens, sentence by sentence, in place.

        postprocessing=False keeps the dependency trees as the grammar
        built them (:no-postprocessing in Lisp).
        """
        ids = {}  # id(Token) -> (cg3 self, cg3 parent)
        grammar = self.grammar_for(variety)
        with cg3.lock, grammar.applicator() as applicator:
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
                self.postprocess(tokens, variety)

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
                if token.segments:
                    for segment, readings in token.segments:
                        _add_cohort(sentence, segment, readings)
                else:
                    if not token.readings:
                        token.readings = [Reading("??", "Unrecognized")]
                    _add_cohort(sentence, token.word, token.readings)
            if end_punct_found:
                break
            if word_seen is None:
                continue
            if i - start > MAX_SENTENCE:
                print("%d word limit reached!" % MAX_SENTENCE, file=sys.stderr)
                break
            if word_seen in SENTENCE_END and not (
                    self.sentence_start_is_uppercase
                    and _lowercase_follows(tokens, i)):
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
                if token.segments:
                    for n, (segment, readings) in enumerate(token.segments):
                        if n:
                            coh += 1
                            cohort = sentence[coh]
                        _set_disambiguation(cohort, readings,
                                            self.features_from_cg3)
                    added = 0
                else:
                    added = _set_disambiguation(cohort, token.readings,
                                                self.features_from_cg3)
                if dependencies:
                    ids[id(token)] = cohort.dependency()
                coh += 1
                if added:
                    continue  # same token again, for the added cohorts
            i += 1


def _add_cohort(sentence, word, readings):
    # "[n]" tells the readings apart again after CG3 has reordered them
    sentence.add_cohort(
        word,
        [['"%s"' % r.lemma, "[%d]" % n]
         + [t for t in r.features.split(" ") if t]
         for n, r in enumerate(readings)])


def _lowercase_follows(tokens, i):
    for token in tokens[i + 1:]:
        if token.word not in _SKIP_FOR_CASE:
            return token.word[0].islower()
    return False


def _reading_number(tags):
    """The [n] tag says which of the readings we sent this one was."""
    return int(tags[2][1:-1])


def _feature_start(tags):
    """Index of the first feature in a reading's tags.

    After wordform, baseform and [n], and after a "<lemma:n>" frequency tag
    if there is one (lemma-unique-frequency in Lisp, which gnc overrides);
    reading-feature-start in cg3-disambiguate.lisp does the same.  Older
    Lisp code assumed the tag and lost the part of speech without it.
    """
    if len(tags) > 3 and tags[3].startswith("<lemma:"):
        return 4
    return 3


def _set_disambiguation(cohort, readings, features_from_cg3=False):
    """Copy CG3's verdict to readings; returns the number of added cohorts."""
    count = len(readings)
    selected = {}
    added = 0
    for index, cg_reading in enumerate(cohort.readings()):
        tags = cg_reading.tags()
        appended = not tags[2].startswith("[")  # made by an APPEND rule
        number = count if appended else _reading_number(tags)
        if index == 0:
            added = sum(t in ("$ADDED", "$ADDED_PP", "$ADDED_Ind")
                        for t in tags[1:])
        if features_from_cg3:
            if not appended and number < len(readings):
                readings[number].features = " ".join(tags[_feature_start(tags):])
        else:
            labels = [t for t in tags[1:] if t[0] in ">@"]
            if labels and number < len(readings):
                readings[number].features += "".join(" " + t for t in labels)
        if appended:
            readings.append(Reading(tags[1][1:-1], " ".join(tags[2:])))
            count += 1
        # Rules like SETCHILD can leave a second reading object with the
        # same [n]; the first one counts, as with find in Lisp.
        selected.setdefault(number, cg_reading.trace())
    discarded = {}
    for r in cohort.deleted_readings():
        discarded.setdefault(_reading_number(r.tags()), r.trace(discarded=True))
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
    """Replace CG3's cohort numbers by positions in text order.

    As in Lisp, the position is that of the first cohort with the same CG3
    number, so if CG3 gives two cohorts one number, the ids skip one.
    """
    position = {}
    count = 0
    for token in tokens:
        if id(token) in ids:
            for node in [token] + token.subtokens:
                count += 1
                position.setdefault(ids[id(node)][0], count)
    for token in tokens:
        if id(token) in ids:
            for node in [token] + token.subtokens:
                own, parent = ids[id(node)]
                node.id = position.get(own, 0)
                node.head = position.get(parent, -1)


def _dependency_label(readings):
    """The last >LABEL of the surviving readings."""
    alive = [r for r in readings if not r.discarded]
    with_label = [r for r in alive if " >" in r.features]
    for reading in (with_label or alive)[:1]:
        start = reading.features.rfind(" >")
        if start >= 0:
            return reading.features[start + 2:].split(" ")[0]
    return None


def attach_commas(tokens):
    """Attach commas and dashes to what follows them; label roots ROOT.

    The second half of process-text :after, the same for both languages.
    """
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


def surface_forms(token):
    """FORM of a token and of its subtokens (added cohorts).

    The word is cut where the subtokens' words are found in it; "_" marks
    where host and clitic were joined.
    """
    word = token.word
    if not token.subtokens:
        return [word]

    def find(subtoken):
        start = word.rfind(subtoken.word[1:])
        return start if start >= 0 else None

    first = find(token.subtokens[0])
    forms = [word[:first] + "_"]
    for n, subtoken in enumerate(token.subtokens):
        rest = token.subtokens[n + 1:]
        end = len(word) - sum(len(s.word) - 1 for s in rest) if rest else None
        forms.append("_" + word[find(subtoken) or 0:end])
    return forms


# ----------------------------------------------------------------------
# CG output
# ----------------------------------------------------------------------

def write_tokens(tokens, stream, dependencies=False, show_all=False,
                 split=False):
    """CG stream format; removed readings are prefixed by ";".

    By default every word is written as it stands in the text, with the
    readings of the host only.  With split=True the clitics that the grammar
    adds are cohorts of their own, and "_" marks on host and clitic show
    where the two were joined.  A word that tmesis split is written in its
    segments.
    """
    links = {}  # id(node) -> (id, head, label), where dependencies are shown
    if dependencies:
        links = _split_links(tokens) if split else _joined_links(tokens)
    for token in tokens:
        nodes = [token]
        words = [token.word]
        if split and token.subtokens:
            nodes += token.subtokens
            words = surface_forms(token)
        for node, word in zip(nodes, words):
            # a tmesis word is one cohort per segment; the last has the link
            cohorts = node.segments or [(word, node.readings)]
            for n, (form, readings) in enumerate(cohorts):
                line = '"<%s>"' % form
                if n == len(cohorts) - 1 and id(node) in links:
                    number, head, label = links[id(node)]
                    line += " #%d->%d" % (number, head)
                    if label:
                        line += " " + label
                print(line, file=stream)
                _write_readings(readings, stream, show_all)


def _write_readings(readings, stream, show_all):
    for reading in readings:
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
