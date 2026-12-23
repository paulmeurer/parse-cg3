"""CoNLL-U output with UD features for parsed Georgian text.

A port of write-dependencies-conll :language :kat :all t (parse-text.lisp,
parse-kat.lisp): morph-to-ud, morph-to-ud-pos, strip-segmentation and
normalize-lemma.  The POS and feature mapping is read from
../feature-names-kat.tsv, which the Lisp code uses too.

    tokens = parser.parse(text, dependencies=True)
    write_conllu(tokens, sys.stdout)

Where Lisp loses words or has no answer, this differs on purpose:
- all words of a multi-word expression are written (Lisp keeps only the first);
- a sentence whose root is an added clitic (post-processing only moves an
  XCOMP above it) is written; Lisp omits it;
- an Old Georgian tmesis word takes its analysis from its verb segment.
"""

import sys
from pathlib import Path

import conllu

FEATURE_NAMES_FILE = Path(__file__).resolve().parents[1] / "feature-names-kat.tsv"

# the :scientific standard of encoding:transliterate, from ა to ჻
_TRANSLITERATION = dict(zip(map(chr, range(0x10D0, 0x10D0 + 44)), ['a', 'b', 'g', 'd', 'e', 'v', 'z', 't', 'i', 'ḳ', 'l', 'm', 'n', 'o', 'ṗ', 'ž', 'r', 's', 'ṭ', 'u', 'p', 'k', 'ġ', 'q̇', 'š', 'č', 'c', 'ʒ', 'c̣', 'č̣', 'x', 'ǯ', 'h', 'ē', 'y', 'w', 'q', 'ō', 'f', 'ǝ', 'ჸ', 'ჹ', 'ჺ', '჻']))


def transliterate(text):
    return "".join(_TRANSLITERATION.get(c, c) if "ა" <= c <= "ჺ" else c
                   for c in text)


def _load_feature_names(path=FEATURE_NAMES_FILE):
    """Feature -> (UD features or None, POS, used-with).

    POS is None, a POS name, or True, meaning that the second column is
    itself the POS.  used-with lists the parts of speech that the feature
    applies to; empty for all.
    """
    table = {}
    with open(path, encoding="utf-8") as stream:
        for line in stream:
            line = line.rstrip("\n")
            if not line or line.startswith("#"):
                continue
            feature, ud, pos, used_with = (line.split("\t") + [""] * 3)[:4]
            if ud or pos:
                table[feature] = (ud or None, True if pos == "x" else pos or None,
                                  used_with.split(" ") if used_with else [])
    return table


_FEATURE_NAMES = _load_feature_names()

_TOTAL = set((
    "ყოვ[ე]ლ·ი",
    "ყოველივე",
    "ყველა",
    "მთელ·ი",
    "ყველაფ[ე]რ·ი",
    "ყოველგვარ·ი",
    "ყოლიფ[ე]რ·ი"))
_INDEFINITE = set((
    "ზოგ·ი",
    "ბევრ·ი",
    "რამდენიმე",
    "მეტ·ი",
    "მრავ[ა]ლ·ი",
    "არაერთ·ი",
    "ერთ-ერთ·ი"))
_NEGATIVE = set((
    "არაფ[ე]რ·ი",
    "არავითარ·ი",
    "ვერავითარ·ი",
    "ნურავითარ·ი"))


def ud_features(morph, lemma=None):
    """The FEATS column for a space separated feature string."""
    full = morph.split(" ")
    features = [f for f in full if ">" not in f]
    pos = features[0] if features else None
    ud = []

    def has(prefix):
        return any(f.startswith(prefix) and len(f) > len(prefix) for f in ud)

    def remove(*values):
        ud[:] = [f for f in ud if f not in values]

    if "$VERB" in features:
        if "VN" in features:
            ud.append("VerbForm=Vnoun")
        elif "PastPart" in features:
            ud += ["VerbForm=Part", "Tense=Past"]
        elif "PresPart" in features:
            ud += ["VerbForm=Part", "Tense=Pres"]
        elif "FutPart" in features:
            ud += ["VerbForm=Part", "Tense=Fut"]
        elif "NegPart" in features:
            ud += ["VerbForm=Part", "Tense=Pres", "Polarity=Neg"]
    if pos == "V":
        ud.append("VerbForm=Fin")
    if pos == "A" and ">XCOMP:AUX" in full:
        ud.append("VerbForm=Part")
        if "PastPart" in features:
            ud.append("Tense=Past")
        elif "PresPart" in features:
            ud.append("Tense=Pres")
        elif "FutPart" in features:
            ud.append("Tense=Fut")
    for f in features:
        if f == "Pred":
            ud.append("Dyn=No")
        if (f == "Sg" and pos == "PP") or (f == "Pl" and pos == "Adv"):
            continue
        if f == "Rel" and pos == "Adv":
            ud.append("AdvType=Rel")
        elif f == "StatPass":
            remove("Dyn=Yes", "Voice=Cau")
            ud += ["Dyn=No", "Voice=Pass"]
        elif f == "Cop" and "Mood=Conj1" in ud:
            remove("Mood=Conj1", "VerbForm=NonFin")
            ud += ["Mood=Nec", "VerbForm=Fin"]
        else:
            values, is_pos, used_with = _FEATURE_NAMES.get(f, (None, None, []))
            if values and is_pos is not True and pos in (used_with or features):
                for value in values.split("|"):
                    if value == "Number=Card":
                        remove("Number=Sing")
                    name = value.split("=")[0]
                    if all(v.split("=")[0] != name for v in ud):
                        ud.append(value)
    if "$ADV" in features:
        ud = []
    if pos == "A" and "Quant" in features and not has("PronType="):
        if lemma in _TOTAL:
            ud.append("PronType=Tot")
        elif lemma in _INDEFINITE:
            ud.append("PronType=Ind")
        elif lemma in _NEGATIVE:
            ud.append("PronType=Neg")
    return "|".join(sorted(set(ud), key=str.upper)) if ud else "_"


def ud_pos(morph, relation=None):
    """The UPOS column; None if no feature determines it."""
    pos = None
    for f in morph.split(" "):
        values, is_pos, _ = _FEATURE_NAMES.get(f, (None, None, []))
        if not is_pos:
            continue
        if is_pos == "CCONJ":
            pos = pos or is_pos
        elif f == "$ADV":
            pos = "ADV"
        elif f == "$VERB":
            pos = "VERB"
        elif is_pos == "AUX" or relation in ("AUX", "COP"):
            pos = "AUX"
        elif is_pos is not True:
            pos = is_pos
        elif pos == "ADJ" and f == "Quant":
            pos = "DET"
        elif pos and values in ("ADP", "NUM"):
            pass
        elif values:
            pos = values
    return pos


def strip_segmentation(lemma, word):
    """The LEMMA column: lemma without morpheme boundary marks."""
    if len(lemma) < 4 or not any(c in "[]/{}-·*" for c in lemma):
        return lemma
    slash = lemma.find("/")
    if slash >= 0:
        lemma = lemma[:slash]
    if len(lemma) >= 3:
        lemma = "".join(c for c in lemma if c not in "[]{}·*")
    ei = lemma.find("ეჲ")
    if ei >= 0 and ei == len(lemma) - 2:  # ეჲ -> ჱ
        lemma = lemma[:-2] + "ჱ"
    return lemma


def normalize_lemma(lemma, morph, word):
    return word if "$ADV" in morph else lemma


def split_off_clitic(form, morph, lemma):
    """Georgian clitics are cohorts of the parser's own: nothing to split."""
    return form, None


def write_conllu(tokens, stream, document_id=None, xpos=False):
    """See conllu.write_conllu; xpos fills the XPOS column as in the treebank.

    Lisp leaves it "_" for text that has no stored annotation.
    """
    conllu.write_conllu(tokens, stream, sys.modules[__name__], document_id, xpos)
