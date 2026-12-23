"""CoNLL-U output with UD features for parsed Abkhaz text.

A port of write-dependencies-conll :language :abk :all t (parse-text.lisp,
parse-abk.lisp).  The POS and feature mapping is read from
../feature-names-abk.tsv, which the Lisp code uses too.

    tokens = parser.parse(text, dependencies=True)
    write_conllu(tokens, sys.stdout)

Where Lisp loses words or writes invalid values, this differs on purpose:
- all words of a three-word expression are written (Lisp keeps only the first);
- a sentence whose root is an added copula (post-processing only moves an XCOMP
  above it) is written; Lisp omits it.
"""

import sys
from pathlib import Path

import conllu

FEATURE_NAMES_FILE = Path(__file__).resolve().parents[1] / "feature-names-abk.tsv"
_COPULA = "а\u0301кә-заа-ра"

# the :abkhaz standard of encoding:transliterate
_TRANSLITERATION = dict(zip(
    "АаБбВвГгҔҕӶӷДдЏџЕеҼҽҾҿЖжЗзӠӡИиКкҚқҞҟЛлМмНнОоҨҩП"
    "пҦҧԤԥРрСсТтҬҭУуФфХхҲҳЦцҴҵЧчҶҷШшЫыЬьӘәЙйЮюЯяЭэЩщ",
    ["A", "a", "B", "b", "V", "v", "G", "g", "Γ", "γ", "Γ", "γ",
     "D", "d", "Ǯ", "ǯ", "E", "e", "Č", "č", "Č̣", "č̣", "Ž", "ž",
     "Z", "z", "Ʒ", "ʒ", "I", "i", "Ḳ", "ḳ", "K", "k", "Q̇", "q̇",
     "L", "l", "M", "m", "N", "n", "O", "o", "Y°", "y°", "Ṗ", "ṗ",
     "P", "p", "P", "p", "R", "r", "S", "s", "Ṭ", "ṭ", "T", "t",
     "U", "u", "F", "f", "X", "x", "Ḥ", "ḥ", "C", "c", "C̣", "c̣",
     "Ć", "ć", "Ć̣", "ć̣", "Š", "š", "Ə", "ə", "’", "’", "W", "°",
     "J", "j", "Ju", "ju", "Ja", "ja", "E", "e", "Šć", "šć"]))


def transliterate(text):
    return "".join(_TRANSLITERATION.get(c, c) for c in text)


def _load_feature_names(path=FEATURE_NAMES_FILE):
    """ABNC feature -> (UD features or None, POS).

    POS is None, a POS name, or True, meaning that the second column is
    itself the POS.
    """
    table = {}
    with open(path, encoding="utf-8") as stream:
        for line in stream:
            line = line.rstrip("\n")
            if not line or line.startswith("#"):
                continue
            feature, ud, pos = (line.split("\t") + ["", ""])[:3]
            if ud or pos:
                table[feature] = (ud or None, True if pos == "x" else pos or None)
    return table


_FEATURE_NAMES = _load_feature_names()


def ud_features(morph, lemma=None):
    """The FEATS column for a space separated feature string."""
    features = [f for f in morph.split(" ") if f and ">" not in f]
    pos = features[0] if features else None
    ud = []

    def has(prefix):
        return any(f.startswith(prefix) and len(f) > len(prefix) for f in ud)

    def remove(*values):
        ud[:] = [f for f in ud if f not in values]

    if pos == "VN":
        ud.append("VerbForm=Vnoun")
    for f in features:
        if f == "Pred":
            ud.append("Dyn=No")
        if ((f == "Sg" and pos == "PP") or (f == "Neg" and pos == "Pron")
                or (f == "Pl" and pos == "Adv")):
            continue
        if f == "StatPass":
            remove("Dyn=Yes", "Voice=Cau")
            ud += ["Dyn=No", "Voice=Pass"]
        elif f == "Cop" and lemma != _COPULA and "Mood=Cnd" in ud:
            remove("Mood=Cnd", "VerbForm=NonFin")
            ud += ["Mood=Nec", "VerbForm=Fin"]
        elif not (f == "Q" and pos != "V"):
            values, is_pos = _FEATURE_NAMES.get(f, (None, None))
            if values and not is_pos:
                for value in values.split("|"):
                    if not value:
                        continue
                    if value == "Number=Card":
                        remove("Number=Sing")
                    name = value.split("=")[0]
                    if all(v.split("=")[0] != name for v in ud):
                        ud.append(value)
    # all finite verb forms need Mood
    if has("Tense=") and "VerbForm=Fin" in ud and not has("Mood="):
        ud.append("Mood=Ind")
    if pos == "Pron" and not has("PronType="):
        if lemma in ("зегьы\u0301", "дасу\u0301"):
            ud.append("PronType=Tot")
        elif lemma in ("акы\u0301", "акгьы\u0301", "руаӡәы\u0301к",
                       "руаӡәы\u0301", "знтәы\u0301к"):
            ud.append("PronType=Ind")
    return "|".join(sorted(ud, key=str.upper)) if ud else "_"


def ud_pos(morph, relation=None):
    """The UPOS column; None if no feature determines it."""
    features = [f for f in morph.split(" ") if f]
    pos = None
    verb = dynamic = False
    for f in features:
        if f == "Dyn":
            dynamic = True
        elif f == "V":
            verb = True
        values, is_pos = _FEATURE_NAMES.get(f, (None, None))
        if is_pos is None:
            continue
        if is_pos == "CCONJ":
            pos = pos or is_pos
        elif is_pos == "AUX":
            pos = is_pos
        elif f == "Pron" and "Int" in features:
            pos = "VERB"
        elif relation in ("AUX", "COP"):
            pos = "AUX"
        elif is_pos is not True:
            pos = is_pos
        elif values and not (values == "AUX" and (dynamic or not verb)):
            pos = values
    return pos


def strip_segmentation(lemma, word):
    """The LEMMA column: lemma without morpheme boundary marks."""
    def strip(text, start, end=None):
        end = len(text) if end is None else end
        middle = "".join(c for c in text[start:end] if c not in "-:·")
        return text[:start] + middle + text[end:]

    if len(lemma) < 5:
        return lemma
    if len(word) > 4 and "-" in word[4:] and "-" in lemma[4:]:
        hyphen = lemma.rfind("-", 0, len(lemma) - 4)
        if hyphen < 0:
            return word
        lemma = strip(lemma, hyphen + 1)
        # the hyphen may be that of the article, before position 3
        return strip(lemma, 3, hyphen) if hyphen > 3 else lemma
    return strip(lemma, 3)


def split_clitic(word, is_copula):
    """Split off an enclitic copula, which UD counts as a token of its own.

    Returns (host, None) or (host, (clitic, lemma, features)); "_" marks
    where the two were joined.
    """
    if is_copula and len(word) >= 4:
        if word.endswith(("оуп", "ауп")):
            return word[:-3] + "а_", (
                "_ауп", _COPULA, "V Stat Fin Pres S:3 IO:3SgNH Cop")
        if word.endswith(("оума", "аума")):
            return word[:-4] + "а_", (
                "_аума", _COPULA, "V Stat NonFin Pres Q S:3 IO:3SgNH Cop")
    return word, None


def normalize_lemma(lemma, morph, word):
    return lemma


def split_off_clitic(form, morph, lemma):
    """Enclitic copula, unless this is the copula's own lemma."""
    is_copula = "Cop" in morph and lemma != _COPULA and "Conj-I" not in morph
    return split_clitic(form, is_copula)


def write_conllu(tokens, stream, document_id=None, xpos=False):
    """See conllu.write_conllu; xpos fills the XPOS column as in the treebank.

    Lisp leaves it "_" for text that has no stored annotation.
    """
    conllu.write_conllu(tokens, stream, sys.modules[__name__], document_id, xpos)
