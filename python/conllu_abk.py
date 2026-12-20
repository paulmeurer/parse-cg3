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

from pathlib import Path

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


def _postag(morph):
    return "_".join(f for f in morph.split(" ")
                    if f and not any(c in f for c in ">@$"))


def _surface_forms(token):
    """FORM of a token and of its subtokens (added cohorts).

    The word is cut where the subtokens' words are found in it.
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


def _main_reading(node):
    """The first surviving reading with a dependency label, else the first."""
    alive = [r for r in node.readings if not r.discarded]
    with_label = [r for r in alive if " >" in r.features]
    readings = with_label or alive or node.readings
    return readings[0]


def _nodes(tokens):
    """id -> (node, FORM) for all tokens and subtokens that have an id."""
    result = {}
    for i, token in enumerate(tokens):
        if token.id is None:
            continue
        forms = _surface_forms(token)
        if token.mwe:
            forms[0] = " ".join([forms[0]] + [t.word for t in
                                              tokens[i + 1:i + token.mwe]])
        for node, form in zip([token] + token.subtokens, forms):
            result[node.id] = (node, form)
    return result


def _sentence_rows(nodes, members):
    """Rows of one sentence as lists, ids and heads renumbered from 1."""
    position = {old: new for new, old in enumerate(members, 1)}
    rows, copula_hosts = [], []
    for old in members:
        node, form = nodes[old]
        reading = _main_reading(node)
        morph, lemma = reading.features, reading.lemma
        relation = node.label or "--"
        head = position.get(node.head, 0)
        is_copula = ("Cop" in morph and lemma != _COPULA
                     and "Conj-I" not in morph)
        host, clitic = split_clitic(form, is_copula)
        number = position[old]
        rows.append([number, head, host, lemma, ud_pos(morph, relation), morph,
                     ud_features(morph, lemma), relation, False])
        if clitic:
            clitic_form, clitic_lemma, clitic_morph = clitic
            copula_hosts.append(number)
            rows.append([number, number, clitic_form, clitic_lemma,
                         ud_pos(clitic_morph, "cop"), clitic_morph,
                         ud_features(clitic_morph, clitic_lemma), "cop", True])
    # make room for the split off copulas, from the end of the sentence
    for host_number in sorted(copula_hosts, reverse=True):
        for row in rows:
            if row[0] > host_number or (row[0] == host_number and row[8]):
                row[0] += 1
            if row[1] > host_number:
                row[1] += 1
    rows.sort(key=lambda row: row[0])
    return rows


def _write_sentence(rows, stream, sentence_id, xpos):
    text = " ".join(row[2] for row in rows)
    for old, new in (("_ _", ""), (" _", ""), (" ,", ","), (" .", "."),
                     (" !", "!"), (" ?", "?"), (" ;", ";"), (" :", ":")):
        text = text.replace(old, new)
    stream.write("# sent_id = %s\n# text = %s\n# text-transcription = %s\n"
                 % (sentence_id, text, transliterate(text)))
    for i, row in enumerate(rows):
        number, head, form, lemma, upos, morph, feats, relation, _ = row
        following = rows[i + 1][2] if i + 1 < len(rows) else ""
        misc = "LMSeg:" + lemma
        if following and following[0] in ".:,;?!_":
            misc += "|SpaceAfter=No"
        stream.write("\t".join([
            str(number), form.replace("_", ""), strip_segmentation(lemma, form),
            upos or "X", _postag(morph) if xpos else "_", feats, str(head),
            "root" if head == 0 else relation.lower(), "_", misc]) + "\n")
    stream.write("\n")


def write_conllu(tokens, stream, document_id=None, xpos=False):
    """Write tokens parsed with dependencies=True, one tree per sentence.

    Every unattached token or subtoken starts a tree of its own.  sent_id is
    "w<n>", n counting the words of the text (that of the host for a
    subtoken, with "-2" etc. if repeated), prefixed by "<document_id>+".  xpos
    fills the XPOS column as in the treebank; Lisp leaves it "_" for text
    that has no stored annotation.
    """
    nodes = _nodes(tokens)
    children = {}
    for number, (node, _) in nodes.items():
        if node.head != -1:
            children.setdefault(node.head, []).append(number)
    roots = [(i, node) for i, token in enumerate(tokens) if token.id is not None
             for node in [token] + token.subtokens if node.head == -1]
    used = {}
    for i, root in roots:
        members, todo = [], [root.id]
        while todo:
            number = todo.pop()
            members.append(number)
            todo += children.get(number, [])
        sentence_id = "w%d" % (i + 1)
        used[i] = used.get(i, 0) + 1
        if used[i] > 1:
            sentence_id += "-%d" % used[i]
        if document_id:
            sentence_id = "%s+%s" % (document_id.rsplit("/", 1)[-1], sentence_id)
        _write_sentence(_sentence_rows(nodes, sorted(members)), stream,
                        sentence_id, xpos)
