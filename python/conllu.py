"""CoNLL-U output for parsed text, shared by Abkhaz and Georgian.

A port of write-dependencies-conll / write-dependency-conll with :all t
(parse-text.lisp).  What depends on the language -- UD mapping, lemma
cleaning, transliteration, splitting off clitics -- is in conllu_abk.py and
conllu_kat.py, which call write_conllu with themselves as language.
"""

from cg3_disambiguate import surface_forms


def _postag(morph):
    return "_".join(f for f in morph.split(" ")
                    if f and not any(c in f for c in ">@$"))


def _main_reading(node):
    """The first surviving reading with a dependency label, else the first."""
    # a tmesis word has the analysis of its verb, the last segment
    all_readings = node.readings or (node.segments[-1][1] if node.segments else [])
    alive = [r for r in all_readings if not r.discarded]
    with_label = [r for r in alive if " >" in r.features]
    readings = with_label or alive or all_readings
    return readings[0]


def _nodes(tokens):
    """id -> (node, FORM) for all tokens and subtokens that have an id."""
    result = {}
    for i, token in enumerate(tokens):
        if token.id is None:
            continue
        forms = surface_forms(token)
        if token.mwe:
            forms[0] = " ".join([forms[0]] + [t.word for t in
                                              tokens[i + 1:i + token.mwe]])
        for node, form in zip([token] + token.subtokens, forms):
            result[node.id] = (node, form)
    return result


def _sentence_rows(nodes, members, language):
    """Rows of one sentence as lists, ids and heads renumbered from 1."""
    position = {old: new for new, old in enumerate(members, 1)}
    rows, copula_hosts = [], []
    for old in members:
        node, form = nodes[old]
        reading = _main_reading(node)
        morph, lemma = reading.features, reading.lemma
        relation = node.label or "--"
        head = position.get(node.head, 0)
        lemma = language.normalize_lemma(lemma, morph, form)
        host, clitic = language.split_off_clitic(form, morph, lemma)
        number = position[old]
        rows.append([number, head, host, lemma, language.ud_pos(morph, relation),
                     morph, language.ud_features(morph, lemma), relation, False])
        if clitic:
            clitic_form, clitic_lemma, clitic_morph = clitic
            copula_hosts.append(number)
            rows.append([number, number, clitic_form, clitic_lemma,
                         language.ud_pos(clitic_morph, "cop"), clitic_morph,
                         language.ud_features(clitic_morph, clitic_lemma),
                         "cop", True])
    # make room for the split off copulas, from the end of the sentence
    for host_number in sorted(copula_hosts, reverse=True):
        for row in rows:
            if row[0] > host_number or (row[0] == host_number and row[8]):
                row[0] += 1
            if row[1] > host_number:
                row[1] += 1
    rows.sort(key=lambda row: row[0])
    return rows


def _write_sentence(rows, stream, sentence_id, xpos, language):
    text = " ".join(row[2] for row in rows)
    for old, new in (("_ _", ""), (" _", ""), (" ,", ","), (" .", "."),
                     (" !", "!"), (" ?", "?"), (" ;", ";"), (" :", ":")):
        text = text.replace(old, new)
    stream.write("# sent_id = %s\n# text = %s\n# text-transcription = %s\n"
                 % (sentence_id, text, language.transliterate(text)))
    for i, row in enumerate(rows):
        number, head, form, lemma, upos, morph, feats, relation, _ = row
        following = rows[i + 1][2] if i + 1 < len(rows) else ""
        misc = "LMSeg:" + lemma
        if following and following[0] in ".:,;?!_":
            misc += "|SpaceAfter=No"
        stream.write("\t".join([
            str(number), form.replace("_", ""), language.strip_segmentation(lemma, form),
            upos or "X", _postag(morph) if xpos else "_", feats, str(head),
            "root" if head == 0 else relation.lower(), "_", misc]) + "\n")
    stream.write("\n")


def write_conllu(tokens, stream, language, document_id=None, xpos=False):
    """Write tokens parsed with dependencies=True, one tree per sentence.

    language is a module with ud_pos, ud_features, strip_segmentation,
    transliterate, normalize_lemma and split_off_clitic (see conllu_abk.py
    and conllu_kat.py).  Every unattached token or subtoken starts a tree of its own.  sent_id is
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
        _write_sentence(_sentence_rows(nodes, sorted(members), language), stream,
                        sentence_id, xpos, language)
