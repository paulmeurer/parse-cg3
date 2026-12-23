# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project overview

Common Lisp system for FST/CG morphosyntactic parsing of Georgian (all historical varieties: OG, MG, NG, JG) and Abkhaz. Morphological analysis with finite-state transducers, then disambiguation and dependency parsing with VISL CG-3 constraint grammars.

## Loading

```lisp
(ql:quickload :parse-cg3-kat)       ;; Georgian, Xerox FST (pulls in :parse-cg3)
(ql:quickload :parse-cg3-foma-kat)  ;; Georgian, foma (pulls in :parse-cg3-foma)
(ql:quickload :parse-cg3-abk)       ;; Abkhaz (pulls in :parse-cg3; needs Xerox FST)
```

Requires Clozure CCL 1.13, CG-3 (`vislcg3` on the PATH and its library), and Xerox FST or foma.

- A logical host `projects:` must point to `quicklisp/local-projects` (see `dot.ccl-init.lisp`). Data is read through it at load time, also from sibling projects.
- `parse-cg3` and `parse-cg3-foma` each define the `PARSE` package, so use only one backend per image. (`KP` in sources is `KORPUSKEL`, an external package that standalone loading does not have.)
- Transducers load in a background thread after quickload. Parsing works once it has printed `:done`.
- Loading `parse-kat.lisp` requires the guessed-verb transducer, loading `parse-abk.lisp` requires `sorted-features-abk.txt`.

| Data | Location |
|---|---|
| Georgian transducers, foma | `regex/kat/` here (not in git, see below) |
| Abkhaz transducers, foma (Python port) | `regex/abk/` here (not in git, see below) |
| Georgian transducers, Xerox | `projects:georgian-morph;regex;` |
| Abkhaz transducers, Xerox, and tokenizer | `projects:abnc;` |
| Abkhaz feature order | `sorted-features-abk.txt` |
| UD feature maps | `feature-names-kat.tsv`, `feature-names-abk.tsv` |
| Tmesis particles, suppressed features (optional) | `projects:gnc;` |

The foma transducers (`regex/kat/`, `regex/abk/`) are not in the git repository because of their size (several GB). Fetch and unpack them:

- Georgian, into `regex/kat/`: https://clarino.uib.no/iness/resources/misc/georgian-morph-foma.tar.gz
- Abkhaz, into `regex/abk/`: https://clarino.uib.no/iness/resources/misc/abkhaz-morph-foma.tar.gz

## Usage

```lisp
(parse-text "სახლი დიდია." :variety :ng)                      ;; returns a parsed-text
(parse-text "სახლი დიდია." :variety :ng :dependencies t)      ;; dependencies are OFF by default
(parse-text "дара ашкол аҟны иҟоуп." :variety :abk :dependencies t)
(parse-text "სახლი" :variety :ng :disambiguate nil)           ;; morphology only
(parse-text "..." :variety :ng :load-grammar t)               ;; reload after editing a grammar

(write-text-json *text* *standard-output*)                    ;; *text* = last parsed text
(parse-kat-file "path/to/file.txt" :format :tsv :dependencies t)  ;; or :json; one text per line
(write-dependencies-conll *text* *standard-output* :language :abk :all t)
```

Without `:all t`, `write-dependencies-conll` writes only sentences that have stored (manual) annotation, so freshly parsed text produces no output.

Variety codes: `:og` (Old), `:xm`/`:hm` (Old sub-varieties), `:mg` (Middle), `:ng` (Modern), `:jg` (Judeo-Georgian), `:kat` (alias for `:ng`), `:abk`. The code selects both transducers and grammar.

## Pipeline

`parse-text` (string, token list or existing `parsed-text`) calls `process-text` twice:

1. **`:analyze`**: tokenize, look up readings (`lookup-morphology`, specialized per language), then 2- and 3-word MWEs, OG tmesis (infixed particles), and stored manual readings from `wid-table`.
2. **`:disambiguate`**: `cg3-disambiguate-text` sends one sentence at a time to CG3, then `:self`/`:parent`/`:label` are extracted. Georgian `gnc-text` objects (`parse-kat.lisp`) and Abkhaz `abnc-text` objects (`parse-abk.lisp`) get an `:after` method that swaps heads for copulas (and Georgian auxiliaries) and re-attaches commas.

That `:after` method and other extensions are hooks: `text-class`, `load-wid-table`, `get-word-codes`, `is-quote-verb` are stubs or defaults here, overridden by the external `gnc` and `abnc` systems. In particular, **standalone Georgian parsing yields a plain `parsed-text`**, so the COP/AUX restructuring only happens when `gnc` is loaded. Abkhaz is restructured also standalone.

### Data structures

- `text-array`: vector of plists, `(:word "..." :morphology ... :self n :parent n :label "..." :subtokens (...))` or `:start-element` / `:end-element` / `:empty-element` for XML structure.
- A reading is `(lemma "Feat Feat ..." flag trace)`. Discarded readings are kept, with flag `:discarded-cg`; the others are `:selected-cg` or `:selected-manually`.
- `:subtokens` hold cohorts created by ADDCOHORT (enclitics).
- Dependency labels travel inside the feature string (`>NSUBJ`, `>OBJ`).
- Readings are tracked through CG3 by `[N]` tags, so grammars must not use tags of that form.

## Files

| File | Content |
|---|---|
| `parse-text.lisp` | `parsed-text`, pipeline, JSON and CoNLL-U output, tree building |
| `cg3-disambiguate.lisp` | grammar splitting and loading, sentence segmentation, CG3 I/O (package `VISLCG3`) |
| `parse-kat.lisp` | Georgian transducers, lookup, hard-coded readings, verb guesser, UD mapping, batch parsing |
| `parse-abk.lisp` | Abkhaz lookup (relaxed spelling, coordination compounds), UD mapping, clitic splitting |
| `parse-api.lisp` | JSON API and client (only in the Xerox `parse-cg3` system) |
| `precision.lisp` | head/label evaluation against stored gold annotation; only loaded under `#+gekko`/`#+gekkox` |
| `macros.lisp`, `parse-package*.lisp` | `json` macro, packages |
| `extract*.lisp`, `tagset.lisp`, `ambiguity.lisp` | one-off lexicon and statistics scripts, in no system |

Readings hard-coded in `lookup-morphology :kat` override the FST, so check there when a word's analyses do not match the transducer.

## Python port

`python/lookup_abk.py` (Python 3.9+) ports `lookup-morphology :abk`, reading foma builds of the transducers from `regex/abk/` and the feature order from `sorted-features-abk.txt`, which `parse-abk.lisp` reads too, and dictionary lemmas from `abk-dictionary.tsv` if present (an export written by `abnc/dictionary.lisp`; Lisp fills its table from the database, so standalone Lisp has none, and analyses then differ). Keep it in step with `parse-abk.lisp`, including the sort: the Lisp predicate is not a consistent order, so the module reproduces CCL's merge sort. libfoma needs `python/foma-large-net.patch` for nets over 2 GB.

`python/lookup_kat.py` ports `lookup-morphology :kat` (all varieties, without the guess tables), following the Xerox backend; it reads `regex/kat/*.foma`, which must be rebuilt when the transducers change. The hard-coded readings are generated into `python/kat_overrides.json`: after editing them in `parse-kat.lisp`, run `python3 python/gen_kat_overrides.py`.

`python/parse_kat.py` adds the rest of `(parse-text ... :variety :ng)` (and the other varieties) for plain text: foma tokenizer, 2- and 3-word MWEs, OG tmesis (needs `../gnc/morphology/fst/tmesis.txt`), CG3 disambiguation with `cg3/geo-{og,mg,ng}-dis.cg3`, dependencies and the `:after` post-processing (only og, mg, ng, as `text-class` has it). `split_grammar_files` ports `split-grammar-file` and rewrites the generated grammar files only if they differ from the sources. Mg has no foma net yet, so mg falls back to ng/og. Features are copied back from CG3 as in Lisp, starting after `[n]` and a `<lemma:n>` tag if there is one (`reading-feature-start`). `python/conllu_kat.py` ports the Georgian CoNLL-U output (`write-dependencies-conll ... :language :kat :all t`, `--conllu`) with the UD mapping of `parse-kat.lisp`, reading `feature-names-kat.tsv`; the language-independent writer is `python/conllu.py`, also used by `conllu_abk.py`. Deliberate differences from Lisp: all words of a multi-word expression are written, a sentence rooted in an added clitic is written, and a tmesis word takes the analysis of its verb segment (Lisp writes `NIL`/`X`).

`python/cg3_disambiguate.py` is the shared part (port of `cg3-disambiguate-text`, `msa-set-disambiguation`, CG output) of `parse_abk.py` and `parse_kat.py`.

`python/parse_abk.py` adds the rest of `(parse-text ... :variety :abk)` for plain text: tokenizer (`regex/abk/abk-tokenize.foma`), three-word MWEs, CG3 disambiguation, dependencies with `cg3/abk-dis.cg3` and the `:after` post-processing, through the ctypes binding `python/cg3.py`. Keep it in step with `parse-text.lisp` and `cg3-disambiguate.lisp`. `python/conllu_abk.py` ports the CoNLL-U output (`write-dependencies-conll ... :all t`) with the UD mapping of `parse-abk.lisp`, reading `feature-names-abk.tsv`; its docstring lists where it deliberately differs. Stored manual readings, XML structure and JSON output are not ported. The foma tokenizer handles line breaks and tabs differently from the Xerox one, so lines are tokenized separately and tabs count as spaces.

## CG3 grammars

| File | Role |
|---|---|
| `cg3/geo-dis.cg3`, `cg3/geo-dep.cg3` | Georgian sources: **edit these** |
| `cg3/geo-{og,mg,ng}-{dis,dep}.cg3` | generated by `split-grammar-file`, **do not edit** |
| `cg3/abk-dis.cg3` | Abkhaz disambiguation and dependencies in one file |
| `cg3/ng-guess-pos-ne.cg3`, `cg3/non-dis.cg3` | POS/NE guessing; `:non` variety |
| `cg3/place-head.cg3`, `comp-verb.cg3`, `geo-dep-lfg-type.cg3` | not currently included |

Rules in the Georgian sources are restricted by a prefix: `o-` (OG), `m-` (MG), `n-` (NG), combined as in `om-`, `mn-`. Unprefixed rules apply to all. The `-dis` file pulls in dependencies through `INCLUDE` lines at its end; `mo-INCLUDE geo-og-dep.cg3` means MG uses the OG dependency file, so an `m-` rule added to `geo-dep.cg3` would have no effect.

Splitting and loading happen together:

```lisp
(vislcg3::load-grammar :ng)     ;; split, validate, load
```

To validate without Lisp (split first if you edited a Georgian source):

```sh
cd cg3 && vislcg3 --grammar abk-dis.cg3 --grammar-only
```

The `abk-dis.cg3-claude*` and `-orig` files are untracked snapshots, not part of the system.

## Evaluation and gold data

`precision.lisp` compares the parser with annotation stored in the corpus database (`korpuskel`), writing to `projects:ud;{kat,abk};precision;`. Its batch forms are under `#+main` and are evaluated by hand.

UD treebanks: `~/quicklisp/local-projects/ud/UD_Georgian-GNC/` and `UD_Abkhaz-AbNC/`.

## Conventions

- Comments explain why, not what; document contracts; flag subtleties. `;;;;` for file headers, `;; ====` dividers for sections.
- CG3: section comments give the linguistic rationale, with corpus examples where helpful.
- No test framework: inline `#+test` forms evaluated in the REPL.
- All CG3 calls go through `+disambiguate-lock+`; the C library is not reentrant.
