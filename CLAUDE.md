# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project overview

Common Lisp system for FST/CG morphosyntactic parsing of Georgian (all historical varieties: OG, MG, NG, JG) and Abkhaz. Two-phase pipeline: (1) morphological analysis via finite-state transducers, (2) disambiguation and dependency parsing via VISL CG-3 constraint grammars.

## Loading

```lisp
;; Core system
(ql:quickload :parse-cg3)

;; Language-specific (load one):
(ql:quickload :parse-cg3-kat)       ;; Georgian with Xerox FST
(ql:quickload :parse-cg3-foma-kat)  ;; Georgian with foma
(ql:quickload :parse-cg3-abk)       ;; Abkhaz
```

Requires Clozure CCL v1.13, CG-3 (https://github.com/GrammarSoft/cg3), and either Xerox FST or foma for morphological transducers.

## Usage examples

```lisp
;; Parse Georgian text (returns parsed-text object)
(parse-text "სახლი დიდია." :variety :ng)

;; Parse Abkhaz text
(parse-text "дара ашкол аҟны иҟоуп." :variety :abk)

;; Parse without disambiguation (morphological analysis only)
(parse-text "სახლი" :variety :ng :disambiguate nil)

;; Batch parse a Georgian text file to TSV or JSON
(parse-kat-file "path/to/file.txt" :format :tsv :dependencies t)

;; CoNLL-U export
(write-dependencies-conll *text* *standard-output* :language :kat)
(write-dependencies-conll *text* *standard-output* :language :abk)

;; Evaluate parser accuracy against gold standard
(calculate-precision *text* *standard-output*)
```

## Variety codes

Georgian varieties: `:og` (Old), `:xm`/`:hm` (Old sub-varieties), `:mg` (Middle), `:ng` (New/Modern), `:jg` (Judeo-Georgian). `:kat` is an alias for `:ng`. Abkhaz: `:abk`.

These codes determine which FST transducer and CG3 grammar to use throughout the pipeline.

## Two-phase pipeline

`parse-text` feeds into `process-text` which runs in two phases:
1. **`:analyze`** — tokenize via FST tokenizer, look up morphological readings via FST analyzers, handle MWEs, tmesis (OG infixed particles), stored manual readings
2. **`:disambiguate`** — pass readings to CG3 engine (via `cl-vislcg3` FFI), extract dependency relations from SETPARENT/SETCHILD rules

All CG3 operations are serialized via `+disambiguate-lock+` because the CG3 C library is not reentrant.

## Key files

- `parse-text.lisp` — Core `parsed-text` class, `parse-text` entry points, two-phase `process-text` pipeline, CoNLL-U export
- `cg3-disambiguate.lisp` — CG3 grammar loading, `split-grammar-file`, `cg3-disambiguate-text`
- `parse-api.lisp` — REST/JSON API server (AllegroServe-based, session model)
- `parse-kat.lisp` — Georgian: FST init, morphological lookup, UD mapping, TSV/file parsing
- `parse-abk.lisp` — Abkhaz: coordination compounds, morphological lookup, UD mapping
- `precision.lisp` — LAS/UAS-style evaluation against gold-standard dependency trees
- `cg3/` — CG3 grammars: `*-dis.cg3` (disambiguation), `*-dep.cg3` (dependency)

## CG3 grammars

Grammar files in `cg3/` use VISL CG-3 syntax. Georgian grammars (`geo-dis.cg3`, `geo-dep.cg3`) are unified source files that are split at load time into variety-specific files (og/mg/ng) by `split-grammar-file`. Rules are prefixed with variety codes: `o-SELECT` (OG only), `m-REMOVE` (MG only), `n-ADD` (NG only), `om-SELECT` (OG+MG), `mn-REMOVE` (MG+NG), etc. Unprefixed rules go into all varieties. The prefix is stripped in the output files.

Abkhaz grammar (`abk-dis.cg3`) handles both disambiguation and dependency in a single file — no splitting needed.

CG3 grammars can be validated standalone: `vislcg3 --grammar cg3/abk-dis.cg3 --grammar-only`

## Coding conventions

- Lisp documentation: explain "why" not "what"; use `;;;;` for major section headers and `;; ====` dividers; document contracts for exported functions; flag subtleties
- CG3 documentation: section-level comments explaining design rationale and linguistic patterns; include corpus examples where helpful
- Packages: core code in `PARSE` package (nicknamed `KP`), FST interface in `FST` package
- Testing: inline `#+test` forms throughout the codebase (not a test framework); evaluate interactively in the REPL

## Dependencies

`:cl-fst` (or `:cl-foma`), `:cl-vislcg3`, `:aserve`, `:graph`, `:st-json`, `:framework-1-2`

## Gold corpora

- Georgian UD treebank at `~/quicklisp/local-projects/ud/UD_Georgian-GNC/` (CoNLL-U format)
- Abkhaz UD treebank at `~/quicklisp/local-projects/ud/UD_Abkhaz-AbNC/` (CoNLL-U format)
