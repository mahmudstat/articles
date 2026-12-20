# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A pedagogical paper for the *Journal of Statistics and Data Science Education* (JSDSE),
by Abdullah Al Mahmud. It presents the classical binomial origin-shift identity
(`b = a - k`, `μ'_r(k) = Σ C(r,j) μ'_j(a) b^(r-j)`) as a single teaching device that
replaces the separate raw-to-central formula lists found in textbooks, backed by
classroom experience at the higher-secondary level and an R package, `convmoment`.

The paper makes no claim to new mathematics — the identity is classical (Kendall &
Stuart, 1977) and is cited as such throughout. The contribution is the mnemonic
framing, the reduction of raw-to-raw/raw-to-central/central-to-raw conversion to one
parameter, and the package. Any edit that starts sounding like a methods/novelty claim
(new theorem, complexity result, benchmark) is drifting from the paper's actual stance
and should be checked against this framing before it goes in.

## Build

```sh
./build.sh
```

Produces `moment-anonymous.pdf` and `moment-full.pdf` — the two files JSDSE requires at
submission — and ends with an automated check that the anonymous build contains no
identifying strings (author name, institution names/cities, personal domains) and no
`Author` field in its PDF metadata. The script fails loudly on a LaTeX error or a failed
leak check; read its tail before trusting a build.

`moment.pdf` (the plain, non-anonymized working copy) is **not** produced by
`build.sh` and must be rebuilt separately:

```sh
pdflatex -interaction=nonstopmode moment.tex
bibtex moment
pdflatex -interaction=nonstopmode moment.tex
pdflatex -interaction=nonstopmode moment.tex
```

All three PDFs come from the same `moment.tex`; there is no separate anonymized source
file. After any edit, it's easy to rebuild the anonymous/full pair via `build.sh` and
forget `moment.pdf` itself has gone stale — this has happened before.

## Anonymization: how it works, and what breaks it

`moment.tex` defines `\anon` once, near the top:

```latex
\newcommand{\anon}{1}
```

Every author-identifying block is wrapped in `\if1\anon ... \fi` / `\if0\anon ... \fi`
pairs — title-page author/affiliation, the corresponding-author line, PDF metadata
(`\hypersetup`), the institution name(s) in the classroom section, and external URLs
(via the `\anonurl` macro), including the Zenodo DOI for the package archive.

**The convention follows the official JSDSE LaTeX template, not intuition**: `\anon=0`
is the anonymized build, `\anon=1` is the full build with author details — the reverse
of what the names suggest. It has been accidentally inverted once already. `build.sh`
sets `\anon` via `sed` per build; there should be no reason to hand-edit the flag in
`moment.tex` itself.

When adding any new identifying detail (an institution, a personal URL, a city), two
things must both happen or anonymization silently regresses:
1. Wrap it in the appropriate `\if...\anon...\fi` block.
2. Add the new string (or a distinguishing substring) to the `grep` pattern inside
   `build.sh`'s leak check. The check only knows about strings it's told about —
   it has already needed updating once (`pabna|sylhet`) after new content was added
   without the pattern being extended.

## Files

- `moment.tex` — the paper; single source for all three PDFs.
- `bibliography.bib` / `moment.bbl` — references (natbib + apalike, per JSDSE style).
  `.bbl` is committed so the anonymized build doesn't need BibTeX re-run in restricted
  environments.
- `moment.pdf`, `moment-anonymous.pdf`, `moment-full.pdf` — committed build outputs,
  kept in the repo so they're readable without a local LaTeX toolchain. Keep in sync
  with `moment.tex` before committing.
- `about.txt` — working notes, not part of the paper: author/affiliation details, the
  framing decisions behind the paper and why they were made, a shortlist of
  statistics-education references with DOIs and relevance notes, and a log of resolved
  issues (e.g. why certain `.bib` entries are orphaned). Read this before making
  structural changes to the paper — it records *why*, not just *what*.
- `scrub_slides.py` — standalone utility to strip author metadata from a rendered
  Quarto/reveal.js slide deck. Not wired into the current build; the submitted paper
  withholds the slide URL entirely rather than hosting an anonymized mirror.
- `moments_conv.Rmd` / `.html` / `.pdf` — an earlier R Markdown companion. Its title is
  stale (still the pre-reframe "A Generalized Binomial Framework for Moment
  Transformations Across Arbitrary Origins," not the current "One Rule Instead of
  Five"). Treat as historical unless explicitly brought back in sync.
- `template/` (gitignored) — contents of the official `ujse-template.zip` from JSDSE,
  kept as a formatting reference. `moment.tex`'s preamble already matches it
  (margins, `\spacingset`, natbib/apalike setup).
- `jsdse_instr.txt` (gitignored) — plain-text extraction of JSDSE's "Instructions for
  Authors," used to check compliance. Re-extract if the journal updates its
  instructions.

## JSDSE compliance already satisfied — don't undo silently

Checked directly against `jsdse_instr.txt` and the official template: 

This txt is copied from https://www.tandfonline.com/action/authorSubmission?journalCode=ujse20&show=instructions#prep

- Abstract: unstructured, ≤200 words, no citations, no math notation.
- Keywords: 3–6, none repeating a word from the title.
- Double-anonymous: both PDF text and metadata verified clean in the anonymous build.
- Required sections present: Ethics Statement, Disclosure Statement, Funding,
  Declaration of Generative AI Use, Data Availability Statement (with a Zenodo DOI for
  `convmoment`, withheld in the anonymous build with a stated reason), Supplementary
  Material.
- American spelling, no footnotes, natbib + apalike.

Any edit touching these should re-verify against `jsdse_instr.txt` rather than assume
the requirement is generic.
