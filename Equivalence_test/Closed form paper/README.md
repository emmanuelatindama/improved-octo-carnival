# Closed-form companion paper

`ecr_closed_form.tex` is a short, math-heavy follow-up to the ECR simulation paper
(`../latex/ecr_paper_wiley_2col_forReview.tex`). It derives the closed form of the
iECR, its maximising margin, the closed-form peak, and the grid-optimal tuning
constants of the four EAC methods, and compares them with the simulation results.

## Files

| File | Role |
|---|---|
| `ecr_closed_form.tex` | the paper (Wiley NJD v5 class, STIX, two-column; XeLaTeX) |
| `ecr_closed_form.pdf` | compiled output |
| `closed_form_numerics.py` | produces every number, `tables/*.tex` and `figs/*.pdf` |
| `numerics_log.txt`, `results.json` | log and all numbers from the last run |
| `tables/` | generated table bodies, `\input` by the paper |
| `figs/` | generated figures (matplotlib) |
| `lean/EcrWindow.lean`, `lean/README.md` | Lean 4 formalisation of the deterministic steps (copied from `_archive/HA/lean`) |
| `ecr_refs.bib` | bibliography (copy of `../latex/ecr_refs.bib` plus five entries) |
| `build.sh` | build script (see below) |
| `WileyNJDv5.cls`, `*.sty`, `*.bst`, `Fonts/` | class support files, copied from `../latex` |

## Build

The `Z:` share is an SMB drive on which `xelatex`/`dvipdfmx` fails intermittently,
so the build runs in a local temp folder and copies the PDF back:

```bash
bash build.sh
```

(xelatex, bibtex, xelatex x3; MiKTeX at the path hard-coded in the script.) A clean
build is 14 pages, 0 undefined references, and the only overfull boxes are the
class's own title block and the page-shipping warnings from full-width floats.

## Regenerating the numbers

```bash
/c/Windows/py -3 closed_form_numerics.py > numerics_log.txt
```

It reads `fac_cache.pkl` (the simulation paper's cached factorial grid) from the
project root or from the local OneDrive copy of the project; without it the
full-grid comparison is skipped. Runtime is a few minutes (fresh Monte Carlo on
the sufficient statistics for the eight reference designs and the 162-scenario
tuning subset).
