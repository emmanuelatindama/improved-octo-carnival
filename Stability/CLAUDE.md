# CLAUDE.md

Guidance for Claude Code when working in this repository.

## Session start — git collaboration workflow (do this first)

At the **start of every session**, and again for **each new task/feature**, drive
the loop below so `main` stays protected and every change is reviewable. Writes are
gated (see Permissions), so **propose the git commands and let me approve them**,
and **pause for my testing before committing**. Run git from the repo root.

> **Tool-agnostic.** The commands below are the canonical intent and run in any
> terminal. Collaborators may use whichever tool they prefer — a terminal, **VS
> Code's Source Control panel** (branch picker in the status bar, Stage/Commit,
> Sync/Push), or the **`gh` CLI** / **GitHub Pull Requests** extension for PRs.
> Always show me the equivalent commands so I can run or confirm them.

> One-time, if git reports *"dubious ownership"*:
> `git config --global --add safe.directory "C:/Users/atindame/OneDrive - Bristol Myers Squibb/Documents/Ongoing_projects/Stability"`

1. **Sync first** — get the latest `main` before touching anything:
   ```powershell
   git checkout main
   git pull                       # origin = bms-corp/Stability
   ```
2. **Track the work** — make sure a GitHub Issue exists for the task and is
   assigned, so collaborators know who owns it. Ask me if there isn't one.
3. **Branch** — create a feature branch from `main` (or check out the designated
   one). Name it `feature/<topic>`, `fix/<bug>`, or `<name>/<topic>`:
   ```powershell
   git checkout -b feature/<topic>
   ```
4. **Make the edits** — keep them modular per the Repository layout; scope to one
   logical change so it maps to a single commit.
5. **Pause for my testing** — stop and let me run/verify the app (see *How to run*)
   before committing. Do **not** commit unverified work.
6. **Commit & push** — only after I confirm it works, with a specific message:
   ```powershell
   git add -A
   git commit -m "<specific message: what changed and why>"
   git push -u origin feature/<topic>
   ```
7. **Open a Pull Request** into `main` (small team → quick review). Use whichever
   tool you have:
   - **CLI:** `gh pr create --base main --head feature/<topic> --fill`
   - **VS Code:** the **"Create Pull Request"** button (GitHub Pull Requests extension)
   - **Web:** `https://github.com/bms-corp/Stability/compare/main...feature/<topic>`
     — base `main`, compare your branch, then Create pull request.
8. **Clean up after merge** — sync `main`, then delete the branch (or keep it if I
   ask to reuse it):
   ```powershell
   git checkout main && git pull
   git branch -d feature/<topic>
   git push origin --delete feature/<topic>
   ```

**Never** commit directly to `main`, and **never** force-push shared branches. If a
force push is truly needed, only on your own branch and only `git push
--force-with-lease`. Resolve conflicts by pulling `main` into the branch early
(`git merge main`), fixing the marked lines, then committing.

## What this project is

An interactive **R/Shiny** application for **ICH Q1A/Q1E-style stability and
shelf-life analysis**. It mirrors JMP's degradation-analysis workflow: it tests
whether study factors can be **pooled**, selects a **degradation model** per
analysis group, picks the **worst-case batch**, projects **proposed
specification limits**, and generates a **BMS-style Word memo**. It is designed
to be hosted on **Domino** and to match JMP results closely.

## Repository layout

```
Stability/                         # repo root (git root)
├─ stability_app/                  # THE APP — almost all app work happens here
│  ├─ app.R                        # single entry point: sources global/ui/server, shinyApp()
│  ├─ global.R                     # libraries + hands-off renv dependency bootstrap
│  ├─ ui.R                         # Shiny UI (returns a UI object via source(...)$value)
│  ├─ server.R                     # Shiny server (returns a server function)
│  ├─ R/                           # helper modules, sourced alphabetically by global.R
│  │  ├─ app_utils.R               # data reading, column auto-detection
│  │  ├─ poolability.R             # Phase 2: lmerTest mixed model, JMP-aligned
│  │  ├─ stability.R               # Phase 3: model-selection tree, worst-batch, spec limits
│  │  ├─ plots.R                   # per-group trend plots
│  │  └─ report.R                  # officer/flextable Word-memo engine (pure model builders)
│  ├─ templates/                   # memo template spec + examples
│  ├─ renv.lock, renv/             # pinned dependencies
│  ├─ app.sh                       # Domino launcher (runApp on 0.0.0.0:8888)
│  ├─ README.md                    # authoritative user + behavior guide — READ THIS FIRST
│  └─ AI_summary.md                # design/planning notes
├─ data_samples/                   # sample CSVs for manual testing
├─ StabilityAutomated_01JUN26.R    # root analysis scripts (encode original stat logic)
├─ stability_analysis.R
├─ *.sas                           # SAS reference implementations of the stat logic
└─ .github/agents/                 # project agent definition
```

## Source-of-truth priority

When behavior is ambiguous, trust in this order:
1. Current `stability_app/` runtime code (`global.R`, `ui.R`, `server.R`, `R/*`).
2. `stability_app/README.md` (documents intended behavior in detail).
3. `stability_app/AI_summary.md`, then the root `.R` / `.sas` scripts.

## How to run / verify

Two R installs exist. **Use R 4.5.3 (user-local); it has `Rscript.exe`:**
`C:\Users\atindame\AppData\Local\Programs\R\R-4.5.3\bin\Rscript.exe`

- **Syntax check a file** (fast, no run):
  ```powershell
  & "C:\Users\atindame\AppData\Local\Programs\R\R-4.5.3\bin\Rscript.exe" -e "invisible(parse('stability_app/R/stability.R'))"
  ```
- **Launch the app locally** (from repo root):
  ```powershell
  & "C:\Users\atindame\AppData\Local\Programs\R\R-4.5.3\bin\Rscript.exe" -e "shiny::runApp('stability_app', port=8888, launch.browser=FALSE)"
  ```
  It runs on http://127.0.0.1:8888. Use a sample from `data_samples/` to exercise it.

**Fallback — R 4.5.2** at `C:\Program Files\R\R-4.5.2\bin\R.exe`. This install
has **no `Rscript.exe`** (use `R.exe` with `--slave --no-save -e`), and from a
non-interactive shell it may fail with *"Fatal error: unable to open the base
package"* (exit 2) because `library\base` is not visible to that process — the
app itself runs fine from the interactive/RStudio setup. If a command exits 2 or
10 with no output, switch to 4.5.3 rather than debugging it:
  ```powershell
  & "C:\Program Files\R\R-4.5.2\bin\R.exe" --slave --no-save -e "invisible(parse('stability_app/R/stability.R'))"
  ```
- Dependencies are managed by **renv**; `global.R` auto-restores/installs on
  first launch, so a fresh run may take a while the first time.

Always verify a change actually runs (parse-check touched files; launch the app
and drive the affected flow with a sample CSV when feasible) before calling it done.

## How Claude should work here

- **Understand before editing.** Read the relevant runtime code and the section
  of `README.md` that covers the feature before changing it.
- **Focused diffs.** Prefer minimal, targeted patches over broad rewrites. Keep
  the existing module boundaries (`R/` helpers stay pure/testable; UI in `ui.R`;
  wiring in `server.R`).
- **Match the surrounding style.** Follow the existing R conventions: base
  pipe/functional style, `#`-banner section headers, ~80-col comments, original
  column names preserved (spaces, `%`), input-gated reactives (`req(...)`) so the
  app shows no errors before required selections are made.
- **Do NOT silently change statistical intent.** The alpha logic (Phase 2 fixed
  at α=0.05; Phase 3 batch-count-based), the JMP-alignment choices (REML, Type III,
  Kenward-Roger DF, effect coding, `Batch[factors]` nesting), the model-selection
  decision tree, order-statistic worst-batch selection, and spec-aware CI/`z`
  math are deliberate. If a request conflicts with existing logic, flag it and
  confirm before changing it. Never introduce user-facing statistical claims
  without traceable implementation.
- **Deployment-safe paths.** Don't add dependencies on the interactive working
  directory or session state — the app must run identically under RStudio, a bare
  `runApp()`, and Domino (`app.sh`). Resolve paths relative to `app_dir` as the
  existing code does.
- **New R packages:** add them to the `required` vector in `global.R` and update
  `renv.lock` (`renv::snapshot()`), so fresh clones and Domino containers still run.
- **Keep docs in sync.** When behavior changes, update `stability_app/README.md`
  (and `AI_summary.md` if design-level).

## Permissions (see `.claude/settings.json`)

Reading, web fetch/search, and PowerShell/Bash (including running R to verify)
are pre-approved. **Any file write or edit asks for confirmation first** — expect
a prompt on `Write`/`Edit`.

## Reporting after a task

State: (1) what changed and where, (2) why it is correct for the request,
(3) what verification was run and its outcome, (4) any remaining risks/assumptions.
