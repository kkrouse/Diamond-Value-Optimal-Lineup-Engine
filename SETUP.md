# Setup Guide — Diamond Value Lineup Engine

This gets you from a fresh clone to a fully working copy of the engine. The
repo ships the **code only**; the ~600 MB of baseball data is downloaded and
rebuilt on your machine by running the pipeline once (standard for data
projects). Plan for **1–2 hours total**, most of it unattended downloading.

> Written for macOS (what the project was built on). Linux works with minor
> tweaks; Windows is possible but the Chadwick step differs — ask if needed.

---

## 0. Prerequisites you install once

| Tool | Why | Get it |
|---|---|---|
| **R** (4.x) | runs the engine | https://cloud.r-project.org |
| **RStudio Desktop** | the IDE you'll work in | https://posit.co/download/rstudio-desktop |
| **Homebrew** | installs Chadwick | https://brew.sh (paste their one-line command) |
| **Chadwick** | parses raw Retrosheet game files | `brew install chadwick` |
| **Git** | clone + collaborate | comes with macOS, or `brew install git` |

Verify Chadwick installed:
```bash
cwevent --version    # or: /opt/homebrew/bin/cwevent --version
```

---

## 1. Clone the repository

```bash
git clone https://github.com/kkrouse/Diamond-Value-Optimal-Lineup-Engine.git
cd Diamond-Value-Optimal-Lineup-Engine
```

(You must be added as a collaborator first — the repo is private. Accept the
GitHub email invite, then the clone will work.)

---

## 2. Install the R packages (one time, ~5–10 min)

Open the project in RStudio (double-click `baseball-lineup-engine.Rproj`), then
in the **Console**:

```r
source("R/00_setup.R")
setup_engine()
```

This installs everything the engine needs: tidyverse, data.table, arrow,
Lahman, baseballr, retrosheet, clue, lpSolve, shiny, and the rest. If it asks
to compile from source, choosing **No** (binary) is fine. It also installs
`baseballr` from GitHub via `remotes`.

---

## 3. Build the data + lineups (one time, slow)

Still in RStudio Console, or from a terminal:

```bash
Rscript main.R
```

What happens on the first run:
1. Downloads ~50 seasons of Retrosheet event files (one zip per year).
2. Parses them with Chadwick into ~9.5M rows (cached as Parquet).
3. Pulls Lahman + FanGraphs reference data.
4. Computes every stat, builds the optimal lineup for every date.
5. Writes 327 monthly CSVs to `out/lineups/`.

**First run takes a while** (downloads dominate). After that everything is
cached, so re-runs are minutes, not hours.

Confirm it worked:
```bash
ls out/lineups/*.csv | wc -l     # should print 327
```

---

## 4. Use it

**Pull one day's lineup (R):**
```r
library(dplyr); library(readr)
read_csv("out/lineups/lineups_2001-07.csv", show_col_types = FALSE) |>
  filter(asof_date == "2001-07-15") |>
  select(position, player_name, wOBA, wRC_plus)
```

**Launch the interactive dashboard:**
```r
library(shiny)
runApp("app.R", launch.browser = TRUE)
```

**Refresh today's live 2026 lineup (MLB Stats API):**
```bash
Rscript refresh_live.R
```

**Run the validation suites:**
```bash
Rscript tests/backtest.R           # 8 accuracy tests
Rscript tests/advanced_backtest.R  # 5 predictive / integrity tests
```

---

## 5. Working together (collaboration flow)

The repo is the shared source of truth. Typical loop:

```bash
git pull                 # get the latest before you start
# ...make changes...
git add -A
git commit -m "what you changed"
git push                 # share it back
```

**Important — read `CLAUDE.md` first.** It documents the design decisions,
the code map, the hard rules (e.g. no Baseball-Reference scraping, offense-only,
no Statcast in the composite), and one known landmine: if you change
`stat_weights` in `config.yml`, you must also update `R/03c_split_stats.R` or
the platoon step will error. `CLAUDE.md` also makes any Claude Code session in
this folder instantly understand the project.

---

## Troubleshooting

| Problem | Fix |
|---|---|
| `cwevent not found` | `brew install chadwick`; the code also checks `/opt/homebrew/bin`. |
| `main.R` crashes out of memory | It processes one season at a time by design; make sure you're on the latest code (`git pull`). |
| FanGraphs fetch fails | The code falls back to bundled coefficients automatically; safe to ignore. |
| 2026 data "not yet published" | Expected — Retrosheet posts a season after it ends. The live path uses the MLB API instead. |
| Slow first run | Normal. Downloads + parsing 50 years. Cached afterward. |

Questions? The whole project history and rationale live in `CLAUDE.md` and
`README.md`.
