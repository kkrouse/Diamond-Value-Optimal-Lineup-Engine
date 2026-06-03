# Start Here 👋

Welcome to **Diamond Value** — a baseball analytics engine that picks the best
possible MLB lineup for any day from 1976 to today. This page is the plain-
English overview. When you're ready to install it, `SETUP.md` has the exact
steps.

---

## The 30-second version

It's written in **R**. I'm sharing the **code, not the data** — the data is huge
(~600 MB) but it *rebuilds itself* when you run the project. So getting started
is: install a few tools, clone this repo, run one command, then let it download
50 years of baseball in the background.

**Budget about an hour** — but most of that is just waiting while it downloads.
The first run is the only slow one; after that everything is cached and fast.

---

## What it actually does

For any date in the last 50 years, it reconstructs the **optimal 9-player lineup**
— one player per position, in batting order — chosen from who actually played
that day, ranked by how much each player truly helps score runs. It only uses
information available *as of that date* (no hindsight), adjusts for ballpark and
era so any two seasons compare fairly, and it's validated against the
industry-standard analytics site (FanGraphs).

There's also a **live 2026 lineup** that updates daily, an interactive
**dashboard**, and a **presentation** explaining the whole thing.

---

## How setup works — the four phases

| Phase | What you do | Time |
|---|---|---|
| **1. Install tools** | R, RStudio, Homebrew, Chadwick (a file parser) | 20 min |
| **2. Get the code** | Accept the GitHub invite, then clone the repo | 5 min |
| **3. Install R packages** | Two lines in the RStudio console | 5–10 min |
| **4. Build the data** | Run `Rscript main.R` and **let it run** | ~1 hr (unattended) |

Full copy-paste commands for every phase are in **`SETUP.md`**.

---

## Three things that will save you a headache

1. **The first run is slow, and that's normal.** When you run `main.R` it may
   look like it's just sitting there — it's downloading 50 years of game files.
   Don't kill it. Let it finish once; it's fast forever after.

2. **Read `CLAUDE.md` before changing anything.** It documents every design
   decision and one important landmine: if you change the stat weights in
   `config.yml`, you must also update `R/03c_split_stats.R`, or the platoon step
   will crash. (`CLAUDE.md` also means any Claude Code session in this folder
   instantly understands the whole project.)

3. **If something errors, read the message — it usually tells you what's
   missing.** Most issues are just Chadwick not installed yet or an R package
   that needs a retry. `SETUP.md` has a troubleshooting table at the bottom.

---

## You don't need to understand the code to run it

Setup is mostly copy-paste from `SETUP.md`. Once it's built, here's the payoff —
pull any day's lineup in a few lines:

```r
library(dplyr); library(readr)
read_csv("out/lineups/lineups_2001-07.csv", show_col_types = FALSE) |>
  filter(asof_date == "2001-07-15") |>
  select(position, player_name, wOBA, wRC_plus)
```

Or launch the dashboard:

```r
library(shiny); runApp("app.R", launch.browser = TRUE)
```

---

## Where to go next

1. **`SETUP.md`** — step-by-step install (start here when you're ready to build it)
2. **`CLAUDE.md`** — design decisions, code map, the rules of the project
3. **`README.md`** — technical reference on how the engine works

Hit a wall? Send me the error message — most are covered in the SETUP
troubleshooting section.
