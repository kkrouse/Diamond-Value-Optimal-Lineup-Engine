# Diamond Value — MLB Optimal Lineup Engine

> This file is project memory. Any new Claude Code session in this folder reads
> it automatically. It captures what the project is, how it's built, key
> decisions, and the working agreement with the user. Read it fully before
> acting.

## What this project is

A data-driven system that picks the **best possible 9-player MLB lineup for any
day from 1976–2026**, using only information available as of that date (no
look-ahead), validated against industry-standard sources. Plus a live 2026
lineup, a dashboard, and a presentation explaining it all.

- **Language:** R (run via `/usr/local/bin/Rscript`; user uses RStudio).
- **Scale:** 74,504 lineup rows, 327 monthly CSVs, 1976–2025 historical +
  live 2026, 2,119 unique players.
- **Output:** `out/lineups/lineups_YYYY-MM.csv` (one row per date × position).

## The user

- Owns the baseball/product decisions; keeps me honest — values accuracy audits,
  honest "is this real?" assessments, and knowing when to stop.
- **Wants brutal honesty over cheerleading.** If something is noise, a bug, or
  my mistake, say so plainly. This has been explicitly appreciated.
- Not a heavy coder — explain in plain terms, run commands for them, and open
  files with `open`. Watch for the macOS stale-cache issue (quit PowerPoint
  with the AppleScript before reopening, or slide counts look stale).

## Hard rules / decisions already made (do not relitigate)

1. **No Baseball-Reference scraping** — violates their ToS. Use Retrosheet,
   Lahman, FanGraphs, MLB Stats API only.
2. **Offense-only model.** Defense was consciously deferred (it's the #1 future
   idea, but not in scope unless the user reopens it).
3. **No Statcast in the composite.** It only exists 2015+, so including it would
   break cross-era comparability. Statcast is informational columns only
   (Approach A), 2015+.
4. **Cross-era fairness via z-scoring within season.** This is the backbone of
   every comparison.
5. **Batting order:** overall talent is the PRIMARY driver, descending slot 1→9;
   on-base tilt up top, power in the heart (3-4-5). Fixed in
   `R/09_batting_order.R` after Yordan-at-7 bug.

## The 5 core stats (composite, weights in config.yml)

wOBA .30 · wRC+ .25 · ISO .15 · BB%−K% .15 · BsR .15 (sum = 1.0).
Plus 6 advanced (informational): wRAA, wRC, Off, OPS+, GPA, WPA.

## Pipeline / code map (R/ scripts run in order via main.R)

- `00_setup.R` — packages.
- `01_fetch_data.R` — Lahman, Retrosheet zips, FanGraphs Guts + leaderboards.
- `01b_park_factors.R` — park run-environment factors (sqrt convention).
- `01c_statcast.R` — Statcast leaderboards (2015+), informational only.
- `02_parse_pbp.R` — normalize Chadwick `cwevent` output → canonical events.
- `02b_starters.R` — opposing starter handedness (for platoon).
- `03_asof_stats.R` — season-to-date + trailing-30 blend (70/30), Bayesian
  shrinkage, the heart of the as-of computation. cumsum-based rolling (fast).
- `03c_split_stats.R` — vs-LHP / vs-RHP platoon composites. **NOTE: this
  hardcodes the stat set; if you change `stat_weights` you MUST generalize this
  or the production regen crashes (it did once, emptied the DB).**
- `03d_wpa.R` — Win Probability Added from an empirical win-expectancy table.
- `04_scoring.R` — PA-weighted z-score composite.
- `05_lineup.R` — Hungarian assignment (`clue::solve_LSAP`), one per position.
- `06_expected_runs.R` / `06b_re24.R` — expected runs (RE24 base/out states).
- `07_run_range.R` — per-year orchestrator (memory-bounded; processes ONE season
  at a time — loading all 50 at once crashes R).
- `08_live_lineup.R` — live 2026 via MLB Stats API (box-score wOBA, ~4-6% off
  FanGraphs by design — same method as history, keeps eras consistent).
- `09_batting_order.R` — assigns batting slots 1–9.

Run everything: `Rscript main.R` (hours first time for downloads, then cached).

## Key tooling facts

- **Chadwick** (`cwevent`, via Homebrew) parses raw Retrosheet — installed at
  `/opt/homebrew/bin`. R's PATH may miss it; code checks explicit paths.
- **Git** is the safety net (a crash once wiped `out/lineups/`; restored from a
  backup dir + git). Commit after meaningful changes. Co-author line not needed.
- **launchd job** `com.lineup.live-refresh` runs `refresh_live.R` daily at 7am
  to keep the 2026 lineup current (only fires when the Mac is awake).
- No `node`/LibreOffice on this machine. Presentation built with **python-pptx**
  (user installed it). Can only render the COVER via `qlmanage` (QuickLook);
  cannot pixel-inspect interior slides — verify those structurally + open for
  the user to eyeball.

## Validation status (all real, honest thresholds — see out/validation_results.csv)

- **Basic 8/8:** wOBA error 5.6% vs FanGraphs (n=6970), wRC+ 6.5%, FG WPA
  r=0.82, Statcast xwOBA r=0.66, platoon edge 66%, era stability, HOF overlap.
- **Advanced 5/5 (ELITE):** predictive validity r=0.44 (out-of-sample, honestly
  this ~ties naive wOBA), YoY r=0.55, split-half r=0.47 @250PA, external WAR
  r=0.76, **zero look-ahead leakage** (the integrity test — must always pass).
- Run: `Rscript tests/backtest.R` and `Rscript tests/advanced_backtest.R`.

## The autoresearch story (important context)

User ran an autoresearch loop to find "better stats." Honest outcome: the best
config beat baseline by **0.8 points / 100 = noise**. The 5 stats were already
near-optimal. The production regen **crashed** (the `03c_split_stats.R` hardcode
bug above) and emptied the database; restored from backup. Lesson: the model
was already good; stat-selection was never the weak link. Branches:
`skillresearch/baseball-fwd30-may30` (and `-offense-may30`) hold the experiments.
Cost: Claude API (paid, ~a few dollars) drove the loop; the R grader was free.

## Presentation (presentation/)

- `Diamond_Value_Presentation.pptx` — **28 slides, graded 88/100.** Editorial
  style: Georgia serif headlines + Calibri body, navy + brick-red, light
  content / dark title+close, native charts. Generated by `build_deck.py`.
- **De-AI rules the user cares about:** NO em-dashes (use commas/periods), no
  cutesy "Label / THE NICKNAME" patterns, first-person voice, no accent lines
  under titles. The user can spot AI slop — keep it human.
- Sample lineup slide uses **today's live lineup** (recognizable players).
- `build_interactive.py` → `browse_lineups.html` — self-contained year browser.
- `demo_commands.html` / `.txt` — copy-paste-ready verified commands.
- Rebuild deck: `python3 presentation/build_deck.py`. **Quit PowerPoint fully
  before reopening** or the slide count shows stale.

## Future ideas (ranked, if user reopens scope)

1. **Defense** (TotalZone all-years) — biggest real gain; would change picks.
2. **Position-specific stat weights** (SS values D, DH values power).
3. Pitcher-matchup adjustment. 4. Recency-window tuning. 5. Career/all-time
   leaderboards from existing data.
Avoid: more offensive stats / reweighting (proven noise), Statcast-in-composite.

## Working agreement

- Be honest first, encouraging second. Flag mistakes as mine.
- Run/verify code before claiming it works. Open files for the user.
- Commit meaningful changes. Don't relitigate the hard rules above.
