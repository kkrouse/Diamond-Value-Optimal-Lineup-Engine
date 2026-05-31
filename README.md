# Baseball Lineup Engine

Day-by-day "best possible MLB lineup" simulator over a configurable year range
(default 1976–2026), driven by five offensive stats:

| Stat | Source | Why it's in |
|---|---|---|
| **wOBA** | Retrosheet PBP × FanGraphs Guts linear weights | Single best one-number offensive value stat. |
| **wRC+** | wOBA + per-season league context | Era-adjusted — comparable across 50 years. |
| **ISO** | Retrosheet PBP | Pure power, distinguishes sluggers from slap hitters. |
| **BB% − K%** | Retrosheet PBP | Discipline; stabilizes faster than wOBA. |
| **BsR** | Retrosheet PBP (proxy: SB/CS run value + extra-base advancement) | Lineups score by advancing, not just hitting. |

For each date in the range, the engine:

1. Computes each player's **as-of stats** (70% season-to-date + 30% trailing-30-days).
2. Filters to players who **actually played that day** (per Retrosheet game logs).
3. PA-weighted **z-scores** each stat within season for cross-era fairness.
4. Solves the **assignment problem** (one player per position, no duplicates)
   maximizing the weighted composite score.
5. Estimates **expected runs scored** via FanGraphs linear weights for that season's
   run environment (optional Monte Carlo simulator also included).

Daily lineup CSVs go to `out/lineups/lineups_YYYY-MM.csv`; monthly summary to
`out/summaries/monthly_summary.csv`.

## Data sources (all free + legal)

- **Lahman**: season-level historical stats. R package: `Lahman`.
- **Retrosheet**: play-by-play event files, per year, going back to 1916.
  Pulled via `baseballr::retrosheet_data()`.
- **FanGraphs Guts**: yearly linear-weights coefficients (`wBB`, `w1B`, ...,
  `wOBAScale`, `R/PA`). Pulled via `baseballr::fg_guts()`.

> Baseball Reference is **not** used. Scraping it violates Sports Reference's
> Terms of Service. Retrosheet + Lahman + FanGraphs cover everything we need.

## First-time setup (RStudio)

```r
# 1. Open the project folder in RStudio.
# 2. Install + load deps (one-time).
source("R/00_setup.R")
setup_engine()
```

## Recommended: validate on one month before scaling

```r
source("tests/validate_2015.R")
# Builds June 2015 lineups, takes ~5 min including the Retrosheet 2015 download.
# Inspect out/lineups/lineups_2015-06.csv before running the full thing.
```

## Full 50-year run

```r
source("main.R")
```

**Expect this to take several hours on first run.** Most of the time is
downloading and parsing 50 Retrosheet zip files; subsequent runs hit the
Parquet cache in `data/` and are minutes, not hours.

## Tuning knobs (edit `config.yml`)

| Key | What it does |
|---|---|
| `years.{start,end}` | Range of seasons to build. |
| `stat_weights` | How the 5 stats combine into the composite score. Must sum to 1.0. |
| `asof_blend.{seasonal,recent}` | Season-to-date vs trailing-30 weighting. Default 0.70 / 0.30. |
| `recency_window_days` | Length of the trailing window. Default 30. |
| `min_pa.before_may15` / `min_pa.after_may15` | Eligibility thresholds — keeps small-sample noise out. |
| `position_eligibility_min_starts` | Player must have started this many games at a position this season to be eligible there. |

If you change weights, the composite re-scoring is automatic on the next run.

## Output schema

### `out/lineups/lineups_YYYY-MM.csv`
One row per (date, position):

| col | meaning |
|---|---|
| `asof_date` | The date this lineup is for. Stats use data through `asof_date − 1`. |
| `position` | C / 1B / 2B / 3B / SS / LF / CF / RF / DH |
| `batter_id` | Retrosheet player id. Join to `Lahman::People$retroID` to resolve to name. |
| `composite` | z-score composite of the 5 stats. |
| `wOBA`, `wRC_plus`, `ISO`, `BB_K`, `BsR` | The blended as-of stat values. |
| `expected_runs` | Linear-weights expected runs for the lineup that day. |

### `out/summaries/monthly_summary.csv`
One row per (year, month) with mean composite score and mean expected runs.

## Caveats

- **wRC+** is reconstructed from running totals; FanGraphs's published wRC+ also
  adjusts for park factors, which we approximate at the league level only. Expect
  small differences vs FanGraphs's per-player published wRC+.
- **BsR** here is a Retrosheet-derived proxy (SB/CS run values + runner-advancement
  count). FanGraphs's official BsR adds UBR (ultimate baserunning) modeling that
  isn't recoverable from PBP alone pre-Statcast. The proxy correlates highly with
  published BsR but is not identical.
- **DH** rows pre-1973 don't exist; pre-2022 NL also has no DH. Days with no AL
  game will produce 8-player lineups (DH slot empty).
- Retrosheet's player IDs are not the same as FanGraphs's. The `Lahman::People`
  bundle (the `retroID` and `bbrefID` columns) is the canonical Rosetta Stone.

## Repo layout

```
baseball-lineup-engine/
├── config.yml              # all knobs
├── main.R                  # entry point: full 50-year build
├── R/
│   ├── 00_setup.R          # package install / load
│   ├── 01_fetch_data.R     # Lahman + Retrosheet + FanGraphs Guts
│   ├── 02_parse_pbp.R      # Retrosheet events -> canonical schema
│   ├── 03_asof_stats.R     # season-to-date + 30-day rolling
│   ├── 04_scoring.R        # PA-weighted z-score composite
│   ├── 05_lineup.R         # assignment-problem optimizer
│   ├── 06_expected_runs.R  # linear weights + Monte Carlo simulator
│   └── 07_run_range.R      # date-loop orchestrator
├── tests/
│   └── validate_2015.R     # one-month smoke test
├── data/                   # cached downloads (gitignored)
│   ├── lahman/
│   ├── retrosheet/
│   └── fangraphs/
└── out/                    # generated outputs
    ├── lineups/
    └── summaries/
```
