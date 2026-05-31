## main.R
## Entry point. Run this from RStudio (or `Rscript main.R`).
##
## First-run flow:
##   1. source("R/00_setup.R") and run setup_engine() to install deps.
##   2. Edit config.yml years if you want a smaller window.
##   3. Run this file. The first execution downloads Retrosheet event files for
##      every year in cfg$years (slow -- a few hours for the full 50-year span).
##   4. Subsequent runs read from data/ caches.

here::i_am("main.R")

source("R/00_setup.R")
setup_engine()
source("R/01_fetch_data.R")
source("R/01b_park_factors.R")
source("R/01c_statcast.R")
source("R/02_parse_pbp.R")
source("R/02b_starters.R")
source("R/03c_split_stats.R")
source("R/03d_wpa.R")
source("R/03_asof_stats.R")
source("R/04_scoring.R")
source("R/05_lineup.R")
source("R/06_expected_runs.R")
source("R/06b_re24.R")
source("R/07_run_range.R")

cfg <- read_config()

# ---- 1) Pull and cache data --------------------------------------------------
lah_bundle    <- fetch_lahman(cfg)
fg_guts       <- fetch_fg_guts(cfg)
park_factors  <- compute_park_factors(cfg)   # all-50-years park-adjusted run env
re24_matrix   <- compute_re24_matrix(cfg)    # per-year base/out-state run expectancy
we_table      <- compute_we_table(cfg)       # win-expectancy table for WPA

# FanGraphs season leaderboards + FG<->Retrosheet ID map for validation.
# Cached after first fetch; harmless to leave on every run.
fg_leaders    <- fetch_fg_bat_leaders(cfg)
fg_retro_map  <- build_fg_to_retro_map(cfg)

# Statcast season leaderboards (2015+), informational only (Approach A).
statcast      <- fetch_statcast_leaders(cfg)

# Ensure each year's Retrosheet zip is downloaded + parsed to the parquet cache.
# We don't load all 50 years into memory here -- that's what crashed the session.
# Each year's parquet is then read on demand inside run_one_year().
invisible(purrr::walk(cfg$years$start:cfg$years$end,
                      function(yr) {
                        out_path <- file.path(cfg$paths$retrosheet, glue::glue("retro_{yr}.parquet"))
                        if (!file.exists(out_path)) {
                          tryCatch(fetch_retrosheet_year(yr, cfg),
                                   error = function(e) message(glue::glue("  [retrosheet] {yr} skipped.")))
                        }
                      }))

# ---- 2) Build daily lineups year by year (memory bounded) -------------------
date_from <- lubridate::ymd(paste0(cfg$years$start, "-04-01"))
date_to   <- lubridate::ymd(paste0(cfg$years$end,   "-10-31"))

progressr::with_progress({
  results <- run_engine(date_from, date_to, cfg,
                        fg_guts = fg_guts,
                        park_factors = park_factors,
                        re24_matrix  = re24_matrix,
                        we_table     = we_table)
})

# ---- 4) Statcast enrichment (Approach A: informational columns, 2015+) ------
enrich_outputs_with_statcast(cfg, statcast, fg_retro_map)

message("Done. Output in out/lineups/*.csv and out/summaries/monthly_summary.csv")
