## tests/validate_2015.R
## Smoke test: build the engine for a single season (2015) and sanity-check the output.
## This is the recommended first run before kicking off the full 50-year build.
##
## Usage from project root:
##   source("tests/validate_2015.R")

here::i_am("tests/validate_2015.R")
source("R/00_setup.R"); setup_engine()
source("R/01_fetch_data.R")
source("R/02_parse_pbp.R")
source("R/03_asof_stats.R")
source("R/04_scoring.R")
source("R/05_lineup.R")
source("R/06_expected_runs.R")
source("R/07_run_range.R")

cfg <- read_config()
cfg$years$start <- 2015; cfg$years$end <- 2015   # override for the smoke test

fg_guts     <- fetch_fg_guts(cfg)
pbp_raw     <- fetch_retrosheet_year(2015, cfg)
pbp         <- normalize_events(pbp_raw)
runner_pbp  <- extract_runner_events(pbp_raw)

asof_stats <- compute_asof_stats(pbp, fg_guts, cfg, runner_pbp = runner_pbp)
scored     <- compute_composite_score(asof_stats, cfg)

date_from <- lubridate::ymd("2015-06-01")
date_to   <- lubridate::ymd("2015-06-30")
progressr::with_progress({
  lineups <- run_engine(date_from, date_to, cfg,
                        pbp = pbp, fg_guts = fg_guts,
                        asof_stats = asof_stats, scored = scored)
})

stopifnot(nrow(lineups) > 0)
stopifnot(all(c("C","1B","2B","3B","SS","LF","CF","RF","DH") %in% lineups$position))

# Spot check: a known June 2015 star like Bryce Harper or Mike Trout should
# appear at least once in the month's lineups (Retrosheet IDs:
# harpb003 / troum001). If they're absent, the join keys are wrong.
ids <- unique(lineups$batter_id)
star_hits <- intersect(ids, c("harpb003", "troum001", "votto001"))
if (length(star_hits) == 0) {
  warning("Validation: expected at least one of Harper/Trout/Votto in June 2015 lineups. ",
          "Check batter_id key alignment between Retrosheet and your join.")
} else {
  message("Validation: found expected stars in lineup pool: ", paste(star_hits, collapse=", "))
}
