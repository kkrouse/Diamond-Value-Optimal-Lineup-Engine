## 06b_re24.R
## RE24-based expected runs estimator.
##
## RE24 ("Run Expectancy 24") replaces the simple linear-weights model with
## the actual run expectancy of each of 24 base-out states (3 outs x 8 base
## configs). For a given event:
##
##   change_in_run_value = RE(end_state) - RE(start_state) + runs_scored_on_play
##
## This is the gold-standard run-value framework used by FanGraphs/Baseball
## Prospectus. We compute the 24-state RE matrix per year from Retrosheet PBP,
## then use it to score lineups.
##
## The expected_runs_re24() function below takes a lineup and returns the
## expected runs per game by simulating each batter cycling through a
## representative initial-state distribution.

# Compute the per-year 24-state RE matrix.
# State key: outs (0/1/2) + bases (000, 100, 010, 001, 110, 101, 011, 111).
# Output: tibble with columns (season, outs, bases, re) where re = mean runs
# scored from that state until the end of that half-inning, averaged across
# all instances of that state in the season's events.
compute_re24_matrix <- function(cfg) {
  out_path <- file.path(cfg$paths$fangraphs, "re24_matrix.parquet")
  if (file.exists(out_path) && file.size(out_path) > 0) {
    return(arrow::read_parquet(out_path))
  }

  yrs   <- cfg$years$start:cfg$years$end
  paths <- file.path(cfg$paths$retrosheet, glue::glue("retro_{yrs}.parquet"))
  paths <- paths[file.exists(paths)]
  if (!length(paths)) stop("No Retrosheet caches found; cannot compute RE24.")

  message("Computing RE24 matrix from ", length(paths), " years of Retrosheet ...")

  re24 <- purrr::map_dfr(paths, function(p) {
    ev <- arrow::read_parquet(p)
    names(ev) <- tolower(names(ev))
    needed <- c("game_id", "inn_ct", "bat_home_id", "outs_ct",
                "start_bases_cd", "event_runs_ct")
    if (!all(needed %in% names(ev))) return(NULL)

    ev |>
      mutate(
        season   = as.integer(substr(game_id, 4, 7)),
        # Half-inning identifier: game + inning + top/bot
        half_id  = paste(game_id, inn_ct, bat_home_id, sep = "_"),
        outs     = as.integer(outs_ct),
        bases    = as.integer(start_bases_cd),
        runs_ev  = as.integer(event_runs_ct)
      ) |>
      group_by(half_id) |>
      arrange(half_id) |>
      mutate(
        # Future runs scored in this half-inning from each event onward.
        future_runs = rev(cumsum(rev(runs_ev))) - runs_ev + 0
      ) |>
      ungroup() |>
      group_by(season, outs, bases) |>
      summarise(re = mean(future_runs, na.rm = TRUE),
                n  = n(),
                .groups = "drop") |>
      filter(n >= 100)   # require enough samples for stable RE
  })

  if (!nrow(re24)) stop("RE24 produced no rows.")
  arrow::write_parquet(re24, out_path)
  re24
}

# Expected runs per game given a lineup's wOBA vs. league baseline,
# expressed in RE24 units. Per-batter expected wRAA per PA is derived
# from the league baseline RE24, scaled by lineup wOBA.
#
# Formula:
#   For each batter i, wRAA_i = (wOBA_i - lg_wOBA) / wOBAScale
#   Lineup wRAA per game = sum(wRAA_i) * (PA_per_game / 9)
#   Expected runs = league_baseline_R/G + lineup_wRAA_per_game
#
# Where league_baseline_R/G comes from the RE24 matrix's initial state
# RE(0 outs, 0 bases) * 9 (innings) -- the league average runs per game.
expected_runs_re24 <- function(lineup, fg_guts, re24_matrix, season) {
  guts <- fg_guts |> filter(Season == season)
  re   <- re24_matrix |> filter(season == !!season)
  if (!nrow(guts) || !nrow(re)) {
    # Fall back to linear-weights estimator if RE24 unavailable for this year.
    return(expected_runs_lw(lineup, fg_guts, season))
  }

  scale    <- guts$wOBAScale
  lg_woba  <- guts$wOBA
  # League runs per game = RE(0 outs, 0 bases) * 9 innings (approximation;
  # ignores per-inning variation but very close in practice).
  base_re  <- re |> filter(outs == 0, bases == 0) |> pull(re) |> first()
  if (is.null(base_re) || !length(base_re) || is.na(base_re)) {
    return(expected_runs_lw(lineup, fg_guts, season))
  }
  baseline_rpg <- base_re * 9

  # Per-batter wRAA per PA, then total per game.
  wraa_per_pa <- (lineup$wOBA - lg_woba) / scale
  pa_per_game <- 38
  pa_share    <- pa_per_game / nrow(lineup)
  lineup_wraa <- sum(wraa_per_pa * pa_share)

  baseline_rpg + lineup_wraa
}
