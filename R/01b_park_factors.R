## 01b_park_factors.R
## Park factors derived from cached Retrosheet PBP.
##
## A park factor (PF) captures how much a ballpark inflates or deflates run
## scoring relative to the league average. Coors Field at altitude is ~1.15
## (15% above average); Petco Park is ~0.95 (5% below).
##
## Method (simple, defensible):
##   For each (park, year):
##     park_rpg    = sum of runs in games played at that park / games_played
##     league_rpg  = total runs across all parks in that year / total games
##     pf_raw      = park_rpg / league_rpg
##   Smooth toward 1.0 with 3-year rolling average to reduce single-season noise.
##
## When applied to a batter's wOBA event contribution:
##   adjusted_woba_num = woba_num / sqrt(pf)
## The square-root convention matches FanGraphs's published methodology.

# Compute park factors from all cached Retrosheet years.
compute_park_factors <- function(cfg) {
  out_path <- file.path(cfg$paths$fangraphs, "park_factors.parquet")
  if (file.exists(out_path) && file.size(out_path) > 0) {
    return(arrow::read_parquet(out_path))
  }

  yrs   <- cfg$years$start:cfg$years$end
  paths <- file.path(cfg$paths$retrosheet, glue::glue("retro_{yrs}.parquet"))
  paths <- paths[file.exists(paths)]
  if (!length(paths)) stop("No Retrosheet caches found; cannot compute park factors.")

  message("Computing park factors from ", length(paths), " years of Retrosheet ...")

  per_year <- purrr::map_dfr(paths, function(p) {
    ev <- arrow::read_parquet(p)
    names(ev) <- tolower(names(ev))
    # Each row is one event. Use EVENT_RUNS_CT (runs scored on this event)
    # plus the GAME_ID's home-team prefix as the park identifier.
    if (!all(c("game_id", "event_runs_ct") %in% names(ev))) return(NULL)
    ev |>
      mutate(
        season = as.integer(substr(game_id, 4, 7)),
        park   = substr(game_id, 1, 3)
      ) |>
      group_by(season, park, game_id) |>
      summarise(game_runs = sum(as.integer(event_runs_ct), na.rm = TRUE),
                .groups = "drop")
  })

  if (!nrow(per_year)) stop("Park factor computation produced no rows.")

  # Per-park-year run environment.
  park_year <- per_year |>
    group_by(season, park) |>
    summarise(park_rpg = mean(game_runs), games = n(), .groups = "drop")

  # League per-year baseline.
  lg <- per_year |>
    group_by(season) |>
    summarise(lg_rpg = mean(game_runs), .groups = "drop")

  pf <- park_year |>
    left_join(lg, by = "season") |>
    mutate(pf_raw = park_rpg / lg_rpg)

  # 3-year rolling smoothing per park (reduces single-season weirdness).
  pf <- pf |>
    arrange(park, season) |>
    group_by(park) |>
    mutate(pf = zoo::rollapply(pf_raw, width = 3, FUN = mean,
                                fill = NA, partial = TRUE, align = "center")) |>
    ungroup() |>
    mutate(pf = coalesce(pf, pf_raw))   # fallback to raw for boundary years

  pf <- pf |> select(season, park, pf, pf_raw, games)
  arrow::write_parquet(pf, out_path)
  pf
}

# Apply park factors to a per-event tibble. Adds a `pf` column joined by
# (season, park) where park is extracted from game_id.
attach_park_factors <- function(ev, park_factors) {
  ev |>
    mutate(park = substr(game_id, 1, 3)) |>
    left_join(park_factors |> select(season, park, pf), by = c("season", "park")) |>
    mutate(pf = coalesce(pf, 1.0))   # 1.0 for unknown parks = no adjustment
}
