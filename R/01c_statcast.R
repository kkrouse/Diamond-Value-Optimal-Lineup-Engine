## 01c_statcast.R
## Statcast season-level leaderboards (2015+), used as INFORMATIONAL columns only.
##
## APPROACH A: these stats are attached to output rows for display/reference but
## do NOT enter the composite score or lineup selection. This preserves cross-era
## comparability (pre-2015 rows simply have NA in these columns) while giving you
## modern quality-of-contact context (xwOBA, exit velo, barrel%, sprint speed).
##
## Statcast began in 2015. Any year < 2015 returns nothing -- by design.
##
## Output schema (per player-season):
##   season, mlbam_id, xwOBA, xBA, xSLG, avg_exit_velo, barrel_pct,
##   hard_hit_pct, sprint_speed

STATCAST_FIRST_YEAR <- 2015

fetch_statcast_leaders <- function(cfg) {
  out_path <- file.path(cfg$paths$fangraphs, "statcast_leaders.parquet")
  if (file.exists(out_path) && file.size(out_path) > 0) {
    return(arrow::read_parquet(out_path))
  }

  yrs <- intersect(cfg$years$start:cfg$years$end, STATCAST_FIRST_YEAR:2100)
  if (!length(yrs)) {
    message("No years >= 2015 in range; Statcast layer skipped.")
    return(tibble())
  }

  message("Fetching Statcast leaderboards (2015+) ...")

  # Expected statistics leaderboard: xwOBA / xBA / xSLG.
  fetch_expected <- function(y) {
    tryCatch({
      d <- baseballr::statcast_leaderboards(
        leaderboard = "expected_statistics", year = y,
        player_type = "batter", min_pa = 100)
      as_tibble(d)
    }, error = function(e) {
      message(glue::glue("  [statcast-xstats] {y}: {conditionMessage(e)}"))
      NULL
    })
  }

  # Exit velocity / barrels leaderboard: avg EV, barrel%, hard-hit%.
  fetch_ev <- function(y) {
    tryCatch({
      d <- baseballr::statcast_leaderboards(
        leaderboard = "exit_velocity_barrels", year = y,
        player_type = "batter", min_pa = 100)
      as_tibble(d)
    }, error = function(e) {
      message(glue::glue("  [statcast-ev] {y}: {conditionMessage(e)}"))
      NULL
    })
  }

  # Sprint speed leaderboard.
  fetch_sprint <- function(y) {
    tryCatch({
      d <- baseballr::statcast_leaderboards(
        leaderboard = "sprint_speed", year = y, min_pa = 100)
      as_tibble(d)
    }, error = function(e) {
      message(glue::glue("  [statcast-sprint] {y}: {conditionMessage(e)}"))
      NULL
    })
  }

  pull_year <- function(y) {
    message(glue::glue("  [statcast] {y} ..."))
    xs <- fetch_expected(y); Sys.sleep(0.4)
    ev <- fetch_ev(y);       Sys.sleep(0.4)
    sp <- fetch_sprint(y);   Sys.sleep(0.4)

    # Each leaderboard keys on player_id (MLBAM). Column names vary by baseballr
    # version, so pick defensively.
    pick <- function(df, candidates) {
      if (is.null(df)) return(NULL)
      hit <- intersect(candidates, names(df))
      if (!length(hit)) return(NULL)
      hit[1]
    }

    out <- tibble(season = y)
    if (!is.null(xs)) {
      id  <- pick(xs, c("player_id", "playerid", "mlbam_id"))
      xw  <- pick(xs, c("est_woba", "xwoba", "xwOBA"))
      xba <- pick(xs, c("est_ba", "xba", "xBA"))
      xsl <- pick(xs, c("est_slg", "xslg", "xSLG"))
      if (!is.null(id)) {
        x2 <- xs |> transmute(season = y,
                              mlbam_id = as.character(.data[[id]]),
                              xwOBA = if (!is.null(xw)) as.numeric(.data[[xw]]) else NA_real_,
                              xBA   = if (!is.null(xba)) as.numeric(.data[[xba]]) else NA_real_,
                              xSLG  = if (!is.null(xsl)) as.numeric(.data[[xsl]]) else NA_real_)
        out <- x2
      }
    }
    if (!is.null(ev) && "mlbam_id" %in% names(out)) {
      id  <- pick(ev, c("player_id", "playerid", "mlbam_id"))
      ave <- pick(ev, c("avg_hit_speed", "avg_exit_velocity", "avg_ev"))
      bar <- pick(ev, c("brl_percent", "barrel_batted_rate", "barrel_pct"))
      hh  <- pick(ev, c("ev95percent", "hard_hit_percent", "hard_hit_pct"))
      if (!is.null(id)) {
        e2 <- ev |> transmute(mlbam_id = as.character(.data[[id]]),
                              avg_exit_velo = if (!is.null(ave)) as.numeric(.data[[ave]]) else NA_real_,
                              barrel_pct    = if (!is.null(bar)) as.numeric(.data[[bar]]) else NA_real_,
                              hard_hit_pct  = if (!is.null(hh)) as.numeric(.data[[hh]]) else NA_real_)
        out <- out |> left_join(e2, by = "mlbam_id")
      }
    }
    if (!is.null(sp) && "mlbam_id" %in% names(out)) {
      id  <- pick(sp, c("player_id", "playerid", "mlbam_id"))
      spd <- pick(sp, c("sprint_speed", "r_sprint_speed", "hp_to_1b"))
      if (!is.null(id)) {
        s2 <- sp |> transmute(mlbam_id = as.character(.data[[id]]),
                              sprint_speed = if (!is.null(spd)) as.numeric(.data[[spd]]) else NA_real_)
        out <- out |> left_join(s2, by = "mlbam_id")
      }
    }
    if (!"mlbam_id" %in% names(out)) return(NULL)
    out
  }

  raw <- purrr::map(yrs, pull_year) |> purrr::compact()
  if (!length(raw)) {
    warning("Statcast fetch produced no rows.")
    return(tibble())
  }
  bound <- harmonize_types(raw) |> bind_rows()
  arrow::write_parquet(bound, out_path)
  bound
}

# Attach Statcast columns to a lineup frame via MLBAM<->retro id mapping.
# `fg_retro_map` must include key_mlbam + key_retro (from chadwick_player_lu).
attach_statcast <- function(lineups, statcast, id_map) {
  if (is.null(statcast) || !nrow(statcast)) return(lineups)
  if (is.null(id_map) || !"key_mlbam" %in% names(id_map)) return(lineups)

  # Chadwick lookup can carry multiple rows per player (career stints / id
  # variants), so dedupe to one mlbam<->retro pair before joining.
  bridge <- id_map |>
    filter(!is.na(key_mlbam), !is.na(key_retro)) |>
    transmute(batter_id = key_retro, mlbam_id = as.character(key_mlbam)) |>
    distinct(batter_id, mlbam_id)

  sc <- statcast |>
    left_join(bridge, by = "mlbam_id") |>
    filter(!is.na(batter_id)) |>
    mutate(year = season) |>
    select(year, batter_id, xwOBA, xBA, xSLG,
           avg_exit_velo, barrel_pct, hard_hit_pct, sprint_speed) |>
    # Guard against any remaining many-to-one: keep one row per (year, batter_id).
    distinct(year, batter_id, .keep_all = TRUE)

  lineups |>
    mutate(year = lubridate::year(asof_date)) |>
    left_join(sc, by = c("year", "batter_id")) |>
    select(-year)
}

# Post-processing pass: enrich every monthly lineup CSV (2015+) in place with
# Statcast informational columns. Pre-2015 files are left untouched.
# This runs AFTER main.R has written all lineups -- keeps the core pipeline
# unaware of Statcast, preserving cross-era comparability.
enrich_outputs_with_statcast <- function(cfg, statcast, id_map) {
  if (is.null(statcast) || !nrow(statcast)) {
    message("No Statcast data; enrichment skipped.")
    return(invisible(NULL))
  }
  files <- list.files(cfg$paths$lineups_dir, pattern = "^lineups_\\d{4}-\\d{2}\\.csv$",
                      full.names = TRUE)
  sc_cols <- c("xwOBA", "xBA", "xSLG", "avg_exit_velo",
               "barrel_pct", "hard_hit_pct", "sprint_speed")

  n_enriched <- 0
  for (f in files) {
    yr <- as.integer(substr(basename(f), 9, 12))
    df <- readr::read_csv(f, show_col_types = FALSE)
    # Drop any prior Statcast columns so re-runs are idempotent.
    df <- df |> select(-any_of(sc_cols))
    # Self-heal: collapse any full-row duplicates from a prior bad join, then
    # enforce one row per (asof_date, position) -- the lineup's natural key.
    df <- df |> distinct() |> distinct(asof_date, position, .keep_all = TRUE)
    if (yr >= STATCAST_FIRST_YEAR) {
      df <- attach_statcast(df, statcast, id_map)
      n_enriched <- n_enriched + 1
    } else {
      # Pre-2015: add empty Statcast columns so the schema is uniform.
      for (col in sc_cols) df[[col]] <- NA_real_
    }
    readr::write_csv(df, f)
  }
  message(glue::glue("Statcast enrichment: {n_enriched} files (2015+) enriched, ",
                     "{length(files) - n_enriched} pre-2015 files schema-padded."))
  invisible(NULL)
}
