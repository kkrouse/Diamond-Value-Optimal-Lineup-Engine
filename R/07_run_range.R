## 07_run_range.R
## Orchestrator: loop over a date range, build the daily best lineup, score it,
## and write one row per (date, position) to lineups CSVs and one row per
## (year, month) summary.

run_engine <- function(date_from, date_to, cfg,
                       pbp = NULL, fg_guts = NULL, asof_stats = NULL,
                       scored = NULL, park_factors = NULL, re24_matrix = NULL,
                       we_table = NULL) {
  stopifnot(inherits(date_from, "Date"), inherits(date_to, "Date"))
  if (is.null(fg_guts)) fg_guts <- fetch_fg_guts(cfg)

  # If the caller supplied prebuilt frames (e.g. validate_2015.R does), use them.
  # Otherwise process year-by-year to keep memory bounded.
  if (!is.null(pbp) && !is.null(asof_stats) && !is.null(scored)) {
    return(run_engine_inmem(date_from, date_to, cfg, pbp, fg_guts, asof_stats, scored))
  }

  yrs <- lubridate::year(date_from):lubridate::year(date_to)
  monthly_summaries <- list()
  pb <- progressr::progressor(steps = length(yrs))

  for (yr in yrs) {
    message(glue::glue("[engine] {yr} ..."))
    yr_from <- max(date_from, lubridate::ymd(paste0(yr, "-04-01")))
    yr_to   <- min(date_to,   lubridate::ymd(paste0(yr, "-10-31")))
    if (yr_to < yr_from) { pb(); next }

    res <- tryCatch(
      run_one_year(yr, yr_from, yr_to, cfg, fg_guts,
                   park_factors = park_factors, re24_matrix = re24_matrix,
                   we_table = we_table),
      error = function(e) {
        message(glue::glue("  [engine] {yr} failed: {conditionMessage(e)} -- skipping."))
        NULL
      }
    )
    if (!is.null(res)) monthly_summaries[[as.character(yr)]] <- res
    # Drop R's memory between years.
    invisible(gc(verbose = FALSE))
    pb()
  }

  # Merge monthly summaries from all years.
  if (length(monthly_summaries)) {
    summary <- bind_rows(monthly_summaries)
    readr::write_csv(summary, file.path(cfg$paths$summaries_dir, "monthly_summary.csv"))
  }
  invisible(monthly_summaries)
}

# Process a single year end-to-end and write that year's lineups to disk.
# Returns a tibble of monthly summary rows for the year.
run_one_year <- function(yr, date_from, date_to, cfg, fg_guts,
                         park_factors = NULL, re24_matrix = NULL,
                         we_table = NULL) {
  # RESUME SUPPORT: if all expected monthly CSVs for this year already exist
  # on disk from a prior run, skip the heavy work and just rebuild the summary.
  expected_months <- format(seq(date_from, date_to, by = "month"), "%Y-%m")
  expected_files  <- file.path(cfg$paths$lineups_dir,
                               glue::glue("lineups_{expected_months}.csv"))
  if (length(expected_files) > 0 && all(file.exists(expected_files)) &&
      all(file.size(expected_files) > 0)) {
    message(glue::glue("  [engine] {yr} already on disk, skipping."))
    prior <- purrr::map_dfr(expected_files,
                            ~ readr::read_csv(.x, show_col_types = FALSE))
    if (!nrow(prior)) return(NULL)
    return(prior |>
      mutate(ym = format(asof_date, "%Y-%m")) |>
      group_by(ym) |>
      summarise(days = n_distinct(asof_date),
                mean_composite  = mean(composite, na.rm = TRUE),
                mean_expected_r = mean(expected_runs, na.rm = TRUE),
                .groups = "drop"))
  }

  # Load only this year's PBP (already cached as parquet).
  raw_path <- file.path(cfg$paths$retrosheet, glue::glue("retro_{yr}.parquet"))
  if (!file.exists(raw_path)) return(NULL)
  raw  <- arrow::read_parquet(raw_path)
  pbp  <- normalize_events(raw)
  runp <- extract_runner_events(raw)

  # WPA: compute per-(batter, date) daily WPA from raw events + the WE table.
  wpa_daily <- NULL
  if (!is.null(we_table)) {
    wpa_daily <- tryCatch(compute_wpa_daily(raw, we_table),
                          error = function(e) {
                            message(glue::glue("  [wpa] {yr}: {conditionMessage(e)}"))
                            NULL
                          })
  }
  rm(raw)

  asof   <- compute_asof_stats(pbp, fg_guts, cfg,
                               runner_pbp = runp, park_factors = park_factors,
                               wpa_daily = wpa_daily)
  scored <- compute_composite_score(asof, cfg)

  # PLATOON: compute per-(player, hand) splits + extract opposing starters.
  # If config has it disabled OR PBP lacks pitcher hands, skip cleanly.
  split_scored <- NULL
  starters     <- NULL
  if (isTRUE(cfg$use_platoon_splits) && "pit_hand" %in% names(pbp)) {
    split_stats   <- compute_split_stats(pbp, fg_guts, cfg, park_factors = park_factors)
    split_scored  <- compute_split_composite(split_stats, cfg)
    raw_for_starters <- arrow::read_parquet(raw_path)
    starters      <- extract_starters(raw_for_starters)
    rm(raw_for_starters, split_stats)
  }
  rm(asof, runp)

  dates  <- seq(date_from, date_to, by = "day")
  yr_lineups <- vector("list", length(dates))
  for (i in seq_along(dates)) {
    d  <- dates[i]
    lu <- build_daily_lineup(scored, pbp, d, cfg,
                             split_scored = split_scored, starters = starters)
    if (is.null(lu) || nrow(lu) == 0) next
    # Use RE24 estimator if matrix available; fall back to linear weights.
    lu$expected_runs <- if (!is.null(re24_matrix)) {
      expected_runs_re24(lu, fg_guts, re24_matrix, yr)
    } else {
      expected_runs_lw(lu, fg_guts, yr)
    }
    yr_lineups[[i]]  <- lu
  }
  yr_lineups <- bind_rows(yr_lineups)
  if (!nrow(yr_lineups)) return(NULL)

  write_outputs(yr_lineups, cfg, write_summary = FALSE)
  yr_lineups |>
    mutate(ym = format(asof_date, "%Y-%m")) |>
    group_by(ym) |>
    summarise(days = n_distinct(asof_date),
              mean_composite  = mean(composite, na.rm = TRUE),
              mean_expected_r = mean(expected_runs, na.rm = TRUE),
              .groups = "drop")
}

# Legacy in-memory path -- used by validate_2015.R which builds intermediate
# frames by hand and passes them in.
run_engine_inmem <- function(date_from, date_to, cfg, pbp, fg_guts, asof_stats, scored) {
  dates <- seq(date_from, date_to, by = "day")
  lineups <- vector("list", length(dates))
  pb <- progressr::progressor(steps = length(dates))
  for (i in seq_along(dates)) {
    d  <- dates[i]
    lu <- build_daily_lineup(scored, pbp, d, cfg)
    if (is.null(lu) || nrow(lu) == 0) { pb(); next }
    lu$expected_runs <- expected_runs_lw(lu, fg_guts, lubridate::year(d))
    lineups[[i]] <- lu
    pb()
  }
  all_lineups <- bind_rows(lineups)
  write_outputs(all_lineups, cfg)
  invisible(all_lineups)
}

write_outputs <- function(all_lineups, cfg, write_summary = TRUE) {
  if (!nrow(all_lineups)) return(invisible(NULL))

  # Join Lahman People for human-readable names + batter handedness.
  people_path <- file.path(cfg$paths$lahman, "lahman_people.parquet")
  if (file.exists(people_path)) {
    people <- arrow::read_parquet(people_path) |>
      filter(!is.na(retroID)) |>
      transmute(batter_id  = retroID,
                player_name = paste(nameFirst, nameLast),
                bats        = as.character(bats))
    all_lineups <- all_lineups |> left_join(people, by = "batter_id")
  }

  # Per-day CSVs grouped by year-month so files stay browsable.
  all_lineups |>
    mutate(ym = format(asof_date, "%Y-%m")) |>
    group_by(ym) |>
    group_walk(~ {
      f <- file.path(cfg$paths$lineups_dir, glue::glue("lineups_{.y$ym}.csv"))
      cols <- intersect(c("asof_date", "position",
                          "batter_id", "player_name", "bats",
                          "composite",
                          # Rate stats (composite inputs):
                          "wOBA", "wRC_plus", "ISO", "BB_K", "BsR",
                          # Six advanced run-producing stats:
                          "wRAA", "wRC", "Off", "OPS+", "GPA", "WPA",
                          "opp_starter_hand", "used_platoon",
                          "expected_runs"),
                        names(.x))
      readr::write_csv(.x |> select(all_of(cols)), f)
    })

  if (!write_summary) return(invisible(NULL))

  # Monthly summary: average composite, avg expected runs.
  summary <- all_lineups |>
    mutate(ym = format(asof_date, "%Y-%m")) |>
    group_by(ym) |>
    summarise(
      days            = n_distinct(asof_date),
      mean_composite  = mean(composite, na.rm = TRUE),
      mean_expected_r = mean(expected_runs, na.rm = TRUE),
      .groups = "drop"
    )
  readr::write_csv(summary, file.path(cfg$paths$summaries_dir, "monthly_summary.csv"))
  invisible(summary)
}
