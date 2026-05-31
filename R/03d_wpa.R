## 03d_wpa.R
## Win Probability Added (WPA) -- the leverage-aware run-value stat.
##
## WPA(plate appearance) = change in the batting team's win probability across
## the play. A walk-off HR ~ +0.9; a bases-loaded K in a tie 9th ~ strongly
## negative. Summed over a season it measures clutch/leverage contribution that
## context-neutral stats (wOBA, wRC+) deliberately ignore.
##
## Two stages:
##   1. compute_we_table(cfg): empirical Win Expectancy table from ALL years.
##      WE(state) = P(home team eventually wins | game state). State =
##      (inning capped at 9, batting-half, home score margin clamped, outs, bases).
##      Cached to data/fangraphs/we_table.parquet.
##   2. compute_wpa_daily(raw_events, we_table): per-(batter, date) WPA for one
##      year, ready to be cumsum'd alongside the other as-of stats.

WE_INNING_CAP <- 9L
WE_LEAD_CLAMP  <- 10L

# Build the empirical Win Expectancy table from every cached Retrosheet year.
compute_we_table <- function(cfg) {
  out_path <- file.path(cfg$paths$fangraphs, "we_table.parquet")
  if (file.exists(out_path) && file.size(out_path) > 0) {
    return(arrow::read_parquet(out_path))
  }

  yrs   <- cfg$years$start:cfg$years$end
  paths <- file.path(cfg$paths$retrosheet, glue::glue("retro_{yrs}.parquet"))
  paths <- paths[file.exists(paths)]
  if (!length(paths)) stop("No Retrosheet caches; cannot build WE table.")

  message("Building Win Expectancy table from ", length(paths), " years ...")

  states <- purrr::map_dfr(paths, function(p) {
    ev <- arrow::read_parquet(p)
    names(ev) <- tolower(names(ev))
    need <- c("game_id", "inn_ct", "bat_home_id", "outs_ct",
              "start_bases_cd", "home_score_ct", "away_score_ct",
              "event_runs_ct")
    if (!all(need %in% names(ev))) return(NULL)

    ev <- ev |>
      mutate(
        home_runs_ev = if_else(as.integer(bat_home_id) == 1L,
                               as.integer(event_runs_ct), 0L),
        away_runs_ev = if_else(as.integer(bat_home_id) == 0L,
                               as.integer(event_runs_ct), 0L)
      )
    # Final outcome per game = total runs each side scored.
    finals <- ev |>
      group_by(game_id) |>
      summarise(home_final = sum(home_runs_ev, na.rm = TRUE),
                away_final = sum(away_runs_ev, na.rm = TRUE),
                .groups = "drop") |>
      mutate(home_won = as.integer(home_final > away_final))

    ev |>
      left_join(finals |> select(game_id, home_won), by = "game_id") |>
      transmute(
        inn   = pmin(as.integer(inn_ct), WE_INNING_CAP),
        half  = as.integer(bat_home_id),
        lead  = pmax(-WE_LEAD_CLAMP, pmin(WE_LEAD_CLAMP,
                  as.integer(home_score_ct) - as.integer(away_score_ct))),
        outs  = as.integer(outs_ct),
        bases = as.integer(start_bases_cd),
        home_won
      ) |>
      filter(!is.na(home_won), !is.na(inn), outs %in% 0:2, bases %in% 0:7)
  })

  we <- states |>
    group_by(inn, half, lead, outs, bases) |>
    summarise(we = mean(home_won), n = n(), .groups = "drop") |>
    filter(n >= 50)   # require enough samples for a stable estimate

  arrow::write_parquet(we, out_path)
  we
}

# Per-(batter, date) WPA for one year of raw events.
# Returns tibble(season, batter_id, game_date, wpa).
compute_wpa_daily <- function(raw_events, we_table) {
  ev <- as_tibble(raw_events)
  names(ev) <- tolower(names(ev))
  need <- c("game_id", "bat_id", "inn_ct", "bat_home_id", "outs_ct",
            "start_bases_cd", "home_score_ct", "away_score_ct", "event_runs_ct",
            "bat_event_fl")
  for (col in need) if (!col %in% names(ev)) ev[[col]] <- NA
  if (!nrow(ev)) return(tibble(season = integer(), batter_id = character(),
                               game_date = as.Date(character()), wpa = numeric()))

  # State key for WE lookup (home perspective), plus game outcome for terminal WE.
  ev <- ev |>
    mutate(
      game_date = lubridate::ymd(substr(game_id, 4, 11), quiet = TRUE),
      season    = lubridate::year(game_date),
      inn   = pmin(as.integer(inn_ct), WE_INNING_CAP),
      half  = as.integer(bat_home_id),
      lead  = pmax(-WE_LEAD_CLAMP, pmin(WE_LEAD_CLAMP,
                as.integer(home_score_ct) - as.integer(away_score_ct))),
      outs  = as.integer(outs_ct),
      bases = as.integer(start_bases_cd),
      home_runs_ev = if_else(as.integer(bat_home_id) == 1L, as.integer(event_runs_ct), 0L),
      away_runs_ev = if_else(as.integer(bat_home_id) == 0L, as.integer(event_runs_ct), 0L)
    ) |>
    filter(!is.na(game_date))

  # Per-game final outcome (home win 1/0) for terminal WE.
  finals <- ev |>
    group_by(game_id) |>
    summarise(home_won = as.integer(sum(home_runs_ev, na.rm = TRUE) >
                                    sum(away_runs_ev, na.rm = TRUE)),
              .groups = "drop")

  # Look up WE_before for each event's state.
  ev <- ev |>
    left_join(we_table |> select(inn, half, lead, outs, bases, we),
              by = c("inn", "half", "lead", "outs", "bases")) |>
    left_join(finals, by = "game_id")

  # WE_after = the WE_before of the next event in the same game (chronological
  # order preserved by the source file). The last event of a game uses the
  # actual home_won outcome as the terminal WE.
  ev <- ev |>
    group_by(game_id) |>
    mutate(
      we_before = we,
      we_after  = dplyr::lead(we),
      is_last   = dplyr::row_number() == dplyr::n(),
      we_after  = if_else(is_last, as.numeric(home_won), we_after)
    ) |>
    ungroup()

  # Fill any WE gaps (rare states below sample threshold) by carrying the
  # before-value forward so the delta is 0 rather than NA.
  ev <- ev |>
    mutate(
      we_before = coalesce(we_before, 0.5),
      we_after  = coalesce(we_after, we_before),
      # Home-perspective WE change, credited from the batting team's side:
      #   home batting  -> batter gains when home WE rises (+delta)
      #   away batting  -> batter gains when home WE falls  (-delta)
      delta_home = we_after - we_before,
      wpa_event  = if_else(half == 1L, delta_home, -delta_home)
    )

  # Credit only plate-appearance (batting) events to the batter. The WE chaining
  # above runs over ALL events so state transitions stay correct, but stolen
  # bases / pickoffs / defensive indifference belong to baserunning/pitching
  # WPA, not batter WPA -- including them roughly doubled the magnitude.
  ev |>
    filter(as.logical(bat_event_fl)) |>
    group_by(season, batter_id = bat_id, game_date) |>
    summarise(wpa = sum(wpa_event, na.rm = TRUE), .groups = "drop")
}
