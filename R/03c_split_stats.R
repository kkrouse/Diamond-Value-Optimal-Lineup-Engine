## 03c_split_stats.R
## Per-batter platoon splits: stats computed separately for events against
## left-handed pitchers (LHP) vs right-handed pitchers (RHP).
##
## Output schema:
##   season, batter_id, asof_date, pit_hand ("L" or "R"),
##   wOBA, wRC_plus, ISO, BB_K, PA_std
##
## Methodology mirrors compute_asof_stats but groups by (batter, pit_hand)
## instead of just (batter). Park factors apply identically.
##
## This table is consumed by build_daily_lineup() which looks up each
## candidate's opp_starter_hand for the day, then uses that hand's split
## composite to rank the player.

compute_split_stats <- function(pbp, fg_guts, cfg, park_factors = NULL) {
  ev_runs <- pbp |>
    filter(pit_hand %in% c("L", "R")) |>     # drop events with unknown hand
    left_join(select(fg_guts, season = Season, wBB, wHBP, w1B, w2B, w3B, wHR,
                     wOBAScale, `R/PA`),
              by = "season")

  if (!is.null(park_factors)) {
    ev_runs <- attach_park_factors(ev_runs, park_factors) |>
      mutate(pf_adj = 1 / sqrt(pmax(pf, 0.5)))
  } else {
    ev_runs <- ev_runs |> mutate(pf_adj = 1)
  }

  ev_runs <- ev_runs |>
    mutate(
      woba_num = pf_adj * case_when(
        event == "BB"  ~ wBB,
        event == "HBP" ~ wHBP,
        event == "1B"  ~ w1B,
        event == "2B"  ~ w2B,
        event == "3B"  ~ w3B,
        event == "HR"  ~ wHR,
        TRUE           ~ 0
      ),
      woba_den = if_else(event %in% c("BB","HBP","1B","2B","3B","HR","OUT","K","SF","ROE"), 1L, 0L),
      h2 = as.integer(event == "2B"),
      h3 = as.integer(event == "3B"),
      hr = as.integer(event == "HR"),
      bb = as.integer(event == "BB"),
      k  = as.integer(event == "K"),
      pa = pa_flag,
      ab = ab_flag
    )

  daily <- ev_runs |>
    group_by(season, batter_id, pit_hand, game_date) |>
    summarise(
      woba_num = sum(woba_num, na.rm = TRUE),
      woba_den = sum(woba_den, na.rm = TRUE),
      h2 = sum(h2), h3 = sum(h3), hr = sum(hr),
      bb = sum(bb), k = sum(k),
      pa = sum(pa), ab = sum(ab),
      .groups = "drop"
    ) |>
    arrange(season, batter_id, pit_hand, game_date)

  # Cumulative-by-(player, pit_hand) within season.
  cum <- daily |>
    group_by(season, batter_id, pit_hand) |>
    mutate(across(c(woba_num, woba_den, h2, h3, hr, bb, k, pa, ab),
                  cumsum, .names = "std_{.col}")) |>
    ungroup()

  # As-of date is one day after the event.
  asof <- cum |>
    mutate(asof_date = game_date + lubridate::days(1)) |>
    left_join(select(fg_guts, season = Season, wOBAScale, `R/PA`), by = "season") |>
    mutate(
      wOBA  = std_woba_num / pmax(std_woba_den, 1),
      ISO   = ((std_h2 + 2*std_h3 + 3*std_hr) / pmax(std_ab, 1)),
      BB_K  = (std_bb - std_k) / pmax(std_pa, 1),
      PA_std = std_pa
    )

  # League means per (season, pit_hand) for wRC+ centering.
  lg <- asof |>
    group_by(season, pit_hand) |>
    summarise(lg_wOBA = weighted.mean(wOBA, w = PA_std, na.rm = TRUE),
              .groups = "drop")
  asof <- asof |>
    left_join(lg, by = c("season", "pit_hand")) |>
    mutate(wRC_plus = (((wOBA - lg_wOBA) / wOBAScale) + `R/PA`) / `R/PA` * 100)

  asof |>
    select(season, batter_id, asof_date, pit_hand,
           wOBA, wRC_plus, ISO, BB_K, PA_std)
}

# Score split stats into a composite using the same weights as the overall
# composite, but applied within each (season, pit_hand) z-score pool.
# Lighter weight on BsR since BsR is hand-independent.
compute_split_composite <- function(split_stats, cfg) {
  w <- cfg$stat_weights
  mp <- cfg$min_pa

  scored <- split_stats |>
    mutate(min_pa = if_else(asof_date < lubridate::ymd(paste0(season, "-05-15")),
                            mp$before_may15, mp$after_may15) / 2) |>   # half threshold per split
    filter(PA_std >= min_pa)

  scored |>
    group_by(season, pit_hand) |>
    mutate(
      z_wOBA     = wt_z(wOBA,     PA_std),
      z_wRC_plus = wt_z(wRC_plus, PA_std),
      z_ISO      = wt_z(ISO,      PA_std),
      z_BB_K     = wt_z(BB_K,     PA_std)
    ) |>
    ungroup() |>
    mutate(
      composite_split = w$wOBA * z_wOBA + w$wRC_plus * z_wRC_plus +
                        w$ISO  * z_ISO  + w$BB_K     * z_BB_K
    ) |>
    select(season, batter_id, asof_date, pit_hand, composite_split,
           wOBA, wRC_plus, ISO, BB_K, PA_std)
}
