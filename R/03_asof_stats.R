## 03_asof_stats.R
## Compute per-(player, season, asof_date) cumulative stats.
##
## Two windows are computed simultaneously:
##   - season-to-date:  all events with game_date <= asof_date - 1, within season
##   - trailing-30:     all events in [asof_date - 30, asof_date - 1]
##
## These are then blended by cfg$asof_blend.
##
## Stats produced:
##   wOBA, wRC_plus, ISO, BB_K, BsR, PA, AB
##
## Implementation note: a naive double loop over (player, date) is O(N*D).
## Instead we use cumulative sums over events sorted by date, then join on date.

compute_asof_stats <- function(pbp, fg_guts, cfg, runner_pbp = NULL,
                               park_factors = NULL, wpa_daily = NULL) {
  # Per-event run values from fg_guts, joined by season.
  ev_runs <- pbp |>
    left_join(select(fg_guts, season = Season, wBB, wHBP, w1B, w2B, w3B, wHR, wOBAScale, `R/PA`),
              by = "season")

  # Optional: park factor adjustment (square-root convention, matches FanGraphs).
  # Without park factors: pf = 1.0 (no adjustment).
  if (!is.null(park_factors)) {
    ev_runs <- attach_park_factors(ev_runs, park_factors) |>
      mutate(pf_adj = 1 / sqrt(pmax(pf, 0.5)))   # clamp pf to avoid blowup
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
      h1 = as.integer(event == "1B"),
      h2 = as.integer(event == "2B"),
      h3 = as.integer(event == "3B"),
      hr = as.integer(event == "HR"),
      bb = as.integer(event == "BB"),
      k  = as.integer(event == "K"),
      hbp= as.integer(event == "HBP"),
      pa = pa_flag,
      ab = ab_flag
    )

  # Per-day per-batter aggregates (no BsR here -- handled separately).
  # Also aggregate run-producing counting stats: RBI and batter-self R (HR scoring).
  daily_bat <- ev_runs |>
    group_by(season, batter_id, game_date) |>
    summarise(
      woba_num = sum(woba_num, na.rm = TRUE),
      woba_den = sum(woba_den, na.rm = TRUE),
      h1 = sum(h1), h2 = sum(h2), h3 = sum(h3), hr = sum(hr),
      bb = sum(bb), k = sum(k), hbp = sum(hbp),
      pa = sum(pa), ab = sum(ab),
      rbi    = sum(coalesce(rbi_play, 0L), na.rm = TRUE),
      r_self = sum(coalesce(r_self,   0L), na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(season, batter_id, game_date)

  # Per-day per-runner BsR (real baserunning, NOT batter power).
  # BsR run-value coefficients are standard linear-weights:
  #   SB +0.20, CS -0.40, XBT +0.25 per extra base, out_on_bases -0.50
  if (!is.null(runner_pbp) && nrow(runner_pbp) > 0) {
    daily_run <- runner_pbp |>
      group_by(season, runner_id, game_date) |>
      summarise(
        bsr_raw = sum(0.20 * sb - 0.40 * cs + 0.25 * xbt - 0.50 * out_on_bases,
                      na.rm = TRUE),
        r_run   = sum(coalesce(r, 0L), na.rm = TRUE),
        .groups = "drop"
      ) |>
      rename(batter_id = runner_id)   # join key = player_id
  } else {
    daily_run <- tibble(season = integer(), batter_id = character(),
                        game_date = as.Date(character()),
                        bsr_raw = numeric(), r_run = integer())
  }

  # Per-day per-batter WPA (leverage-aware win contribution).
  if (!is.null(wpa_daily) && nrow(wpa_daily) > 0) {
    daily_wpa <- wpa_daily |>
      group_by(season, batter_id, game_date) |>
      summarise(wpa_day = sum(wpa, na.rm = TRUE), .groups = "drop")
  } else {
    daily_wpa <- tibble(season = integer(), batter_id = character(),
                        game_date = as.Date(character()), wpa_day = numeric())
  }

  # Outer-join batting + running + WPA so any player with activity appears.
  daily <- daily_bat |>
    full_join(daily_run, by = c("season", "batter_id", "game_date")) |>
    full_join(daily_wpa, by = c("season", "batter_id", "game_date")) |>
    mutate(across(c(woba_num, woba_den, h1, h2, h3, hr, bb, k, hbp, pa, ab,
                    bsr_raw, rbi, r_self, r_run, wpa_day),
                  ~ coalesce(.x, 0))) |>
    mutate(r_total = r_self + r_run) |>           # total Runs scored that day
    arrange(season, batter_id, game_date)

  # Cumulative-by-player within season.
  cum <- daily |>
    group_by(season, batter_id) |>
    mutate(across(c(woba_num, woba_den, h1, h2, h3, hr, bb, k, hbp, pa, ab,
                    bsr_raw, rbi, r_total, wpa_day),
                  cumsum, .names = "std_{.col}")) |>
    ungroup()

  # Trailing-30 by player: rolling sum over the player's daily series.
  # cumsum-subtract approach: O(n) per group.
  win <- cfg$recency_window_days
  roll_partial <- function(x, n) {
    k <- length(x)
    if (k == 0) return(numeric(0))
    cs <- c(0, cumsum(x))                # length k+1; cs[i+1] = sum(x[1:i])
    i  <- seq_len(k)
    cs[i + 1] - cs[pmax(1L, i - n + 1L)]
  }
  trail <- daily |>
    group_by(season, batter_id) |>
    mutate(across(c(woba_num, woba_den, h1, h2, h3, hr, bb, k, hbp, pa, ab,
                    bsr_raw, rbi, r_total, wpa_day),
                  ~ roll_partial(.x, win),
                  .names = "r30_{.col}")) |>
    ungroup()

  # The "as-of" stat is the value through (game_date - 1). We achieve that by
  # left-joining the cumulative table onto an "as-of" date one day after.
  std <- cum |> mutate(asof_date = game_date + lubridate::days(1)) |>
    select(season, batter_id, asof_date, starts_with("std_"))

  r30 <- trail |> mutate(asof_date = game_date + lubridate::days(1)) |>
    select(season, batter_id, asof_date, starts_with("r30_"))

  asof <- full_join(std, r30, by = c("season", "batter_id", "asof_date"))

  # Compute the actual rate stats from the running totals.
  asof <- asof |>
    left_join(select(fg_guts, season = Season, wOBAScale, `R/PA`), by = "season") |>
    mutate(
      std_wOBA = std_woba_num / pmax(std_woba_den, 1),
      r30_wOBA = r30_woba_num / pmax(r30_woba_den, 1),

      std_ISO  = ((std_h2 + 2*std_h3 + 3*std_hr) / pmax(std_ab, 1)),
      r30_ISO  = ((r30_h2 + 2*r30_h3 + 3*r30_hr) / pmax(r30_ab, 1)),

      std_BB_K = (std_bb - std_k) / pmax(std_pa, 1),
      r30_BB_K = (r30_bb - r30_k) / pmax(r30_pa, 1),

      std_BsR  = std_bsr_raw,    # already a runs-above-average proxy in raw form
      r30_BsR  = r30_bsr_raw,

      # wRC+ approximation: wRAA per PA + league R/PA, all divided by league R/PA, x100.
      # League wOBA is the season mean of std_wOBA weighted by PA -- joined below.
      std_PA = std_pa, r30_PA = r30_pa
    )

  # League means per season for wRC+ centering.
  lg <- asof |>
    group_by(season) |>
    summarise(lg_wOBA = weighted.mean(std_wOBA, w = std_PA, na.rm = TRUE), .groups = "drop")
  asof <- asof |> left_join(lg, by = "season") |>
    mutate(
      std_wRC_plus = (((std_wOBA - lg_wOBA) / wOBAScale) + `R/PA`) / `R/PA` * 100,
      r30_wRC_plus = (((r30_wOBA - lg_wOBA) / wOBAScale) + `R/PA`) / `R/PA` * 100
    )

  # Blend std + r30 first, then apply Bayesian shrinkage.
  ws <- cfg$asof_blend$seasonal
  wr <- cfg$asof_blend$recent

  blended <- asof |>
    mutate(
      wOBA     = ws*std_wOBA     + wr*r30_wOBA,
      wRC_plus = ws*std_wRC_plus + wr*r30_wRC_plus,
      ISO      = ws*std_ISO      + wr*r30_ISO,
      BB_K     = ws*std_BB_K     + wr*r30_BB_K,
      BsR      = ws*std_BsR      + wr*r30_BsR,
      PA_std   = std_PA
    )

  # BAYESIAN SHRINKAGE: regress each rate stat toward the season league mean
  # weighted by sample size (PAs accumulated). Formula:
  #   shrunk = (pa * raw + k * prior) / (pa + k)
  # where k is the "shrinkage point" (PAs at which 50% prior, 50% observed).
  # k values from FanGraphs's research on rate-stat stabilization points:
  #   wOBA  ~ 300 PA
  #   ISO   ~ 150 PA
  #   BB-K  ~ 100 PA
  # BsR and wRC+ are already PA-weighted in computation; no shrinkage needed.
  k_woba <- 300; k_iso <- 150; k_bbk <- 100
  prior  <- blended |>
    group_by(season) |>
    summarise(prior_wOBA = weighted.mean(wOBA, w = PA_std, na.rm = TRUE),
              prior_ISO  = weighted.mean(ISO,  w = PA_std, na.rm = TRUE),
              prior_BB_K = weighted.mean(BB_K, w = PA_std, na.rm = TRUE),
              .groups = "drop")
  blended <- blended |>
    left_join(prior, by = "season") |>
    mutate(
      pa_eff   = pmax(PA_std, 1),
      wOBA     = (pa_eff * wOBA + k_woba * prior_wOBA) / (pa_eff + k_woba),
      ISO      = (pa_eff * ISO  + k_iso  * prior_ISO)  / (pa_eff + k_iso),
      BB_K     = (pa_eff * BB_K + k_bbk  * prior_BB_K) / (pa_eff + k_bbk)
    )

  # ADVANCED RUN-PRODUCING STATS:
  #   wRAA  = Weighted Runs Above Average = (wOBA - lg_wOBA) / wOBAScale * PA
  #   wRC   = Weighted Runs Created       = wRAA + (lg R/PA) * PA
  #   Off   = Total Offensive runs        = wRAA + BsR
  #   OPS+  = Era-normalized OPS          = 100 * (OBP/lgOBP + SLG/lgSLG - 1)
  #   GPA   = Gross Production Average    = (1.8 * OBP + SLG) / 4
  # OBP and SLG approximated from cumulative event counts (ignores SH which is rare).
  blended <- blended |>
    mutate(
      OBP = (std_h1 + std_h2 + std_h3 + std_hr + std_bb + std_hbp) / pmax(std_pa, 1),
      SLG = (std_h1 + 2*std_h2 + 3*std_h3 + 4*std_hr) / pmax(std_ab, 1),
      OPS = OBP + SLG
    )

  # Per-season league OBP and SLG for OPS+ normalization (PA-weighted).
  lg_rates <- blended |>
    group_by(season) |>
    summarise(lg_OBP = weighted.mean(OBP, w = PA_std, na.rm = TRUE),
              lg_SLG = weighted.mean(SLG, w = PA_std, na.rm = TRUE),
              .groups = "drop")

  blended <- blended |>
    left_join(lg_rates, by = "season") |>
    mutate(
      wRAA  = ((wOBA - lg_wOBA) / wOBAScale) * PA_std,
      wRC   = wRAA + (`R/PA` * PA_std),
      Off   = wRAA + BsR,
      `OPS+`= 100 * (OBP / pmax(lg_OBP, 0.01) + SLG / pmax(lg_SLG, 0.01) - 1),
      GPA   = (1.8 * OBP + SLG) / 4,
      WPA   = std_wpa_day                 # cumulative season-to-date WPA
    )

  blended |>
    select(season, batter_id, asof_date,
           # Rate stats (composite inputs):
           wOBA, wRC_plus, ISO, BB_K, BsR, PA_std,
           # Six advanced run-producing stats:
           wRAA, wRC, Off, `OPS+`, GPA, WPA)
}
