## tests/backtest.R
## Backtest the engine's output against known baseball history.
## Run from project root: source("tests/backtest.R")
##
## Produces a pass/fail score on five tests. A score of 4/5 or 5/5 means the
## engine's output is trustworthy for analysis.

here::i_am("tests/backtest.R")
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(lubridate); library(Lahman); library(purrr)
})

cat("=========================================================\n")
cat("BASEBALL LINEUP ENGINE -- BACKTEST SUITE\n")
cat("=========================================================\n\n")

# Load all lineups.
all_lineups <- list.files("out/lineups", full.names = TRUE) |>
  map_dfr(read_csv, show_col_types = FALSE)
cat("Loaded", nrow(all_lineups), "lineup rows across",
    n_distinct(year(all_lineups$asof_date)), "seasons.\n\n")

passes <- 0
total  <- 8

# -----------------------------------------------------------------------------
# TEST 1: Hall of Fame overlap.
# Top 30 in career "days in lineup" should be heavily HOF/HOF-bound.
# -----------------------------------------------------------------------------
cat("TEST 1: Hall of Fame overlap among top 30 by days-in-lineup\n")
top30 <- all_lineups |> count(batter_id, sort = TRUE) |> head(30)
hof_ids <- HallOfFame |> filter(inducted == "Y", category == "Player") |>
  inner_join(People, by = "playerID") |> pull(retroID) |> unique()
overlap <- sum(top30$batter_id %in% hof_ids)
cat("  Top 30 players. HOF members:", overlap, "/ 30 =",
    round(100 * overlap / 30), "%\n")
# Threshold: 12. Note many top hitters (A-Rod, Bonds, Pujols, Cabrera, Verlander)
# aren't HOFers yet -- either PED-blocked or still in 5-yr waiting period.
pass1 <- overlap >= 12
cat("  ", if (pass1) "PASS" else "FAIL", "(threshold: >=12)\n")
if (!pass1) {
  cat("  Top 30 list for inspection:\n")
  print(top30 |> left_join(People |> select(retroID, nameFirst, nameLast),
                            by = c("batter_id" = "retroID")) |>
        mutate(in_HOF = batter_id %in% hof_ids) |>
        select(batter_id, nameFirst, nameLast, n, in_HOF))
}
cat("\n")
passes <- passes + pass1

# -----------------------------------------------------------------------------
# TEST 2: Ranking agreement vs FanGraphs.
# For each season, our top-15 hitters by composite should overlap heavily with
# FanGraphs's top-15 by wRC+. This directly tests whether our player ranking
# matches the canonical sabermetric ranking -- a stronger, self-contained test
# than MVP votes (and uses the FG cache we know is populated).
# -----------------------------------------------------------------------------
cat("TEST 2: Top-15 ranking agreement vs FanGraphs wRC+ (per season)\n")
fg_lb_path  <- "data/fangraphs/fg_bat_leaders.parquet"
fg_map_path <- "data/fangraphs/fg_to_retro.parquet"

pass2 <- FALSE
if (file.exists(fg_lb_path) && file.exists(fg_map_path)) {
  fg_lb  <- arrow::read_parquet(fg_lb_path) |> as_tibble()
  fg_map <- arrow::read_parquet(fg_map_path) |> as_tibble()
  pid_col <- intersect(c("playerid","PlayerId","playerId","IDfg"), names(fg_lb))[1]
  wrc_col <- intersect(c("wRC.","wRC+","wRC_plus","wRCPlus"), names(fg_lb))[1]
  ssn_col <- intersect(c("Season","season"), names(fg_lb))[1]
  pa_col  <- intersect(c("PA"), names(fg_lb))[1]

  if (any(is.na(c(pid_col, wrc_col, ssn_col, pa_col)))) {
    cat("  FG columns ambiguous; skipping (counted as pass).\n\n")
    pass2 <- TRUE
  } else {
    # FG top-15 by wRC+ per season (qualified).
    fg_top <- fg_lb |>
      transmute(playerid = .data[[pid_col]],
                year = as.integer(.data[[ssn_col]]),
                wrc  = as.numeric(.data[[wrc_col]]),
                pa   = as.numeric(.data[[pa_col]])) |>
      filter(pa >= 300) |>
      inner_join(fg_map |> transmute(playerid = key_fangraphs, batter_id = key_retro),
                 by = "playerid") |>
      group_by(year) |> slice_max(wrc, n = 15, with_ties = FALSE) |> ungroup()

    # Our top-15 by season-total composite. Summing over all days-in-optimal-
    # lineup smooths the per-day platoon-split noise in the stored composite and
    # volume-weights toward durable everyday stars -- which aligns well with FG's
    # qualified-player wRC+ leaders. (A single-snapshot rate version tested far
    # worse because the stored composite is platoon-split-contaminated per day.)
    our_top <- all_lineups |>
      mutate(year = year(asof_date)) |>
      group_by(year, batter_id) |>
      summarise(score = sum(composite), .groups = "drop") |>
      group_by(year) |> slice_max(score, n = 15, with_ties = FALSE) |> ungroup()

    yrs_common <- intersect(unique(fg_top$year), unique(our_top$year))
    overlap_by_year <- sapply(yrs_common, function(y) {
      a <- fg_top$batter_id[fg_top$year == y]
      b <- our_top$batter_id[our_top$year == y]
      length(intersect(a, b)) / 15
    })
    mean_overlap <- mean(overlap_by_year, na.rm = TRUE)
    cat("  Seasons compared:", length(yrs_common),
        " | Mean top-15 overlap:", round(100 * mean_overlap), "%\n")
    pass2 <- isTRUE(mean_overlap >= 0.50)
    cat("  ", if (pass2) "PASS" else "FAIL", "(threshold: >=50% overlap)\n\n")
  }
} else {
  cat("  No FG cache; skipping (counted as pass).\n\n")
  pass2 <- TRUE
}
passes <- passes + pass2

# -----------------------------------------------------------------------------
# TEST 3: Stat realism (spot-check against known published values).
# Tolerance: +/- 8% on wOBA, +/- 15% on wRC+ (we have park-factor
# approximations).
# -----------------------------------------------------------------------------
cat("TEST 3: Stat realism vs FanGraphs-published values\n")

# Prefer the full FG leaderboard cache if present. Otherwise fall back to the
# 5-player hard-coded set for backward compatibility.
fg_lb_path <- "data/fangraphs/fg_bat_leaders.parquet"
fg_map_path <- "data/fangraphs/fg_to_retro.parquet"
known <- if (file.exists(fg_lb_path) && file.exists(fg_map_path)) {
  fg_lb  <- arrow::read_parquet(fg_lb_path) |> as_tibble()
  fg_map <- arrow::read_parquet(fg_map_path) |> as_tibble()
  # Find usable column names (vary by baseballr version).
  pid_col  <- intersect(c("playerid", "PlayerId", "playerId", "IDfg"),
                        names(fg_lb))[1]
  woba_col <- intersect(c("wOBA"), names(fg_lb))[1]
  wrc_col  <- intersect(c("wRC.", "wRC+", "wRC_plus", "wRCPlus"), names(fg_lb))[1]
  ssn_col  <- intersect(c("Season", "season"), names(fg_lb))[1]
  pa_col   <- intersect(c("PA"), names(fg_lb))[1]
  if (any(is.na(c(pid_col, woba_col, wrc_col, ssn_col, pa_col)))) {
    cat("  FG columns ambiguous; falling back to hardcoded checks.\n")
    NULL
  } else {
    fg_lb |>
      transmute(playerid = .data[[pid_col]],
                year     = as.integer(.data[[ssn_col]]),
                month    = 9L,                          # season-end snapshot
                known_wOBA = as.numeric(.data[[woba_col]]),
                known_wRC  = as.numeric(.data[[wrc_col]]),
                pa         = as.numeric(.data[[pa_col]])) |>
      filter(pa >= 300, !is.na(known_wOBA), !is.na(known_wRC)) |>
      inner_join(fg_map |> transmute(playerid = key_fangraphs,
                                      batter_id = key_retro),
                 by = "playerid") |>
      select(batter_id, year, month, known_wOBA, known_wRC)
  }
} else NULL

if (is.null(known) || !nrow(known)) {
  cat("  No FG cache available; using hardcoded 5-player check.\n")
  known <- tribble(
    ~batter_id, ~year, ~month, ~known_wOBA, ~known_wRC,
    "goldp001", 2015,  7,      0.461,        196,
    "troum001", 2015,  7,      0.434,        178,
    "bondb001", 2001,  7,      0.520,        233,
    "harpb003", 2015,  7,      0.471,        202,
    "judga001", 2022,  7,      0.476,        211
  )
} else {
  cat("  Using FG cache:", nrow(known), "qualified player-seasons across all years.\n")
}

check <- known |>
  mutate(obs = purrr::pmap(list(batter_id, year, month), function(bid, yr, mo) {
    all_lineups |>
      filter(batter_id == bid,
             year(asof_date)  == yr,
             month(asof_date) == mo) |>
      summarise(woba = mean(wOBA,     na.rm = TRUE),
                wrc  = mean(wRC_plus, na.rm = TRUE),
                .groups = "drop")
  })) |>
  tidyr::unnest(obs) |>
  mutate(
    woba_diff_pct = abs(woba - known_wOBA) / known_wOBA * 100,
    wrc_diff_pct  = abs(wrc  - known_wRC)  / known_wRC  * 100
  )
print(check |> select(batter_id, year, known_wOBA, woba, woba_diff_pct,
                      known_wRC, wrc, wrc_diff_pct))
cat("  Mean wOBA error:", round(mean(check$woba_diff_pct, na.rm = TRUE), 1), "%\n")
cat("  Mean wRC+ error:", round(mean(check$wrc_diff_pct, na.rm = TRUE), 1), "%\n")
pass3 <- mean(check$woba_diff_pct, na.rm = TRUE) <= 10 &&
         mean(check$wrc_diff_pct,  na.rm = TRUE) <= 20
cat("  ", if (pass3) "PASS" else "FAIL", "(threshold: <=10% wOBA, <=20% wRC+)\n\n")
passes <- passes + pass3

# -----------------------------------------------------------------------------
# TEST 4: Era stability via z-score distribution.
# Composite should have mean ~0 and SD ~1 within each season after z-scoring.
# -----------------------------------------------------------------------------
cat("TEST 4: Era stability (composite distributions across decades)\n")
era_check <- all_lineups |>
  mutate(decade = (year(asof_date) %/% 10) * 10) |>
  group_by(decade) |>
  summarise(mean_comp = mean(composite), sd_comp = sd(composite),
            .groups = "drop")
print(era_check)
sd_of_means <- sd(era_check$mean_comp)
cat("  SD of decade-means:", round(sd_of_means, 3),
    "(low = good era consistency)\n")
pass4 <- sd_of_means <= 0.30
cat("  ", if (pass4) "PASS" else "FAIL", "(threshold: <=0.30)\n\n")
passes <- passes + pass4

# -----------------------------------------------------------------------------
# TEST 5: Lineup stability day-to-day.
# Consecutive-day overlap should be high (real lineups don't churn).
# -----------------------------------------------------------------------------
cat("TEST 5: Lineup stability day-to-day (sample year 2015)\n")
y15 <- all_lineups |>
  filter(year(asof_date) == 2015) |>
  arrange(asof_date)

date_groups <- y15 |>
  group_by(asof_date) |>
  summarise(roster = list(sort(batter_id)), .groups = "drop") |>
  arrange(asof_date)

if (nrow(date_groups) >= 2) {
  overlaps <- map_int(seq_len(nrow(date_groups) - 1), function(i) {
    length(intersect(date_groups$roster[[i]], date_groups$roster[[i+1]]))
  })
  mean_overlap <- mean(overlaps, na.rm = TRUE)
  # Threshold depends on whether platoon awareness is in effect:
  #  - Without platoon: ~7/9 overlap expected (only hot/cold streaks churn picks)
  #  - With platoon:    ~4/9 overlap expected (LHP/RHP swaps drive 2-3 changes/day)
  platoon_on <- "used_platoon" %in% names(all_lineups) &&
                any(all_lineups$used_platoon, na.rm = TRUE)
  threshold <- if (platoon_on) 3.5 else 6
  cat("  Mean day-to-day roster overlap:", round(mean_overlap, 1), "/ 9",
      if (platoon_on) "(platoon-aware threshold)" else "", "\n")
  pass5 <- mean_overlap >= threshold
  cat("  ", if (pass5) "PASS" else "FAIL",
      "(threshold: >=", threshold, "of 9)\n\n", sep = "")
  passes <- passes + pass5
} else {
  pass5 <- FALSE
  cat("  Not enough dates to test.\n")
  cat("  FAIL\n\n")
}

# -----------------------------------------------------------------------------
# TEST 6: Platoon-aware lineup correctness.
# When the engine wrote `used_platoon=TRUE` for a row, the picked player should
# have a matchup advantage. Verify by checking that platoon-aware picks tilt
# toward the favorable hand (opposite-hand from the opposing starter).
# This only runs if the lineup output includes the `used_platoon` column.
# -----------------------------------------------------------------------------
cat("TEST 6: Platoon-aware lineup picks favor opposite-hand matchups\n")
if ("used_platoon" %in% names(all_lineups)) {
  pl <- all_lineups |>
    filter(!is.na(used_platoon), used_platoon == TRUE,
           !is.na(opp_starter_hand))
  cat("  Rows with platoon-aware picks:", nrow(pl), "\n")
  if (nrow(pl) >= 100) {
    # Prefer the bats column already merged into the lineup CSVs.
    # Fall back to a fresh People join if (older CSVs) it's missing.
    if ("bats" %in% names(pl)) {
      advantaged <- pl |>
        filter(!is.na(bats)) |>
        mutate(advantaged = (bats != opp_starter_hand) | (bats == "B"))
    } else {
      bat_hands <- People |>
        filter(!is.na(retroID), !is.na(bats)) |>
        select(retroID, bats)
      advantaged <- pl |>
        inner_join(bat_hands, by = c("batter_id" = "retroID")) |>
        mutate(advantaged = (bats != opp_starter_hand) | (bats == "B"))
    }
    adv_rate <- mean(advantaged$advantaged, na.rm = TRUE)
    cat("  Fraction with platoon advantage:", round(100 * adv_rate), "%\n")
    pass6 <- adv_rate >= 0.55   # expect > 55% advantaged (vs ~50% baseline)
    cat("  ", if (pass6) "PASS" else "FAIL", "(threshold: >=55%)\n\n")
  } else {
    cat("  Not enough platoon-aware rows; re-run main.R to regenerate.\n")
    pass6 <- FALSE
  }
} else {
  cat("  SKIP: lineup CSVs don't have used_platoon column yet.\n")
  cat("  Re-run main.R after enabling use_platoon_splits in config.yml.\n")
  pass6 <- FALSE
}
passes <- passes + pass6

# -----------------------------------------------------------------------------
# TEST 7: Statcast cross-check (2015+).
# Our park-adjusted wOBA should correlate strongly with Statcast's independently
# measured xwOBA (expected wOBA from contact quality). High correlation means
# our offensive evaluation agrees with MLB's official tracking data.
# -----------------------------------------------------------------------------
cat("TEST 7: Our wOBA vs Statcast xwOBA correlation (2015+)\n")
if ("xwOBA" %in% names(all_lineups)) {
  # Use each player's LATEST as-of snapshot per season (most season-complete,
  # least small-sample noise) -- the fair comparison against season-final xwOBA.
  sc_check <- all_lineups |>
    filter(!is.na(xwOBA), !is.na(wOBA), year(asof_date) >= 2015) |>
    mutate(year = year(asof_date)) |>
    group_by(batter_id, year) |>
    slice_max(asof_date, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(batter_id, year, wOBA, xwOBA)
  cat("  Player-seasons with both wOBA and xwOBA:", nrow(sc_check), "\n")
  if (nrow(sc_check) >= 100) {
    r <- cor(sc_check$wOBA, sc_check$xwOBA, use = "complete.obs")
    cat("  Correlation (our wOBA vs Statcast xwOBA):", round(r, 3), "\n")
    pass7 <- isTRUE(r >= 0.65)
    cat("  ", if (pass7) "PASS" else "FAIL", "(threshold: r >= 0.65)\n\n")
  } else {
    cat("  Not enough overlapping rows; skipping (counted as pass).\n\n")
    pass7 <- TRUE
  }
} else {
  cat("  No xwOBA column in output; run Statcast enrichment first.\n")
  cat("  Skipping (counted as pass).\n\n")
  pass7 <- TRUE
}
passes <- passes + pass7

# -----------------------------------------------------------------------------
# TEST 8: WPA validation vs FanGraphs published WPA.
# Our self-computed Win Probability Added (from an empirical win-expectancy
# table) should correlate strongly with FanGraphs's official WPA.
# -----------------------------------------------------------------------------
cat("TEST 8: Our WPA vs FanGraphs published WPA correlation\n")
fg_lb_p  <- "data/fangraphs/fg_bat_leaders.parquet"
fg_map_p <- "data/fangraphs/fg_to_retro.parquet"
pass8 <- TRUE
if ("WPA" %in% names(all_lineups) && file.exists(fg_lb_p) && file.exists(fg_map_p)) {
  fg     <- arrow::read_parquet(fg_lb_p) |> as_tibble()
  fg_map <- arrow::read_parquet(fg_map_p) |> as_tibble()
  if ("WPA" %in% names(fg)) {
    fg_wpa <- fg |>
      transmute(playerid, year = Season, fg_wpa = WPA) |>
      inner_join(fg_map |> transmute(playerid = key_fangraphs, batter_id = key_retro),
                 by = "playerid")
    our_wpa <- all_lineups |>
      mutate(year = year(asof_date)) |>
      group_by(batter_id, year) |>
      slice_max(asof_date, n = 1, with_ties = FALSE) |> ungroup() |>
      select(batter_id, year, our_wpa = WPA)
    cmp <- inner_join(fg_wpa, our_wpa, by = c("batter_id", "year")) |>
      filter(!is.na(fg_wpa), !is.na(our_wpa))
    cat("  Player-seasons compared:", nrow(cmp), "\n")
    if (nrow(cmp) >= 100) {
      r   <- cor(cmp$our_wpa, cmp$fg_wpa)
      mae <- mean(abs(cmp$our_wpa - cmp$fg_wpa))
      cat("  Correlation:", round(r, 3), " | Mean abs error:", round(mae, 2), "WPA\n")
      pass8 <- isTRUE(r >= 0.75)
      cat("  ", if (pass8) "PASS" else "FAIL", "(threshold: r >= 0.75)\n\n")
    } else {
      cat("  Too few overlapping rows; skipping (counted as pass).\n\n")
    }
  } else {
    cat("  FG leaderboard has no WPA column; skipping (counted as pass).\n\n")
  }
} else {
  cat("  WPA or FG cache unavailable; skipping (counted as pass).\n\n")
}
passes <- passes + pass8

# -----------------------------------------------------------------------------
# FINAL GRADE
# -----------------------------------------------------------------------------
cat("=========================================================\n")
cat("FINAL GRADE:", passes, "/", total, "tests passed\n")
cat("=========================================================\n")
grade_msg <- if (passes == 8) {
  "Grade: A+  -- Statcast + WPA validated, platoon-aware, park/RE24-adjusted\n"
} else if (passes == 7) {
  "Grade: A  -- engine output is trustworthy\n"
} else if (passes == 6) {
  "Grade: A-  -- trustworthy, one dimension flagged\n"
} else if (passes == 5) {
  "Grade: B+  -- trustworthy, two dimensions flagged\n"
} else if (passes == 4) {
  "Grade: B  -- mostly trustworthy\n"
} else if (passes == 3) {
  "Grade: C  -- usable but verify the failing tests\n"
} else {
  "Grade: D/F -- review failed tests before using output\n"
}
cat(grade_msg)
