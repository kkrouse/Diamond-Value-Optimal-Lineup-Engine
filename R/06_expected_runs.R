## 06_expected_runs.R
## Estimate runs scored per game for a given 9-man lineup.
##
## Two estimators are provided:
##   1. Linear weights (fast, no simulation):
##         R/G = sum_i (PA_i * wRAA_i) + 9 * league R/PA * lineup_PA
##      This treats the lineup as 9 independent batters whose wRAA per PA
##      is the season-to-date wOBA-derived run value.
##
##   2. Monte Carlo (slower, more accurate):
##         9 batters cycle through a state-based simulator over N=10k games,
##         drawing outcomes from each batter's empirical event distribution.
##      This captures lineup-order effects (slugger-after-OBP synergy).
##
## The orchestrator runs #1 always and #2 optionally.

# Linear-weights estimator. Returns expected runs per game.
# Bug fix: lg_woba MUST come from the league context (fg_guts$wOBA), not from
# the lineup itself. The old code averaged the lineup's wOBA against itself,
# which made (wOBA - lg_woba) sum to zero and the formula collapse to a
# constant equal to league R/PA * pa_per_game.
expected_runs_lw <- function(lineup, fg_guts, season) {
  guts <- fg_guts |> filter(Season == season)
  if (!nrow(guts)) return(NA_real_)
  rp      <- guts$`R/PA`
  scale   <- guts$wOBAScale
  lg_woba <- guts$wOBA          # the actual league wOBA for that season
  # wRAA per PA per batter = (wOBA - lgwOBA) / wOBAScale
  wraa_per_pa <- (lineup$wOBA - lg_woba) / scale
  # Assume ~38 PA / game across 9 batters in a modern game.
  pa_per_game <- 38
  pa_share <- pa_per_game / nrow(lineup)
  sum(wraa_per_pa * pa_share) + pa_per_game * rp
}

# Monte Carlo lineup simulator. State: (outs, runners_on_base) -> events draw.
# Each batter has a multinomial event probability fit from his as-of stats.
# Returns mean and SD of runs per game.
expected_runs_mc <- function(lineup, fg_guts, season,
                             n_games = 5000, innings = 9) {
  # Build per-batter event probabilities from his rate stats.
  # Rough decomposition: from wOBA, ISO, BB_K we derive (1B, 2B, 3B, HR, BB, K, OUT).
  probs <- lineup |>
    rowwise() |>
    mutate(pb = list(event_probs_from_rates(wOBA, ISO, BB_K))) |>
    pull(pb)

  scores <- numeric(n_games)
  order <- seq_len(nrow(lineup))
  for (g in seq_len(n_games)) {
    runs <- 0; idx <- 1
    for (inn in seq_len(innings)) {
      outs <- 0; bases <- c(0,0,0)  # 1B,2B,3B occupancy
      while (outs < 3) {
        p <- probs[[order[idx]]]
        ev <- sample(names(p), 1, prob = p)
        res <- advance_state(bases, outs, ev)
        bases <- res$bases; outs <- res$outs; runs <- runs + res$runs
        idx <- if (idx == nrow(lineup)) 1 else idx + 1
      }
    }
    scores[g] <- runs
  }
  list(mean = mean(scores), sd = sd(scores))
}

event_probs_from_rates <- function(wOBA, ISO, BB_K) {
  # Heuristic decomposition. Tuned so totals sum to 1 and rates are plausible.
  bb_rate <- pmax(0.04, pmin(0.20, 0.08 + BB_K/2))
  k_rate  <- pmax(0.10, pmin(0.40, 0.22 - BB_K/2))
  # Hit rate driven by wOBA above league baseline 0.320.
  hit_rate <- pmax(0.18, pmin(0.36, 0.24 + (wOBA - 0.320) * 1.4))
  # Of hits, split by ISO.
  hr_share <- pmax(0.05, pmin(0.30, 0.10 + ISO * 0.8))
  xb_share <- pmax(0.18, pmin(0.40, 0.20 + ISO * 0.5))  # 2B+3B share of hits
  ones_share <- 1 - hr_share - xb_share

  hr <- hit_rate * hr_share
  d2 <- hit_rate * xb_share * 0.85
  d3 <- hit_rate * xb_share * 0.15
  s1 <- hit_rate * ones_share
  out_rate <- pmax(0.01, 1 - (bb_rate + k_rate + s1 + d2 + d3 + hr))
  p <- c(BB = bb_rate, K = k_rate, "1B" = s1, "2B" = d2, "3B" = d3, HR = hr, OUT = out_rate)
  p / sum(p)
}

# Advance baserunners on an event. Simplified canonical advancement.
advance_state <- function(bases, outs, ev) {
  runs <- 0
  if (ev == "BB") {
    if (bases[1] == 1) {
      if (bases[2] == 1) {
        if (bases[3] == 1) runs <- runs + 1
        bases[3] <- 1
      }
      bases[2] <- 1
    }
    bases[1] <- 1
  } else if (ev == "1B") {
    if (bases[3] == 1) { runs <- runs + 1; bases[3] <- 0 }
    if (bases[2] == 1) { bases[3] <- 1; bases[2] <- 0 }
    if (bases[1] == 1) { bases[2] <- 1; bases[1] <- 0 }
    bases[1] <- 1
  } else if (ev == "2B") {
    if (bases[3] == 1) { runs <- runs + 1; bases[3] <- 0 }
    if (bases[2] == 1) { runs <- runs + 1; bases[2] <- 0 }
    if (bases[1] == 1) { bases[3] <- 1; bases[1] <- 0 }
    bases[2] <- 1
  } else if (ev == "3B") {
    runs <- runs + sum(bases); bases <- c(0,0,0); bases[3] <- 1
  } else if (ev == "HR") {
    runs <- runs + sum(bases) + 1; bases <- c(0,0,0)
  } else { # K or OUT
    outs <- outs + 1
  }
  list(bases = bases, outs = outs, runs = runs)
}
