## 09_batting_order.R
## Assign the 9 chosen players to batting-order slots 1-9.
##
## Approach: same assignment-problem solver used for fielding positions. Each
## batting slot has a "profile" -- how much it values on-base ability, power,
## and overall hitting -- following mainstream sabermetric lineup theory
## (The Book / Tango): get your best on-base guys at the top, power in the
## middle (3-4-5), descending overall talent after.
##
## Player traits (z-scored within the 9-man lineup):
##   onbase  -- proxy from wOBA + BB_K (reaching base / not making outs)
##   power   -- ISO
##   overall -- the composite score
##
## fit(player, slot) = sum(slot_profile * player_z_traits). Hungarian solve
## maximizes total fit -> the optimal batting order.

# Slot profiles: weights on (onbase, power, overall). Rows = slots 1..9.
#
# DESIGN (per Tango's "The Book"): overall talent is the PRIMARY driver and
# DESCENDS slot 1 -> 9, so your best hitters fill the highest-PA slots and never
# fall to the bottom. On-base and power are SECONDARY tilts: OBP up top (1-2),
# power in the heart (3-4-5). The "overall" weights below descend monotonically
# (with 2 and 4 emphasized, the modern best-hitter slots) which guarantees an
# elite all-around bat lands in the top third regardless of its OBP/power mix.
BATTING_SLOT_PROFILES <- rbind(
  c(0.30, 0.05, 0.65),  # 1 leadoff: top-tier hitter, on-base tilt
  c(0.25, 0.10, 0.65),  # 2: BEST overall hitter (modern 2-hole), slight OBP
  c(0.15, 0.20, 0.62),  # 3: elite all-around
  c(0.08, 0.32, 0.60),  # 4 cleanup: elite + most power
  c(0.10, 0.28, 0.55),  # 5: strong + secondary power
  c(0.18, 0.20, 0.48),  # 6
  c(0.22, 0.16, 0.40),  # 7
  c(0.26, 0.14, 0.34),  # 8
  c(0.30, 0.16, 0.32)   # 9: "second leadoff" tilt
)

# z-score helper (population sd; safe on tiny n).
.z9 <- function(x) {
  if (all(is.na(x))) return(rep(0, length(x)))
  m <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE)
  if (!is.finite(s) || s == 0) return(rep(0, length(x)))
  z <- (x - m) / s; z[is.na(z)] <- 0; z
}

# lineup_df: one row per chosen player. Needs columns:
#   wOBA, ISO, composite, and (BB_K optional). Returns the same df with a new
#   integer column `bat_order` (1-9) added, sorted by bat_order.
assign_batting_order <- function(lineup_df) {
  n <- nrow(lineup_df)
  if (n == 0) return(lineup_df)
  if (n != 9) {
    # Fallback: if not exactly 9 (e.g. NL no-DH day), order by composite.
    return(lineup_df |> dplyr::arrange(dplyr::desc(composite)) |>
             dplyr::mutate(bat_order = dplyr::row_number()))
  }

  bbk <- if ("BB_K" %in% names(lineup_df)) lineup_df$BB_K else rep(0, n)
  traits <- cbind(
    onbase  = .z9(lineup_df$wOBA) * 0.7 + .z9(bbk) * 0.3,
    power   = .z9(lineup_df$ISO),
    overall = .z9(lineup_df$composite)
  )

  # fit matrix [players x slots]
  fit <- traits %*% t(BATTING_SLOT_PROFILES)   # n x 9
  fit[!is.finite(fit)] <- -1e9

  if (requireNamespace("clue", quietly = TRUE)) {
    sol <- clue::solve_LSAP(fit - min(fit), maximum = TRUE)
    slot_of_player <- as.integer(sol)           # slot assigned to each player
  } else {
    # Greedy fallback if clue unavailable.
    slot_of_player <- integer(n); taken <- logical(9)
    for (i in order(-apply(fit, 1, max))) {
      cand <- which(!taken); s <- cand[which.max(fit[i, cand])]
      slot_of_player[i] <- s; taken[s] <- TRUE
    }
  }

  lineup_df |>
    dplyr::mutate(bat_order = slot_of_player) |>
    dplyr::arrange(bat_order)
}
