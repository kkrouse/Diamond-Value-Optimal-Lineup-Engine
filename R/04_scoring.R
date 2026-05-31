## 04_scoring.R
## Convert the 5 as-of stats into a single composite score per player per date.
##
## Method:
##   1. Filter to players who meet the minimum PA threshold for the asof_date.
##   2. Within each season-year, z-score each stat across the eligible player pool
##      using PA-weighted mean and SD (so part-time players don't blow up scale).
##   3. Linearly combine via cfg$stat_weights.
##
## The output is a single composite score in z-units. It is comparable across
## seasons because the centering happens within season.

compute_composite_score <- function(asof_stats, cfg) {
  w <- cfg$stat_weights
  mp <- cfg$min_pa

  scored <- asof_stats |>
    mutate(
      min_pa = if_else(asof_date < lubridate::ymd(paste0(season, "-05-15")),
                      mp$before_may15, mp$after_may15)
    ) |>
    filter(PA_std >= min_pa)

  # PA-weighted standardization per season.
  z <- scored |>
    group_by(season) |>
    mutate(
      z_wOBA     = wt_z(wOBA,     PA_std),
      z_wRC_plus = wt_z(wRC_plus, PA_std),
      z_ISO      = wt_z(ISO,      PA_std),
      z_BB_K     = wt_z(BB_K,     PA_std),
      z_BsR      = wt_z(BsR,      PA_std)
    ) |>
    ungroup() |>
    mutate(
      composite = w$wOBA     * z_wOBA     +
                  w$wRC_plus * z_wRC_plus +
                  w$ISO      * z_ISO      +
                  w$BB_K     * z_BB_K     +
                  w$BsR      * z_BsR
    )

  z
}

# PA-weighted z-score: (x - weighted_mean) / weighted_sd.
wt_z <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) < 2) return(rep(NA_real_, length(x)))
  mu <- weighted.mean(x[ok], w[ok])
  v  <- sum(w[ok] * (x[ok] - mu)^2) / sum(w[ok])
  s  <- sqrt(v)
  if (!is.finite(s) || s == 0) return(rep(0, length(x)))
  (x - mu) / s
}
