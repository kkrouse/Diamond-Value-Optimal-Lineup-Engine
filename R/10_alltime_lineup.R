## 10_alltime_lineup.R
## The all-time optimal lineup: the single best player at each position across
## the entire 1976-2025 span, each represented by his PEAK season.
##
## Method (consistent with the daily engine):
##   1. Read every monthly lineup CSV (these already hold season-representative,
##      park-adjusted, era-normalized stats per player per date).
##   2. Collapse to one row per (player, season): the season-end snapshot
##      (latest as-of date that year) = his most complete rating for that year.
##   3. For each player, keep his PEAK season (highest composite). This is the
##      "career-best" version of the player.
##   4. Position eligibility: a player can fill a position if his peak-season
##      lineup appearance was at that position. (Anyone can also DH.)
##   5. Hungarian assignment (clue::solve_LSAP) picks one player per position to
##      maximize total composite -- the same optimal solver the daily engine uses.
##
## Output: out/alltime_lineup.csv  (one row per position, in batting order)
##
## Run:  Rscript R/10_alltime_lineup.R      (after main.R has populated out/lineups)

suppressMessages({
  library(dplyr); library(readr); library(purrr); library(lubridate)
  library(clue); library(stringr)
})
source("R/09_batting_order.R")

ALLTIME_POSITIONS <- c("C","1B","2B","3B","SS","LF","CF","RF","DH")

build_alltime_lineup <- function(lineups_dir = "out/lineups",
                                 out_path = "out/alltime_lineup.csv") {
  files <- list.files(lineups_dir, pattern = "^lineups_\\d{4}-\\d{2}\\.csv$",
                      full.names = TRUE)
  if (!length(files)) stop("No lineup CSVs found. Run main.R first.")

  all <- map_dfr(files, ~ suppressWarnings(read_csv(.x, show_col_types = FALSE))) |>
    mutate(asof_date = as.Date(asof_date), season = year(asof_date))

  # ROBUST PEAK (avoids one-day small-sample flukes):
  #   - For each (player, season, position), take that season's MEAN composite
  #     and count how many days the player was in an optimal lineup that year.
  #   - Require a sustained presence: >= MIN_DAYS days in optimal lineups that
  #     season. A one-day fluke (e.g. a .500 BABIP afternoon) can't qualify.
  #   - A player's career value = his best qualifying season's mean composite.
  #   - His position = the position he most often occupied in that peak season.
  MIN_DAYS <- 40   # ~quarter-season of being the best at the spot

  season_stats <- all |>
    group_by(player_name, season) |>
    summarise(days = n_distinct(asof_date),
              comp = mean(composite, na.rm = TRUE),
              wOBA = mean(wOBA, na.rm = TRUE),
              wRC_plus = mean(wRC_plus, na.rm = TRUE),
              ISO = mean(ISO, na.rm = TRUE),
              # position most occupied that season
              position = names(which.max(table(as.character(position)))),
              bats = dplyr::first(bats),
              .groups = "drop") |>
    filter(days >= MIN_DAYS)

  if (!nrow(season_stats))
    stop("No player-seasons clear the MIN_DAYS threshold; lower it.")

  peak <- season_stats |>
    group_by(player_name) |>
    slice_max(comp, n = 1, with_ties = FALSE) |>
    ungroup() |>
    transmute(player_name, peak_season = season, position,
              composite = comp, wOBA, wRC_plus, ISO, bats)

  # Eligibility: peak position, plus everyone eligible at DH.
  elig <- bind_rows(
    peak,
    peak |> mutate(position = "DH")
  ) |> distinct(player_name, position, .keep_all = TRUE)

  players <- peak |> distinct(player_name, composite)
  n <- nrow(players); m <- length(ALLTIME_POSITIONS)
  if (n < m) stop("Not enough distinct players to fill 9 positions.")

  # Build [player x position] score matrix; -Inf where ineligible.
  score_mat <- matrix(-1e9, nrow = n, ncol = m,
                      dimnames = list(players$player_name, ALLTIME_POSITIONS))
  for (i in seq_len(nrow(elig))) {
    r <- match(elig$player_name[i], rownames(score_mat))
    c <- match(elig$position[i],   colnames(score_mat))
    if (!is.na(r) && !is.na(c)) score_mat[r, c] <- max(score_mat[r, c], elig$composite[i])
  }

  # Square-pad and solve (Hungarian; requires non-negative -> shift).
  k <- max(n, m); pad <- matrix(-1e9, k, k)
  pad[seq_len(n), seq_len(m)] <- score_mat
  pad[!is.finite(pad)] <- -1e9
  sol <- clue::solve_LSAP(pad - min(pad), maximum = TRUE)

  picks <- tibble(row = seq_along(sol), col = as.integer(sol)) |>
    filter(row <= n, col <= m) |>
    transmute(player_name = rownames(score_mat)[row],
              position = factor(colnames(score_mat)[col], levels = ALLTIME_POSITIONS))

  lineup <- picks |>
    left_join(peak, by = "player_name") |>
    select(-position.y) |> rename(position = position.x) |>
    arrange(position)

  # Assign batting order with the same logic as the daily engine.
  lineup <- assign_batting_order(lineup) |>
    transmute(bat_order, position = as.character(position), player_name,
              peak_season, wOBA = round(wOBA, 3), wRC_plus = round(wRC_plus, 0),
              ISO = round(ISO, 3),
              composite = round(composite, 2))

  write_csv(lineup, out_path)
  message("All-time lineup written to ", out_path)
  lineup
}

# Run when sourced as a script.
if (sys.nframe() == 0 || identical(environment(), globalenv())) {
  lu <- build_alltime_lineup()
  print(as.data.frame(lu), row.names = FALSE)
}
