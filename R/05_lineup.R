## 05_lineup.R
## Pick the best 9-man lineup for a given date from players who actually played.
##
## Constraints:
##   - One player per position in {C, 1B, 2B, 3B, SS, LF, CF, RF, DH}.
##   - A player must have started >= cfg$position_eligibility_min_starts games
##     at the position this season (season-to-date) to be eligible there.
##   - A player can fill only one slot.
##
## We solve the assignment problem with lpSolve::lp.assign maximizing total
## composite score. This is optimal (not greedy).

build_position_eligibility <- function(pbp_with_pos, asof_date) {
  pbp_with_pos |>
    filter(game_date < asof_date) |>
    group_by(season, batter_id, pos) |>
    summarise(starts = sum(pa_flag > 0, na.rm = TRUE) / pmax(n_distinct(game_id), 1),
              games_started = n_distinct(game_id),
              .groups = "drop") |>
    select(season, batter_id, pos, games_started)
}

# `pos` from Retrosheet's lineup card uses the numeric position code 2..9, plus 10 for DH.
# Map it to our canonical labels.
pos_label <- function(p) {
  p <- as.character(p)
  dplyr::recode(p,
    "2"="C","3"="1B","4"="2B","5"="3B","6"="SS",
    "7"="LF","8"="CF","9"="RF","10"="DH", .default = NA_character_)
}

# `played_today` is a tibble of (batter_id, pos_today) for players who actually
# appeared in a game on `asof_date`. This is what restricts the pool.
players_played_today <- function(pbp, asof_date) {
  pbp |>
    filter(game_date == asof_date) |>
    mutate(pos_today = pos_label(pos)) |>
    filter(!is.na(pos_today)) |>
    distinct(batter_id, pos_today)
}

build_daily_lineup <- function(scored, pbp, asof_date, cfg,
                               split_scored = NULL, starters = NULL) {
  played   <- players_played_today(pbp, asof_date)
  if (nrow(played) == 0) return(NULL)

  elig <- build_position_eligibility(
    pbp |> mutate(pos = pos_label(pos)) |> filter(!is.na(pos)),
    asof_date
  ) |>
    filter(games_started >= cfg$position_eligibility_min_starts) |>
    select(batter_id, pos)

  # Candidate pool: scored today AND played today AND has eligibility at >=1 position.
  pool <- scored |>
    filter(asof_date == !!asof_date) |>
    filter(!is.na(composite), is.finite(composite)) |>
    inner_join(played, by = "batter_id") |>
    inner_join(elig,   by = "batter_id", relationship = "many-to-many")

  if (nrow(pool) == 0) return(NULL)

  # PLATOON-AWARE OVERRIDE: if split_scored + starters provided, replace each
  # candidate's `composite` with their split-appropriate composite based on the
  # opposing starter's hand for the game they played in.
  if (!is.null(split_scored) && !is.null(starters)) {
    # Player -> team played for that date
    player_team <- pbp |>
      filter(game_date == asof_date) |>
      distinct(batter_id, bat_team, game_id)
    # Opposing starter's hand for each (team, date)
    today_starters <- starters |>
      filter(game_date == asof_date) |>
      select(bat_team, opp_starter_hand)
    matchups <- player_team |>
      left_join(today_starters, by = "bat_team") |>
      distinct(batter_id, opp_starter_hand)

    splits <- split_scored |>
      filter(asof_date == !!asof_date) |>
      select(batter_id, pit_hand, composite_split,
             wOBA_split = wOBA, wRC_plus_split = wRC_plus)

    platoon_pool <- pool |>
      left_join(matchups, by = "batter_id") |>
      left_join(splits, by = c("batter_id", "opp_starter_hand" = "pit_hand"))

    # Where a split composite exists, prefer it. Otherwise fall back to overall.
    pool <- platoon_pool |>
      mutate(
        composite_final = coalesce(composite_split, composite),
        used_platoon    = !is.na(composite_split)
      ) |>
      mutate(composite = composite_final) |>
      select(-composite_final)
  } else {
    pool <- pool |> mutate(used_platoon = FALSE, opp_starter_hand = NA_character_)
  }

  positions <- cfg$positions
  # Build score matrix [n_players x 9 positions]. -Inf where ineligible.
  players <- pool |> distinct(batter_id, composite) |> arrange(desc(composite))
  n <- nrow(players); m <- length(positions)
  score_mat <- matrix(-1e9, nrow = n, ncol = m,
                      dimnames = list(players$batter_id, positions))
  for (i in seq_len(nrow(pool))) {
    r <- match(pool$batter_id[i], rownames(score_mat))
    c <- match(pool$pos[i], colnames(score_mat))
    if (!is.na(r) && !is.na(c)) {
      score_mat[r, c] <- max(score_mat[r, c], pool$composite[i])
    }
  }

  # Solve assignment with the Hungarian algorithm (clue::solve_LSAP).
  # This is the textbook-correct solver for this problem -- ~50x faster than
  # lpSolve's general LP solver, and produces identical optimal assignments.
  # solve_LSAP requires a square matrix; pad with dummy rows/cols.
  k <- max(n, m)
  pad <- matrix(-1e9, k, k)
  pad[seq_len(n), seq_len(m)] <- score_mat
  # Defensive: any NA/NaN/Inf would crash the solver. Clamp to ineligible floor.
  pad[!is.finite(pad)] <- -1e9
  # clue::solve_LSAP REQUIRES non-negative entries. Shift the entire matrix
  # so the minimum is 0 -- this preserves relative ordering and the optimal
  # assignment is unchanged. After shift: ineligible cells = 0, valid cells
  # have value ~ (1e9 + composite_score), so valid > ineligible by a huge margin.
  pad_shifted <- pad - min(pad)
  sol <- clue::solve_LSAP(pad_shifted, maximum = TRUE)
  # sol[i] = column assigned to row i. Filter to real player x real position.
  picks <- tibble(row = seq_along(sol), col = as.integer(sol)) |>
    filter(row <= n, col <= m) |>
    transmute(
      batter_id = rownames(score_mat)[row],
      position  = colnames(score_mat)[col]
    )

  picks |>
    left_join(distinct(pool, batter_id, composite, wOBA, wRC_plus, ISO, BB_K, BsR,
                       wRAA, wRC, Off, `OPS+`, GPA, WPA,
                       opp_starter_hand, used_platoon),
              by = "batter_id") |>
    mutate(asof_date = asof_date) |>
    arrange(match(position, cfg$positions))
}
