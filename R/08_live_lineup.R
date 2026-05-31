## 08_live_lineup.R
## Live current-season optimal lineup via the MLB Stats API (statsapi.mlb.com).
##
## WHY a separate path: Retrosheet event files for the in-progress season don't
## exist until ~November, so the historical engine can't see the current year.
## MLB's official Stats API is free, legal, and updates daily. We pull
## season-to-date box-score hitting stats, derive the same composite (wOBA,
## wRC+, ISO, BB%-K%), and build the optimal lineup with one player per position.
##
## LIMITATION (by design): box-score stats only -- no play-by-play. So the live
## lineup has NO park factors, platoon splits, BsR, or WPA. It's a rate-stat
## optimal lineup, refreshed on demand.

LIVE_POSITIONS <- c("C","1B","2B","3B","SS","LF","CF","RF","DH")

# Pull season-to-date hitting stats for all players for `season`.
fetch_live_hitting <- function(season, min_pa = 50) {
  raw <- tryCatch(
    baseballr::mlb_stats(stat_type = "season", stat_group = "hitting",
                         season = season, player_pool = "All", sport_id = 1),
    error = function(e) {
      message(glue::glue("mlb_stats failed: {conditionMessage(e)}"))
      NULL
    }
  )
  if (is.null(raw) || !nrow(raw)) return(tibble())
  df <- as_tibble(raw)
  names(df) <- tolower(names(df))

  pick <- function(cands) { hit <- intersect(cands, names(df)); if (length(hit)) hit[1] else NA }
  c_id  <- pick(c("player_id","playerid","id"))
  c_nm  <- pick(c("player_full_name","player_name","name_full","fullname"))
  c_pos <- pick(c("position_abbreviation","primary_position_abbreviation","position_name"))
  c_pa  <- pick(c("plate_appearances","pa"))
  c_ab  <- pick(c("at_bats","ab"))
  c_h   <- pick(c("hits","h"))
  c_2b  <- pick(c("doubles","x2b","doubles_ct"))
  c_3b  <- pick(c("triples","x3b"))
  c_hr  <- pick(c("home_runs","hr"))
  c_bb  <- pick(c("base_on_balls","bb","walks"))
  c_ibb <- pick(c("intentional_walks","ibb"))
  c_hbp <- pick(c("hit_by_pitch","hbp"))
  c_so  <- pick(c("strike_outs","so","strikeouts","k"))
  c_sf  <- pick(c("sac_flies","sf","sacrifice_flies"))
  c_avg <- pick(c("avg","batting_average"))
  c_slg <- pick(c("slg","slugging"))
  c_obp <- pick(c("obp","on_base_percentage"))

  numify <- function(col) if (is.na(col)) 0 else suppressWarnings(as.numeric(df[[col]]))

  out <- tibble(
    mlbam_id = if (!is.na(c_id)) as.character(df[[c_id]]) else NA_character_,
    player_name = if (!is.na(c_nm)) as.character(df[[c_nm]]) else NA_character_,
    pos_raw = if (!is.na(c_pos)) as.character(df[[c_pos]]) else NA_character_,
    PA = numify(c_pa), AB = numify(c_ab), H = numify(c_h),
    x2b = numify(c_2b), x3b = numify(c_3b), HR = numify(c_hr),
    BB = numify(c_bb), IBB = numify(c_ibb), HBP = numify(c_hbp),
    SO = numify(c_so), SF = numify(c_sf),
    AVG = numify(c_avg), SLG = numify(c_slg), OBP = numify(c_obp)
  ) |>
    filter(!is.na(mlbam_id), PA >= min_pa)

  out
}

# Map MLB positions to our canonical slots. Pitchers excluded.
map_live_pos <- function(p) {
  p <- toupper(as.character(p))
  dplyr::case_when(
    p %in% c("C") ~ "C",
    p %in% c("1B") ~ "1B",
    p %in% c("2B") ~ "2B",
    p %in% c("3B") ~ "3B",
    p %in% c("SS") ~ "SS",
    p %in% c("LF") ~ "LF",
    p %in% c("CF") ~ "CF",
    p %in% c("RF") ~ "RF",
    p %in% c("OF") ~ "CF",        # generic OF -> treat as CF-eligible
    p %in% c("DH") ~ "DH",
    TRUE ~ NA_character_
  )
}

# Compute the composite + advanced rates from box-score stats using fg_guts
# constants for the season (falls back to most recent available year).
score_live_hitting <- function(h, fg_guts, season) {
  guts <- fg_guts |> filter(Season == season)
  if (!nrow(guts)) guts <- fg_guts |> filter(Season == max(Season))  # latest available
  g <- guts[1, ]

  h <- h |>
    mutate(
      x1b = pmax(H - x2b - x3b - HR, 0),
      uBB = pmax(BB - IBB, 0),
      woba_den = pmax(AB + BB - IBB + SF + HBP, 1),
      wOBA = (g$wBB*uBB + g$wHBP*HBP + g$w1B*x1b + g$w2B*x2b + g$w3B*x3b + g$wHR*HR) / woba_den,
      ISO  = pmax(SLG - AVG, 0),
      BB_K = (BB - SO) / pmax(PA, 1)
    )

  lg_wOBA <- weighted.mean(h$wOBA, w = h$PA, na.rm = TRUE)
  h <- h |>
    mutate(
      wRC_plus = (((wOBA - lg_wOBA) / g$wOBAScale) + g$`R/PA`) / g$`R/PA` * 100,
      wRAA = ((wOBA - lg_wOBA) / g$wOBAScale) * PA
    )

  # PA-weighted z-scores -> composite (same weights as historical engine, minus
  # BsR which we can't compute from box scores; reweight the remaining four).
  wt_z2 <- function(x, w) {
    ok <- !is.na(x) & w > 0
    if (sum(ok) < 2) return(rep(0, length(x)))
    mu <- weighted.mean(x[ok], w[ok]); s <- sqrt(sum(w[ok]*(x[ok]-mu)^2)/sum(w[ok]))
    if (!is.finite(s) || s == 0) return(rep(0, length(x)))
    (x - mu) / s
  }
  h |>
    mutate(
      z_wOBA = wt_z2(wOBA, PA), z_wRC = wt_z2(wRC_plus, PA),
      z_ISO = wt_z2(ISO, PA), z_BBK = wt_z2(BB_K, PA),
      composite = 0.37*z_wOBA + 0.31*z_wRC + 0.18*z_ISO + 0.14*z_BBK
    )
}

# Build the optimal live lineup: one player per position, Hungarian assignment.
build_live_lineup <- function(cfg, season = NULL, min_pa = 50) {
  if (is.null(season)) season <- as.integer(format(Sys.Date(), "%Y"))
  fg_guts <- fetch_fg_guts(cfg)

  h <- fetch_live_hitting(season, min_pa = min_pa)
  if (!nrow(h)) {
    warning(glue::glue("No live hitting data for {season}."))
    return(NULL)
  }
  h <- h |> mutate(pos = map_live_pos(pos_raw)) |> filter(!is.na(pos))
  scored <- score_live_hitting(h, fg_guts, season)

  # Eligibility: a player can fill his primary position, and anyone can DH.
  elig <- bind_rows(
    scored |> transmute(mlbam_id, player_name, composite, wOBA, wRC_plus, ISO, BB_K, wRAA, pos),
    scored |> transmute(mlbam_id, player_name, composite, wOBA, wRC_plus, ISO, BB_K, wRAA, pos = "DH")
  ) |> distinct()

  players <- elig |> distinct(mlbam_id, player_name, composite)
  n <- nrow(players); m <- length(LIVE_POSITIONS)
  if (n < m) { warning("Too few eligible players."); return(NULL) }

  score_mat <- matrix(-1e9, nrow = n, ncol = m,
                      dimnames = list(players$mlbam_id, LIVE_POSITIONS))
  for (i in seq_len(nrow(elig))) {
    r <- match(elig$mlbam_id[i], rownames(score_mat))
    cc <- match(elig$pos[i], colnames(score_mat))
    if (!is.na(r) && !is.na(cc)) score_mat[r, cc] <- max(score_mat[r, cc], elig$composite[i])
  }
  k <- max(n, m); pad <- matrix(-1e9, k, k)
  pad[seq_len(n), seq_len(m)] <- score_mat
  pad[!is.finite(pad)] <- -1e9
  sol <- clue::solve_LSAP(pad - min(pad), maximum = TRUE)
  picks <- tibble(row = seq_along(sol), col = as.integer(sol)) |>
    filter(row <= n, col <= m) |>
    transmute(mlbam_id = rownames(score_mat)[row],
              position = factor(colnames(score_mat)[col], levels = LIVE_POSITIONS))

  lineup <- picks |>
    left_join(distinct(scored, mlbam_id, player_name, composite,
                       wOBA, wRC_plus, ISO, BB_K, wRAA, PA),
              by = "mlbam_id") |>
    arrange(position) |>
    mutate(season = season, refreshed_at = as.character(Sys.time()))

  # Cache to disk.
  out_path <- file.path(cfg$paths$out_dir, glue::glue("live_{season}_lineup.csv"))
  readr::write_csv(lineup, out_path)
  lineup
}
