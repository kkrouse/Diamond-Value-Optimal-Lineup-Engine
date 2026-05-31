## 02_parse_pbp.R
## Normalize Retrosheet events into a single batter-event tibble per row.
##
## Output columns (the canonical schema other modules consume):
##   game_date   Date
##   game_id     chr     Retrosheet game id (e.g. "ATL198704060")
##   season      int
##   batter_id   chr     Retrosheet player id
##   bat_team    chr
##   pos         chr     position played that game (lineup card)
##   pa_flag     int     1 if event is a PA, else 0
##   ab_flag     int     1 if event is an AB, else 0
##   event       chr     one of: 1B, 2B, 3B, HR, BB, IBB, HBP, K, SF, GIDP, OUT, ROE, SH, OTHER
##   bases_adv   int     bases gained by runners on the play (for BsR proxy)
##   sb, cs      int     stolen base / caught stealing flags credited to this batter
##
## The Retrosheet event coding is a domain-specific string. The mapping below
## is the standard one used by Chadwick / baseballr's parsed output.

normalize_events <- function(raw_events) {
  ev <- as_tibble(raw_events)
  # Chadwick returns UPPERCASE column names. Lowercase everything.
  names(ev) <- tolower(names(ev))

  # Defensive: ensure every column we read exists, even if empty.
  needed <- c("game_id", "bat_id", "bat_team_id", "bat_fld_cd",
              "event_cd", "ab_fl", "pa_new_fl",
              "pit_hand_cd",                    # for platoon splits
              "rbi_ct", "bat_dest_id",          # for R and RBI counting stats
              "run1_sb_fl", "run2_sb_fl", "run3_sb_fl",
              "run1_cs_fl", "run2_cs_fl", "run3_cs_fl",
              "run1_dest_id", "run2_dest_id", "run3_dest_id")
  for (col in needed) if (!col %in% names(ev)) ev[[col]] <- NA

  # Chadwick GAME_ID format: "TTTYYYYMMDDN" -- 3-letter home team, 8-digit date, game#.
  # No separate GAME_DT column is produced; we extract date from GAME_ID.
  parse_game_id_date <- function(gid) {
    s <- as.character(gid)
    lubridate::ymd(substr(s, 4, 11), quiet = TRUE)
  }

  # cwevent _FL columns parse as R logicals already; coerce to 0/1.
  as01 <- function(x) as.integer(as.logical(x))

  # NOTE: SB/CS used to be credited to the batter here -- that was wrong.
  # They're runner events and now live in extract_runner_events() instead.
  ev <- ev |>
    mutate(
      game_date  = parse_game_id_date(game_id),
      season     = lubridate::year(game_date),
      bat_team   = as.character(bat_team_id),
      pa_flag    = as01(pa_new_fl),
      ab_flag    = as01(ab_fl),
      event      = map_event(event_cd)
    ) |>
    transmute(
      game_date, game_id, season,
      batter_id = bat_id,
      bat_team,
      pos        = as.character(bat_fld_cd),  # defensive position (1=P,2=C,3=1B,...10=DH)
      pit_hand   = as.character(pit_hand_cd), # "L" / "R" / NA for platoon splits
      pa_flag, ab_flag, event,
      # Counting-stat ingredients:
      rbi_play  = coalesce(as.integer(rbi_ct), 0L),
      r_self    = as.integer(coalesce(as.integer(bat_dest_id), 0L) == 4L)
    ) |>
    filter(!is.na(game_date))

  ev
}

# Retrosheet event codes -> our compact taxonomy.
# Reference: https://www.retrosheet.org/eventfile.htm "event_cd"
# event_cd alone fully encodes hit type (20/21/22/23 for 1B/2B/3B/HR).
map_event <- function(event_cd) {
  ec <- as.integer(event_cd)
  out <- rep("OTHER", length(ec))
  out[ec == 2]  <- "OUT"        # generic out
  out[ec == 3]  <- "K"          # strikeout
  out[ec == 14] <- "BB"
  out[ec == 15] <- "IBB"
  out[ec == 16] <- "HBP"
  out[ec == 18] <- "OUT"        # error -> reach on error
  out[ec == 19] <- "OUT"        # fielder's choice
  out[ec == 20] <- "1B"
  out[ec == 21] <- "2B"
  out[ec == 22] <- "3B"
  out[ec == 23] <- "HR"
  out[ec == 4]  <- "SB"
  out[ec == 6]  <- "CS"
  out[ec == 8]  <- "OUT"        # pickoff
  out
}

# Convenience: load all parsed PBP for a year range from the cache.
load_pbp <- function(years, cfg) {
  paths <- file.path(cfg$paths$retrosheet, glue::glue("retro_{years}.parquet"))
  paths <- paths[file.exists(paths)]
  if (!length(paths)) stop("No Retrosheet cache found. Run fetch_retrosheet_range() first.")
  purrr::map_dfr(paths, ~ normalize_events(arrow::read_parquet(.x)))
}

# Extract runner-keyed baserunning events (SB, CS, extra-base-taken, out-on-bases).
# For each event with runners on base, emit one row per active runner.
# Crucially these are credited to the RUNNER's id, not the batter's.
#
# Output schema:
#   game_date, game_id, season, runner_id, sb, cs, xbt, out_on_bases
# Where:
#   xbt           = extra bases taken beyond the default advancement
#   out_on_bases  = 1 if runner was thrown out on a hit (dest=0 on event_cd 20-23)
extract_runner_events <- function(raw_events) {
  ev <- as_tibble(raw_events)
  names(ev) <- tolower(names(ev))

  needed <- c("game_id", "event_cd",
              "base1_run_id", "base2_run_id", "base3_run_id",
              "run1_dest_id", "run2_dest_id", "run3_dest_id",
              "run1_sb_fl", "run2_sb_fl", "run3_sb_fl",
              "run1_cs_fl", "run2_cs_fl", "run3_cs_fl")
  for (col in needed) if (!col %in% names(ev)) ev[[col]] <- NA

  as01 <- function(x) as.integer(as.logical(x))

  # Default destination for a runner on `base` given event_cd:
  # base=1 single->2, double->3, triple/HR->4
  # base=2 single->3, double/triple/HR->4
  # base=3 single/double/triple/HR->4
  # Else (walk, out, etc.) default = base (no advance expected).
  default_dest <- function(base, ec) {
    ec <- as.integer(ec)
    dplyr::case_when(
      base == 1 & ec == 20 ~ 2L,
      base == 1 & ec == 21 ~ 3L,
      base == 1 & ec %in% c(22L, 23L) ~ 4L,
      base == 2 & ec == 20 ~ 3L,
      base == 2 & ec %in% c(21L, 22L, 23L) ~ 4L,
      base == 3 & ec %in% c(20L, 21L, 22L, 23L) ~ 4L,
      TRUE ~ as.integer(base)
    )
  }

  # Build per-base runner records, then bind.
  per_base <- function(base) {
    rid_col  <- glue::glue("base{base}_run_id")
    dest_col <- glue::glue("run{base}_dest_id")
    sb_col   <- glue::glue("run{base}_sb_fl")
    cs_col   <- glue::glue("run{base}_cs_fl")
    ev |>
      filter(!is.na(.data[[rid_col]])) |>
      mutate(
        runner_id    = .data[[rid_col]],
        dest         = as.integer(.data[[dest_col]]),
        sb           = as01(.data[[sb_col]]),
        cs           = as01(.data[[cs_col]]),
        default_d    = default_dest(base, event_cd),
        xbt          = pmax(0L, coalesce(dest, base) - default_d),
        out_on_bases = as.integer(coalesce(dest, 0L) == 0L &
                                  event_cd %in% c(20L, 21L, 22L, 23L)),
        game_date    = lubridate::ymd(substr(game_id, 4, 11), quiet = TRUE),
        season       = lubridate::year(game_date)
      ) |>
      mutate(r = as.integer(coalesce(dest, 0L) == 4L)) |>
      transmute(game_date, game_id, season, runner_id, sb, cs, xbt, out_on_bases, r)
  }

  bind_rows(per_base(1), per_base(2), per_base(3)) |>
    filter(!is.na(game_date))
}
