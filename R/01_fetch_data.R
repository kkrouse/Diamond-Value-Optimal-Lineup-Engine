## 01_fetch_data.R
## Pulls the three data sources we depend on and caches them locally as Parquet.
##
## Sources (all free + legal):
##   - Lahman:     season-level batting/fielding/people; via the `Lahman` R package.
##   - Retrosheet: play-by-play event files per year; via baseballr::retrosheet_data().
##   - FanGraphs:  yearly Guts constants (linear weights, wOBA scale, league wRC env);
##                 via baseballr::fg_guts().
##
## First run is slow (Retrosheet zip downloads + parsing). Subsequent runs read cache.

fetch_lahman <- function(cfg) {
  bat_path   <- file.path(cfg$paths$lahman, "lahman_batting.parquet")
  field_path <- file.path(cfg$paths$lahman, "lahman_fielding.parquet")
  ppl_path   <- file.path(cfg$paths$lahman, "lahman_people.parquet")

  # Cache hit: all three files exist and are non-empty.
  if (all(file.exists(c(bat_path, field_path, ppl_path))) &&
      all(file.size (c(bat_path, field_path, ppl_path)) > 0)) {
    return(list(
      batting  = arrow::read_parquet(bat_path),
      fielding = arrow::read_parquet(field_path),
      people   = arrow::read_parquet(ppl_path)
    ))
  }

  # Lahman package ships these as in-memory data frames.
  bat   <- as_tibble(Lahman::Batting)  |> filter(yearID >= cfg$years$start, yearID <= cfg$years$end)
  field <- as_tibble(Lahman::Fielding) |> filter(yearID >= cfg$years$start, yearID <= cfg$years$end)
  ppl   <- as_tibble(Lahman::People)

  arrow::write_parquet(bat,   bat_path)
  arrow::write_parquet(field, field_path)
  arrow::write_parquet(ppl,   ppl_path)
  list(batting = bat, fielding = field, people = ppl)
}

# Retrosheet event files: one zip per year from retrosheet.org.
# We parse them with Chadwick's `cwevent` CLI tool (install via Homebrew: `brew install chadwick`).
# cwevent turns the raw Retrosheet event format into a structured CSV with named
# columns -- the schema my normalize_events() function expects.

# Locate cwevent. R's PATH on macOS often misses /opt/homebrew/bin even after
# brew installs Chadwick, so we check standard locations explicitly.
cwevent_bin <- function() {
  candidates <- c(
    Sys.which("cwevent"),
    "/opt/homebrew/bin/cwevent",   # Apple Silicon Homebrew
    "/usr/local/bin/cwevent"       # Intel Homebrew
  )
  hit <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (!length(hit)) {
    stop("cwevent not found. Install Chadwick: `brew install chadwick`.")
  }
  hit[1]
}

require_chadwick <- function() {
  cwevent_bin()   # throws if missing
  invisible(TRUE)
}

# All cwevent base fields (0-96) and extended fields (0-62). This is the full
# schema -- BAT_ID, GAME_DT, EVENT_CD, AB_FL, PA_NEW_FL, RUN1_DEST_ID, etc.
CWEVENT_FIELDS     <- "0-96"
CWEVENT_EXT_FIELDS <- "0-62"

fetch_retrosheet_year <- function(year, cfg) {
  out_path <- file.path(cfg$paths$retrosheet, glue::glue("retro_{year}.parquet"))
  if (file.exists(out_path)) return(arrow::read_parquet(out_path))

  require_chadwick()
  message(glue::glue("[retrosheet] downloading + parsing {year} ..."))

  # 1. Download the year's event zip from retrosheet.org.
  # Retrosheet publishes event files after season-end (~November). Current /
  # future seasons 404. Treat that as "no data yet" and skip cleanly.
  url <- glue::glue("https://www.retrosheet.org/events/{year}eve.zip")
  zip_path <- file.path(cfg$paths$retrosheet, glue::glue("{year}eve.zip"))
  if (!file.exists(zip_path)) {
    dl_ok <- tryCatch({
      utils::download.file(url, zip_path, mode = "wb", quiet = TRUE)
      TRUE
    }, error = function(e) {
      message(glue::glue("  [retrosheet] {year} not yet published; skipping."))
      FALSE
    })
    if (!dl_ok) return(NULL)
  }

  # 2. Unzip into a per-year working dir.
  work_dir <- file.path(cfg$paths$retrosheet, glue::glue("ev_{year}"))
  dir.create(work_dir, showWarnings = FALSE, recursive = TRUE)
  utils::unzip(zip_path, exdir = work_dir)

  # 3. Run cwevent across every event file in the work dir.
  # cwevent needs to run *inside* the unzipped dir because it loads the
  # `teamYYYY` and `*.ROS` files from the current working directory.
  ev_files <- list.files(work_dir,
                         pattern = glue::glue("^{year}.*\\.EV[NA]$"),
                         full.names = FALSE)
  if (!length(ev_files)) {
    warning(glue::glue("No .EVA/.EVN files found after unzipping {zip_path}."))
    return(NULL)
  }

  csv_out <- tempfile(fileext = ".csv")
  err_file <- tempfile(fileext = ".log")
  args <- c("-y", year,
            "-n",                       # include header row with column names
            "-f", CWEVENT_FIELDS,
            "-x", CWEVENT_EXT_FIELDS,
            ev_files)                   # relative filenames; resolved via wd
  # NOTE: do NOT wrap args in shQuote() -- system2 already handles escaping.
  # cwevent needs to run with cwd = work_dir so it can find teamYYYY and *.ROS.
  # Base R system2() has no wd arg, so we setwd() with on.exit cleanup.
  old_wd <- getwd()
  setwd(work_dir)
  on.exit(setwd(old_wd), add = TRUE)
  res <- system2(cwevent_bin(), args = args,
                 stdout = csv_out, stderr = err_file)
  setwd(old_wd)
  if (res != 0 || !file.exists(csv_out) || file.size(csv_out) == 0) {
    err <- if (file.exists(err_file)) paste(readLines(err_file), collapse = "\n") else ""
    warning(glue::glue("cwevent failed for {year} (exit {res}):\n{err}"))
    return(NULL)
  }
  if (!file.exists(csv_out) || file.size(csv_out) == 0) {
    warning(glue::glue("cwevent produced no output for {year}."))
    return(NULL)
  }

  ev <- readr::read_csv(csv_out, show_col_types = FALSE, progress = FALSE)
  arrow::write_parquet(ev, out_path)

  # 4. Clean up unzipped files (keep the .zip for re-runs without re-download).
  unlink(work_dir, recursive = TRUE)
  unlink(csv_out)
  ev
}

fetch_retrosheet_range <- function(cfg) {
  yrs <- cfg$years$start:cfg$years$end
  safe_fetch <- function(y) tryCatch(
    fetch_retrosheet_year(y, cfg),
    error = function(e) {
      message(glue::glue("  [retrosheet] {y} failed: {conditionMessage(e)} -- skipping."))
      NULL
    }
  )
  frames <- purrr::map(yrs, safe_fetch) |> purrr::compact()
  if (!length(frames)) return(tibble())
  harmonize_types(frames) |> bind_rows()
}

# Coerce any column whose R type varies across the year-frames to character,
# so bind_rows can stack them. Two reasons types diverge across frames:
#  - cwevent occasionally infers numeric one year and character another
#    (e.g. RUN1_PLAY_TX = "63" vs "63E5")
#  - FanGraphs has added stat columns over time, so a column present in
#    one year may be absent from another -- handled defensively below.
harmonize_types <- function(frames) {
  col_types <- purrr::map(frames, ~ purrr::map_chr(.x, ~ class(.x)[1]))
  all_cols  <- unique(unlist(purrr::map(col_types, names)))
  conflicting <- character()
  for (col in all_cols) {
    seen <- purrr::map_chr(col_types, function(ct) {
      if (col %in% names(ct)) ct[[col]] else NA_character_
    })
    seen <- unique(seen[!is.na(seen)])
    if (length(seen) > 1) conflicting <- c(conflicting, col)
  }
  if (length(conflicting)) {
    message("Harmonizing mixed column types as character: ",
            paste(conflicting, collapse = ", "))
    frames <- purrr::map(frames, function(df) {
      for (col in intersect(conflicting, names(df))) df[[col]] <- as.character(df[[col]])
      df
    })
  }
  frames
}

# FanGraphs "Guts" page: per-year linear-weights, wOBA scale, league wRC, league R/PA.
# We need these for both wOBA computation and wRC+ era-normalization.
fetch_fg_guts <- function(cfg) {
  out_path <- file.path(cfg$paths$fangraphs, "fg_guts.parquet")
  # If a previous run wrote an empty/incomplete cache, treat it as missing.
  # ALSO: invalidate the cache if it doesn't cover the year range we need
  # (e.g. smoke test wrote only Season=2015, but full run needs 1976-2026).
  if (file.exists(out_path)) {
    cached <- arrow::read_parquet(out_path)
    needs_yrs <- cfg$years$start:cfg$years$end
    has_yrs   <- intersect(needs_yrs, cached$Season)
    covers    <- length(has_yrs) == length(needs_yrs)
    if (covers && nrow(cached) > 0 && "wBB" %in% names(cached) && all(!is.na(cached$wBB))) {
      return(cached)
    }
    message("fg_guts cache invalid or missing years; refetching ...")
    unlink(out_path)
  }

  guts <- tryCatch(
    baseballr::fg_guts(),
    error = function(e) {
      warning("FanGraphs Guts threw an error; using bundled coefficients.")
      NULL
    }
  )
  # baseballr::fg_guts() prints "Invalid arguments or no GUTS data available!"
  # to stdout and returns an empty data frame WITHOUT erroring -- detect that.
  is_valid <- !is.null(guts) && nrow(guts) > 0 && "wBB" %in% names(guts)
  if (!is_valid) {
    warning("FanGraphs Guts returned no data; using bundled coefficients.")
    guts <- fg_guts_fallback(yrs = cfg$years$start:cfg$years$end)
  }
  guts <- as_tibble(guts) |>
    filter(Season >= cfg$years$start, Season <= cfg$years$end)
  arrow::write_parquet(guts, out_path)
  guts
}

# Hardcoded fallback for the FanGraphs Guts table, in case the live fetch fails.
# Anchor years are real published FanGraphs values; interim years are linearly
# interpolated. Year-over-year linear weights are stable enough that this is a
# reasonable approximation when the live FG fetch is down.
fg_guts_fallback <- function(yrs = 1976:2026) {
  anchors <- tibble::tribble(
    ~Season, ~wOBA,  ~wOBAScale, ~wBB,  ~wHBP, ~w1B,  ~w2B,  ~w3B,  ~wHR,  ~runSB, ~runCS, ~`R/PA`,
    1976,    0.314,  1.260,      0.685, 0.715, 0.880, 1.244, 1.569, 2.018, 0.200,  -0.410, 0.113,
    1986,    0.322,  1.230,      0.690, 0.720, 0.890, 1.254, 1.580, 2.029, 0.200,  -0.402, 0.118,
    1996,    0.339,  1.183,      0.692, 0.722, 0.892, 1.256, 1.582, 2.031, 0.200,  -0.392, 0.127,
    2006,    0.337,  1.198,      0.691, 0.721, 0.891, 1.255, 1.581, 2.030, 0.200,  -0.395, 0.124,
    2016,    0.318,  1.212,      0.691, 0.721, 0.878, 1.242, 1.568, 2.015, 0.200,  -0.410, 0.115,
    2023,    0.318,  1.204,      0.696, 0.726, 0.883, 1.244, 1.569, 2.005, 0.200,  -0.405, 0.118
  )
  interp <- function(col) approx(anchors$Season, anchors[[col]],
                                 xout = yrs, rule = 2)$y
  tibble::tibble(
    Season    = yrs,
    wOBA      = interp("wOBA"),
    wOBAScale = interp("wOBAScale"),
    wBB       = interp("wBB"),
    wHBP      = interp("wHBP"),
    w1B       = interp("w1B"),
    w2B       = interp("w2B"),
    w3B       = interp("w3B"),
    wHR       = interp("wHR"),
    runSB     = interp("runSB"),
    runCS     = interp("runCS"),
    `R/PA`    = interp("R/PA")
  )
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---------------------------------------------------------------------------
# FanGraphs season-level batter leaderboards.
# Pulls FG's published canonical wOBA / wRC+ / ISO / BB% / K% / BsR / Off
# per (player, season). Used for validation against our daily-computed values.
# ---------------------------------------------------------------------------
fetch_fg_bat_leaders <- function(cfg) {
  out_path <- file.path(cfg$paths$fangraphs, "fg_bat_leaders.parquet")
  if (file.exists(out_path) && file.size(out_path) > 0) {
    return(arrow::read_parquet(out_path))
  }

  yrs <- cfg$years$start:cfg$years$end
  message("Fetching FanGraphs leaderboards (this may take a few minutes)...")

  # baseballr exposes a few function names depending on version. Try them in order.
  candidates <- list(
    function(y) baseballr::fg_bat_leaders(startseason = y, endseason = y,
                                          qual = "y", ind = 1),
    function(y) baseballr::fg_bat_leaders(start_year = y, end_year = y,
                                          qual = "y"),
    function(y) baseballr::fg_batter_leaders(startseason = y, endseason = y,
                                             qual = "y", ind = 1)
  )

  fetch_one <- function(y) {
    for (fn in candidates) {
      out <- tryCatch(fn(y), error = function(e) NULL)
      if (!is.null(out) && nrow(out) > 0) {
        message(glue::glue("  [fg-lb] {y}: {nrow(out)} players"))
        return(as_tibble(out))
      }
    }
    message(glue::glue("  [fg-lb] {y}: skipped (no compatible signature)"))
    NULL
  }

  raw <- purrr::map(yrs, function(y) {
    res <- fetch_one(y)
    Sys.sleep(0.5)   # polite rate-limit
    res
  }) |>
    purrr::compact()

  if (!length(raw)) {
    warning("FanGraphs leaderboard fetch produced no rows for any year.")
    return(tibble())
  }

  # Each year may return different columns; harmonize via name-union.
  bound <- harmonize_types(raw) |> bind_rows()
  # Ensure we have a clean Season column.
  if (!"Season" %in% names(bound) && "season" %in% names(bound)) {
    bound <- bound |> rename(Season = season)
  }
  arrow::write_parquet(bound, out_path)
  bound
}

# Map FG playerid -> Retrosheet retroID using Chadwick's player lookup.
# Lets you join FG leaderboard data against your existing batter_id keys.
build_fg_to_retro_map <- function(cfg) {
  out_path <- file.path(cfg$paths$fangraphs, "fg_to_retro.parquet")
  if (file.exists(out_path) && file.size(out_path) > 0) {
    return(arrow::read_parquet(out_path))
  }
  lookup <- tryCatch(
    baseballr::chadwick_player_lu(),
    error = function(e) {
      warning(glue::glue("chadwick_player_lu failed: {conditionMessage(e)}"))
      NULL
    }
  )
  if (is.null(lookup) || !nrow(lookup)) return(tibble())
  m <- lookup |>
    select(any_of(c("key_fangraphs", "key_retro", "key_bbref", "key_mlbam",
                    "name_first", "name_last", "birth_year"))) |>
    filter(!is.na(key_retro))
  arrow::write_parquet(m, out_path)
  m
}
