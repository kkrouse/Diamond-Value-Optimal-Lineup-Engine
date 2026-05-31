#!/usr/bin/env Rscript
## refresh_live.R
## Standalone daily refresh of the live 2026 optimal lineup.
## Run by the launchd schedule (see scripts/com.lineup.live-refresh.plist),
## or manually:  Rscript refresh_live.R
##
## Pulls 2026 season-to-date stats from the MLB Stats API and rewrites
## out/live_2026_lineup.csv so the dashboard is always current on open.

# Resolve project root regardless of where launchd invokes us from.
PROJECT <- "/Users/kylekrousejr/baseball-lineup-engine"
setwd(PROJECT)

log_path <- file.path(PROJECT, "out", "live_refresh.log")
log_line <- function(msg) {
  cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), msg),
      file = log_path, append = TRUE)
}

ok <- tryCatch({
  suppressMessages(suppressWarnings({
    source("R/00_setup.R")
    # Load libraries without reinstalling (assume setup already ran once).
    invisible(lapply(c("tidyverse","lubridate","yaml","arrow","glue",
                       "clue","baseballr","here"),
                     require, character.only = TRUE))
    source("R/01_fetch_data.R")
    source("R/08_live_lineup.R")
  }))
  cfg <- read_config(PROJECT)
  season <- as.integer(format(Sys.Date(), "%Y"))
  lu <- build_live_lineup(cfg, season, min_pa = 80)
  if (is.null(lu) || !nrow(lu)) stop("build_live_lineup returned no rows")
  log_line(sprintf("OK: refreshed %d-player lineup for %d season.", nrow(lu), season))
  TRUE
}, error = function(e) {
  log_line(paste("ERROR:", conditionMessage(e)))
  FALSE
})

quit(status = if (isTRUE(ok)) 0 else 1)
