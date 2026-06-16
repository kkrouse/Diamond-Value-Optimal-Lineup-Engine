## export_data.R
## Build the compact JSON datasets that power the interactive database
## (browse_db.html). Run after main.R has populated out/lineups.
##   Rscript presentation/export_data.R

suppressMessages({
  library(dplyr); library(readr); library(purrr); library(lubridate); library(jsonlite)
})
source("R/09_batting_order.R")

POS <- c("C","1B","2B","3B","SS","LF","CF","RF","DH")
out_json <- list()

# ---- Load everything ----
files <- list.files("out/lineups", pattern="^lineups_\\d{4}-\\d{2}\\.csv$", full.names=TRUE)
all <- map_dfr(files, ~suppressWarnings(read_csv(.x, show_col_types=FALSE))) |>
  mutate(asof_date=as.Date(asof_date), season=year(asof_date))

# ---- 1) One representative lineup per year (season-end snapshot) ----
rep_dates <- all |> group_by(season) |> summarise(d=max(asof_date), .groups="drop")
by_year <- list()
for(i in seq_len(nrow(rep_dates))){
  y <- rep_dates$season[i]; d <- rep_dates$d[i]
  lu <- all |> filter(asof_date==d) |> distinct(position,.keep_all=TRUE)
  if(nrow(lu)<9) next
  lu <- assign_batting_order(lu) |> arrange(bat_order)
  by_year[[as.character(y)]] <- lu |> transmute(ord=bat_order, pos=as.character(position),
    name=player_name, woba=sprintf("%.3f",round(wOBA,3)), wrc=round(wRC_plus,0))
}
# live 2026
if(file.exists("out/live_2026_lineup.csv")){
  live <- read_csv("out/live_2026_lineup.csv", show_col_types=FALSE) |> assign_batting_order() |>
    arrange(bat_order) |> transmute(ord=bat_order, pos=as.character(position),
    name=player_name, woba=sprintf("%.3f",round(wOBA,3)), wrc=round(wRC_plus,0))
  by_year[["2026"]] <- live
}
out_json$byYear <- by_year

# ---- 2) All-time lineup (reuse the built CSV if present) ----
if(file.exists("out/alltime_lineup.csv")){
  at <- read_csv("out/alltime_lineup.csv", show_col_types=FALSE)
  out_json$allTime <- at |> transmute(ord=bat_order, pos=as.character(position),
    name=player_name, season=peak_season, woba=sprintf("%.3f",round(wOBA,3)),
    wrc=round(wRC_plus,0))
}

# ---- 3) Player career index (for search) ----
career <- all |>
  group_by(player_name) |>
  summarise(
    days = n_distinct(asof_date),
    first_yr = min(season), last_yr = max(season),
    seasons = n_distinct(season),
    peak_woba = sprintf("%.3f", round(max(wOBA, na.rm=TRUE),3)),
    peak_wrc = round(max(wRC_plus, na.rm=TRUE),0),
    positions = paste(sort(unique(as.character(position))), collapse="/"),
    .groups="drop") |>
  arrange(desc(days))
out_json$players <- career

# ---- 4) Leaderboard: most days in the optimal lineup, all-time ----
out_json$leaders <- career |>
  transmute(name=player_name, days, span=paste0(first_yr,"-",last_yr),
            pos=positions, peak_wrc) |>
  slice_head(n=100)

writeLines(toJSON(out_json, auto_unbox=TRUE, dataframe="rows"),
           "presentation/db_data.json")
cat("Wrote presentation/db_data.json\n")
cat("  years:", length(out_json$byYear), "\n")
cat("  all-time rows:", if(!is.null(out_json$allTime)) nrow(out_json$allTime) else 0, "\n")
cat("  players indexed:", nrow(out_json$players), "\n")
