## 02b_starters.R
## Extract each game's starting pitcher for each side (home and visiting),
## along with their handedness. Used for platoon-aware lineup decisions.
##
## Output schema:
##   game_id        chr       Retrosheet game id
##   game_date      Date
##   bat_team       chr       Team that batted (visiting OR home)
##   opp_starter_hand chr     "L" or "R" -- the handedness of the pitcher
##                            this team faced at game start
##
## A team faces the OPPOSING starter. For a game ATL hosting NYN:
##   bat_team = NYN -> opp_starter_hand = the home (ATL) starter's hand
##   bat_team = ATL -> opp_starter_hand = the away (NYN) starter's hand

extract_starters <- function(raw_events) {
  ev <- as_tibble(raw_events)
  names(ev) <- tolower(names(ev))
  needed <- c("game_id", "inn_ct", "bat_home_id", "pit_id", "pit_hand_cd",
              "home_team_id", "away_team_id", "pit_start_fl")
  for (col in needed) if (!col %in% names(ev)) ev[[col]] <- NA

  # Each game has two starting pitchers -- one for each half-inning of the 1st.
  # Use PIT_START_FL = TRUE to identify them robustly.
  starters <- ev |>
    filter(as.logical(pit_start_fl)) |>
    mutate(
      game_date = lubridate::ymd(substr(game_id, 4, 11), quiet = TRUE),
      season    = lubridate::year(game_date)
    ) |>
    distinct(game_id, game_date, season, bat_home_id, pit_id,
             pit_hand = as.character(pit_hand_cd),
             home_team_id, away_team_id) |>
    filter(!is.na(game_date))

  if (!nrow(starters)) return(tibble())

  # For each team's at-bats: the opposing starter is whichever pitcher
  # has bat_home_id != that team's home/away role.
  home_view <- starters |>
    filter(bat_home_id == 0) |>   # visiting team batting -> home team's starter pitching
    transmute(game_id, game_date, season,
              bat_team = as.character(away_team_id),
              opp_starter_hand = pit_hand)

  away_view <- starters |>
    filter(bat_home_id == 1) |>   # home team batting -> away team's starter pitching
    transmute(game_id, game_date, season,
              bat_team = as.character(home_team_id),
              opp_starter_hand = pit_hand)

  bind_rows(home_view, away_view) |>
    distinct(game_id, game_date, season, bat_team, opp_starter_hand)
}
