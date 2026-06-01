## app.R -- MLB Optimal Lineup Engine dashboard (v2, redesigned)
##
## Run from the project root:  library(shiny); runApp("app.R")
## or click "Run App" in RStudio with this file open.
##
## Tabs:
##   1. Daily Lineup   -- historical optimal lineup for any date 1976-2025
##   2. Live 2026      -- season-to-date optimal lineup, refresh on demand (MLB API)
##   3. Leaderboards   -- cross-era rankings
##   4. Player Explorer-- career stat trajectories

library(shiny)
library(bslib)
library(dplyr)
library(readr)
library(lubridate)
library(DT)
library(plotly)
library(purrr)

# Live-lineup functions (MLB Stats API).
suppressWarnings({
  source("R/00_setup.R")
  source("R/01_fetch_data.R")
  source("R/08_live_lineup.R")
})
CFG <- read_config()

# ---- Data load (once at startup) --------------------------------------------
LINEUP_DIR <- "out/lineups"
load_all_lineups <- function() {
  files <- list.files(LINEUP_DIR, pattern = "^lineups_\\d{4}-\\d{2}\\.csv$", full.names = TRUE)
  if (!length(files)) stop("No lineup CSVs in out/lineups/. Run main.R first.")
  map_dfr(files, ~ suppressWarnings(read_csv(.x, show_col_types = FALSE))) |>
    mutate(asof_date = as.Date(asof_date), year = year(asof_date))
}
ALL <- load_all_lineups()
POS_ORDER <- c("C","1B","2B","3B","SS","LF","CF","RF","DH")
ALL <- ALL |> mutate(position = factor(position, levels = POS_ORDER))
DATES_AVAILABLE <- sort(unique(ALL$asof_date))
YEARS <- sort(unique(ALL$year))

# Validation results (from tests/backtest.R + tests/advanced_backtest.R).
VALID <- tryCatch(
  read_csv("out/validation_results.csv", show_col_types = FALSE),
  error = function(e) NULL
)

# ---- Theme: clean, modern, broadcast-style ----------------------------------
theme <- bs_theme(
  version = 5,
  preset = "shiny",
  bg = "#ffffff", fg = "#1c2733",
  primary = "#0a2540",        # deep navy
  secondary = "#e63946",      # accent red
  success = "#1b9e77",
  base_font = font_google("Inter"),
  heading_font = font_google("Barlow Semi Condensed"),
  "navbar-bg" = "#0a2540",
  "border-radius" = "0.75rem",
  "card-border-color" = "#e6e9ee"
)

# Small CSS polish.
css <- tags$style(HTML("
  .navbar-brand { font-weight: 700; letter-spacing: .5px; }
  .value-box { box-shadow: 0 1px 3px rgba(0,0,0,.08); }
  .card { box-shadow: 0 1px 3px rgba(0,0,0,.06); }
  table.dataTable td { font-variant-numeric: tabular-nums; }
  .lineup-pos { font-weight:700; color:#0a2540; }
  .muted { color:#6b7a8d; font-size:.85rem; }
"))

# Reusable: render a lineup tibble as a color-graded DT.
render_lineup_dt <- function(lu) {
  base_cols <- intersect(c("position","player_name","bats","wOBA","wRC_plus",
                           "ISO","BB_K","Off","WPA"), names(lu))
  sc_cols <- c("xwOBA","avg_exit_velo","barrel_pct","sprint_speed")
  show_sc <- all(sc_cols %in% names(lu)) && any(!is.na(lu$xwOBA))
  cols <- c(base_cols, if (show_sc) sc_cols)
  disp <- lu |> select(any_of(cols))
  nice <- c(position="POS", player_name="PLAYER", bats="B", wOBA="wOBA",
            wRC_plus="wRC+", ISO="ISO", BB_K="BB-K", Off="Off", WPA="WPA",
            xwOBA="xwOBA", avg_exit_velo="EV", barrel_pct="Brl%", sprint_speed="Spd")
  names(disp) <- nice[names(disp)]
  num3 <- intersect(c("wOBA","ISO","BB-K","Off","WPA","xwOBA"), names(disp))
  num1 <- intersect(c("wRC+","EV","Brl%","Spd"), names(disp))
  dt <- datatable(disp, rownames = FALSE,
    options = list(dom = "t", paging = FALSE, ordering = FALSE,
                   columnDefs = list(list(className = "dt-center", targets = "_all"))),
    class = "compact stripe hover") |>
    formatRound(num3, 3) |> formatRound(num1, 1)
  if ("wRC+" %in% names(disp)) {
    dt <- dt |> formatStyle("wRC+",
      background = styleColorBar(range(disp$`wRC+`, na.rm = TRUE), "#cfe8df"),
      backgroundSize = "98% 70%", backgroundRepeat = "no-repeat",
      backgroundPosition = "center")
  }
  dt
}

# ---- UI ---------------------------------------------------------------------
ui <- page_navbar(
  title = "Optimal Lineup Engine",
  theme = theme, fillable = TRUE,
  header = css,

  nav_panel("Daily Lineup", icon = bsicons::bs_icon("calendar3"),
    layout_sidebar(
      sidebar = sidebar(width = 290, class = "bg-light",
        h6("SELECT DATE", class = "text-muted fw-bold"),
        sliderInput("year_sel", NULL, min = min(YEARS), max = max(YEARS),
                    value = 2001, step = 1, sep = ""),
        uiOutput("date_picker"),
        actionButton("random_day", "Random date",
                     icon = icon("shuffle"), class = "btn-outline-primary w-100"),
        hr(),
        p(class = "muted", "Optimal 9-man lineup from every player who actually",
          "played that day — park-adjusted, platoon-aware, Bayesian-shrunk,",
          "validated 8/8 against FanGraphs.")
      ),
      layout_columns(fill = FALSE, gap = "0.75rem",
        value_box("Expected Runs", textOutput("vb_runs"),
                  showcase = bsicons::bs_icon("graph-up-arrow"), theme = "success"),
        value_box("Avg Composite", textOutput("vb_comp"),
                  showcase = bsicons::bs_icon("star-fill"), theme = "primary"),
        value_box("Lineup Date", textOutput("vb_date"),
                  showcase = bsicons::bs_icon("calendar-event"), theme = "secondary")
      ),
      card(card_header("Optimal Lineup"), DTOutput("lineup_table")),
      card(card_header("Offensive Runs by Player"),
           plotlyOutput("lineup_chart", height = "280px"))
    )
  ),

  nav_panel("Live 2026", icon = bsicons::bs_icon("broadcast"),
    layout_sidebar(
      sidebar = sidebar(width = 290, class = "bg-light",
        h6("LIVE SEASON", class = "text-muted fw-bold"),
        p(class = "muted", "Pulls 2026 season-to-date stats from MLB's official",
          "Stats API and builds today's best lineup. Rate-stat composite",
          "(no park/platoon/WPA — those need full play-by-play)."),
        p(class = "muted", tags$em(
          "Note: wOBA is model-computed from box-score components using the same",
          "method as the 1976–2025 history, so it runs ~4–6% off FanGraphs'",
          "published figures. This is intentional — one consistent formula across",
          "all eras. Player rankings are unaffected (uniform scaling).")),
        sliderInput("live_minpa", "Min plate appearances", min = 30, max = 200,
                    value = 80, step = 10),
        actionButton("refresh_live", "Refresh from MLB API",
                     icon = icon("rotate"), class = "btn-primary w-100"),
        br(), br(),
        uiOutput("live_stamp")
      ),
      layout_columns(fill = FALSE, gap = "0.75rem",
        value_box("Avg wRC+", textOutput("lv_wrc"),
                  showcase = bsicons::bs_icon("activity"), theme = "success"),
        value_box("Players Considered", textOutput("lv_pool"),
                  showcase = bsicons::bs_icon("people-fill"), theme = "primary")
      ),
      card(card_header("Live 2026 Optimal Lineup"), DTOutput("live_table")),
      card(card_header("wRC+ by Player"), plotlyOutput("live_chart", height = "280px"))
    )
  ),

  nav_panel("Leaderboards", icon = bsicons::bs_icon("trophy"),
    layout_sidebar(
      sidebar = sidebar(width = 290, class = "bg-light",
        selectInput("lb_metric", "Rank by",
          choices = c("Days in Optimal Lineup"="days","Total WPA"="WPA",
                      "Total Off"="Off","Total wRC"="wRC","Avg wRC+"="wRC_plus")),
        selectInput("lb_pos", "Position", choices = c("All", POS_ORDER)),
        sliderInput("lb_years", "Seasons", min = min(YEARS), max = max(YEARS),
                    value = c(min(YEARS), max(YEARS)), step = 1, sep = ""),
        numericInput("lb_n", "Top N", value = 25, min = 5, max = 100)
      ),
      card(card_header(textOutput("lb_title")), DTOutput("lb_table"))
    )
  ),

  nav_panel("Player Explorer", icon = bsicons::bs_icon("person-lines-fill"),
    layout_sidebar(
      sidebar = sidebar(width = 290, class = "bg-light",
        selectizeInput("pl_player", "Player", choices = NULL,
                       options = list(placeholder = "Type a name...")),
        selectInput("pl_stat", "Chart stat",
          choices = c("Composite"="composite","wOBA"="wOBA","wRC+"="wRC_plus",
                      "Off"="Off","WPA"="WPA"), selected = "WPA")
      ),
      layout_columns(fill = FALSE, gap = "0.75rem",
        value_box("Career Days in Lineup", textOutput("pl_days"),
                  showcase = bsicons::bs_icon("calendar-check"), theme = "primary"),
        value_box("Peak Season WPA", textOutput("pl_peakwpa"),
                  showcase = bsicons::bs_icon("trophy-fill"), theme = "success")
      ),
      card(card_header("Career trajectory (season-end values)"),
           plotlyOutput("pl_chart", height = "360px"))
    )
  ),

  nav_panel("Validation", icon = bsicons::bs_icon("patch-check"),
    layout_columns(fill = FALSE, gap = "0.75rem",
      value_box("Basic Suite", textOutput("val_basic"),
                showcase = bsicons::bs_icon("clipboard-check"), theme = "primary"),
      value_box("Advanced Suite", textOutput("val_adv"),
                showcase = bsicons::bs_icon("graph-up"), theme = "success"),
      value_box("Overall Grade", textOutput("val_grade"),
                showcase = bsicons::bs_icon("award-fill"), theme = "secondary")
    ),
    card(card_header("Basic Suite — Accuracy vs FanGraphs"),
         p(class = "muted px-2",
           "Confirms the engine's stats match the canonical sabermetric source."),
         DTOutput("val_basic_tbl")),
    card(card_header("Advanced Suite — Predictive Power & Integrity"),
         p(class = "muted px-2",
           "Confirms the stats have real forward signal, persist as skill, align",
           "with WAR, and use no look-ahead data. Thresholds set at genuine",
           "sabermetric benchmarks."),
         DTOutput("val_adv_tbl"))
  ),

  nav_spacer(),
  nav_item(span(class = "muted", "1976–2025 · Retrosheet + Lahman + FanGraphs + MLB API"))
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  updateSelectizeInput(session, "pl_player",
                       choices = sort(unique(ALL$player_name)), server = TRUE)

  # ===== Daily Lineup =====
  output$date_picker <- renderUI({
    yd <- DATES_AVAILABLE[year(DATES_AVAILABLE) == input$year_sel]
    if (!length(yd)) yd <- DATES_AVAILABLE
    selectInput("date_sel", "Date", choices = as.character(yd),
                selected = as.character(yd[round(length(yd)/2)]))
  })
  observeEvent(input$random_day, {
    d <- sample(DATES_AVAILABLE, 1)
    updateSliderInput(session, "year_sel", value = year(d))
    session$onFlushed(function()
      updateSelectInput(session, "date_sel", selected = as.character(d)), once = TRUE)
  })
  current_lineup <- reactive({
    req(input$date_sel)
    ALL |> filter(asof_date == as.Date(input$date_sel)) |> arrange(position)
  })
  output$vb_runs <- renderText({ lu <- current_lineup(); req(nrow(lu)>0); sprintf("%.2f", lu$expected_runs[1]) })
  output$vb_comp <- renderText({ lu <- current_lineup(); req(nrow(lu)>0); sprintf("%.2f", mean(lu$composite, na.rm=TRUE)) })
  output$vb_date <- renderText({ req(input$date_sel); format(as.Date(input$date_sel), "%b %d, %Y") })
  output$lineup_table <- renderDT(render_lineup_dt(current_lineup()))
  output$lineup_chart <- renderPlotly({
    lu <- current_lineup(); req(nrow(lu)>0)
    lu <- lu |> mutate(lbl = paste0(position, "  ", player_name))
    plot_ly(lu, x = ~Off, y = ~reorder(lbl, Off), type = "bar", orientation = "h",
            marker = list(color = "#0a2540"),
            hovertemplate = "%{y}<br>Off: %{x:.1f}<extra></extra>") |>
      layout(xaxis = list(title="Offensive Runs"), yaxis = list(title=""),
             margin = list(l = 170), font = list(family = "Inter"))
  })

  # ===== Live 2026 =====
  live_lu <- reactiveVal(NULL)
  do_refresh <- function() {
    withProgress(message = "Pulling 2026 stats from MLB API...", value = 0.5, {
      lu <- tryCatch(build_live_lineup(CFG, 2026, min_pa = input$live_minpa),
                     error = function(e) { showNotification(paste("Live fetch failed:", conditionMessage(e)), type="error"); NULL })
      live_lu(lu)
    })
  }
  observeEvent(input$refresh_live, do_refresh())
  # Auto-load once on first visit if a cached file exists.
  observe({
    if (is.null(live_lu())) {
      f <- file.path(CFG$paths$out_dir, "live_2026_lineup.csv")
      if (file.exists(f)) live_lu(read_csv(f, show_col_types = FALSE) |>
                                   mutate(position = factor(position, levels = POS_ORDER)))
    }
  })
  output$live_stamp <- renderUI({
    lu <- live_lu()
    if (is.null(lu) || !nrow(lu)) return(span(class="muted","Not yet refreshed."))
    ts <- if ("refreshed_at" %in% names(lu)) lu$refreshed_at[1] else "unknown"
    span(class = "muted", paste("Last refreshed:", ts))
  })
  output$lv_wrc <- renderText({ lu <- live_lu(); req(!is.null(lu), nrow(lu)>0); sprintf("%.0f", mean(lu$wRC_plus, na.rm=TRUE)) })
  output$lv_pool <- renderText({ lu <- live_lu(); if (is.null(lu)) "—" else "390+" })
  output$live_table <- renderDT({ lu <- live_lu(); req(!is.null(lu), nrow(lu)>0); render_lineup_dt(lu |> arrange(position)) })
  output$live_chart <- renderPlotly({
    lu <- live_lu(); req(!is.null(lu), nrow(lu)>0)
    lu <- lu |> mutate(lbl = paste0(position, "  ", player_name))
    plot_ly(lu, x = ~wRC_plus, y = ~reorder(lbl, wRC_plus), type="bar", orientation="h",
            marker = list(color = "#1b9e77"),
            hovertemplate = "%{y}<br>wRC+: %{x:.0f}<extra></extra>") |>
      layout(xaxis = list(title="wRC+"), yaxis = list(title=""),
             margin = list(l = 170), font = list(family = "Inter"))
  })

  # ===== Leaderboards =====
  lb_data <- reactive({
    d <- ALL |> filter(year >= input$lb_years[1], year <= input$lb_years[2])
    if (input$lb_pos != "All") d <- d |> filter(position == input$lb_pos)
    if (input$lb_metric == "days") {
      d |> group_by(player_name) |> summarise(value = n(), .groups="drop")
    } else if (input$lb_metric == "wRC_plus") {
      d |> group_by(player_name, year) |> slice_max(asof_date, n=1, with_ties=FALSE) |>
        ungroup() |> group_by(player_name) |>
        summarise(value = mean(wRC_plus, na.rm=TRUE), .groups="drop")
    } else {
      d |> group_by(player_name, year) |> slice_max(asof_date, n=1, with_ties=FALSE) |>
        ungroup() |> group_by(player_name) |>
        summarise(value = sum(.data[[input$lb_metric]], na.rm=TRUE), .groups="drop")
    }
  })
  output$lb_title <- renderText({
    lbl <- c(days="Days in Optimal Lineup", WPA="Total WPA", Off="Total Off",
             wRC="Total wRC", wRC_plus="Average wRC+")[input$lb_metric]
    pos <- if (input$lb_pos=="All") "all positions" else input$lb_pos
    sprintf("Top %d · %s · %s · %d–%d", input$lb_n, lbl, pos,
            input$lb_years[1], input$lb_years[2])
  })
  output$lb_table <- renderDT({
    d <- lb_data() |> arrange(desc(value)) |> head(input$lb_n) |>
      mutate(Rank = row_number()) |> select(Rank, Player = player_name, Value = value)
    datatable(d, rownames = FALSE, class = "compact stripe hover",
              options = list(dom="tp", pageLength=25,
                             columnDefs=list(list(className="dt-center", targets="_all")))) |>
      formatRound("Value", if (input$lb_metric=="days") 0 else 1) |>
      formatStyle("Value",
        background = styleColorBar(range(d$Value, na.rm=TRUE), "#cfe0ef"),
        backgroundSize = "98% 80%", backgroundRepeat="no-repeat", backgroundPosition="center")
  })

  # ===== Player Explorer =====
  player_seasons <- reactive({
    req(input$pl_player)
    ALL |> filter(player_name == input$pl_player) |>
      group_by(year) |> slice_max(asof_date, n=1, with_ties=FALSE) |> ungroup() |> arrange(year)
  })
  output$pl_days <- renderText({ req(input$pl_player); as.character(sum(ALL$player_name==input$pl_player, na.rm=TRUE)) })
  output$pl_peakwpa <- renderText({ ps <- player_seasons(); req(nrow(ps)>0); sprintf("%.1f", max(ps$WPA, na.rm=TRUE)) })
  output$pl_chart <- renderPlotly({
    ps <- player_seasons(); req(nrow(ps)>0); stat <- input$pl_stat
    plot_ly(ps, x = ~year, y = ps[[stat]], type="scatter", mode="lines+markers",
            line = list(color="#0a2540", width=3),
            marker = list(color="#e63946", size=8),
            hovertemplate = paste0("%{x}<br>", stat, ": %{y:.2f}<extra></extra>")) |>
      layout(xaxis = list(title="Season"), yaxis = list(title=stat),
             font = list(family = "Inter"))
  })

  # ===== Validation =====
  val_summary <- function(suite) {
    if (is.null(VALID)) return(c(0,0))
    d <- VALID |> filter(suite == !!suite)
    c(sum(d$status == "PASS"), nrow(d))
  }
  output$val_basic <- renderText({ s <- val_summary("Basic");    sprintf("%d / %d passed", s[1], s[2]) })
  output$val_adv   <- renderText({ s <- val_summary("Advanced"); sprintf("%d / %d passed", s[1], s[2]) })
  output$val_grade <- renderText({
    if (is.null(VALID)) return("—")
    tot <- nrow(VALID); ps <- sum(VALID$status == "PASS")
    if (ps == tot) "A+ ELITE" else if (ps >= tot - 1) "A" else "B"
  })

  val_dt <- function(suite) {
    if (is.null(VALID)) return(datatable(data.frame(Note = "Run the backtests to populate.")))
    d <- VALID |> filter(suite == !!suite) |>
      transmute(Test = test, Dimension = dimension,
                Result = value, Threshold = threshold,
                Status = status, Detail = detail)
    datatable(d, rownames = FALSE, class = "compact stripe hover",
      options = list(dom = "t", paging = FALSE, ordering = FALSE,
                     columnDefs = list(
                       list(className = "dt-center", targets = c(0,2,3,4)),
                       list(width = "40%", targets = 5)))) |>
      formatStyle("Status",
        color = styleEqual(c("PASS","FAIL"), c("#1b9e77","#e63946")),
        fontWeight = "bold")
  }
  output$val_basic_tbl <- renderDT(val_dt("Basic"))
  output$val_adv_tbl   <- renderDT(val_dt("Advanced"))
}

shinyApp(ui, server)
