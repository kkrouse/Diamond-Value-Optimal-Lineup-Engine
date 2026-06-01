## app.R -- DIAMOND VALUE | MLB Optimal Lineup Engine (v3, pro redesign)
##
## Run:  library(shiny); runApp("app.R", launch.browser = TRUE)
##
## Tabs: Daily Lineup · Live 2026 · Leaderboards · Player Explorer · Validation
## Redesign: branded header, player headshots, batting-ORDER lineup cards,
## full-table heat-mapping, polished charts.

library(shiny); library(bslib); library(dplyr); library(readr)
library(lubridate); library(DT); library(plotly); library(purrr)

suppressWarnings({
  source("R/00_setup.R"); source("R/01_fetch_data.R")
  source("R/08_live_lineup.R"); source("R/09_batting_order.R")
})
CFG <- read_config()

# ---- Data -------------------------------------------------------------------
LINEUP_DIR <- "out/lineups"
ALL <- list.files(LINEUP_DIR, pattern = "^lineups_\\d{4}-\\d{2}\\.csv$", full.names = TRUE) |>
  map_dfr(~ suppressWarnings(read_csv(.x, show_col_types = FALSE))) |>
  mutate(asof_date = as.Date(asof_date), year = year(asof_date))
POS_ORDER <- c("C","1B","2B","3B","SS","LF","CF","RF","DH")
ALL <- ALL |> mutate(position = factor(position, levels = POS_ORDER))
DATES_AVAILABLE <- sort(unique(ALL$asof_date)); YEARS <- sort(unique(ALL$year))
VALID <- tryCatch(read_csv("out/validation_results.csv", show_col_types = FALSE), error=function(e) NULL)

# MLBAM headshot URL (official). Falls back to a silhouette if id missing.
headshot_url <- function(mlbam_id) {
  if (is.na(mlbam_id) || mlbam_id == "")
    return("https://img.mlbstatic.com/mlb-photos/image/upload/d_people:generic:headshot:67:current.png/w_120,q_auto:best/v1/people/0/headshot/67/current.png")
  sprintf("https://img.mlbstatic.com/mlb-photos/image/upload/d_people:generic:headshot:67:current.png/w_120,q_auto:best/v1/people/%s/headshot/67/current.png",
          mlbam_id)
}

# ---- Theme: light, clean, professional (FanGraphs-style) --------------------
theme <- bs_theme(
  version = 5,
  bg = "#ffffff", fg = "#1a2230",
  primary = "#13507a",          # single restrained accent (deep blue)
  secondary = "#6c7a89",
  success = "#2f8f6b",
  base_font = font_google("Inter"),
  heading_font = font_google("Inter"),
  "navbar-bg" = "#ffffff",
  "border-radius" = "0.5rem"
)

css <- tags$style(HTML("
  body{background:#f4f6f9;color:#1a2230;}
  .navbar{border-bottom:1px solid #e3e8ee;box-shadow:0 1px 2px rgba(0,0,0,.03);}
  .navbar .nav-link{color:#4a5666 !important;font-weight:500;}
  .navbar .nav-link.active{color:#13507a !important;font-weight:600;}
  /* brand */
  .brand-wrap{display:flex;align-items:center;gap:10px;}
  .brand-mark{font-weight:700;font-size:1.15rem;letter-spacing:.3px;color:#13507a;line-height:1;}
  .brand-sub{font-size:.62rem;color:#90a0b3;letter-spacing:2px;text-transform:uppercase;}
  /* cards: subtle border, no heavy shadow */
  .card{background:#fff;border:1px solid #e3e8ee;border-radius:.6rem;box-shadow:none;}
  .card-header{background:#fff;color:#1a2230;font-weight:600;font-size:.95rem;
    border-bottom:1px solid #eef1f5;letter-spacing:.2px;padding:.7rem 1rem;}
  .sidebar{background:#fff !important;border-right:1px solid #e3e8ee;}
  /* batting-order rows: clean, aligned, generous spacing */
  .lineup-grid{display:flex;flex-direction:column;}
  .bat-row{display:grid;grid-template-columns:32px 44px 1fr repeat(3,72px);
    align-items:center;gap:14px;padding:10px 8px;border-bottom:1px solid #eef1f5;}
  .bat-row:last-child{border-bottom:none;}
  .bat-row:hover{background:#f7fafc;}
  .bat-num{font-weight:700;font-size:1.15rem;color:#b3bccb;text-align:center;}
  .bat-head{width:40px;height:40px;border-radius:50%;object-fit:cover;
    border:1px solid #e3e8ee;background:#f4f6f9;}
  .bat-name{font-weight:600;font-size:.95rem;color:#1a2230;}
  .bat-sub{font-size:.72rem;color:#90a0b3;margin-top:1px;}
  .bat-pos{display:inline-block;min-width:30px;padding:1px 7px;border-radius:4px;
    background:#eaf1f7;color:#13507a;font-weight:700;font-size:.72rem;text-align:center;
    margin-right:6px;}
  .bat-stat{text-align:right;}
  .bat-stat .v{font-weight:600;color:#1a2230;font-size:.92rem;font-variant-numeric:tabular-nums;}
  .bat-stat .l{font-size:.6rem;color:#90a0b3;text-transform:uppercase;letter-spacing:.8px;}
  /* column header strip above the lineup */
  .bat-head-row{display:grid;grid-template-columns:32px 44px 1fr repeat(3,72px);
    gap:14px;padding:0 8px 6px;border-bottom:2px solid #e3e8ee;
    font-size:.6rem;color:#90a0b3;text-transform:uppercase;letter-spacing:1px;font-weight:600;}
  .bat-head-row .r{text-align:right;}
  .muted{color:#90a0b3;font-size:.83rem;}
  table.dataTable td{font-variant-numeric:tabular-nums;}
  table.dataTable thead th{border-bottom:2px solid #e3e8ee;color:#6c7a89;
    font-size:.78rem;text-transform:uppercase;letter-spacing:.5px;}
"))

brand <- div(class="brand-wrap",
  span(style="font-size:1.3rem;","⚾"),
  div(div(class="brand-mark","Diamond Value"),
      div(class="brand-sub","Optimal Lineup Engine")))

# Muted single-hue heat-map (light bg friendly).
heat <- function(dt, col, df, lowc="#ffffff", highc="#bcd9ec") {
  rng <- range(df[[col]], na.rm=TRUE)
  if (!all(is.finite(rng)) || diff(rng)==0) return(dt)
  formatStyle(dt, col, backgroundColor = styleInterval(
    seq(rng[1], rng[2], length.out=8),
    colorRampPalette(c(lowc, highc))(9)), color="#1a2230")
}

# Clean batting-order card with a header strip and aligned grid columns.
lineup_card <- function(lu) {
  lu <- assign_batting_order(lu)
  has_id <- "mlbam_id" %in% names(lu)
  header <- div(class="bat-head-row",
    span(""), span(""), span("Batter"),
    span(class="r","wOBA"), span(class="r","wRC+"), span(class="r","ISO"))
  rows <- lapply(seq_len(nrow(lu)), function(i) {
    r <- lu[i, ]
    mid <- if (has_id) as.character(r$mlbam_id) else NA
    bats <- if ("bats" %in% names(r) && !is.na(r$bats)) paste0(r$bats, "HB") else ""
    div(class="bat-row",
      div(class="bat-num", r$bat_order),
      tags$img(class="bat-head", src=headshot_url(mid),
               onerror="this.src='https://img.mlbstatic.com/mlb-photos/image/upload/d_people:generic:headshot:67:current.png/w_120/v1/people/0/headshot/67/current.png'"),
      div(span(class="bat-name", r$player_name),
          div(class="bat-sub", span(class="bat-pos", as.character(r$position)), bats)),
      div(class="bat-stat", div(class="v", sprintf("%.3f", r$wOBA)), div(class="l","wOBA")),
      div(class="bat-stat", div(class="v", sprintf("%.0f", r$wRC_plus)), div(class="l","wRC+")),
      div(class="bat-stat", div(class="v", sprintf(".%03d", round(r$ISO*1000))), div(class="l","ISO")))
  })
  div(class="lineup-grid", header, rows)
}

# ---- UI ---------------------------------------------------------------------
ui <- page_navbar(
  title = brand, theme = theme, fillable = TRUE, header = css,

  nav_panel("Daily Lineup", icon = bsicons::bs_icon("calendar3"),
    layout_sidebar(
      sidebar = sidebar(width=300, class="",
        h6("SELECT DATE", class="text-secondary fw-bold"),
        sliderInput("year_sel", NULL, min=min(YEARS), max=max(YEARS), value=2001, step=1, sep=""),
        uiOutput("date_picker"),
        actionButton("random_day","Random date", icon=icon("shuffle"),
                     class="btn-outline-primary w-100"),
        hr(),
        p(class="muted","Players shown in optimal BATTING ORDER (slots 1–9),",
          "assigned by on-base / power / overall profile. Park-adjusted,",
          "platoon-aware, Bayesian-shrunk — 13/13 validated.")),
      layout_columns(fill=FALSE, gap="0.75rem",
        value_box("Expected Runs", textOutput("vb_runs"),
                  showcase=bsicons::bs_icon("graph-up-arrow"), theme="success"),
        value_box("Avg Composite", textOutput("vb_comp"),
                  showcase=bsicons::bs_icon("star-fill"), theme="primary"),
        value_box("Date", textOutput("vb_date"),
                  showcase=bsicons::bs_icon("calendar-event"), theme="secondary")),
      card(card_header("Optimal Lineup — Batting Order"), uiOutput("lineup_card_ui")),
      card(card_header("Full Stat Sheet"), DTOutput("lineup_table"))
    )
  ),

  nav_panel("Live 2026", icon=bsicons::bs_icon("broadcast"),
    layout_sidebar(
      sidebar = sidebar(width=300, class="",
        h6("LIVE SEASON", class="text-secondary fw-bold"),
        p(class="muted","Today's best lineup from 2026 season-to-date stats",
          "(MLB Stats API). Shown in optimal batting order with headshots."),
        p(class="muted", tags$em("wOBA is model-computed (~4–6% vs FanGraphs),",
          "consistent with the 1976–2025 history. Rankings unaffected.")),
        sliderInput("live_minpa","Min plate appearances", min=30, max=200, value=80, step=10),
        actionButton("refresh_live","Refresh from MLB API", icon=icon("rotate"),
                     class="btn-primary w-100"),
        br(), br(), uiOutput("live_stamp")),
      layout_columns(fill=FALSE, gap="0.75rem",
        value_box("Avg wRC+", textOutput("lv_wrc"),
                  showcase=bsicons::bs_icon("activity"), theme="success"),
        value_box("Season", textOutput("lv_season"),
                  showcase=bsicons::bs_icon("calendar2-week"), theme="primary")),
      card(card_header("Live 2026 Lineup — Batting Order"), uiOutput("live_card_ui")),
      card(card_header("Full Stat Sheet"), DTOutput("live_table"))
    )
  ),

  nav_panel("Leaderboards", icon=bsicons::bs_icon("trophy"),
    layout_sidebar(
      sidebar = sidebar(width=300, class="",
        selectInput("lb_metric","Rank by",
          choices=c("Days in Optimal Lineup"="days","Total WPA"="WPA",
                    "Total Off"="Off","Total wRC"="wRC","Avg wRC+"="wRC_plus")),
        selectInput("lb_pos","Position", choices=c("All", POS_ORDER)),
        sliderInput("lb_years","Seasons", min=min(YEARS), max=max(YEARS),
                    value=c(min(YEARS),max(YEARS)), step=1, sep=""),
        numericInput("lb_n","Top N", value=25, min=5, max=100)),
      card(card_header(textOutput("lb_title")), DTOutput("lb_table"))
    )
  ),

  nav_panel("Player Explorer", icon=bsicons::bs_icon("person-lines-fill"),
    layout_sidebar(
      sidebar = sidebar(width=300, class="",
        selectizeInput("pl_player","Player", choices=NULL,
                       options=list(placeholder="Type a name...")),
        selectInput("pl_stat","Chart stat",
          choices=c("Composite"="composite","wOBA"="wOBA","wRC+"="wRC_plus",
                    "Off"="Off","WPA"="WPA"), selected="WPA")),
      layout_columns(fill=FALSE, gap="0.75rem",
        value_box("Career Days in Lineup", textOutput("pl_days"),
                  showcase=bsicons::bs_icon("calendar-check"), theme="primary"),
        value_box("Peak Season WPA", textOutput("pl_peakwpa"),
                  showcase=bsicons::bs_icon("trophy-fill"), theme="success")),
      card(card_header("Career trajectory (season-end values)"),
           plotlyOutput("pl_chart", height="360px"))
    )
  ),

  nav_panel("Validation", icon=bsicons::bs_icon("patch-check"),
    layout_columns(fill=FALSE, gap="0.75rem",
      value_box("Basic Suite", textOutput("val_basic"),
                showcase=bsicons::bs_icon("clipboard-check"), theme="primary"),
      value_box("Advanced Suite", textOutput("val_adv"),
                showcase=bsicons::bs_icon("graph-up"), theme="success"),
      value_box("Overall Grade", textOutput("val_grade"),
                showcase=bsicons::bs_icon("award-fill"), theme="secondary")),
    card(card_header("Basic Suite — Accuracy vs FanGraphs"), DTOutput("val_basic_tbl")),
    card(card_header("Advanced Suite — Predictive Power & Integrity"), DTOutput("val_adv_tbl"))
  ),

  nav_spacer(),
  nav_item(span(class="muted","Retrosheet · Lahman · FanGraphs · MLB API"))
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  updateSelectizeInput(session,"pl_player", choices=sort(unique(ALL$player_name)), server=TRUE)

  # Stat-sheet DT with full heat-mapping.
  stat_dt <- function(lu) {
    lu <- assign_batting_order(lu)
    cols <- intersect(c("bat_order","position","player_name","bats","wOBA","wRC_plus",
                        "ISO","BB_K","Off","WPA","xwOBA","avg_exit_velo","barrel_pct",
                        "sprint_speed"), names(lu))
    disp <- lu |> select(any_of(cols))
    nm <- c(bat_order="#",position="POS",player_name="PLAYER",bats="B",wOBA="wOBA",
            wRC_plus="wRC+",ISO="ISO",BB_K="BB-K",Off="Off",WPA="WPA",xwOBA="xwOBA",
            avg_exit_velo="EV",barrel_pct="Brl%",sprint_speed="Spd")
    names(disp) <- nm[names(disp)]
    dt <- datatable(disp, rownames=FALSE,
      options=list(dom="t", paging=FALSE, ordering=FALSE,
                   columnDefs=list(list(className="dt-center", targets="_all"))),
      class="compact stripe hover") |>
      formatRound(intersect(c("wOBA","ISO","BB-K","Off","WPA","xwOBA"), names(disp)), 3) |>
      formatRound(intersect(c("wRC+","EV","Brl%","Spd"), names(disp)), 1)
    for (c in intersect(c("wOBA","wRC+","ISO","Off","WPA"), names(disp))) dt <- heat(dt, c, disp)
    dt
  }

  # Daily
  output$date_picker <- renderUI({
    yd <- DATES_AVAILABLE[year(DATES_AVAILABLE)==input$year_sel]; if(!length(yd)) yd<-DATES_AVAILABLE
    selectInput("date_sel","Date", choices=as.character(yd),
                selected=as.character(yd[round(length(yd)/2)]))
  })
  observeEvent(input$random_day, {
    d <- sample(DATES_AVAILABLE,1); updateSliderInput(session,"year_sel", value=year(d))
    session$onFlushed(function() updateSelectInput(session,"date_sel", selected=as.character(d)), once=TRUE)
  })
  current_lineup <- reactive({ req(input$date_sel)
    ALL |> filter(asof_date==as.Date(input$date_sel)) |> arrange(position) })
  output$vb_runs <- renderText({ lu<-current_lineup(); req(nrow(lu)>0); sprintf("%.2f", lu$expected_runs[1]) })
  output$vb_comp <- renderText({ lu<-current_lineup(); req(nrow(lu)>0); sprintf("%.2f", mean(lu$composite,na.rm=TRUE)) })
  output$vb_date <- renderText({ req(input$date_sel); format(as.Date(input$date_sel),"%b %d, %Y") })
  output$lineup_card_ui <- renderUI({ lu<-current_lineup(); req(nrow(lu)>0); lineup_card(lu) })
  output$lineup_table <- renderDT({ lu<-current_lineup(); req(nrow(lu)>0); stat_dt(lu) })

  # Live
  live_lu <- reactiveVal(NULL)
  observeEvent(input$refresh_live, {
    withProgress(message="Pulling 2026 stats from MLB API...", value=0.5, {
      lu <- tryCatch(build_live_lineup(CFG, 2026, min_pa=input$live_minpa),
                     error=function(e){ showNotification(paste("Live fetch failed:",conditionMessage(e)),type="error"); NULL })
      live_lu(lu)
    })
  })
  observe({ if (is.null(live_lu())) {
    f <- file.path(CFG$paths$out_dir,"live_2026_lineup.csv")
    if (file.exists(f)) live_lu(read_csv(f, show_col_types=FALSE) |>
                                 mutate(position=factor(position, levels=POS_ORDER))) } })
  output$live_stamp <- renderUI({ lu<-live_lu()
    if(is.null(lu)||!nrow(lu)) return(span(class="muted","Not yet refreshed."))
    span(class="muted", paste("Last refreshed:", if("refreshed_at"%in%names(lu)) lu$refreshed_at[1] else "?")) })
  output$lv_wrc <- renderText({ lu<-live_lu(); req(!is.null(lu),nrow(lu)>0); sprintf("%.0f", mean(lu$wRC_plus,na.rm=TRUE)) })
  output$lv_season <- renderText("2026")
  output$live_card_ui <- renderUI({ lu<-live_lu(); req(!is.null(lu),nrow(lu)>0); lineup_card(lu) })
  output$live_table <- renderDT({ lu<-live_lu(); req(!is.null(lu),nrow(lu)>0); stat_dt(lu) })

  # Leaderboards
  lb_data <- reactive({
    d <- ALL |> filter(year>=input$lb_years[1], year<=input$lb_years[2])
    if (input$lb_pos!="All") d <- d |> filter(position==input$lb_pos)
    if (input$lb_metric=="days") d |> count(player_name, name="value")
    else if (input$lb_metric=="wRC_plus")
      d |> group_by(player_name,year) |> slice_max(asof_date,n=1,with_ties=FALSE) |> ungroup() |>
        group_by(player_name) |> summarise(value=mean(wRC_plus,na.rm=TRUE), .groups="drop")
    else d |> group_by(player_name,year) |> slice_max(asof_date,n=1,with_ties=FALSE) |> ungroup() |>
        group_by(player_name) |> summarise(value=sum(.data[[input$lb_metric]],na.rm=TRUE), .groups="drop")
  })
  output$lb_title <- renderText({
    lbl<-c(days="Days in Optimal Lineup",WPA="Total WPA",Off="Total Off",wRC="Total wRC",wRC_plus="Average wRC+")[input$lb_metric]
    sprintf("Top %d · %s · %s · %d–%d", input$lb_n, lbl,
            if(input$lb_pos=="All")"all positions" else input$lb_pos, input$lb_years[1], input$lb_years[2]) })
  output$lb_table <- renderDT({
    d <- lb_data() |> arrange(desc(value)) |> head(input$lb_n) |>
      mutate(Rank=row_number()) |> select(Rank, Player=player_name, Value=value)
    dt <- datatable(d, rownames=FALSE, class="compact stripe hover",
      options=list(dom="tp", pageLength=25, columnDefs=list(list(className="dt-center",targets="_all")))) |>
      formatRound("Value", if(input$lb_metric=="days") 0 else 1)
    heat(dt, "Value", d, lowc="#ffffff", highc="#bcd9ec")
  })

  # Explorer
  player_seasons <- reactive({ req(input$pl_player)
    ALL |> filter(player_name==input$pl_player) |> group_by(year) |>
      slice_max(asof_date,n=1,with_ties=FALSE) |> ungroup() |> arrange(year) })
  output$pl_days <- renderText({ req(input$pl_player); as.character(sum(ALL$player_name==input$pl_player,na.rm=TRUE)) })
  output$pl_peakwpa <- renderText({ ps<-player_seasons(); req(nrow(ps)>0); sprintf("%.1f", max(ps$WPA,na.rm=TRUE)) })
  output$pl_chart <- renderPlotly({ ps<-player_seasons(); req(nrow(ps)>0); st<-input$pl_stat
    plot_ly(ps, x=~year, y=ps[[st]], type="scatter", mode="lines+markers",
            line=list(color="#13507a",width=2.5), marker=list(color="#13507a",size=7),
            hovertemplate=paste0("%{x}<br>",st,": %{y:.2f}<extra></extra>")) |>
      layout(xaxis=list(title="Season",gridcolor="#eef1f5"),
             yaxis=list(title=st,gridcolor="#eef1f5"),
             paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)",
             font=list(color="#1a2230", family="Inter")) })

  # Validation
  vsum <- function(s){ if(is.null(VALID)) return(c(0,0)); d<-VALID|>filter(suite==s); c(sum(d$status=="PASS"),nrow(d)) }
  output$val_basic <- renderText({ s<-vsum("Basic"); sprintf("%d / %d passed", s[1],s[2]) })
  output$val_adv   <- renderText({ s<-vsum("Advanced"); sprintf("%d / %d passed", s[1],s[2]) })
  output$val_grade <- renderText({ if(is.null(VALID)) return("—")
    ps<-sum(VALID$status=="PASS"); if(ps==nrow(VALID)) "A+ ELITE" else if(ps>=nrow(VALID)-1) "A" else "B" })
  vdt <- function(s){ if(is.null(VALID)) return(datatable(data.frame(Note="Run backtests.")))
    d <- VALID|>filter(suite==s)|>transmute(Test=test,Dimension=dimension,Result=value,Threshold=threshold,Status=status,Detail=detail)
    datatable(d, rownames=FALSE, class="compact stripe hover",
      options=list(dom="t",paging=FALSE,ordering=FALSE,
                   columnDefs=list(list(className="dt-center",targets=c(0,2,3,4)),list(width="38%",targets=5)))) |>
      formatStyle("Status", color=styleEqual(c("PASS","FAIL"),c("#3ddc97","#ff5d5d")), fontWeight="bold") }
  output$val_basic_tbl <- renderDT(vdt("Basic"))
  output$val_adv_tbl   <- renderDT(vdt("Advanced"))
}

shinyApp(ui, server)
