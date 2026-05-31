## 00_setup.R
## Installs and loads required packages. Run once per machine; idempotent.

required_pkgs <- c(
  "tidyverse",    # data wrangling
  "lubridate",    # dates
  "yaml",         # config
  "data.table",   # fast PBP joins
  "arrow",        # parquet caching
  "lpSolve",      # assignment-problem lineup optimizer
  "Lahman",       # season-level historical stats
  "baseballr",    # FanGraphs + Retrosheet wrappers
  "fs",           # filesystem
  "glue",         # string interp
  "progressr",    # progress bars over long loops
  "here",         # project-root-aware paths
  "slider",       # rolling-window aggregation for trailing-30 stats
  "retrosheet",   # Retrosheet event-file downloader + parser
  "clue",         # Hungarian-algorithm assignment solver (replaces lpSolve)
  "zoo",          # rolling-window smoothing for park-factor stabilization
  "shiny",        # dashboard framework
  "bslib",        # modern Bootstrap theming for Shiny
  "bsicons",      # icons for value boxes
  "DT",           # interactive data tables
  "plotly"        # interactive charts
)

install_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    cran_pkgs <- setdiff(missing, "baseballr")
    if (length(cran_pkgs)) install.packages(cran_pkgs, repos = "https://cloud.r-project.org")
    if ("baseballr" %in% missing) {
      if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
      remotes::install_github("BillPetti/baseballr")
    }
  }
}

load_pkgs <- function(pkgs) invisible(lapply(pkgs, library, character.only = TRUE))

setup_engine <- function() {
  install_missing(required_pkgs)
  load_pkgs(required_pkgs)
  invisible(TRUE)
}

# Read config.yml from project root.
read_config <- function(root = here::here()) {
  if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
  yaml::read_yaml(file.path(root, "config.yml"))
}
