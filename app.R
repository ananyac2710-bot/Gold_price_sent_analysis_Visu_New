# ==============================================================================
# Gold Market Sentiment Analysis - Interactive R Shiny Dashboard
# ==============================================================================
# Run:  Rscript -e "shiny::runApp('app.R', port = 8502)"
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(tidyverse)
  library(ggplot2)
  library(scales)
  library(gridExtra)
  library(corrplot)
  library(GGally)
  library(plotly)
  library(rmarkdown)
  library(knitr)
  library(kableExtra)
  library(DT)
  library(lubridate)
  library(randomForest)
  library(xgboost)
  library(pROC)
  library(PRROC)
  library(htmlwidgets)
})

# Resolve app directory robustly
app_dir <- normalizePath(".", winslash = "/", mustWork = FALSE)

# Load modular components
source(file.path(app_dir, "R", "data_validation.R"), local = TRUE)
source(file.path(app_dir, "R", "gold_market_analysis.R"), local = TRUE)
source(file.path(app_dir, "R", "insights_generator.R"), local = TRUE)
source(file.path(app_dir, "R", "modeling.R"), local = TRUE)

# -- Colour palette ------------------------------------------------------------
SENTIMENT_COLOURS <- c(
  "positive" = "#27ae60",
  "neutral"  = "#f39c12",
  "none"     = "#95a5a6",
  "negative" = "#c0392b"
)
GOLD_AMBER   <- "#e8b923"
UP_GREEN     <- "#27ae60"
DOWN_RED     <- "#c0392b"
CONST_ORANGE <- "#f39c12"
PAST_BLUE    <- "#2980b9"
FUTURE_ORG   <- "#e67e22"

# -- Default datasets ----------------------------------------------------------
DATA_PATHS <- c(
  file.path(app_dir, "data", "gold-dataset-sinha-khandait.csv"),
  file.path(app_dir, "data", "gold_dataset.csv")
)

load_default_dataset <- function() {
  for (p in DATA_PATHS) {
    if (file.exists(p)) {
      raw <- readr::read_csv(p, show_col_types = FALSE)
      return(validate_and_clean_gold_df(raw, source_name = basename(p)))
    }
  }
  list(valid = FALSE, data = NULL, errors = "Default dataset not found in data/.", warnings = character(0), report = NULL)
}

initial_bundle <- load_default_dataset()
initial_df     <- initial_bundle$data
gold_prices_df <- load_gold_prices(app_dir)

# -- UI helper functions -------------------------------------------------------
kpi_card_ui <- function(label, value, sub = "") {
  sub_tag <- if (nzchar(sub)) div(class = "kpi-sub", sub) else NULL
  div(
    class = "kpi-card",
    div(class = "kpi-label", HTML(gsub("\n", "<br/>", label))),
    div(class = "kpi-value", value),
    sub_tag
  )
}

insight_box_ui <- function(text) {
  div(class = "insight-box", HTML(text))
}

plot_note_ui <- function(text) {
  div(class = "plot-note", HTML(text))
}

section_header_ui <- function(text) {
  div(class = "section-header", text)
}

styled_kable <- function(df) {
  HTML(
    kable(df, format = "html", escape = TRUE, table.attr = 'class="dark-table"') %>%
      kable_styling(full_width = TRUE, bootstrap_options = c("condensed", "hover"))
  )
}

dark_ggplot_theme <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      text              = element_text(family = "sans", colour = "#ecf0f1"),
      plot.title        = element_text(colour = "#ecf0f1", face = "bold", size = 15),
      axis.title        = element_text(colour = "#ecf0f1", face = "bold", size = 12.5),
      axis.text         = element_text(colour = "#aab4be", size = 11.5),
      panel.background  = element_rect(fill = "transparent", colour = NA),
      plot.background   = element_rect(fill = "transparent", colour = NA),
      panel.grid.major  = element_line(colour = "rgba(255,255,255,0.08)"),
      panel.grid.minor  = element_blank(),
      legend.background = element_rect(fill = "rgba(26,26,46,0.85)", colour = "#2c3e50"),
      legend.text       = element_text(colour = "#ecf0f1", size = 11.5),
      legend.title      = element_text(colour = "#ecf0f1", size = 11.5),
      strip.background  = element_rect(fill = "#16213e", colour = "#2c3e50"),
      strip.text        = element_text(colour = "#e8b923", face = "bold", size = 11.5)
    )
}

style_plotly <- function(p, height = 420) {
  p %>%
    layout(
      height        = height,
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "Inter, sans-serif", size = 13.5, color = "#ecf0f1"),
      margin        = list(l = 55, r = 20, t = 55, b = 45),
      legend        = list(
        bgcolor     = "rgba(26,26,46,0.85)",
        bordercolor = "#2c3e50",
        borderwidth = 1,
        font        = list(size = 12.5, color = "#ecf0f1")
      ),
      xaxis = list(gridcolor = "rgba(255,255,255,0.08)", zeroline = FALSE),
      yaxis = list(gridcolor = "rgba(255,255,255,0.08)", zeroline = FALSE)
    ) %>%
    config(displayModeBar = "hover", displaylogo = FALSE)
}

chart_card_footer <- function(note_id, dl_id) {
  div(
    style = "margin-bottom:0.8rem;",
    uiOutput(note_id),
    div(
      style = "text-align:right;margin-top:-0.4rem;margin-bottom:0.5rem;",
      downloadButton(dl_id, "Download Chart (PNG)", class = "btn-chart-dl")
    )
  )
}

# -- Custom CSS ----------------------------------------------------------------
custom_css <- HTML("
@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700;900&display=swap');

html {
  background-color: #0f0f1a !important;
  color: #ecf0f1 !important;
  font-family: 'Inter', sans-serif !important;
  font-size: 16px !important;
  margin: 0;
  padding: 0;
}

body {
  background-color: #0f0f1a !important;
  color: #ecf0f1 !important;
  font-family: 'Inter', sans-serif !important;
  font-size: 15.5px !important;
  line-height: 1.6 !important;
  margin: 0;
  padding: 0;
}

.app-wrapper {
  display: flex;
  min-height: 100vh;
}

.sidebar-panel {
  width: 310px;
  min-width: 310px;
  background: linear-gradient(180deg, #1a1a2e 0%, #16213e 100%);
  border-right: 1px solid #2c3e50;
  padding: 1.3rem 1.15rem;
  color: #bdc3c7;
  font-size: 0.94rem;
  box-sizing: border-box;
  transition: all 0.2s ease;
}

.sidebar-panel.collapsed {
  display: none;
}

.sidebar-panel h2 {
  color: #ecf0f1;
  font-size: 1.5rem;
  font-weight: 700;
  margin-top: 0;
}

.sidebar-panel h3 {
  color: #ecf0f1;
  font-size: 1.12rem;
  font-weight: 700;
}

.sidebar-panel hr {
  border-color: #2c3e50;
  margin: 0.9rem 0;
}

.main-panel {
  flex: 1;
  padding: 1.4rem 2.3rem;
  background-color: #0f0f1a;
  overflow-x: hidden;
  font-size: 1rem;
}
.main-panel h3 {
  font-size: 1.45rem;
  font-weight: 700;
  color: #ecf0f1;
}
.main-panel h4 {
  font-size: 1.18rem;
  font-weight: 700;
  color: #ecf0f1;
}

.topbar-row {
  display: flex;
  align-items: center;
  justify-content: space-between;
  margin-bottom: 0.8rem;
  gap: 0.8rem;
  flex-wrap: wrap;
}

.btn-sidebar-toggle {
  background-color: #16213e !important;
  color: #e8b923 !important;
  border: 1px solid #2c3e50 !important;
  border-radius: 8px !important;
  padding: 0.38rem 0.85rem !important;
  font-weight: 600 !important;
  font-size: 0.88rem !important;
}
.btn-sidebar-toggle:hover {
  border-color: #e8b923 !important;
  background-color: rgba(232, 185, 35, 0.14) !important;
}

.count-badge {
  background: rgba(232, 185, 35, 0.14);
  border: 1px solid #e8b923;
  color: #e8b923;
  border-radius: 8px;
  padding: 0.42rem 0.85rem;
  font-weight: 700;
  font-size: 0.88rem;
  display: inline-block;
}

/* Radio & checkbox styling */
.sidebar-panel .shiny-input-radiogroup label,
.sidebar-panel .shiny-input-checkboxgroup label {
  display: flex;
  align-items: center;
  padding: 0.35rem 0.6rem;
  border-radius: 6px;
  color: #ecf0f1;
  font-weight: 500;
  cursor: pointer;
}
.sidebar-panel .shiny-input-radiogroup label:hover,
.sidebar-panel .shiny-input-checkboxgroup label:hover {
  background: rgba(232, 185, 35, 0.12);
}
.sidebar-panel .shiny-input-checkboxgroup input[type='checkbox'] {
  accent-color: #e8b923;
  margin-right: 0.55rem;
}

/* Buttons */
.btn-reset {
  width: 100%;
  background-color: #16213e !important;
  color: #ecf0f1 !important;
  border: 1px solid #e8b923 !important;
  border-radius: 8px !important;
  padding: 0.42rem 0.8rem !important;
  font-weight: 600 !important;
  margin-bottom: 0.7rem !important;
}
.btn-reset:hover {
  background-color: rgba(232, 185, 35, 0.18) !important;
  color: #e8b923 !important;
}

.btn-download {
  background-color: #16213e !important;
  color: #e8b923 !important;
  border: 1px solid #e8b923 !important;
  border-radius: 8px !important;
  padding: 0.45rem 1rem !important;
  font-weight: 600 !important;
}
.btn-download:hover {
  background-color: #e8b923 !important;
  color: #0f0f1a !important;
}

.btn-chart-dl {
  background-color: transparent !important;
  color: #aab4be !important;
  border: 1px solid #2c3e50 !important;
  border-radius: 6px !important;
  padding: 0.22rem 0.6rem !important;
  font-size: 0.75rem !important;
}
.btn-chart-dl:hover {
  color: #e8b923 !important;
  border-color: #e8b923 !important;
}

/* KPI card (compact) */
.kpi-card {
  background: linear-gradient(135deg, #1a1a2e 0%, #16213e 100%);
  border: 1px solid #e8b923;
  border-radius: 10px;
  padding: 0.72rem 0.65rem;
  text-align: center;
  margin-bottom: 0.45rem;
  box-shadow: 0 3px 10px rgba(232, 185, 35, 0.12);
}
.kpi-card .kpi-label {
  font-size: 0.7rem;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: #aab4be;
  margin-bottom: 0.25rem;
}
.kpi-card .kpi-value {
  font-size: 1.5rem;
  font-weight: 700;
  color: #e8b923;
  line-height: 1.1;
}
.kpi-card .kpi-sub {
  font-size: 0.7rem;
  color: #7f8c8d;
  margin-top: 0.2rem;
}

/* Metric box */
.metric-box {
  background: #1a1a2e;
  border: 1px solid #2c3e50;
  border-radius: 8px;
  padding: 0.85rem 1rem;
  margin-bottom: 0.8rem;
}
.metric-box .m-label {
  font-size: 0.88rem;
  color: #aab4be;
}
.metric-box .m-value {
  font-size: 1.85rem;
  font-weight: 700;
  color: #ecf0f1;
}

/* Section header */
.section-header {
  font-size: 1.6rem;
  font-weight: 700;
  color: #e8b923;
  border-bottom: 2px solid #e8b923;
  padding-bottom: 0.3rem;
  margin-top: 1.2rem;
  margin-bottom: 1rem;
}

/* Insight box */
.insight-box {
  background: linear-gradient(135deg, #0f3460 0%, #16213e 100%);
  border-left: 4px solid #e8b923;
  border-radius: 8px;
  padding: 0.9rem 1.15rem;
  margin: 0.6rem 0;
  color: #ecf0f1;
  font-size: 0.96rem;
}

/* Small-font note below each plot */
.plot-note {
  background: rgba(22, 33, 62, 0.72);
  border-left: 3px solid #e8b923;
  border-radius: 6px;
  padding: 0.55rem 0.85rem;
  margin: 0.4rem 0 0.75rem 0;
  color: #aab4be;
  font-size: 0.8rem;
  line-height: 1.45;
}

/* Overview & finding cards */
.overview-card,
.finding-card {
  background: #16213e;
  border: 1px solid #2c3e50;
  border-radius: 10px;
  padding: 1rem 1.25rem;
  margin-bottom: 0.9rem;
}
.overview-card h4,
.finding-card h4 {
  color: #e8b923 !important;
  font-size: 1.08rem !important;
  font-weight: 700;
  margin-top: 0;
  margin-bottom: 0.5rem;
}
.finding-card p,
.overview-card p,
.overview-card ul {
  margin-bottom: 0.45rem;
  color: #ecf0f1;
}

/* Priority text & number highlights */
.hl-gold  { color: #e8b923; font-weight: 700; }
.hl-pos   { color: #2ecc71; font-weight: 700; }
.hl-neg   { color: #e74c3c; font-weight: 700; }
.hl-amber { color: #f39c12; font-weight: 700; }
.hl-blue  { color: #5dade2; font-weight: 700; }

/* Tabs */
.nav-tabs {
  border-bottom: 1px solid #2c3e50 !important;
  margin-bottom: 1rem;
}
.nav-tabs > li > a {
  color: #aab4be !important;
  font-weight: 600 !important;
  font-size: 1rem !important;
  background: transparent !important;
  border: none !important;
}
.nav-tabs > li.active > a,
.nav-tabs > li.active > a:hover,
.nav-tabs > li.active > a:focus {
  color: #e8b923 !important;
  background: transparent !important;
  border: none !important;
  border-bottom: 2px solid #e8b923 !important;
}

/* Dark tables (kableExtra) */
.dark-table {
  width: 100%;
  background-color: #16213e !important;
  color: #ecf0f1 !important;
  font-size: 0.94rem !important;
  border-collapse: collapse;
  border-radius: 8px;
  overflow: hidden;
  margin-bottom: 1rem;
}
.dark-table th {
  background-color: #1a1a2e !important;
  color: #e8b923 !important;
  border-bottom: 1px solid #2c3e50 !important;
  padding: 0.6rem 0.8rem !important;
  text-align: left;
}
.dark-table td {
  border-top: 1px solid #2c3e50 !important;
  padding: 0.5rem 0.8rem !important;
  color: #ecf0f1 !important;
}
.dark-table tbody tr,
.dark-table.table-hover > tbody > tr {
  background-color: #16213e !important;
}
.dark-table.table-hover > tbody > tr:hover,
.dark-table.table-hover > tbody > tr:hover > td,
.dark-table.table-hover > tbody > tr:hover > th,
.dark-table tbody tr:hover,
.dark-table tbody tr:hover > td {
  background-color: #24345a !important;
  color: #ffffff !important;
}

/* DT dark styling */
.dataTables_wrapper {
  color: #ecf0f1 !important;
  font-size: 0.94rem !important;
}
table.dataTable {
  background-color: #16213e !important;
  color: #ecf0f1 !important;
}
table.dataTable thead th {
  background-color: #1a1a2e !important;
  color: #e8b923 !important;
  border-bottom: 1px solid #2c3e50 !important;
}
table.dataTable tbody tr,
table.dataTable.stripe tbody tr.odd,
table.dataTable.display tbody tr.odd,
table.dataTable.display tbody tr.odd > .sorting_1,
table.dataTable.order-column.stripe tbody tr.odd > .sorting_1 {
  background-color: #16213e !important;
  color: #ecf0f1 !important;
}
table.dataTable.stripe tbody tr.even,
table.dataTable.display tbody tr.even,
table.dataTable.display tbody tr.even > .sorting_1,
table.dataTable.order-column.stripe tbody tr.even > .sorting_1 {
  background-color: #1a2642 !important;
  color: #ecf0f1 !important;
}
table.dataTable tbody tr:hover,
table.dataTable tbody tr:hover > td,
table.dataTable.hover tbody tr:hover,
table.dataTable.display tbody tr:hover,
table.dataTable.display tbody tr:hover > .sorting_1,
table.dataTable.order-column.hover tbody tr:hover > .sorting_1 {
  background-color: #24345a !important;
  color: #ffffff !important;
}
.dataTables_wrapper .dataTables_filter input,
.dataTables_wrapper .dataTables_length select {
  background-color: #1a1a2e !important;
  color: #ecf0f1 !important;
  border: 1px solid #2c3e50 !important;
}
.dataTables_wrapper .dataTables_info,
.dataTables_wrapper .dataTables_paginate .paginate_button {
  color: #aab4be !important;
}

/* Text inputs & selectize */
.form-control, .selectize-input {
  background-color: #1a1a2e !important;
  color: #ecf0f1 !important;
  border: 1px solid #2c3e50 !important;
}
.selectize-dropdown {
  background-color: #16213e !important;
  color: #ecf0f1 !important;
  border: 1px solid #2c3e50 !important;
}
.selectize-input > div {
  background: #e8b923 !important;
  color: #0f0f1a !important;
  font-weight: 600 !important;
}

/* Status alerts */
.alert-warn-dark {
  background: rgba(243, 156, 18, 0.15);
  border-left: 4px solid #f39c12;
  color: #ecf0f1;
  padding: 1rem 1.2rem;
  border-radius: 8px;
  margin: 1rem 0;
}
.alert-err-dark {
  background: rgba(192, 57, 43, 0.18);
  border-left: 4px solid #e74c3c;
  color: #ecf0f1;
  padding: 1rem 1.2rem;
  border-radius: 8px;
  margin: 1rem 0;
}
.alert-ok-dark {
  background: rgba(39, 174, 96, 0.15);
  border-left: 4px solid #27ae60;
  color: #ecf0f1;
  padding: 0.9rem 1.2rem;
  border-radius: 8px;
  margin: 0.8rem 0;
}

@media (max-width: 900px) {
  .app-wrapper { flex-direction: column; }
  .sidebar-panel { width: 100%; min-width: 100%; border-right: none; border-bottom: 1px solid #2c3e50; }
  .main-panel { padding: 1.1rem 1rem; }
}
")

# ==============================================================================
# UI
# ==============================================================================
ui <- fluidPage(
  tags$head(
    tags$title("Gold Market Sentiment Analysis"),
    tags$style(custom_css),
    tags$script(HTML("
      Shiny.addCustomMessageHandler('toggleSidebar', function(collapsed) {
        var sb = document.getElementById('sidebar_container');
        if (sb) {
          if (collapsed) sb.classList.add('collapsed');
          else sb.classList.remove('collapsed');
        }
      });
    "))
  ),
  div(
    class = "app-wrapper",
    # ── SIDEBAR ────────────────────────────────────────────────────────────────
    div(
      id    = "sidebar_container",
      class = "sidebar-panel",
      h2("Gold Sentiment"),
      tags$strong("Dashboard Navigation"),
      tags$hr(),
      radioButtons(
        inputId  = "page",
        label    = NULL,
        choices  = c(
          "Home / Overview",
          "Data Exploration",
          "Analysis & Visualisations",
          "Model Performance & Evaluation",
          "Insights & Conclusions",
          "Methodology & Data Sources"
        ),
        selected = "Home / Overview"
      ),
      tags$hr(),
      h3("Dataset Source"),
      fileInput("uploaded_csv", "Upload Custom CSV (optional)", accept = c(".csv")),
      uiOutput("reset_default_btn_ui"),
      uiOutput("dataset_status_ui"),
      conditionalPanel(
        condition = "input.page == 'Analysis & Visualisations'",
        tags$hr(),
        h3("Global Filters"),
        uiOutput("sidebar_record_count_ui"),
        tags$p(style = "font-size:0.84rem;color:#7f8c8d;margin-top:0.4rem;", "Applied to visualisations"),
        actionButton("reset_filters", "Reset Filters", class = "btn-reset"),
        sliderInput(
          inputId = "year_range",
          label   = "Year range",
          min     = if (!is.null(initial_df) && nrow(initial_df) > 0) min(initial_df$Year, na.rm = TRUE) else 2000,
          max     = if (!is.null(initial_df) && nrow(initial_df) > 0) max(initial_df$Year, na.rm = TRUE) else 2019,
          value   = c(
            if (!is.null(initial_df) && nrow(initial_df) > 0) min(initial_df$Year, na.rm = TRUE) else 2000,
            if (!is.null(initial_df) && nrow(initial_df) > 0) max(initial_df$Year, na.rm = TRUE) else 2019
          ),
          step    = 1,
          sep     = ""
        ),
        checkboxGroupInput(
          inputId  = "sent_classes",
          label    = "Sentiment classes",
          choices  = SENTIMENT_LEVELS,
          selected = SENTIMENT_LEVELS
        ),
        selectInput("filter_asset_comp", "Asset Comparison",
                    choices = c("All" = "all", "Present (1)" = "1", "Absent (0)" = "0"), selected = "all"),
        selectInput("filter_past_info", "Past Information",
                    choices = c("All" = "all", "Present (1)" = "1", "Absent (0)" = "0"), selected = "all"),
        selectInput("filter_future_info", "Future Information",
                    choices = c("All" = "all", "Present (1)" = "1", "Absent (0)" = "0"), selected = "all")
      ),
      tags$hr(),
      tags$small(
        style = "font-size:0.84rem;line-height:1.5;display:block;",
        HTML("Default: <em>Sinha &amp; Khandait</em><br/>Historical Prices: COMEX Gold (GC=F)")
      )
    ),

    # ── MAIN CONTENT ──────────────────────────────────────────────────────────
    div(
      class = "main-panel",
      div(
        class = "topbar-row",
        actionButton("toggle_sidebar_btn", "Hide / Show Sidebar", class = "btn-sidebar-toggle"),
        uiOutput("topbar_record_badge_ui")
      ),
      uiOutput("page_content"),
      tags$hr(style = "border-color:#2c3e50;margin-top:2rem;"),
      div(
        style = "text-align:center;color:#7f8c8d;font-size:0.88rem;padding-bottom:1rem;",
        HTML("Gold Market Sentiment Analysis Dashboard &nbsp;|&nbsp; Built with R, Shiny, Plotly &amp; R Markdown")
      )
    )
  )
)

# ==============================================================================
# SERVER
# ==============================================================================
server <- function(input, output, session) {

  rv <- reactiveValues(
    bundle        = initial_bundle,
    is_custom     = FALSE,
    sidebar_hide  = FALSE,
    last_err      = NULL
  )

  observeEvent(input$toggle_sidebar_btn, {
    rv$sidebar_hide <- !rv$sidebar_hide
    session$sendCustomMessage("toggleSidebar", rv$sidebar_hide)
  })

  output$reset_default_btn_ui <- renderUI({
    if (isTRUE(rv$is_custom)) {
      actionButton("reset_default_data", "Revert to Default Dataset", class = "btn-reset")
    }
  })

  output$dataset_status_ui <- renderUI({
    b <- rv$bundle
    if (!is.null(rv$last_err)) {
      return(div(class = "alert-err-dark", style = "font-size:0.82rem;padding:0.6rem;", rv$last_err))
    }
    if (!is.null(b$data)) {
      div(
        style = "font-size:0.82rem;color:#aab4be;margin-top:0.2rem;",
        HTML(sprintf("Active: <span class='hl-gold'>%s</span><br/>Valid rows: <span class='hl-pos'>%s</span> / %s",
                     b$report$source_name, comma(b$report$clean_rows), comma(b$report$raw_rows)))
      )
    }
  })

  observeEvent(input$uploaded_csv, {
    req(input$uploaded_csv)
    tryCatch({
      df_up <- readr::read_csv(input$uploaded_csv$datapath, show_col_types = FALSE)
      res <- validate_and_clean_gold_df(df_up, source_name = input$uploaded_csv$name)
      if (!isTRUE(res$valid)) {
        rv$last_err <- res$errors
        showNotification(res$errors, type = "error", duration = 8)
      } else {
        rv$bundle    <- res
        rv$is_custom <- TRUE
        rv$last_err  <- NULL
        yr_min <- min(res$data$Year, na.rm = TRUE)
        yr_max <- max(res$data$Year, na.rm = TRUE)
        updateSliderInput(session, "year_range", min = yr_min, max = yr_max, value = c(yr_min, yr_max))
        updateCheckboxGroupInput(session, "sent_classes", selected = SENTIMENT_LEVELS)
        updateSelectInput(session, "filter_asset_comp", selected = "all")
        updateSelectInput(session, "filter_past_info", selected = "all")
        updateSelectInput(session, "filter_future_info", selected = "all")
        showNotification(sprintf("Loaded %s (%s valid rows).", res$report$source_name, comma(res$report$clean_rows)),
                         type = "message")
      }
    }, error = function(e) {
      rv$last_err <- paste("CSV parse error:", e$message)
      showNotification(rv$last_err, type = "error", duration = 8)
    })
  })

  observeEvent(input$reset_default_data, {
    rv$bundle    <- initial_bundle
    rv$is_custom <- FALSE
    rv$last_err  <- NULL
    if (!is.null(initial_bundle$data)) {
      yr_min <- min(initial_bundle$data$Year, na.rm = TRUE)
      yr_max <- max(initial_bundle$data$Year, na.rm = TRUE)
      updateSliderInput(session, "year_range", min = yr_min, max = yr_max, value = c(yr_min, yr_max))
      updateCheckboxGroupInput(session, "sent_classes", selected = SENTIMENT_LEVELS)
      updateSelectInput(session, "filter_asset_comp", selected = "all")
      updateSelectInput(session, "filter_past_info", selected = "all")
      updateSelectInput(session, "filter_future_info", selected = "all")
    }
  })

  observeEvent(input$reset_filters, {
    df <- rv$bundle$data
    req(df)
    yr_min <- min(df$Year, na.rm = TRUE)
    yr_max <- max(df$Year, na.rm = TRUE)
    updateSliderInput(session, "year_range", value = c(yr_min, yr_max))
    updateCheckboxGroupInput(session, "sent_classes", selected = SENTIMENT_LEVELS)
    updateSelectInput(session, "filter_asset_comp", selected = "all")
    updateSelectInput(session, "filter_past_info", selected = "all")
    updateSelectInput(session, "filter_future_info", selected = "all")
  })

  active_df <- reactive({
    rv$bundle$data
  })

  merged_market_df <- reactive({
    df <- active_df()
    join_headlines_with_prices(df, gold_prices_df)
  })

  market_stats_all <- reactive({
    compute_market_return_stats(merged_market_df())
  })

  filtered_df <- reactive({
    df <- active_df()
    if (is.null(df)) return(NULL)
    if (identical(input$page, "Analysis & Visualisations")) {
      if (!is.null(input$year_range) && length(input$year_range) == 2) {
        df <- df %>% filter(Year >= input$year_range[1], Year <= input$year_range[2])
      }
      sents <- input$sent_classes
      if (is.null(sents)) sents <- character(0)
      df <- df %>% filter(as.character(Sentiment) %in% sents)

      if (!is.null(input$filter_asset_comp) && input$filter_asset_comp != "all") {
        df <- df %>% filter(Asset_Comparison == as.integer(input$filter_asset_comp))
      }
      if (!is.null(input$filter_past_info) && input$filter_past_info != "all") {
        df <- df %>% filter(Past_Info == as.integer(input$filter_past_info))
      }
      if (!is.null(input$filter_future_info) && input$filter_future_info != "all") {
        df <- df %>% filter(Future_Info == as.integer(input$filter_future_info))
      }
    }
    df
  })

  filtered_market_df <- reactive({
    df <- filtered_df()
    join_headlines_with_prices(df, gold_prices_df)
  })

  filtered_market_stats <- reactive({
    compute_market_return_stats(filtered_market_df())
  })

  dynamic_insights <- reactive({
    generate_dynamic_insights(active_df(), market_stats_all())
  })

  dynamic_notes <- reactive({
    generate_dynamic_plot_notes(filtered_df())
  })

  model_results <- reactive({
    m_df <- merged_market_df()
    tgt <- if (!is.null(input$model_target)) input$model_target else "next_day_market"
    run_chronological_models(m_df, target_mode = tgt, train_frac = 0.8)
  })

  output$sidebar_record_count_ui <- renderUI({
    df_all <- active_df()
    df_flt <- filtered_df()
    if (is.null(df_all)) return(NULL)
    div(class = "count-badge",
        sprintf("Filtered: %s / %s", comma(nrow(df_flt)), comma(nrow(df_all))))
  })

  output$topbar_record_badge_ui <- renderUI({
    df_all <- active_df()
    df_flt <- filtered_df()
    if (is.null(df_all)) return(NULL)
    if (identical(input$page, "Analysis & Visualisations")) {
      div(class = "count-badge",
          sprintf("Showing %s of %s valid headlines (%s–%s)",
                  comma(nrow(df_flt)), comma(nrow(df_all)),
                  ifelse(nrow(df_flt) > 0, min(df_flt$Year), "-"),
                  ifelse(nrow(df_flt) > 0, max(df_flt$Year), "-")))
    } else {
      div(class = "count-badge",
          sprintf("Active Dataset: %s valid headlines", comma(nrow(df_all))))
    }
  })

  # ── Page Router ─────────────────────────────────────────────────────────────
  output$page_content <- renderUI({
    req(input$page)
    if (input$page == "Home / Overview") {
      render_home_ui(active_df(), rv$bundle$report, market_stats_all())
    } else if (input$page == "Data Exploration") {
      render_exploration_ui(active_df(), rv$bundle$report)
    } else if (input$page == "Analysis & Visualisations") {
      render_analysis_ui(active_df())
    } else if (input$page == "Model Performance & Evaluation") {
      render_modeling_ui()
    } else if (input$page == "Insights & Conclusions") {
      render_insights_ui(active_df(), dynamic_insights())
    } else {
      render_methodology_ui()
    }
  })

  # ── HOME / OVERVIEW UI ──────────────────────────────────────────────────────
  render_home_ui <- function(df_kpi, val_rep, m_stats) {
    methodology_tbl <- tibble(
      Stage = c("Data Validation", "Univariate / Bivariate / Multivariate EDA",
                "Market Return Analysis", "Chronological ML Evaluation"),
      Purpose = c(
        "Required-column, date, sentiment, duplicate, and missing-value audit",
        "Headline polarity, volume, binary indicators, and correlation structure",
        "Same-day vs. 1d/3d/7d COMEX gold returns and significance testing",
        "Chronological 80/20 Logistic Regression, Random Forest, and XGBoost"
      )
    )

    if (!is.null(df_kpi) && nrow(df_kpi) > 0) {
      total_n  <- comma(nrow(df_kpi))
      yr_span  <- paste0(min(df_kpi$Year), "–", max(df_kpi$Year))
      pos_pct  <- sprintf("%.1f%%", mean(as.character(df_kpi$Sentiment) == "positive", na.rm = TRUE) * 100)
      neg_pct  <- sprintf("%.1f%%", mean(as.character(df_kpi$Sentiment) == "negative", na.rm = TRUE) * 100)
      neu_pct  <- sprintf("%.1f%%", mean(as.character(df_kpi$Sentiment) == "neutral",  na.rm = TRUE) * 100)
      pos_sub  <- df_kpi %>% filter(as.character(Sentiment) == "positive")
      pos_up   <- if (nrow(pos_sub) > 0) sprintf("%.1f%%", mean(pos_sub$Price_Up == 1, na.rm = TRUE) * 100) else "N/A"
      fut_pct  <- sprintf("%.1f%%", mean(df_kpi$Future_Info == 1, na.rm = TRUE) * 100)
      past_pct <- sprintf("%.1f%%", mean(df_kpi$Past_Info == 1,   na.rm = TRUE) * 100)
      c_ud     <- safe_pair_cor(df_kpi, "Price_Up", "Price_Down")
      c_pf     <- safe_pair_cor(df_kpi, "Past_Info", "Future_Info")
      corr_ud  <- fmt_r(c_ud)
      corr_pf  <- fmt_r(c_pf)
      raw_n    <- if (!is.null(val_rep)) comma(val_rep$raw_rows) else total_n
      inv_dt_n <- if (!is.null(val_rep)) comma(val_rep$invalid_date_count) else "0"
      miss_n   <- if (!is.null(val_rep)) comma(sum(val_rep$raw_missing_tbl$Missing)) else "0"
      date_rng <- paste0(format(min(df_kpi$Date), "%b %Y"), " – ", format(max(df_kpi$Date), "%b %Y"))
      n_years  <- as.integer(max(df_kpi$Year) - min(df_kpi$Year) + 1)
    } else {
      total_n <- "0"; yr_span <- "-"; pos_pct <- "-"; neg_pct <- "-"; neu_pct <- "-"
      pos_up <- "-"; fut_pct <- "-"; past_pct <- "-"; corr_ud <- "-"; corr_pf <- "-"
      raw_n <- "0"; inv_dt_n <- "0"; miss_n <- "0"; date_rng <- "-"; n_years <- 0
    }

    next_day_str <- if (!is.null(m_stats) && !is.na(m_stats$next_day_acc)) sprintf("%.1f%%", m_stats$next_day_acc) else "N/A"
    same_day_str <- if (!is.null(m_stats) && !is.na(m_stats$same_day_acc)) sprintf("%.1f%%", m_stats$same_day_acc) else "N/A"

    meth_cards <- list(
      list("01", "Data Validation", "Schema checks, malformed-date removal, invalid sentiment detection, and duplicate auditing"),
      list("02", "Exploratory Analysis", "Dynamic Univariate, Bivariate, and Multivariate visualisations with live filtered statistics"),
      list("03", "Real Market Returns", "Matching headlines to historical COMEX Gold (GC=F) closes for Same-Day, 1d, 3d, and 7d returns"),
      list("04", "Chronological ML", "Out-of-sample Logistic Regression, Random Forest, and XGBoost without future-data leakage")
    )

    tagList(
      div(
        style = "text-align:center;padding:0.8rem 0 0.4rem;",
        h1(style = "color:#e8b923;font-size:2.45rem;margin:0;font-weight:700;", "Gold Market Sentiment Analysis"),
        p(style = "color:#aab4be;font-size:1.15rem;margin-top:0.3rem;", "A News-Driven Approach to Price Direction Prediction")
      ),
      tags$hr(style = "border-color:#2c3e50;"),
      section_header_ui("Project Overview"),
      fluidRow(
        column(
          7,
          div(
            class = "overview-card",
            h4("Objective"),
            tags$p(HTML(sprintf("Investigate whether <em>headline semantics</em> — sentiment polarity, information time-horizon, and comparative asset framing — explain contemporaneous moves and predict future <span class='hl-gold'>gold price direction</span> across <span class='hl-gold'>%s</span> validated headlines.", total_n))),
            h4("Problem Statement"),
            tags$p(HTML("Headline annotation alignment measures internal label consistency, not future trading performance. This dashboard pairs the annotated news corpus with <span class='hl-gold'>real historical COMEX gold prices</span> to test same-day vs. multi-day forward returns and evaluate <span class='hl-blue'>chronological ML models</span>.")),
            h4("Methodology"),
            styled_kable(methodology_tbl)
          )
        ),
        column(
          5,
          div(
            class = "overview-card",
            h4("Dataset Highlights"),
            tags$ul(
              tags$li(HTML(sprintf("<span class='hl-gold'>%s</span> valid headlines (<span class='hl-blue'>%s</span> raw, <span class='hl-amber'>%s</span> invalid dates removed)", total_n, raw_n, inv_dt_n))),
              tags$li(HTML(sprintf("<span class='hl-blue'>%s</span> (<span class='hl-gold'>%d</span> calendar years)", date_rng, n_years))),
              tags$li(HTML(sprintf("<span class='hl-gold'>%d</span> columns, <span class='hl-pos'>%s</span> missing cells in raw input", ncol(df_kpi), miss_n))),
              tags$li(HTML("<span class='hl-gold'>4</span> sentiment classes &amp; <span class='hl-gold'>6</span> binary indicator features"))
            )
          ),
          div(
            class = "overview-card",
            h4("Key Events & Market Benchmark"),
            tags$ul(
              tags$li(HTML("<span class='hl-neg'>2008</span> Global Financial Crisis &amp; <span class='hl-gold'>2011</span> Gold Peak")),
              tags$li(HTML("<span class='hl-neg'>Post-2013</span> Bear Market &amp; <span class='hl-amber'>2016–2018</span> Volatility")),
              tags$li(HTML(sprintf("Same-day market match: <span class='hl-gold'>%s</span> vs. Next-day accuracy: <span class='hl-blue'>%s</span>", same_day_str, next_day_str)))
            )
          )
        )
      ),
      tags$hr(style = "border-color:#2c3e50;"),
      section_header_ui("Key Performance Indicators"),
      fluidRow(
        column(2, kpi_card_ui("Valid Headlines", total_n, yr_span)),
        column(2, kpi_card_ui("Positive Sentiment", pos_pct, "Bullish share")),
        column(3, kpi_card_ui("Negative Sentiment", neg_pct, "Bearish share")),
        column(3, kpi_card_ui("Headline Label Match", pos_up, "Pos -> Price_Up (text)")),
        column(2, kpi_card_ui("Next-Day Market Acc", next_day_str, "Actual GC=F close"))
      ),
      fluidRow(
        column(3, kpi_card_ui("Past Info Prevalence", past_pct, "Retrospective cues")),
        column(3, kpi_card_ui("Future Info Cues", fut_pct, "Forward-looking cues")),
        column(3, kpi_card_ui("Corr: Up<->Down", corr_ud, "Directional exclusivity")),
        column(3, kpi_card_ui("Corr: Past<->Future", corr_pf, "Temporal exclusivity"))
      ),
      tags$hr(style = "border-color:#2c3e50;"),
      section_header_ui("Methodology Summary"),
      fluidRow(
        lapply(meth_cards, function(m) {
          column(
            3,
            div(
              style = "background:#16213e;border:1px solid #2c3e50;border-radius:10px;padding:1rem;text-align:center;height:205px;display:flex;flex-direction:column;justify-content:center;margin-bottom:0.8rem;",
              div(style = "font-size:2.1rem;color:#e8b923;font-weight:900;", m[[1]]),
              div(style = "font-size:1.1rem;font-weight:700;color:#ecf0f1;margin:0.4rem 0;", m[[2]]),
              div(style = "font-size:0.86rem;color:#aab4be;", m[[3]])
            )
          )
        })
      )
    )
  }

  # ── DATA EXPLORATION UI ─────────────────────────────────────────────────────
  render_exploration_ui <- function(df, val_rep) {
    if (is.null(df) || nrow(df) == 0) {
      return(tagList(
        section_header_ui("Data Exploration"),
        div(class = "alert-warn-dark", "No valid dataset loaded. Upload a valid CSV from the sidebar.")
      ))
    }

    var_dict <- tibble(
      Variable = c("Date", "News", "Price_Up", "Price_Constant",
                   "Price_Down", "Asset_Comparison", "Past_Info", "Future_Info", "Sentiment"),
      Type = c("Date", "Character", "Binary 0/1", "Binary 0/1",
               "Binary 0/1", "Binary 0/1", "Binary 0/1", "Binary 0/1", "Categorical"),
      Description = c(
        "Publication date of headline",
        "Raw headline text",
        "Headline annotation implies gold price increase (text label)",
        "Headline annotation implies price stability (text label)",
        "Headline annotation implies gold price decrease (text label)",
        "Headline compares gold to another asset",
        "Headline references past price data",
        "Headline references future price outlook",
        "Overall tone: positive / neutral / none / negative"
      )
    )

    bin_cols <- intersect(BINARY_INDICATOR_COLS, names(df))
    prev_tbl <- tibble(
      Variable      = bin_cols,
      `Present (1)` = purrr::map_int(bin_cols, ~ sum(df[[.x]] == 1, na.rm = TRUE)),
      `Absent (0)`  = purrr::map_int(bin_cols, ~ sum(df[[.x]] == 0, na.rm = TRUE)),
      `Rate (%)`    = purrr::map_dbl(bin_cols, ~ round(mean(df[[.x]], na.rm = TRUE) * 100, 2))
    )

    sent_tbl <- df %>%
      count(Sentiment, name = "Count") %>%
      mutate(Percent = round(Count / sum(Count) * 100, 2)) %>%
      arrange(desc(Count))

    miss_tbl <- tibble(
      Column      = names(df),
      Missing     = purrr::map_int(names(df), ~ sum(is.na(df[[.x]]))),
      `Missing %` = purrr::map_dbl(names(df), ~ round(mean(is.na(df[[.x]])) * 100, 2)),
      Dtype       = purrr::map_chr(names(df), ~ paste(class(df[[.x]]), collapse = "/"))
    )
    total_missing <- sum(miss_tbl$Missing)

    # Validation summary table
    val_summary_tbl <- if (!is.null(val_rep)) {
      tibble(
        Check = c(
          "Dataset Source",
          "Raw Input Rows",
          "Valid Rows Retained",
          "Records Removed (Invalid Dates)",
          "Records Removed (Invalid Sentiment)",
          "Exact Duplicate (Date + News) Records",
          "Duplicate Headline Texts (News only)",
          "Sample Invalid Dates Removed"
        ),
        Result = c(
          val_rep$source_name,
          comma(val_rep$raw_rows),
          comma(val_rep$clean_rows),
          comma(val_rep$invalid_date_count),
          comma(val_rep$invalid_sent_count),
          comma(val_rep$dup_date_news),
          comma(val_rep$dup_news_only),
          if (length(val_rep$invalid_date_samples) > 0) paste(val_rep$invalid_date_samples, collapse = ", ") else "None"
        )
      )
    } else NULL

    tagList(
      section_header_ui("Data Exploration & Validation"),
      tabsetPanel(
        id = "explore_tabs",
        tabPanel(
          "Overview",
          tags$br(),
          fluidRow(
            column(3, div(class = "metric-box", div(class = "m-label", "Valid Rows"), div(class = "m-value", comma(nrow(df))))),
            column(3, div(class = "metric-box", div(class = "m-label", "Columns"), div(class = "m-value", ncol(df)))),
            column(3, div(class = "metric-box", div(class = "m-label", "Date range"), div(class = "m-value", paste0(min(df$Year), "–", max(df$Year))))),
            column(3, div(class = "metric-box", div(class = "m-label", "Sentiment classes"), div(class = "m-value", n_distinct(df$Sentiment))))
          ),
          h4("Variable Dictionary"),
          styled_kable(var_dict)
        ),
        tabPanel(
          "Validation Report",
          tags$br(),
          h4("Data Quality & Integrity Audit"),
          if (!is.null(val_summary_tbl)) styled_kable(val_summary_tbl),
          if (!is.null(val_rep) && val_rep$invalid_date_count > 0) {
            div(class = "alert-warn-dark",
                HTML(sprintf("<span class='hl-amber'>%s</span> record(s) had unparseable dates (e.g., <code>%s</code>) and were safely excluded prior to analysis.",
                             comma(val_rep$invalid_date_count), paste(val_rep$invalid_date_samples, collapse = ", "))))
          } else {
            div(class = "alert-ok-dark", "All input dates parsed cleanly with zero invalid-date removals.")
          },
          h4("Raw Input Missing Value Audit"),
          if (!is.null(val_rep$raw_missing_tbl)) styled_kable(val_rep$raw_missing_tbl)
        ),
        tabPanel(
          "Statistics",
          tags$br(),
          h4("Binary Indicators - Prevalence"),
          styled_kable(prev_tbl),
          h4("Sentiment Class Counts"),
          styled_kable(sent_tbl),
          h4("Correlation Matrix - Binary Indicators"),
          plotlyOutput("explore_corr_plot", height = "420px")
        ),
        tabPanel(
          "Data Table",
          tags$br(),
          h4("Active Dataset"),
          textInput("headline_search", "Search headlines (keyword)", placeholder = "Type to filter..."),
          DTOutput("filtered_dt"),
          uiOutput("table_caption_ui"),
          tags$br(),
          downloadButton("download_filtered_csv", "Download data (CSV)", class = "btn-download")
        ),
        tabPanel(
          "Missing Values",
          tags$br(),
          h4("Post-Cleaning Missing Value Check"),
          styled_kable(miss_tbl),
          if (total_missing == 0) {
            div(class = "alert-ok-dark", "No missing values detected across cleaned analysis columns.")
          } else {
            div(class = "alert-warn-dark", paste(comma(total_missing), "missing values found across cleaned columns."))
          }
        )
      )
    )
  }

  table_filtered_df <- reactive({
    df <- active_df()
    req(df, nrow(df) > 0)
    disp_cols <- intersect(
      c("Date", "News", "Sentiment", "Price_Up", "Price_Constant",
        "Price_Down", "Asset_Comparison", "Past_Info", "Future_Info", "Year"),
      names(df)
    )
    out <- df %>% select(all_of(disp_cols))
    q <- input$headline_search
    if (!is.null(q) && nzchar(q) && "News" %in% names(out)) {
      out <- out %>% filter(str_detect(News, fixed(q, ignore_case = TRUE)))
    }
    out
  })

  output$filtered_dt <- renderDT({
    out <- table_filtered_df()
    datatable(head(out, 500), rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "ltip"))
  })

  output$table_caption_ui <- renderUI({
    out <- table_filtered_df()
    tags$p(style = "color:#aab4be;font-size:0.95rem;margin-top:0.4rem;",
           sprintf("Showing up to 500 of %s matching rows.", comma(nrow(out))))
  })

  output$download_filtered_csv <- downloadHandler(
    filename = function() "gold_filtered.csv",
    content  = function(file) readr::write_csv(table_filtered_df(), file)
  )

  # Helper to build correlation ggplot & plotly safely handling constant columns
  build_corr_ggplot <- function(df, title_text) {
    nice_names <- c(
      "Price_Up"         = "Price Up",
      "Price_Constant"   = "Price Const.",
      "Price_Down"       = "Price Down",
      "Asset_Comparison" = "Asset Comp.",
      "Past_Info"        = "Past Info",
      "Future_Info"      = "Future Info"
    )
    cor_res <- safe_cor_matrix(df, BINARY_INDICATOR_COLS, nice_names)
    validate(need(!is.null(cor_res$cor_mat),
                  "At least two non-constant binary columns are required to compute a correlation matrix."))
    cor_mat <- cor_res$cor_mat
    long_cor <- as.data.frame(as.table(cor_mat), stringsAsFactors = FALSE) %>%
      rename(Var1 = Var1, Var2 = Var2, Correlation = Freq) %>%
      mutate(
        Var1 = factor(Var1, levels = colnames(cor_mat)),
        Var2 = factor(Var2, levels = rev(rownames(cor_mat)))
      )

    sub_txt <- if (length(cor_res$constant_cols) > 0) {
      paste("Constant columns omitted:", paste(cor_res$constant_cols, collapse = ", "))
    } else NULL

    ggplot(long_cor, aes(x = Var1, y = Var2, fill = Correlation,
                         text = paste0(Var1, " vs ", Var2, "<br>r = ", Correlation))) +
      geom_tile(colour = "#0f0f1a", linewidth = 0.5) +
      geom_text(aes(label = sprintf("%.2f", Correlation)), colour = "#111111", size = 3.5, fontface = "bold") +
      scale_fill_gradient2(low = "#c0392b", mid = "white", high = "#27ae60",
                           midpoint = 0, limits = c(-1, 1), name = "r") +
      labs(title = title_text, subtitle = sub_txt, x = NULL, y = NULL) +
      dark_ggplot_theme() +
      theme(axis.text.x = element_text(angle = 25, hjust = 1))
  }

  output$explore_corr_plot <- renderPlotly({
    df <- active_df()
    req(df, nrow(df) > 0)
    ggplotly(build_corr_ggplot(df, "Pearson Correlation - Binary Indicators"), tooltip = "text") %>%
      style_plotly(420)
  })

  # ── ANALYSIS & VISUALISATIONS UI ────────────────────────────────────────────
  render_analysis_ui <- function(df) {
    if (is.null(df) || nrow(df) == 0) {
      return(tagList(
        section_header_ui("Analysis & Visualisations"),
        div(class = "alert-warn-dark", "No valid dataset loaded. Upload a valid CSV from the sidebar.")
      ))
    }

    tagList(
      section_header_ui("Analysis & Visualisations"),
      tabsetPanel(
        id = "analysis_tabs",
        tabPanel(
          "Univariate",
          tags$br(),
          h3("Univariate Analysis"),
          fluidRow(
            column(6, plotlyOutput("fig1_plot", height = "420px"), chart_card_footer("fig1_note", "dl_fig1")),
            column(6, plotlyOutput("fig2_plot", height = "420px"), chart_card_footer("fig2_note", "dl_fig2"))
          ),
          fluidRow(
            column(6, plotlyOutput("fig3_plot", height = "420px"), chart_card_footer("fig3_note", "dl_fig3")),
            column(6, plotlyOutput("fig4_plot", height = "420px"), chart_card_footer("fig4_note", "dl_fig4"))
          )
        ),
        tabPanel(
          "Bivariate",
          tags$br(),
          h3("Bivariate Analysis"),
          fluidRow(
            column(6, plotlyOutput("fig5_plot", height = "420px"), chart_card_footer("fig5_note", "dl_fig5")),
            column(6, plotlyOutput("fig6_plot", height = "420px"), chart_card_footer("fig6_note", "dl_fig6"))
          ),
          fluidRow(
            column(6, plotlyOutput("fig7_plot", height = "420px"), chart_card_footer("fig7_note", "dl_fig7")),
            column(6, plotlyOutput("fig8_plot", height = "420px"), chart_card_footer("fig8_note", "dl_fig8"))
          )
        ),
        tabPanel(
          "Multivariate",
          tags$br(),
          h3("Multivariate Analysis"),
          fluidRow(
            column(6, plotlyOutput("fig9_plot", height = "430px"), chart_card_footer("fig9_note", "dl_fig9")),
            column(6, plotlyOutput("fig10_plot", height = "430px"), chart_card_footer("fig10_note", "dl_fig10"))
          ),
          tags$hr(style = "border-color:#2c3e50;"),
          fluidRow(
            column(12, plotlyOutput("fig11_plot", height = "480px"), chart_card_footer("fig11_note", "dl_fig11"))
          ),
          tags$hr(style = "border-color:#2c3e50;"),
          fluidRow(
            column(12, plotlyOutput("fig12_plot", height = "420px"), chart_card_footer("fig12_note", "dl_fig12"))
          )
        ),
        tabPanel(
          "Market Returns (Actual GC=F)",
          tags$br(),
          h3("Actual Historical Gold Price Movement Analysis"),
          p(HTML("Joined headlines against real historical daily <span class='hl-gold'>COMEX Gold Futures (GC=F)</span> closing prices to test whether headline sentiment reflects same-day price action or predicts future 1-day, 3-day, and 7-day returns.")),
          fluidRow(
            column(12, plotlyOutput("market_horizon_plot", height = "430px"),
                   chart_card_footer("market_horizon_note", "dl_market_horizon"))
          ),
          fluidRow(
            column(12, plotlyOutput("market_dist_plot", height = "420px"),
                   chart_card_footer("market_dist_note", "dl_market_dist"))
          ),
          tags$hr(style = "border-color:#2c3e50;"),
          h4("Headline Annotation Alignment vs. Actual Realised Market Accuracy"),
          uiOutput("market_validity_table_ui"),
          h4("Mean Returns (%) & Up-Day Rate by Sentiment Class"),
          uiOutput("market_returns_table_ui"),
          h4("Statistical Significance Tests (Positive vs. Negative Headlines)"),
          uiOutput("market_sig_table_ui")
        )
      )
    )
  }

  # Dynamic notes bindings
  for (i in 1:12) {
    local({
      idx <- i
      key <- paste0("fig", idx)
      output[[paste0("fig", idx, "_note")]] <- renderUI({
        plot_note_ui(dynamic_notes()[[key]])
      })
    })
  }

  # Reusable ggplot builders for Figures 1-12 (enables both Plotly display & PNG download)
  make_fig1_gg <- function(df) {
    sent_counts <- df %>%
      count(Sentiment, name = "Count") %>%
      mutate(
        Percent = round(Count / sum(Count) * 100, 1),
        label   = paste0(comma(Count), "\n(", Percent, "%)"),
        tip     = paste0("Sentiment: ", Sentiment, "<br>Count: ", comma(Count), " (", Percent, "%)")
      )
    ggplot(sent_counts, aes(x = Sentiment, y = Count, fill = Sentiment, text = tip)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = label), vjust = -0.3, colour = "#ecf0f1", size = 3.5) +
      scale_fill_manual(values = SENTIMENT_COLOURS, guide = "none") +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.22))) +
      labs(title = "Fig 1 – Sentiment Distribution", x = "Sentiment", y = "Count") +
      dark_ggplot_theme() +
      theme(legend.position = "none")
  }

  make_fig2_gg <- function(df) {
    annual <- df %>% count(Year, name = "Count") %>% arrange(Year)
    max_y <- max(annual$Count, na.rm = TRUE)
    p <- ggplot(annual, aes(x = Year, y = Count))
    if (min(annual$Year) <= 2009 && max(annual$Year) >= 2008) {
      p <- p + annotate("rect", xmin = 2007.5, xmax = 2009.5, ymin = 0, ymax = Inf, fill = "#c0392b", alpha = 0.12) +
        annotate("text", x = 2008.5, y = max_y * 0.88, label = "GFC", colour = "#c0392b", size = 3.5)
    }
    if (min(annual$Year) <= 2012 && max(annual$Year) >= 2011) {
      p <- p + annotate("rect", xmin = 2010.5, xmax = 2012.5, ymin = 0, ymax = Inf, fill = "#27ae60", alpha = 0.12) +
        annotate("text", x = 2011.5, y = max_y * 0.88, label = "Gold Peak", colour = "#27ae60", size = 3.5)
    }
    p +
      geom_area(fill = GOLD_AMBER, alpha = 0.18) +
      geom_line(colour = GOLD_AMBER, linewidth = 1.1) +
      geom_point(aes(text = paste0("Year: ", Year, "<br>Headlines: ", comma(Count))),
                 colour = GOLD_AMBER, size = 2.6) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 8)) +
      scale_y_continuous(labels = comma) +
      labs(title = "Fig 2 – Annual Headline Volume", x = "Year", y = "Headlines") +
      dark_ggplot_theme()
  }

  make_fig3_gg <- function(df) {
    bin_cols <- intersect(BINARY_INDICATOR_COLS, names(df))
    bin_labels <- c(
      "Price_Up"         = "Price Direction Up",
      "Price_Constant"   = "Price Direction Constant",
      "Price_Down"       = "Price Direction Down",
      "Asset_Comparison" = "Asset Comparison",
      "Past_Info"        = "Past Information",
      "Future_Info"      = "Future Information"
    )
    prev_df <- tibble(
      Variable = factor(unname(bin_labels[bin_cols]), levels = rev(unname(bin_labels[bin_cols]))),
      Present  = purrr::map_dbl(bin_cols, ~ mean(df[[.x]], na.rm = TRUE) * 100),
      Absent   = purrr::map_dbl(bin_cols, ~ (1 - mean(df[[.x]], na.rm = TRUE)) * 100)
    ) %>%
      pivot_longer(cols = c("Present", "Absent"), names_to = "Status", values_to = "Pct") %>%
      mutate(
        Status = factor(Status, levels = c("Absent", "Present"), labels = c("Absent (0)", "Present (1)")),
        tip    = paste0(Variable, " (", Status, "): ", sprintf("%.1f%%", Pct))
      )
    ggplot(prev_df, aes(x = Variable, y = Pct, fill = Status, text = tip)) +
      geom_col(position = "stack", width = 0.7) +
      coord_flip() +
      scale_fill_manual(values = c("Present (1)" = PAST_BLUE, "Absent (0)" = "#bdc3c7")) +
      labs(title = "Fig 3 – Binary Indicator Prevalence", x = NULL, y = "Proportion (%)", fill = NULL) +
      dark_ggplot_theme()
  }

  make_fig4_gg <- function(df) {
    monthly <- df %>% count(Month_Name, name = "Count") %>% arrange(Month_Name)
    ggplot(monthly, aes(x = Month_Name, y = Count, group = 1)) +
      geom_area(fill = GOLD_AMBER, alpha = 0.18) +
      geom_line(colour = GOLD_AMBER, linewidth = 1.1) +
      geom_point(aes(text = paste0("Month: ", Month_Name, "<br>Headlines: ", comma(Count))),
                 colour = "#c8960c", fill = GOLD_AMBER, shape = 21, size = 3.5, stroke = 1) +
      scale_y_continuous(labels = comma) +
      labs(title = "Fig 4 – Monthly Seasonality (Filtered)", x = "Month", y = "Headlines") +
      dark_ggplot_theme()
  }

  make_fig5_gg <- function(df) {
    dir_df <- df %>%
      select(Sentiment, Price_Up, Price_Constant, Price_Down) %>%
      pivot_longer(cols = c("Price_Up", "Price_Constant", "Price_Down"),
                   names_to = "Direction", values_to = "Flag") %>%
      filter(Flag == 1) %>%
      count(Sentiment, Direction, name = "Count") %>%
      group_by(Sentiment) %>%
      mutate(Prop = Count / sum(Count)) %>%
      ungroup() %>%
      mutate(
        Direction = recode(Direction, "Price_Up" = "Up", "Price_Constant" = "Constant", "Price_Down" = "Down"),
        tip = paste0("Sentiment: ", Sentiment, "<br>Direction: ", Direction, "<br>Share: ", sprintf("%.1f%%", Prop * 100))
      )
    validate(need(nrow(dir_df) > 0, "No directional indicator flags found in the selected filters."))
    ggplot(dir_df, aes(x = Sentiment, y = Prop, fill = Direction, text = tip)) +
      geom_col(position = "stack", width = 0.65) +
      scale_fill_manual(values = c("Up" = UP_GREEN, "Constant" = CONST_ORANGE, "Down" = DOWN_RED)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 5 – Price Direction by Sentiment", x = "Sentiment", y = "Proportion", fill = "Direction") +
      dark_ggplot_theme()
  }

  make_fig6_gg <- function(df) {
    sent_year <- df %>%
      count(Year, Sentiment, name = "n") %>%
      group_by(Year) %>%
      mutate(Prop = n / sum(n)) %>%
      ungroup() %>%
      mutate(
        Sentiment_Label = str_to_title(as.character(Sentiment)),
        tip = paste0("<b>", Sentiment, "</b><br>Year: ", Year, "<br>Share: ", sprintf("%.1f%%", Prop * 100))
      )
    col_map <- setNames(unname(SENTIMENT_COLOURS), str_to_title(names(SENTIMENT_COLOURS)))
    ggplot(sent_year, aes(x = Year, y = Prop, colour = Sentiment_Label, group = Sentiment_Label)) +
      geom_line(linewidth = 1) +
      geom_point(aes(text = tip), size = 2.2) +
      scale_colour_manual(values = col_map) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 8)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 6 – Annual Sentiment Composition", x = "Year", y = "Proportion", colour = NULL) +
      dark_ggplot_theme()
  }

  make_fig7_gg <- function(df) {
    asset_df <- df %>%
      group_by(Sentiment) %>%
      summarise(AssetRate = mean(Asset_Comparison, na.rm = TRUE), .groups = "drop") %>%
      mutate(lbl = sprintf("%.1f%%", AssetRate * 100),
             tip = paste0("Sentiment: ", Sentiment, "<br>Asset Comparison Rate: ", lbl))
    ggplot(asset_df, aes(x = Sentiment, y = AssetRate, fill = Sentiment, text = tip)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = lbl), vjust = -0.4, colour = "#ecf0f1", size = 3.6) +
      scale_fill_manual(values = SENTIMENT_COLOURS, guide = "none") +
      scale_y_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
      labs(title = "Fig 7 – Asset Comparison Rate by Sentiment",
           x = "Sentiment", y = "Proportion with Asset Comparison") +
      dark_ggplot_theme() +
      theme(legend.position = "none")
  }

  make_fig8_gg <- function(df) {
    dir_yr <- df %>%
      group_by(Year) %>%
      summarise(Up = mean(Price_Up, na.rm = TRUE),
                Constant = mean(Price_Constant, na.rm = TRUE),
                Down = mean(Price_Down, na.rm = TRUE), .groups = "drop") %>%
      pivot_longer(cols = c("Up", "Constant", "Down"), names_to = "Direction", values_to = "Rate") %>%
      mutate(tip = paste0("Direction: ", Direction, "<br>Year: ", Year, "<br>Rate: ", sprintf("%.1f%%", Rate * 100)))
    ggplot(dir_yr, aes(x = Year, y = Rate, colour = Direction, group = Direction)) +
      geom_line(linewidth = 1) +
      geom_point(aes(text = tip), size = 2.2) +
      scale_colour_manual(values = c("Up" = UP_GREEN, "Constant" = CONST_ORANGE, "Down" = DOWN_RED)) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 8)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 8 – Annual Price Direction Rate", x = "Year", y = "Rate (proportion)", colour = NULL) +
      dark_ggplot_theme()
  }

  make_fig9_gg <- function(df) {
    build_corr_ggplot(df, "Fig 9 – Correlation Heatmap (Binary Indicators)")
  }

  make_fig10_gg <- function(df) {
    tri_df <- df %>%
      select(Sentiment, Price_Up, Price_Constant, Price_Down, Past_Info, Future_Info) %>%
      pivot_longer(cols = c("Price_Up", "Price_Constant", "Price_Down"),
                   names_to = "Direction", values_to = "Dir_Flag") %>%
      filter(Dir_Flag == 1) %>%
      group_by(Sentiment, Direction) %>%
      summarise(`Past Information` = mean(Past_Info, na.rm = TRUE),
                `Future Information` = mean(Future_Info, na.rm = TRUE), .groups = "drop") %>%
      pivot_longer(cols = c("Past Information", "Future Information"), names_to = "InfoType", values_to = "Rate") %>%
      mutate(
        Direction = recode(Direction, "Price_Up" = "Up", "Price_Constant" = "Const.", "Price_Down" = "Down"),
        tip = paste0("Sentiment: ", Sentiment, "<br>Direction: ", Direction,
                     "<br>", InfoType, ": ", sprintf("%.1f%%", Rate * 100))
      )
    validate(need(nrow(tri_df) > 0, "No directional cues present in the current filter selection."))
    ggplot(tri_df, aes(x = Direction, y = Rate, fill = InfoType, text = tip)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.7) +
      facet_wrap(~ Sentiment, nrow = 1) +
      scale_fill_manual(values = c("Past Information" = PAST_BLUE, "Future Information" = FUTURE_ORG)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 10 – Info Time-Horizon × Direction × Sentiment",
           x = "Direction", y = "Proportion with Info Cue", fill = NULL) +
      dark_ggplot_theme()
  }

  make_fig11_gg <- function(df) {
    stack_df <- df %>%
      count(Year, Sentiment, name = "Count") %>%
      mutate(Year_Cat = factor(Year),
             tip = paste0("Year: ", Year, "<br>Sentiment: ", Sentiment, "<br>Count: ", comma(Count)))
    ggplot(stack_df, aes(x = Year_Cat, y = Count, fill = Sentiment, text = tip)) +
      geom_col(position = "stack", width = 0.75) +
      coord_flip() +
      scale_fill_manual(values = SENTIMENT_COLOURS) +
      scale_y_continuous(labels = comma) +
      labs(title = "Fig 11 – Annual Headline Volume by Sentiment",
           x = "Year", y = "Number of Headlines", fill = NULL) +
      dark_ggplot_theme()
  }

  make_fig12_gg <- function(df) {
    heat_df <- df %>%
      count(Sentiment, Month_Name, name = "n") %>%
      group_by(Sentiment) %>%
      mutate(
        Prop    = n / sum(n),
        txt_col = ifelse(Prop > 0.105, "#ffffff", "#111111"),
        tip     = paste0("Sentiment: ", Sentiment, "<br>Month: ", Month_Name,
                         "<br>Share: ", sprintf("%.1f%%", Prop * 100))
      ) %>%
      ungroup() %>%
      mutate(Sentiment = factor(Sentiment, levels = rev(SENTIMENT_LEVELS)))
    ggplot(heat_df, aes(x = Month_Name, y = Sentiment, fill = Prop, text = tip)) +
      geom_tile(colour = "#0f0f1a", linewidth = 0.7) +
      geom_text(aes(label = sprintf("%.1f%%", Prop * 100), colour = txt_col), size = 3.8, fontface = "bold") +
      scale_colour_identity(guide = "none") +
      scale_fill_gradientn(colours = c("#f7fbff", "#6baed6", "#08519c"),
                           labels = percent_format(), name = "Share") +
      scale_y_discrete(drop = TRUE) +
      labs(title = "Fig 12 – Month × Sentiment Heatmap (Row-Normalised)", x = "Month", y = "Sentiment") +
      dark_ggplot_theme()
  }

  fig_builders <- list(
    fig1 = make_fig1_gg, fig2 = make_fig2_gg, fig3 = make_fig3_gg, fig4 = make_fig4_gg,
    fig5 = make_fig5_gg, fig6 = make_fig6_gg, fig7 = make_fig7_gg, fig8 = make_fig8_gg,
    fig9 = make_fig9_gg, fig10 = make_fig10_gg, fig11 = make_fig11_gg, fig12 = make_fig12_gg
  )
  fig_heights <- c(fig1 = 420, fig2 = 420, fig3 = 420, fig4 = 420,
                   fig5 = 420, fig6 = 420, fig7 = 420, fig8 = 420,
                   fig9 = 430, fig10 = 430, fig11 = 480, fig12 = 420)
  fig_bottom_legend <- c("fig6", "fig8", "fig10", "fig11")

  for (nm in names(fig_builders)) {
    local({
      key <- nm
      builder <- fig_builders[[key]]
      h <- fig_heights[[key]]
      output[[paste0(key, "_plot")]] <- renderPlotly({
        df <- filtered_df()
        validate(need(!is.null(df) && nrow(df) > 0,
                      "No data matches the current filters. Select at least one sentiment class or expand filters."))
        p <- ggplotly(builder(df), tooltip = "text")
        if (key %in% fig_bottom_legend) {
          p <- p %>% layout(legend = list(orientation = "h", y = -0.22))
        }
        style_plotly(p, h)
      })

      output[[paste0("dl_", key)]] <- downloadHandler(
        filename = function() paste0(key, "_gold_sentiment.png"),
        content  = function(file) {
          df <- filtered_df()
          req(df, nrow(df) > 0)
          gg <- builder(df) + theme(plot.background = element_rect(fill = "#0f0f1a", colour = NA))
          ggplot2::ggsave(file, plot = gg, width = 10, height = 6, dpi = 150)
        }
      )
    })
  }

  # ── MARKET RETURNS TAB OUTPUTS ──────────────────────────────────────────────
  make_market_horizon_gg <- function(m_stats) {
    sum_df <- m_stats$ret_long %>%
      group_by(Sentiment, Horizon) %>%
      summarise(Mean_Ret = mean(Return_Pct, na.rm = TRUE), N = n(), .groups = "drop") %>%
      mutate(tip = paste0("Sentiment: ", Sentiment, "<br>Horizon: ", Horizon,
                          "<br>Mean Return: ", sprintf("%+.3f%%", Mean_Ret), "<br>N: ", comma(N)))
    ggplot(sum_df, aes(x = Horizon, y = Mean_Ret, fill = Sentiment, text = tip)) +
      geom_hline(yintercept = 0, colour = "#7f8c8d", linetype = "dashed") +
      geom_col(position = position_dodge(width = 0.75), width = 0.68) +
      scale_fill_manual(values = SENTIMENT_COLOURS) +
      labs(title = "Mean Realised COMEX Gold (GC=F) Return by Headline Sentiment & Horizon",
           x = "Return Horizon", y = "Mean Return (%)", fill = "Sentiment") +
      dark_ggplot_theme()
  }

  make_market_dist_gg <- function(m_stats) {
    sub_df <- m_stats$ret_long %>%
      filter(Horizon %in% c("Same-Day", "1-Day Forward"),
             as.character(Sentiment) %in% c("positive", "negative"))
    validate(need(nrow(sub_df) > 10, "Insufficient matched positive/negative records for return distribution."))
    ggplot(sub_df, aes(x = Sentiment, y = Return_Pct, fill = Sentiment)) +
      geom_hline(yintercept = 0, colour = "#7f8c8d", linetype = "dashed") +
      geom_boxplot(alpha = 0.8, outlier.alpha = 0.25, colour = "#ecf0f1") +
      facet_wrap(~ Horizon, nrow = 1) +
      scale_fill_manual(values = SENTIMENT_COLOURS, guide = "none") +
      coord_cartesian(ylim = c(-4.5, 4.5)) +
      labs(title = "Same-Day vs. 1-Day Forward Gold Return Distribution (Positive vs. Negative)",
           x = "Headline Sentiment", y = "Return (%)") +
      dark_ggplot_theme() +
      theme(legend.position = "none")
  }

  output$market_horizon_plot <- renderPlotly({
    ms <- filtered_market_stats()
    validate(need(!is.null(ms), "No headlines could be matched with historical gold prices for the active filter."))
    ggplotly(make_market_horizon_gg(ms), tooltip = "text") %>% style_plotly(430)
  })

  output$market_dist_plot <- renderPlotly({
    ms <- filtered_market_stats()
    validate(need(!is.null(ms), "No headlines could be matched with historical gold prices for the active filter."))
    ggplotly(make_market_dist_gg(ms)) %>% style_plotly(420)
  })

  output$dl_market_horizon <- downloadHandler(
    filename = function() "market_returns_by_horizon.png",
    content = function(file) {
      ms <- filtered_market_stats(); req(ms)
      gg <- make_market_horizon_gg(ms) + theme(plot.background = element_rect(fill = "#0f0f1a", colour = NA))
      ggplot2::ggsave(file, plot = gg, width = 10, height = 5.5, dpi = 150)
    }
  )

  output$dl_market_dist <- downloadHandler(
    filename = function() "market_same_vs_next_day_dist.png",
    content = function(file) {
      ms <- filtered_market_stats(); req(ms)
      gg <- make_market_dist_gg(ms) + theme(plot.background = element_rect(fill = "#0f0f1a", colour = NA))
      ggplot2::ggsave(file, plot = gg, width = 10, height = 5.5, dpi = 150)
    }
  )

  output$market_horizon_note <- renderUI({
    ms <- filtered_market_stats()
    if (is.null(ms)) return(plot_note_ui("No historical gold price matches found for the current filter."))
    sd <- ms$sig_tests %>% filter(Horizon == "Same-Day")
    nd <- ms$sig_tests %>% filter(Horizon == "1-Day Forward")
    plot_note_ui(sprintf(
      "Matched <span class='hl-gold'>%s</span> of %s headlines to GC=F trading closes. On the <span class='hl-blue'>Same Day</span>, positive vs. negative returns differ by <span class='hl-gold'>%+.3f pp</span> (p = <span class='hl-gold'>%s</span>), whereas the <span class='hl-amber'>1-Day Forward</span> spread is <span class='hl-gold'>%+.3f pp</span> (p = <span class='hl-gold'>%s</span>).",
      comma(ms$matched_count), comma(ms$total_count),
      sd$`Diff (pp)`[1], sd$`t p-value`[1],
      nd$`Diff (pp)`[1], nd$`t p-value`[1]
    ))
  })

  output$market_dist_note <- renderUI({
    ms <- filtered_market_stats()
    if (is.null(ms)) return(plot_note_ui("No market return distribution available."))
    plot_note_ui(sprintf(
      "Boxplots highlight why headline sentiment separates <span class='hl-blue'>Same-Day</span> moves (<span class='hl-gold'>%.1f%%</span> match) far more strongly than <span class='hl-amber'>Next-Day</span> forward moves (<span class='hl-gold'>%.1f%%</span> directional accuracy).",
      ms$same_day_acc, ms$next_day_acc
    ))
  })

  output$market_validity_table_ui <- renderUI({
    ms <- filtered_market_stats()
    if (is.null(ms)) return(NULL)
    styled_kable(ms$validity_tbl)
  })

  output$market_returns_table_ui <- renderUI({
    ms <- filtered_market_stats()
    if (is.null(ms)) return(NULL)
    styled_kable(ms$by_sentiment)
  })

  output$market_sig_table_ui <- renderUI({
    ms <- filtered_market_stats()
    if (is.null(ms)) return(NULL)
    styled_kable(ms$sig_tests)
  })

  # ── MODEL PERFORMANCE & EVALUATION UI ───────────────────────────────────────
  render_modeling_ui <- function() {
    tagList(
      section_header_ui("Model Performance & Evaluation"),
      div(
        class = "overview-card",
        fluidRow(
          column(
            6,
            selectInput(
              "model_target",
              "Prediction Target (Chronological 80/20 Train/Test Split)",
              choices = c(
                "Actual Next-Day Gold Direction (GC=F Close[t+1] > Close[t])" = "next_day_market",
                "Headline Implied Direction (Price_Up vs. Price_Down)"         = "headline_direction"
              ),
              selected = "next_day_market"
            )
          ),
          column(
            6,
            uiOutput("model_split_summary_ui")
          )
        )
      ),
      uiOutput("model_kpis_ui"),
      h4("Model Comparison (Held-Out Chronological Test Set)"),
      uiOutput("model_comparison_table_ui"),
      fluidRow(
        column(6, plotlyOutput("model_roc_plot", height = "420px")),
        column(6, plotlyOutput("model_pr_plot", height = "420px"))
      ),
      tags$hr(style = "border-color:#2c3e50;"),
      fluidRow(
        column(
          6,
          selectInput("cm_model_select", "Select Model for Confusion Matrix",
                      choices = c("Logistic Regression", "Random Forest", "XGBoost"),
                      selected = "XGBoost"),
          plotlyOutput("model_cm_plot", height = "380px")
        ),
        column(
          6,
          plotlyOutput("model_imp_plot", height = "430px")
        )
      )
    )
  }

  output$model_split_summary_ui <- renderUI({
    mr <- model_results()
    if (!isTRUE(mr$valid)) {
      return(div(class = "alert-warn-dark", mr$message))
    }
    div(
      style = "padding-top:0.4rem;",
      HTML(sprintf(
        "<span class='hl-gold'>Train:</span> %s (%s)<br/><span class='hl-blue'>Test:</span> %s (%s) &nbsp;|&nbsp; <span class='hl-gold'>Features:</span> %d (train-only vocab) &nbsp;|&nbsp; Test Up-rate: <span class='hl-pos'>%.1f%%</span>",
        comma(mr$n_train), mr$train_range, comma(mr$n_test), mr$test_range, mr$n_features, mr$test_base_rate
      ))
    )
  })

  output$model_kpis_ui <- renderUI({
    mr <- model_results()
    if (!isTRUE(mr$valid)) return(NULL)
    mt <- mr$metrics_tbl
    best_acc <- mt %>% arrange(desc(Accuracy)) %>% dplyr::slice(1)
    best_f1  <- mt %>% arrange(desc(`Macro F1`)) %>% dplyr::slice(1)
    best_roc <- mt %>% arrange(desc(`ROC-AUC`)) %>% dplyr::slice(1)
    best_pr  <- mt %>% arrange(desc(`PR-AUC`)) %>% dplyr::slice(1)
    fluidRow(
      column(3, kpi_card_ui("Best Test Accuracy", sprintf("%.2f%%", best_acc$Accuracy), best_acc$Model)),
      column(3, kpi_card_ui("Best Macro F1-Score", sprintf("%.2f%%", best_f1$`Macro F1`), best_f1$Model)),
      column(3, kpi_card_ui("Best ROC-AUC", sprintf("%.4f", best_roc$`ROC-AUC`), best_roc$Model)),
      column(3, kpi_card_ui("Best PR-AUC", sprintf("%.4f", best_pr$`PR-AUC`), best_pr$Model))
    )
  })

  output$model_comparison_table_ui <- renderUI({
    mr <- model_results()
    if (!isTRUE(mr$valid)) return(NULL)
    styled_kable(mr$metrics_tbl)
  })

  output$model_roc_plot <- renderPlotly({
    mr <- model_results()
    validate(need(isTRUE(mr$valid), mr$message))
    roc_all <- purrr::imap_dfr(mr$models, function(m, nm) {
      m$roc_df %>% mutate(Model = sprintf("%s (AUC=%.3f)", nm, m$roc_auc))
    })
    p <- ggplot(roc_all, aes(x = FPR, y = TPR, colour = Model)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#7f8c8d") +
      geom_line(linewidth = 1) +
      labs(title = "ROC Curves (Chronological Test Set)", x = "False Positive Rate", y = "True Positive Rate", colour = NULL) +
      dark_ggplot_theme()
    ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.22)) %>% style_plotly(420)
  })

  output$model_pr_plot <- renderPlotly({
    mr <- model_results()
    validate(need(isTRUE(mr$valid), mr$message))
    pr_all <- purrr::imap_dfr(mr$models, function(m, nm) {
      m$pr_df %>% mutate(Model = sprintf("%s (PR-AUC=%.3f)", nm, m$pr_auc))
    })
    p <- ggplot(pr_all, aes(x = Recall, y = Precision, colour = Model)) +
      geom_line(linewidth = 1) +
      labs(title = "Precision-Recall Curves (Chronological Test Set)", x = "Recall", y = "Precision", colour = NULL) +
      dark_ggplot_theme()
    ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.22)) %>% style_plotly(420)
  })

  output$model_cm_plot <- renderPlotly({
    mr <- model_results()
    validate(need(isTRUE(mr$valid), mr$message))
    sel <- if (!is.null(input$cm_model_select) && input$cm_model_select %in% names(mr$models)) {
      input$cm_model_select
    } else "XGBoost"
    cm <- mr$models[[sel]]$cm
    cm_df <- as.data.frame(as.table(cm), stringsAsFactors = FALSE) %>%
      rename(Actual = Actual, Predicted = Predicted, Count = Freq)
    p <- ggplot(cm_df, aes(x = Predicted, y = Actual, fill = Count,
                           text = paste0("Actual: ", Actual, "<br>Predicted: ", Predicted, "<br>Count: ", comma(Count)))) +
      geom_tile(colour = "#0f0f1a", linewidth = 0.8) +
      geom_text(aes(label = comma(Count)), colour = "#ffffff", size = 5, fontface = "bold") +
      scale_fill_gradient(low = "#16213e", high = "#e8b923") +
      labs(title = paste("Confusion Matrix -", sel), x = "Predicted Class", y = "Actual Class") +
      dark_ggplot_theme()
    ggplotly(p, tooltip = "text") %>% style_plotly(380)
  })

  output$model_imp_plot <- renderPlotly({
    mr <- model_results()
    validate(need(isTRUE(mr$valid), mr$message))
    imp <- mr$rf_imp %>%
      mutate(Feature = factor(Feature, levels = rev(Feature)),
             tip = paste0(Feature, "<br>MeanDecreaseGini: ", round(MeanDecreaseGini, 2)))
    p <- ggplot(imp, aes(x = Feature, y = MeanDecreaseGini, text = tip)) +
      geom_col(fill = GOLD_AMBER, width = 0.7) +
      coord_flip() +
      labs(title = "Top 15 Predictors (Random Forest Importance)", x = NULL, y = "Mean Decrease Gini") +
      dark_ggplot_theme()
    ggplotly(p, tooltip = "text") %>% style_plotly(430)
  })

  # ── INSIGHTS & CONCLUSIONS UI (100% Dynamic) ────────────────────────────────
  render_insights_ui <- function(df, ins) {
    make_finding_cards <- function(items) {
      lapply(items, function(x) {
        div(class = "finding-card", h4(x[1]), tags$p(HTML(x[2])))
      })
    }

    models <- list(
      c("Logistic Regression",     "Interpretable linear baseline trained chronologically on binary cues and headline text terms."),
      c("Random Forest",           "Bagged ensemble capturing non-linear interactions and providing Gini feature importance."),
      c("XGBoost",                 "Gradient boosted trees evaluated on out-of-sample chronological ROC-AUC and Macro F1.")
    )

    tagList(
      section_header_ui("Key Insights & Conclusions"),
      div(
        style = "background:#16213e;border-radius:12px;padding:1.1rem 1.4rem;border:1px solid #2c3e50;margin-bottom:1rem;",
        tags$p(
          style = "color:#aab4be;font-size:1rem;margin:0;",
          HTML("Every statistic, correlation, p-value, and conclusion below is <span class='hl-gold'>computed dynamically</span> from the active dataset and historical gold price series.")
        )
      ),
      tabsetPanel(
        id = "insights_tabs",
        tabPanel(
          "Univariate",
          tags$br(),
          h3("Univariate Findings"),
          make_finding_cards(ins$uni_findings),
          if (!is.null(df) && nrow(df) > 0) plotlyOutput("insights_pie_plot", height = "350px")
        ),
        tabPanel(
          "Bivariate & Market",
          tags$br(),
          h3("Bivariate & Market Return Findings"),
          make_finding_cards(ins$biv_findings),
          if (!is.null(df) && nrow(df) > 0) styled_kable(ins$corr_summary_tbl)
        ),
        tabPanel(
          "Multivariate",
          tags$br(),
          h3("Multivariate Findings"),
          make_finding_cards(ins$multi_findings),
          h4("Correlation Summary Table"),
          styled_kable(ins$corr_tbl)
        ),
        tabPanel(
          "Implications & Export",
          tags$br(),
          h3("Practical Implications & Export"),
          fluidRow(
            column(
              6,
              h4("Practical Implications"),
              lapply(ins$implications, function(x) {
                div(class = "insight-box",
                    HTML(paste0('<strong style="color:#e8b923;">', x[1], "</strong> — ", x[2])))
              })
            ),
            column(
              6,
              h4("Evaluated Chronological Models"),
              lapply(models, function(m) {
                div(
                  style = "background:#1a1a2e;border:1px solid #2c3e50;border-radius:8px;padding:0.9rem 1rem;margin:0.5rem 0;",
                  tags$strong(style = paste0("color:", GOLD_AMBER, ";font-size:1.05rem;"), m[1]),
                  div(style = "color:#aab4be;font-size:0.95rem;margin-top:0.35rem;", m[2])
                )
              })
            )
          ),
          tags$hr(style = "border-color:#2c3e50;"),
          h4("Export Complete Dynamic Results"),
          fluidRow(
            column(4, downloadButton("download_findings_csv", "Download Findings Summary (CSV)", class = "btn-download")),
            column(4, downloadButton("download_full_pdf", "Download Complete Report (PDF)", class = "btn-download"))
          )
        )
      )
    )
  }

  output$insights_pie_plot <- renderPlotly({
    df <- active_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No active data available."))
    sent_cnt <- df %>% count(Sentiment, name = "Count")
    cols <- unname(SENTIMENT_COLOURS[as.character(sent_cnt$Sentiment)])
    plot_ly(
      sent_cnt,
      labels   = ~Sentiment,
      values   = ~Count,
      type     = "pie",
      hole     = 0.42,
      marker   = list(colors = cols, line = list(color = "#0f0f1a", width = 1.5)),
      textinfo = "label+percent"
    ) %>%
      layout(title = list(text = "Sentiment Share (Active Dataset)", font = list(color = "#ecf0f1"))) %>%
      style_plotly(350)
  })

  output$download_findings_csv <- downloadHandler(
    filename = function() "gold_analysis_findings.csv",
    content  = function(file) {
      readr::write_csv(dynamic_insights()$export_df, file)
    }
  )

  output$download_full_pdf <- downloadHandler(
    filename = function() paste0("Gold_Sentiment_Analysis_Report_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
    content  = function(file) {
      tmp_rmd <- file.path(tempdir(), "report_template.Rmd")
      file.copy(file.path(app_dir, "report_template.Rmd"), tmp_rmd, overwrite = TRUE)
      rmarkdown::render(
        input       = tmp_rmd,
        output_file = file,
        params      = list(
          val_report   = rv$bundle$report,
          active_df    = active_df(),
          market_stats = market_stats_all(),
          insights     = dynamic_insights(),
          model_res    = model_results()
        ),
        envir = new.env(parent = globalenv()),
        quiet = TRUE
      )
    }
  )

  # ── METHODOLOGY & DATA SOURCES UI ───────────────────────────────────────────
  render_methodology_ui <- function() {
    tagList(
      section_header_ui("Methodology & Data Sources"),
      div(
        class = "overview-card",
        h4("1. News Headline Corpus (Sinha & Khandait, 2019)"),
        tags$p("Curated corpus of gold-market news headlines sourced from MarketWatch and financial outlets, annotated with polarity (positive, neutral, none, negative), binary directional cues (Price_Up, Price_Constant, Price_Down), asset comparison flags, and temporal framing (Past_Info, Future_Info)."),
        h4("2. Real Historical Gold Price Data (COMEX GC=F)"),
        tags$p("Daily COMEX Gold Futures OHLCV closing prices (2000-08-30 to 2026-11-30) bundled at data/gold_prices_historical.csv. Headlines published on weekends or market holidays are forward-matched to the next trading close within 5 calendar days to compute Same-Day, 1-Day, 3-Day, and 7-Day returns."),
        h4("3. Data Validation Pipeline"),
        tags$p("Every loaded or uploaded CSV undergoes required-column verification, flexible date parsing with malformed-date removal reporting, sentiment label validation, duplicate headline detection, missing-value auditing, and zero-variance column filtering prior to correlation analysis."),
        h4("4. Chronological ML & Leakage Prevention"),
        tags$p("All predictive models (Logistic Regression, Random Forest, XGBoost) are trained strictly on the earliest 80% of records by Date and evaluated on the most recent 20%. Text unigram vocabularies and zero-variance filters are computed exclusively on the training partition to prevent future-data leakage."),
        h4("5. Statistical Testing"),
        tags$p("Differences between positive and negative headline market returns are evaluated using Welch two-sample t-tests and non-parametric Wilcoxon rank-sum tests across Same-Day, 1-Day, 3-Day, and 7-Day horizons.")
      )
    )
  }
}

shinyApp(ui = ui, server = server)
