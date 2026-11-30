# ==============================================================================
# Gold Market Sentiment Analysis - Interactive R Shiny Dashboard
# ==============================================================================
# Interactive web application presenting the exploratory data analysis
# of the Gold Market Sentiment dataset (Sinha & Khandait, 2000-2019).
#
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
})

# -- Serve local static PNG figures from project root --------------------------
app_dir <- normalizePath(".", winslash = "/", mustWork = FALSE)
addResourcePath("eda_figs", app_dir)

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
SENTIMENT_LEVELS <- c("positive", "neutral", "none", "negative")

# -- Data loader & standardisation ---------------------------------------------
DATA_PATHS <- c(
  file.path(app_dir, "data", "gold-dataset-sinha-khandait.csv"),
  file.path(app_dir, "data", "gold_dataset.csv")
)

COL_RENAME_MAP <- c(
  "Dates"                    = "Date",
  "Price Direction Up"       = "Price_Up",
  "Price.Direction.Up"       = "Price_Up",
  "Price Direction Constant" = "Price_Constant",
  "Price.Direction.Constant" = "Price_Constant",
  "Price Direction Down"     = "Price_Down",
  "Price.Direction.Down"     = "Price_Down",
  "Asset Comparision"        = "Asset_Comparison",
  "Asset.Comparision"        = "Asset_Comparison",
  "Asset Comparison"         = "Asset_Comparison",
  "Past Information"         = "Past_Info",
  "Past.Information"         = "Past_Info",
  "Future Information"       = "Future_Info",
  "Future.Information"       = "Future_Info",
  "Price Sentiment"          = "Sentiment",
  "Price.Sentiment"          = "Sentiment"
)

clean_gold_df <- function(df) {
  for (old_nm in names(COL_RENAME_MAP)) {
    new_nm <- COL_RENAME_MAP[[old_nm]]
    if (old_nm %in% names(df) && !(new_nm %in% names(df))) {
      names(df)[names(df) == old_nm] <- new_nm
    }
  }
  df %>%
    mutate(
      Date       = suppressWarnings(dmy(as.character(Date))),
      Sentiment  = str_trim(tolower(as.character(Sentiment)))
    ) %>%
    filter(!is.na(Date)) %>%
    mutate(
      Year       = as.integer(year(Date)),
      Month      = as.integer(month(Date)),
      Month_Num  = as.integer(month(Date)),
      Month_Name = factor(month(Date, label = TRUE, abbr = TRUE),
                          levels = month.abb, ordered = TRUE),
      Sentiment  = factor(Sentiment, levels = SENTIMENT_LEVELS)
    )
}

load_gold_data <- function() {
  for (p in DATA_PATHS) {
    if (file.exists(p)) {
      raw <- readr::read_csv(p, show_col_types = FALSE)
      return(clean_gold_df(raw))
    }
  }
  NULL
}

initial_df <- load_gold_data()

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

# -- Custom CSS matching app.py ------------------------------------------------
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
  width: 300px;
  min-width: 300px;
  background: linear-gradient(180deg, #1a1a2e 0%, #16213e 100%);
  border-right: 1px solid #2c3e50;
  padding: 1.5rem 1.2rem;
  color: #bdc3c7;
  font-size: 0.95rem;
  box-sizing: border-box;
}

.sidebar-panel h2 {
  color: #ecf0f1;
  font-size: 1.55rem;
  font-weight: 700;
  margin-top: 0;
}

.sidebar-panel h3 {
  color: #ecf0f1;
  font-size: 1.15rem;
  font-weight: 700;
}

.sidebar-panel hr {
  border-color: #2c3e50;
  margin: 1rem 0;
}

.main-panel {
  flex: 1;
  padding: 1.8rem 2.5rem;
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
  font-size: 1.2rem;
  font-weight: 700;
  color: #ecf0f1;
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

/* Reset button */
.btn-reset {
  width: 100%;
  background-color: #16213e !important;
  color: #ecf0f1 !important;
  border: 1px solid #e8b923 !important;
  border-radius: 8px !important;
  padding: 0.45rem 0.8rem !important;
  font-weight: 600 !important;
  margin-bottom: 0.8rem !important;
}
.btn-reset:hover {
  background-color: rgba(232, 185, 35, 0.18) !important;
  color: #e8b923 !important;
}

/* Download button */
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

/* Metric box (Data Exploration Overview) */
.metric-box {
  background: #1a1a2e;
  border: 1px solid #2c3e50;
  border-radius: 8px;
  padding: 0.9rem 1rem;
  margin-bottom: 0.8rem;
}
.metric-box .m-label {
  font-size: 0.9rem;
  color: #aab4be;
}
.metric-box .m-value {
  font-size: 1.95rem;
  font-weight: 700;
  color: #ecf0f1;
}

/* Section header */
.section-header {
  font-size: 1.65rem;
  font-weight: 700;
  color: #e8b923;
  border-bottom: 2px solid #e8b923;
  padding-bottom: 0.3rem;
  margin-top: 1.5rem;
  margin-bottom: 1rem;
}

/* Insight box */
.insight-box {
  background: linear-gradient(135deg, #0f3460 0%, #16213e 100%);
  border-left: 4px solid #e8b923;
  border-radius: 8px;
  padding: 1rem 1.2rem;
  margin: 0.6rem 0;
  color: #ecf0f1;
  font-size: 0.98rem;
}

/* Small-font note below each plot */
.plot-note {
  background: rgba(22, 33, 62, 0.72);
  border-left: 3px solid #e8b923;
  border-radius: 6px;
  padding: 0.55rem 0.85rem;
  margin: 0.4rem 0 1rem 0;
  color: #aab4be;
  font-size: 0.8rem;
  line-height: 1.45;
}

/* Overview & finding cards (always visible, no tap-to-open) */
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

/* Collapsible expander */
details.dark-expander {
  background: #16213e;
  border: 1px solid #2c3e50;
  border-radius: 10px;
  padding: 0.9rem 1.25rem;
  margin-bottom: 0.8rem;
  font-size: 0.98rem;
}
details.dark-expander summary {
  cursor: pointer;
  font-weight: 700;
  font-size: 1.1rem;
  color: #ecf0f1;
  list-style: none;
}
details.dark-expander[open] summary {
  margin-bottom: 0.8rem;
  color: #e8b923;
}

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
  font-size: 0.95rem !important;
  border-collapse: collapse;
  border-radius: 8px;
  overflow: hidden;
  margin-bottom: 1rem;
}
.dark-table th {
  background-color: #1a1a2e !important;
  color: #e8b923 !important;
  border-bottom: 1px solid #2c3e50 !important;
  padding: 0.65rem 0.85rem !important;
  text-align: left;
}
.dark-table td {
  border-top: 1px solid #2c3e50 !important;
  padding: 0.55rem 0.85rem !important;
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
  font-size: 0.95rem !important;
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
.dataTables_wrapper .dataTables_info,
.dataTables_wrapper .dataTables_paginate .paginate_button {
  color: #aab4be !important;
}
.dataTables_wrapper .dataTables_filter input,
.dataTables_wrapper .dataTables_length select {
  background-color: #1a1a2e !important;
  color: #ecf0f1 !important;
  border: 1px solid #2c3e50 !important;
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
.alert-ok-dark {
  background: rgba(39, 174, 96, 0.15);
  border-left: 4px solid #27ae60;
  color: #ecf0f1;
  padding: 0.9rem 1.2rem;
  border-radius: 8px;
  margin: 0.8rem 0;
}

/* Gallery cards */
.fig-card {
  background: #16213e;
  border: 1px solid #2c3e50;
  border-radius: 10px;
  padding: 0.8rem;
  margin-bottom: 1rem;
  text-align: center;
}
.fig-card img {
  width: 100%;
  border-radius: 6px;
}
.fig-caption {
  color: #aab4be;
  font-size: 0.95rem;
  margin-top: 0.5rem;
}

@media (max-width: 900px) {
  .app-wrapper { flex-direction: column; }
  .sidebar-panel { width: 100%; min-width: 100%; border-right: none; border-bottom: 1px solid #2c3e50; }
}
")

# ==============================================================================
# UI
# ==============================================================================
ui <- fluidPage(
  tags$head(
    tags$title("Gold Market Sentiment Analysis"),
    tags$style(custom_css)
  ),
  div(
    class = "app-wrapper",
    # ── SIDEBAR ────────────────────────────────────────────────────────────────
    div(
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
          "Insights & Conclusions"
        ),
        selected = "Home / Overview"
      ),
      uiOutput("upload_ui"),
      conditionalPanel(
        condition = "input.page == 'Analysis & Visualisations'",
        tags$hr(),
        h3("Global Filters"),
        tags$p(style = "font-size:0.86rem;color:#7f8c8d;", "Applied to visualisations"),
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
        )
      ),
      tags$hr(),
      tags$small(
        style = "font-size:0.86rem;line-height:1.5;display:block;",
        HTML("Dataset: <em>Sinha &amp; Khandait (2019)</em><br/>10,570 gold-market headlines · 2000–2019")
      )
    ),

    # ── MAIN CONTENT ──────────────────────────────────────────────────────────
    div(
      class = "main-panel",
      uiOutput("page_content"),
      tags$hr(style = "border-color:#2c3e50;margin-top:2rem;"),
      div(
        style = "text-align:center;color:#7f8c8d;font-size:0.88rem;padding-bottom:1rem;",
        HTML("Gold Market Sentiment Analysis Dashboard &nbsp;|&nbsp; Dataset: Sinha &amp; Khandait (2019) &nbsp;|&nbsp; Built with R, Shiny &amp; Plotly")
      )
    )
  )
)

# ==============================================================================
# SERVER
# ==============================================================================
server <- function(input, output, session) {

  rv <- reactiveValues(raw_df = initial_df)

  output$upload_ui <- renderUI({
    if (is.null(rv$raw_df)) {
      fileInput("uploaded_csv", "Upload Gold Sentiment CSV", accept = c(".csv"))
    }
  })

  observeEvent(input$uploaded_csv, {
    req(input$uploaded_csv)
    tryCatch({
      df_up <- readr::read_csv(input$uploaded_csv$datapath, show_col_types = FALSE)
      cleaned <- clean_gold_df(df_up)
      rv$raw_df <- cleaned
      if (nrow(cleaned) > 0) {
        yr_min <- min(cleaned$Year, na.rm = TRUE)
        yr_max <- max(cleaned$Year, na.rm = TRUE)
        updateSliderInput(session, "year_range", min = yr_min, max = yr_max, value = c(yr_min, yr_max))
        updateCheckboxGroupInput(session, "sent_classes", selected = SENTIMENT_LEVELS)
      }
    }, error = function(e) {
      showNotification(paste("Could not parse CSV:", e$message), type = "error")
    })
  })

  observeEvent(input$reset_filters, {
    df <- rv$raw_df
    req(df)
    yr_min <- min(df$Year, na.rm = TRUE)
    yr_max <- max(df$Year, na.rm = TRUE)
    updateSliderInput(session, "year_range", value = c(yr_min, yr_max))
    updateCheckboxGroupInput(session, "sent_classes", selected = SENTIMENT_LEVELS)
  })

  filtered_df <- reactive({
    df <- rv$raw_df
    if (is.null(df)) return(NULL)
    if (identical(input$page, "Analysis & Visualisations")) {
      if (!is.null(input$year_range) && length(input$year_range) == 2) {
        df <- df %>% filter(Year >= input$year_range[1], Year <= input$year_range[2])
      }
      sents <- input$sent_classes
      if (is.null(sents)) {
        sents <- character(0)
      }
      df <- df %>% filter(as.character(Sentiment) %in% sents)
    }
    df
  })

  # ── Page Router ─────────────────────────────────────────────────────────────
  output$page_content <- renderUI({
    req(input$page)

    if (input$page == "Home / Overview") {
      render_home_ui(rv$raw_df)
    } else if (input$page == "Data Exploration") {
      render_exploration_ui(rv$raw_df)
    } else if (input$page == "Analysis & Visualisations") {
      render_analysis_ui(rv$raw_df)
    } else {
      render_insights_ui(rv$raw_df)
    }
  })

  # ── HOME / OVERVIEW UI ──────────────────────────────────────────────────────
  render_home_ui <- function(df_kpi) {
    methodology_tbl <- tibble(
      Stage = c("Univariate EDA", "Bivariate EDA", "Multivariate EDA"),
      Purpose = c(
        "Baseline distributions, temporal trends, class prevalence",
        "Sentiment <-> price-direction alignment, regime shifts",
        "Interaction patterns across sentiment, direction & time-horizon"
      )
    )

    if (!is.null(df_kpi) && nrow(df_kpi) > 0) {
      total_n  <- comma(nrow(df_kpi))
      yr_span  <- paste0(min(df_kpi$Year), "–", max(df_kpi$Year))
      pos_pct  <- sprintf("%.1f%%", mean(df_kpi$Sentiment == "positive", na.rm = TRUE) * 100)
      neg_pct  <- sprintf("%.1f%%", mean(df_kpi$Sentiment == "negative", na.rm = TRUE) * 100)
      neu_pct  <- sprintf("%.1f%%", mean(df_kpi$Sentiment == "neutral",  na.rm = TRUE) * 100)
      pos_sub  <- df_kpi %>% filter(Sentiment == "positive")
      pos_up   <- if (nrow(pos_sub) > 0) sprintf("%.1f%%", mean(pos_sub$Price_Up, na.rm = TRUE) * 100) else "N/A"
      fut_pct  <- sprintf("%.1f%%", mean(df_kpi$Future_Info, na.rm = TRUE) * 100)
      past_pct <- sprintf("%.1f%%", mean(df_kpi$Past_Info,   na.rm = TRUE) * 100)
      c_ud     <- suppressWarnings(cor(df_kpi$Price_Up, df_kpi$Price_Down, use = "complete.obs"))
      c_pf     <- suppressWarnings(cor(df_kpi$Past_Info, df_kpi$Future_Info, use = "complete.obs"))
      corr_ud  <- if (!is.na(c_ud)) gsub("-", "−", sprintf("%.2f", c_ud)) else "N/A"
      corr_pf  <- if (!is.na(c_pf)) gsub("-", "−", sprintf("%.3f", c_pf)) else "N/A"
    } else {
      total_n <- "10,570"; yr_span <- "2000–2019"
      pos_pct <- "41.7%"; neg_pct <- "36.1%"; neu_pct <- "3.6%"
      pos_up <- "100.0%"; fut_pct <- "3.0%"; past_pct <- "97.0%"
      corr_ud <- "−0.61"; corr_pf <- "−0.998"
    }

    meth_cards <- list(
      list("01", "Data Acquisition", "10,570 headlines from MarketWatch (2000–2019) annotated by Sinha & Khandait with sentiment & directional flags"),
      list("02", "Univariate EDA",   "Distribution of each variable individually — sentiment prevalence, annual volume, monthly seasonality"),
      list("03", "Bivariate EDA",    "Pairwise relationships — sentiment vs direction, temporal sentiment evolution, asset comparison"),
      list("04", "Multivariate EDA", "Interaction effects — correlation heatmap, three-way analysis of sentiment × direction × info-type")
    )

    tagList(
      div(
        style = "text-align:center;padding:1.2rem 0 0.5rem;",
        h1(style = "color:#e8b923;font-size:2.6rem;margin:0;font-weight:700;", "Gold Market Sentiment Analysis"),
        p(style = "color:#aab4be;font-size:1.2rem;margin-top:0.35rem;", "A News-Driven Approach to Price Direction Prediction")
      ),
      tags$hr(style = "border-color:#2c3e50;"),
      section_header_ui("Project Overview"),
      fluidRow(
        column(
          7,
          div(
            class = "overview-card",
            h4("Objective"),
            tags$p(HTML("Investigate whether <em>headline semantics</em> — sentiment polarity, information time-horizon, and comparative asset framing — can reliably predict short-term <span class='hl-gold'>gold price direction</span> using <span class='hl-gold'>20 years</span> of annotated financial news.")),
            h4("Problem Statement"),
            tags$p(HTML("Despite the intuition that <em>\"bad news raises gold prices,\"</em> the precise mapping from headline language to price movement remains poorly quantified. Existing NLP studies focus mainly on equity markets, leaving the gold domain underexplored. This project uses the <span class='hl-gold'>Gold Market Sentiment dataset</span> (Sinha &amp; Khandait, <span class='hl-blue'>2000–2019</span>) to surface these patterns through <span class='hl-gold'>three complementary layers</span> of EDA.")),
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
              tags$li(HTML("<span class='hl-gold'>10,570</span> annotated headlines")),
              tags$li(HTML("<span class='hl-blue'>Feb 2000 – Feb 2019</span> (<span class='hl-gold'>19 years</span>)")),
              tags$li(HTML("<span class='hl-gold'>10</span> variables, <span class='hl-pos'>0 missing values</span>")),
              tags$li(HTML("Source: <em>MarketWatch</em> &amp; similar outlets")),
              tags$li(HTML("<span class='hl-gold'>4</span> sentiment classes")),
              tags$li(HTML("<span class='hl-gold'>6</span> binary indicator features"))
            )
          ),
          div(
            class = "overview-card",
            h4("Key Events Captured"),
            tags$ul(
              tags$li(HTML("<span class='hl-neg'>2008</span> Global Financial Crisis")),
              tags$li(HTML("<span class='hl-gold'>2011</span> Gold Price Peak (<span class='hl-gold'>~$1,900/oz</span>)")),
              tags$li(HTML("<span class='hl-neg'>Post-2013</span> Bear Market")),
              tags$li(HTML("<span class='hl-amber'>2016–2018</span> Volatility Period"))
            )
          )
        )
      ),
      tags$hr(style = "border-color:#2c3e50;"),
      section_header_ui("Key Performance Indicators"),
      fluidRow(
        column(2, kpi_card_ui("Total Headlines", total_n, yr_span)),
        column(2, kpi_card_ui("Positive Sentiment", pos_pct, "Bullish tone")),
        column(3, kpi_card_ui("Negative Sentiment", neg_pct, "Bearish tone")),
        column(3, kpi_card_ui("Positive -> Price Up", pos_up, "Headline alignment")),
        column(2, kpi_card_ui("Future Info Cues", fut_pct, "High-signal rarity"))
      ),
      fluidRow(
        column(3, kpi_card_ui("Past Info Prevalence", past_pct, "Near-universal feature")),
        column(3, kpi_card_ui("Neutral Headlines", neu_pct, "Rare class")),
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
              style = "background:#16213e;border:1px solid #2c3e50;border-radius:10px;padding:1.1rem;text-align:center;height:215px;display:flex;flex-direction:column;justify-content:center;margin-bottom:0.8rem;",
              div(style = "font-size:2.2rem;color:#e8b923;font-weight:900;", m[[1]]),
              div(style = "font-size:1.12rem;font-weight:700;color:#ecf0f1;margin:0.4rem 0;", m[[2]]),
              div(style = "font-size:0.88rem;color:#aab4be;", m[[3]])
            )
          )
        })
      )
    )
  }

  # ── DATA EXPLORATION UI ─────────────────────────────────────────────────────
  render_exploration_ui <- function(df) {
    if (is.null(df)) {
      return(tagList(
        section_header_ui("Data Exploration"),
        div(class = "alert-warn-dark",
            HTML("<strong>Dataset not found.</strong> Please place <code>gold-dataset-sinha-khandait.csv</code> in the <code>data/</code> folder or upload it from the sidebar."))
      ))
    }
    if (nrow(df) == 0) {
      return(tagList(
        section_header_ui("Data Exploration"),
        div(class = "alert-warn-dark", "No data matches the current filters. Adjust the sidebar filters.")
      ))
    }

    var_dict <- tibble(
      Variable = c("Date", "URL", "News", "Price_Up", "Price_Constant",
                   "Price_Down", "Asset_Comparison", "Past_Info", "Future_Info", "Sentiment"),
      Type = c("Date", "Character", "Character", "Binary 0/1", "Binary 0/1",
               "Binary 0/1", "Binary 0/1", "Binary 0/1", "Binary 0/1", "Categorical"),
      Description = c(
        "Publication date of headline",
        "Source URL of the article",
        "Raw headline text",
        "Headline implies gold price increase",
        "Headline implies price stability",
        "Headline implies gold price decrease",
        "Headline compares gold to another asset",
        "Headline references past price data",
        "Headline references future price outlook",
        "Overall tone: positive/neutral/none/negative"
      )
    )

    bin_cols <- intersect(
      c("Price_Up", "Price_Constant", "Price_Down", "Asset_Comparison", "Past_Info", "Future_Info"),
      names(df)
    )
    prev_tbl <- tibble(
      Variable      = bin_cols,
      `Present (1)` = map_int(bin_cols, ~ sum(df[[.x]] == 1, na.rm = TRUE)),
      `Absent (0)`  = map_int(bin_cols, ~ sum(df[[.x]] == 0, na.rm = TRUE)),
      `Rate (%)`    = map_dbl(bin_cols, ~ round(mean(df[[.x]], na.rm = TRUE) * 100, 2))
    )

    sent_tbl <- df %>%
      count(Sentiment, name = "Count") %>%
      mutate(Percent = round(Count / sum(Count) * 100, 2)) %>%
      arrange(desc(Count))

    miss_tbl <- tibble(
      Column      = names(df),
      Missing     = map_int(names(df), ~ sum(is.na(df[[.x]]))),
      `Missing %` = map_dbl(names(df), ~ round(mean(is.na(df[[.x]])) * 100, 2)),
      Dtype       = map_chr(names(df), ~ paste(class(df[[.x]]), collapse = "/"))
    )
    total_missing <- sum(miss_tbl$Missing)

    tagList(
      section_header_ui("Data Exploration"),
      tabsetPanel(
        id = "explore_tabs",
        tabPanel(
          "Overview",
          tags$br(),
          fluidRow(
            column(3, div(class = "metric-box", div(class = "m-label", "Rows (filtered)"), div(class = "m-value", comma(nrow(df))))),
            column(3, div(class = "metric-box", div(class = "m-label", "Columns"), div(class = "m-value", ncol(df)))),
            column(3, div(class = "metric-box", div(class = "m-label", "Date range"), div(class = "m-value", paste0(min(df$Year), "–", max(df$Year))))),
            column(3, div(class = "metric-box", div(class = "m-label", "Sentiment classes"), div(class = "m-value", n_distinct(df$Sentiment))))
          ),
          h4("Variable Dictionary"),
          styled_kable(var_dict)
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
          h4("Filtered Dataset"),
          textInput("headline_search", "Search headlines (keyword)", placeholder = "Type to filter..."),
          DTOutput("filtered_dt"),
          uiOutput("table_caption_ui"),
          tags$br(),
          downloadButton("download_filtered_csv", "Download filtered data (CSV)", class = "btn-download")
        ),
        tabPanel(
          "Missing Values",
          tags$br(),
          h4("Missing Value Analysis"),
          styled_kable(miss_tbl),
          if (total_missing == 0) {
            div(class = "alert-ok-dark", "No missing values detected in the filtered dataset.")
          } else {
            div(class = "alert-warn-dark", paste(comma(total_missing), "missing values found across the dataset."))
          }
        )
      )
    )
  }

  table_filtered_df <- reactive({
    df <- filtered_df()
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
    datatable(
      head(out, 500),
      rownames = FALSE,
      options  = list(pageLength = 15, scrollX = TRUE, dom = "ltip")
    )
  })

  output$table_caption_ui <- renderUI({
    out <- table_filtered_df()
    tags$p(style = "color:#aab4be;font-size:0.95rem;margin-top:0.4rem;",
           sprintf("Showing up to 500 of %s filtered rows.", comma(nrow(out))))
  })

  output$download_filtered_csv <- downloadHandler(
    filename = function() "gold_filtered.csv",
    content  = function(file) readr::write_csv(table_filtered_df(), file)
  )

  # Helper to build interactive correlation heatmap with ggplot2 + plotly
  build_corr_plotly <- function(df, title_text, height = 420) {
    bin_cols <- intersect(
      c("Price_Up", "Price_Constant", "Price_Down", "Asset_Comparison", "Past_Info", "Future_Info"),
      names(df)
    )
    nice_names <- c(
      "Price_Up"         = "Price Up",
      "Price_Constant"   = "Price Const.",
      "Price_Down"       = "Price Down",
      "Asset_Comparison" = "Asset Comp.",
      "Past_Info"        = "Past Info",
      "Future_Info"      = "Future Info"
    )
    corr_df <- df %>% select(all_of(bin_cols))
    names(corr_df) <- unname(nice_names[names(corr_df)])
    cor_mat <- round(cor(corr_df, use = "pairwise.complete.obs"), 3)
    # Validate correlation structure via corrplot matrix ordering if desired
    long_cor <- as.data.frame(as.table(cor_mat), stringsAsFactors = FALSE) %>%
      rename(Var1 = Var1, Var2 = Var2, Correlation = Freq) %>%
      mutate(
        Var1 = factor(Var1, levels = colnames(cor_mat)),
        Var2 = factor(Var2, levels = rev(rownames(cor_mat)))
      )

    p <- ggplot(long_cor, aes(x = Var1, y = Var2, fill = Correlation,
                              text = paste0(Var1, " vs ", Var2, "<br>r = ", Correlation))) +
      geom_tile(colour = "#0f0f1a", linewidth = 0.5) +
      geom_text(aes(label = sprintf("%.2f", Correlation)), colour = "#111111", size = 3.5, fontface = "bold") +
      scale_fill_gradient2(low = "#c0392b", mid = "white", high = "#27ae60",
                           midpoint = 0, limits = c(-1, 1), name = "r") +
      labs(title = title_text, x = NULL, y = NULL) +
      dark_ggplot_theme() +
      theme(axis.text.x = element_text(angle = 25, hjust = 1))

    ggplotly(p, tooltip = "text") %>% style_plotly(height = height)
  }

  output$explore_corr_plot <- renderPlotly({
    df <- filtered_df()
    req(df, nrow(df) > 0)
    build_corr_plotly(df, "Pearson Correlation - Binary Indicators", 420)
  })

  # ── ANALYSIS & VISUALISATIONS UI ────────────────────────────────────────────
  render_analysis_ui <- function(df) {
    if (is.null(df)) {
      return(tagList(
        section_header_ui("Analysis & Visualisations"),
        div(class = "alert-warn-dark", "Dataset not found. Please place the CSV in the data/ folder.")
      ))
    }
    if (nrow(df) == 0) {
      return(tagList(
        section_header_ui("Analysis & Visualisations"),
        div(class = "alert-warn-dark", "No data matches the current filters. Adjust the sidebar filters.")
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
            column(
              6,
              plotlyOutput("fig1_plot", height = "420px"),
              plot_note_ui("This chart shows how headlines are distributed across sentiment classes: <span class='hl-pos'>positive (41.7%)</span> and <span class='hl-neg'>negative (36.1%)</span> dominate, while <span class='hl-amber'>neutral</span> headlines are rare (<span class='hl-amber'>3.6%</span>).")
            ),
            column(
              6,
              plotlyOutput("fig2_plot", height = "420px"),
              plot_note_ui("This chart tracks annual headline volume from <span class='hl-blue'>2000 to 2019</span>, showing a sharp post-<span class='hl-gold'>2015</span> surge peaking in <span class='hl-gold'>2017 (&gt;2,000 headlines)</span> alongside <span class='hl-neg'>GFC (2008)</span> and <span class='hl-pos'>Gold Peak (2011)</span>.")
            )
          ),
          fluidRow(
            column(
              6,
              plotlyOutput("fig3_plot", height = "420px"),
              plot_note_ui("This bar chart shows how often each binary indicator appears: <span class='hl-blue'>Past Information</span> is present in <span class='hl-gold'>~97%</span> of headlines, whereas <span class='hl-amber'>Future Information</span> appears in only <span class='hl-amber'>~3%</span>.")
            ),
            column(
              6,
              plotlyOutput("fig4_plot", height = "420px"),
              plot_note_ui("This monthly trend aggregates headlines across all years and shows <span class='hl-gold'>steady coverage</span> across the calendar year with no extreme single-month spike.")
            )
          )
        ),
        tabPanel(
          "Bivariate",
          tags$br(),
          h3("Bivariate Analysis"),
          fluidRow(
            column(
              6,
              plotlyOutput("fig5_plot", height = "420px"),
              plot_note_ui("This stacked breakdown shows that <span class='hl-pos'>positive headlines</span> align strongly with <span class='hl-pos'>Price Up</span> cues and <span class='hl-neg'>negative headlines</span> align strongly with <span class='hl-neg'>Price Down</span> cues.")
            ),
            column(
              6,
              plotlyOutput("fig6_plot", height = "420px"),
              plot_note_ui("This time series reveals a clear regime shift after <span class='hl-gold'>2013</span>: <span class='hl-neg'>negative sentiment</span> became persistently dominant as the gold bear market unfolded.")
            )
          ),
          fluidRow(
            column(
              6,
              plotlyOutput("fig7_plot", height = "420px"),
              plot_note_ui("This comparison shows <span class='hl-gold'>Asset Comparison</span> flags appear slightly more often in <span class='hl-amber'>neutral</span> and unclassified (none) headlines, where comparative framing dilutes directional clarity.")
            ),
            column(
              6,
              plotlyOutput("fig8_plot", height = "420px"),
              plot_note_ui("This annual rate chart shows <span class='hl-neg'>Price-Down</span> cues rising sharply after <span class='hl-gold'>2013</span> while <span class='hl-pos'>Price-Up</span> cues declined, mirroring the broader market cycle.")
            )
          )
        ),
        tabPanel(
          "Multivariate",
          tags$br(),
          h3("Multivariate Analysis"),
          fluidRow(
            column(
              6,
              plotlyOutput("fig9_plot", height = "430px"),
              plot_note_ui("This correlation matrix confirms that <span class='hl-blue'>Past</span> and <span class='hl-amber'>Future Information</span> are near-perfect complements (<span class='hl-gold'>r = −0.998</span>) and <span class='hl-pos'>Price Up</span> vs. <span class='hl-neg'>Price Down</span> are strongly inverse (<span class='hl-gold'>r = −0.61</span>).")
            ),
            column(
              6,
              plotlyOutput("fig10_plot", height = "430px"),
              plot_note_ui("This three-way view shows that rare <span class='hl-amber'>Future Information</span> cues concentrate heavily in <span class='hl-pos'>positive, upward-direction</span> headlines rather than bearish coverage.")
            )
          ),
          tags$hr(style = "border-color:#2c3e50;"),
          fluidRow(
            column(
              12,
              plotlyOutput("fig11_plot", height = "480px"),
              plot_note_ui("This stacked bar chart displays absolute annual headline counts by sentiment, highlighting both the <span class='hl-gold'>2016–2018 volume spike</span> and the shifting <span class='hl-pos'>positive</span> vs. <span class='hl-neg'>negative</span> polarity mix.")
            )
          ),
          tags$hr(style = "border-color:#2c3e50;"),
          fluidRow(
            column(
              12,
              plotlyOutput("fig12_plot", height = "420px"),
              plot_note_ui("This row-normalised heatmap shows how each sentiment class is distributed across calendar months, indicating <span class='hl-gold'>subtle seasonal shifts</span> (e.g., <span class='hl-blue'>Oct–Nov</span> highs around <span class='hl-gold'>11%–13%</span>) across the <span class='hl-blue'>20-year</span> span.")
            )
          )
        )
      )
    )
  }

  # Fig 1: Sentiment distribution
  output$fig1_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    sent_counts <- df %>%
      count(Sentiment, name = "Count") %>%
      mutate(
        Percent = round(Count / sum(Count) * 100, 1),
        label   = paste0(comma(Count), "\n(", Percent, "%)"),
        tip     = paste0("Sentiment: ", Sentiment, "<br>Count: ", comma(Count), " (", Percent, "%)")
      )

    p <- ggplot(sent_counts, aes(x = Sentiment, y = Count, fill = Sentiment, text = tip)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = label), vjust = -0.3, colour = "#ecf0f1", size = 3.5) +
      scale_fill_manual(values = SENTIMENT_COLOURS, guide = "none") +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.22))) +
      labs(title = "Fig 1 – Sentiment Distribution", x = "Sentiment", y = "Count") +
      dark_ggplot_theme() +
      theme(legend.position = "none")

    ggplotly(p, tooltip = "text") %>% style_plotly(420)
  })

  # Fig 2: Annual volume
  output$fig2_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    annual <- df %>% count(Year, name = "Count") %>% arrange(Year)
    max_y <- max(annual$Count, na.rm = TRUE)

    p <- ggplot(annual, aes(x = Year, y = Count)) +
      annotate("rect", xmin = 2007.5, xmax = 2009.5, ymin = 0, ymax = Inf, fill = "#c0392b", alpha = 0.12) +
      annotate("rect", xmin = 2010.5, xmax = 2012.5, ymin = 0, ymax = Inf, fill = "#27ae60", alpha = 0.12) +
      geom_area(fill = GOLD_AMBER, alpha = 0.18) +
      geom_line(colour = GOLD_AMBER, linewidth = 1.1) +
      geom_point(aes(text = paste0("Year: ", Year, "<br>Headlines: ", comma(Count))),
                 colour = GOLD_AMBER, size = 2.6) +
      annotate("text", x = 2008.5, y = max_y * 0.88, label = "GFC", colour = "#c0392b", size = 3.5) +
      annotate("text", x = 2011.5, y = max_y * 0.88, label = "Gold Peak", colour = "#27ae60", size = 3.5) +
      scale_x_continuous(breaks = seq(2000, 2019, 2)) +
      scale_y_continuous(labels = comma) +
      labs(title = "Fig 2 – Annual Headline Volume (2000–2019)", x = "Year", y = "Headlines") +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>% style_plotly(420)
  })

  # Fig 3: Binary indicator prevalence
  output$fig3_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    bin_cols <- intersect(
      c("Price_Up", "Price_Constant", "Price_Down", "Asset_Comparison", "Past_Info", "Future_Info"),
      names(df)
    )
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
      Present  = map_dbl(bin_cols, ~ mean(df[[.x]], na.rm = TRUE) * 100),
      Absent   = map_dbl(bin_cols, ~ (1 - mean(df[[.x]], na.rm = TRUE)) * 100)
    ) %>%
      pivot_longer(cols = c("Present", "Absent"), names_to = "Status", values_to = "Pct") %>%
      mutate(
        Status = factor(Status, levels = c("Absent", "Present"), labels = c("Absent (0)", "Present (1)")),
        tip    = paste0(Variable, " (", Status, "): ", sprintf("%.1f%%", Pct))
      )

    p <- ggplot(prev_df, aes(x = Variable, y = Pct, fill = Status, text = tip)) +
      geom_col(position = "stack", width = 0.7) +
      coord_flip() +
      scale_fill_manual(values = c("Present (1)" = PAST_BLUE, "Absent (0)" = "#bdc3c7")) +
      labs(title = "Fig 3 – Binary Indicator Prevalence", x = NULL, y = "Proportion (%)", fill = NULL) +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>% style_plotly(420)
  })

  # Fig 4: Monthly seasonality
  output$fig4_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    monthly <- df %>%
      count(Month_Name, name = "Count") %>%
      arrange(Month_Name)

    p <- ggplot(monthly, aes(x = Month_Name, y = Count, group = 1)) +
      geom_area(fill = GOLD_AMBER, alpha = 0.18) +
      geom_line(colour = GOLD_AMBER, linewidth = 1.1) +
      geom_point(aes(text = paste0("Month: ", Month_Name, "<br>Headlines: ", comma(Count))),
                 colour = "#c8960c", fill = GOLD_AMBER, shape = 21, size = 3.5, stroke = 1) +
      scale_y_continuous(labels = comma) +
      labs(title = "Fig 4 – Monthly Seasonality (All Years)", x = "Month", y = "Headlines") +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>% style_plotly(420)
  })

  # Fig 5: Direction by sentiment
  output$fig5_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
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
        Direction = recode(Direction,
                           "Price_Up" = "Up",
                           "Price_Constant" = "Constant",
                           "Price_Down" = "Down"),
        tip = paste0("Sentiment: ", Sentiment, "<br>Direction: ", Direction,
                     "<br>Share: ", sprintf("%.1f%%", Prop * 100))
      )

    validate(need(nrow(dir_df) > 0, "No directional indicator flags found in the selected sentiment filter."))

    p <- ggplot(dir_df, aes(x = Sentiment, y = Prop, fill = Direction, text = tip)) +
      geom_col(position = "stack", width = 0.65) +
      scale_fill_manual(values = c("Up" = UP_GREEN, "Constant" = CONST_ORANGE, "Down" = DOWN_RED)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 5 – Price Direction by Sentiment", x = "Sentiment", y = "Proportion", fill = "Direction") +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>% style_plotly(420)
  })

  # Fig 6: Sentiment over time
  output$fig6_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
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

    p <- ggplot(sent_year, aes(x = Year, y = Prop, colour = Sentiment_Label, group = Sentiment_Label)) +
      geom_line(linewidth = 1) +
      geom_point(aes(text = tip), size = 2.2) +
      scale_colour_manual(values = col_map) +
      scale_x_continuous(breaks = seq(2000, 2019, 2)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 6 – Annual Sentiment Composition", x = "Year", y = "Proportion", colour = NULL) +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.22)) %>%
      style_plotly(420)
  })

  # Fig 7: Asset Comparison by sentiment
  output$fig7_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    asset_df <- df %>%
      group_by(Sentiment) %>%
      summarise(AssetRate = mean(Asset_Comparison, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        lbl = sprintf("%.1f%%", AssetRate * 100),
        tip = paste0("Sentiment: ", Sentiment, "<br>Asset Comparison Rate: ", lbl)
      )

    p <- ggplot(asset_df, aes(x = Sentiment, y = AssetRate, fill = Sentiment, text = tip)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = lbl), vjust = -0.4, colour = "#ecf0f1", size = 3.6) +
      scale_fill_manual(values = SENTIMENT_COLOURS, guide = "none") +
      scale_y_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
      labs(title = "Fig 7 – Asset Comparison Rate by Sentiment",
           x = "Sentiment", y = "Proportion with Asset Comparison") +
      dark_ggplot_theme() +
      theme(legend.position = "none")

    ggplotly(p, tooltip = "text") %>% style_plotly(420)
  })

  # Fig 8: Direction rate by year
  output$fig8_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    dir_yr <- df %>%
      group_by(Year) %>%
      summarise(
        Up       = mean(Price_Up, na.rm = TRUE),
        Constant = mean(Price_Constant, na.rm = TRUE),
        Down     = mean(Price_Down, na.rm = TRUE),
        .groups  = "drop"
      ) %>%
      pivot_longer(cols = c("Up", "Constant", "Down"), names_to = "Direction", values_to = "Rate") %>%
      mutate(tip = paste0("Direction: ", Direction, "<br>Year: ", Year, "<br>Rate: ", sprintf("%.1f%%", Rate * 100)))

    p <- ggplot(dir_yr, aes(x = Year, y = Rate, colour = Direction, group = Direction)) +
      geom_line(linewidth = 1) +
      geom_point(aes(text = tip), size = 2.2) +
      scale_colour_manual(values = c("Up" = UP_GREEN, "Constant" = CONST_ORANGE, "Down" = DOWN_RED)) +
      scale_x_continuous(breaks = seq(2000, 2019, 2)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 8 – Annual Price Direction Rate", x = "Year", y = "Rate (proportion)", colour = NULL) +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.22)) %>%
      style_plotly(420)
  })

  # Fig 9: Correlation heatmap
  output$fig9_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    build_corr_plotly(df, "Fig 9 – Correlation Heatmap (Binary Indicators)", 430)
  })

  # Fig 10: 3-way facet (Sentiment x Direction x Info-type)
  output$fig10_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    tri_df <- df %>%
      select(Sentiment, Price_Up, Price_Constant, Price_Down, Past_Info, Future_Info) %>%
      pivot_longer(cols = c("Price_Up", "Price_Constant", "Price_Down"),
                   names_to = "Direction", values_to = "Dir_Flag") %>%
      filter(Dir_Flag == 1) %>%
      group_by(Sentiment, Direction) %>%
      summarise(
        `Past Information`   = mean(Past_Info, na.rm = TRUE),
        `Future Information` = mean(Future_Info, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      pivot_longer(cols = c("Past Information", "Future Information"),
                   names_to = "InfoType", values_to = "Rate") %>%
      mutate(
        Direction = recode(Direction,
                           "Price_Up" = "Up",
                           "Price_Constant" = "Const.",
                           "Price_Down" = "Down"),
        tip = paste0("Sentiment: ", Sentiment, "<br>Direction: ", Direction,
                     "<br>", InfoType, ": ", sprintf("%.1f%%", Rate * 100))
      )

    validate(need(nrow(tri_df) > 0, "No directional cues present in the current filter selection."))

    p <- ggplot(tri_df, aes(x = Direction, y = Rate, fill = InfoType, text = tip)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.7) +
      facet_wrap(~ Sentiment, nrow = 1) +
      scale_fill_manual(values = c("Past Information" = PAST_BLUE, "Future Information" = FUTURE_ORG)) +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fig 10 – Info Time-Horizon × Direction × Sentiment",
           x = "Direction", y = "Proportion with Info Cue", fill = NULL) +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.22)) %>%
      style_plotly(430)
  })

  # Fig 11: Annual stacked sentiment
  output$fig11_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    stack_df <- df %>%
      count(Year, Sentiment, name = "Count") %>%
      mutate(
        Year_Cat = factor(Year),
        tip      = paste0("Year: ", Year, "<br>Sentiment: ", Sentiment, "<br>Count: ", comma(Count))
      )

    p <- ggplot(stack_df, aes(x = Year_Cat, y = Count, fill = Sentiment, text = tip)) +
      geom_col(position = "stack", width = 0.75) +
      coord_flip() +
      scale_fill_manual(values = SENTIMENT_COLOURS) +
      scale_y_continuous(labels = comma) +
      labs(title = "Fig 11 – Annual Headline Volume by Sentiment",
           x = "Year", y = "Number of Headlines", fill = NULL) +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.18)) %>%
      style_plotly(480)
  })

  # Fig 12: Month x Sentiment heatmap
  output$fig12_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    heat_df <- df %>%
      count(Sentiment, Month_Name, name = "n") %>%
      group_by(Sentiment) %>%
      mutate(
        Prop     = n / sum(n),
        txt_col  = ifelse(Prop > 0.105, "#ffffff", "#111111"),
        tip      = paste0("Sentiment: ", Sentiment, "<br>Month: ", Month_Name,
                          "<br>Share: ", sprintf("%.1f%%", Prop * 100))
      ) %>%
      ungroup() %>%
      mutate(Sentiment = factor(Sentiment, levels = rev(SENTIMENT_LEVELS)))

    p <- ggplot(heat_df, aes(x = Month_Name, y = Sentiment, fill = Prop, text = tip)) +
      geom_tile(colour = "#0f0f1a", linewidth = 0.7) +
      geom_text(aes(label = sprintf("%.1f%%", Prop * 100), colour = txt_col), size = 3.8, fontface = "bold") +
      scale_colour_identity(guide = "none") +
      scale_fill_gradientn(colours = c("#f7fbff", "#6baed6", "#08519c"),
                           labels = percent_format(), name = "Share") +
      scale_y_discrete(drop = TRUE) +
      labs(title = "Fig 12 – Month × Sentiment Heatmap (Row-Normalised)",
           x = "Month", y = "Sentiment") +
      dark_ggplot_theme()

    ggplotly(p, tooltip = "text") %>% style_plotly(420)
  })

  # ── INSIGHTS & CONCLUSIONS UI ───────────────────────────────────────────────
  render_insights_ui <- function(df) {
    uni_findings <- list(
      c("Sentiment Class Imbalance",
        "<span class='hl-pos'>Positive sentiment (41.7%)</span> and <span class='hl-neg'>negative (36.1%)</span> dominate; <span class='hl-amber'>neutral</span> headlines are rare (<span class='hl-amber'>3.6%</span>) and 'none' accounts for <span class='hl-gold'>18.6%</span>. This imbalance must be addressed in any classifier via SMOTE or class-weighted loss."),
      c("Past Information is Near-Universal",
        "<span class='hl-blue'>Past Information</span> is present in <span class='hl-gold'>~97%</span> of all headlines. Its near-ubiquity means it contributes minimal marginal discriminatory power on its own, though interactions with sentiment may still be informative."),
      c("Future Information is a High-Signal Rarity",
        "<span class='hl-amber'>Future Information</span> appears in only <span class='hl-gold'>~3%</span> of articles. Despite its rarity, it is disproportionately associated with <span class='hl-pos'>bullish framing</span> — making it a high-weight feature for any classifier."),
      c("Temporal Skew in Volume",
        "News coverage is heavily right-skewed: the majority of headlines are concentrated in <span class='hl-gold'>2016–2018</span>. Temporal stratification is essential when constructing train/test splits to avoid leakage.")
    )

    biv_findings <- list(
      c("Strong Sentiment–Direction Alignment",
        "<span class='hl-pos'>Positive sentiment</span> co-occurs with <span class='hl-pos'>Price Up</span> in <span class='hl-gold'>~85%</span> of cases; <span class='hl-neg'>negative sentiment</span> co-occurs with <span class='hl-neg'>Price Down</span> in <span class='hl-gold'>~83%</span> of cases. This high alignment validates the internal annotation consistency and supports feasible real-time alerting."),
      c("Structural Regime Shift After 2013",
        "The <span class='hl-gold'>2013</span> gold price correction triggered a persistent shift: before <span class='hl-blue'>2013</span>, <span class='hl-pos'>positive sentiment</span> dominated; after <span class='hl-gold'>2013</span>, <span class='hl-neg'>negative sentiment</span> became the majority. Any static model trained on pre-2013 data will be miscalibrated for the later period."),
      c("Asset Comparison Signals Ambiguity",
        "Headlines invoking <span class='hl-gold'>Asset Comparison</span> tend toward <span class='hl-amber'>neutral/none</span> sentiment, suggesting comparative framing dilutes directional clarity. These headlines may need separate handling in a multi-class architecture.")
    )

    multi_findings <- list(
      c("Mutual Exclusivity of Information Time-Horizon",
        "<span class='hl-blue'>Past Information</span> and <span class='hl-amber'>Future Information</span> have a Pearson correlation of <span class='hl-gold'>−0.998</span>, confirming they are effectively binary complements. Articles adopt exactly one temporal perspective — a constraint that simplifies the feature space."),
      c("Directional Exclusivity",
        "<span class='hl-pos'>Price Up</span> and <span class='hl-neg'>Price Down</span> are strongly negatively correlated (<span class='hl-gold'>r = −0.61</span>), confirming that directional signals are largely non-overlapping. The dataset annotation is internally consistent."),
      c("Future Information × Direction × Sentiment Interaction",
        "Even within the small cluster of <span class='hl-amber'>Future Information</span>-bearing headlines, sentiment polarity strongly governs directional activation. Future Information cues concentrate in <span class='hl-pos'>positive, upward-direction</span> framing — a high-order interaction that a linear model is likely to miss.")
    )

    corr_summary_tbl <- tibble(
      Relationship = c(
        "Positive Sentiment -> Price Up",
        "Negative Sentiment -> Price Down",
        "Neutral/None -> Asset Comparison"
      ),
      `Alignment Rate` = c("~85%", "~83%", "Higher than average"),
      Implication = c(
        "Strong positive predictive signal",
        "Strong negative predictive signal",
        "Comparative framing -> ambiguity"
      )
    )

    corr_tbl <- tibble(
      `Variable Pair` = c(
        "Price Up <-> Price Down",
        "Past Info <-> Future Info",
        "Price Up <-> Price Constant",
        "Price Down <-> Price Constant"
      ),
      `Pearson r` = c("−0.61", "−0.998", "−0.44", "−0.44"),
      Interpretation = c(
        "Strong directional exclusivity",
        "Near-perfect temporal exclusivity",
        "Moderate — Constant dilutes Up signal",
        "Moderate — Constant dilutes Down signal"
      )
    )

    implications <- list(
      c("~85% alignment", "enables feasible real-time alerting systems based on headline sentiment alone."),
      c("Future Info cues", "are disproportionately bullish — assign high feature weight in any NLP classifier."),
      c("Post-2013 regime shift", "demands rolling-window retraining or temporal cross-validation for production."),
      c("Class imbalance", "(neutral ~3.6%, constant ~4%) must be handled via SMOTE or class-weighted loss functions."),
      c("Asset comparison framing", "signals ambiguity and may need a separate sub-model treatment.")
    )

    models <- list(
      c("Logistic Regression",     "Interpretable baseline using binary flags and sentiment polarity."),
      c("Random Forest / XGBoost", "Non-linear interaction capture; produces feature importance scores."),
      c("LSTM",                    "Exploits temporal autocorrelation in daily sentiment sequences."),
      c("FinBERT",                 "Raw headline text; NLP upper-bound benchmark for the task.")
    )

    make_finding_cards <- function(items) {
      lapply(items, function(x) {
        div(
          class = "finding-card",
          h4(x[1]),
          tags$p(HTML(x[2]))
        )
      })
    }

    tagList(
      section_header_ui("Key Insights & Conclusions"),
      div(
        style = "background:#16213e;border-radius:12px;padding:1.2rem 1.5rem;border:1px solid #2c3e50;margin-bottom:1rem;",
        tags$p(
          style = "color:#aab4be;font-size:1.05rem;margin:0;",
          HTML("The EDA confirms that gold-market news sentiment is a <strong style=\"color:#e8b923;\">reliable proxy for price direction</strong>, validating the feasibility of an NLP-driven prediction model. All findings below are derived directly from the annotated dataset (Sinha &amp; Khandait, 2000–2019).")
        )
      ),
      tabsetPanel(
        id = "insights_tabs",
        tabPanel(
          "Univariate",
          tags$br(),
          h3("Univariate Findings"),
          make_finding_cards(uni_findings),
          if (!is.null(df) && nrow(df) > 0) plotlyOutput("insights_pie_plot", height = "350px")
        ),
        tabPanel(
          "Bivariate",
          tags$br(),
          h3("Bivariate Findings"),
          make_finding_cards(biv_findings),
          if (!is.null(df) && nrow(df) > 0) styled_kable(corr_summary_tbl)
        ),
        tabPanel(
          "Multivariate",
          tags$br(),
          h3("Multivariate Findings"),
          make_finding_cards(multi_findings),
          h4("Correlation Summary Table"),
          styled_kable(corr_tbl)
        ),
        tabPanel(
          "Implications",
          tags$br(),
          h3("Practical Implications & Future Work"),
          fluidRow(
            column(
              6,
              h4("Practical Implications"),
              lapply(implications, function(x) {
                div(class = "insight-box",
                    HTML(paste0('<strong style="color:#e8b923;">', x[1], "</strong> — ", x[2])))
              })
            ),
            column(
              6,
              h4("Future Work"),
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
          h4("Download Analysis Summary"),
          downloadButton("download_findings_csv", "Download Findings Summary (CSV)", class = "btn-download")
        )
      )
    )
  }

  output$insights_pie_plot <- renderPlotly({
    df <- filtered_df()
    validate(need(!is.null(df) && nrow(df) > 0, "No data matches the current filters. Select at least one sentiment class or adjust the year range."))
    sent_cnt <- df %>% count(Sentiment, name = "Count")
    cols <- unname(SENTIMENT_COLOURS[as.character(sent_cnt$Sentiment)])

    plot_ly(
      sent_cnt,
      labels = ~Sentiment,
      values = ~Count,
      type   = "pie",
      hole   = 0.42,
      marker = list(colors = cols, line = list(color = "#0f0f1a", width = 1.5)),
      textinfo = "label+percent"
    ) %>%
      layout(title = list(text = "Sentiment Share (Filtered Data)", font = list(color = "#ecf0f1"))) %>%
      style_plotly(350)
  })

  output$download_findings_csv <- downloadHandler(
    filename = function() "gold_analysis_findings.csv",
    content  = function(file) {
      summary_df <- tibble(
        `Finding Type` = c("Univariate", "Univariate", "Univariate", "Univariate",
                           "Bivariate", "Bivariate", "Bivariate",
                           "Multivariate", "Multivariate", "Multivariate"),
        `Key Finding` = c(
          "Positive sentiment dominates (41.7%)",
          "Past Information in ~97% of headlines",
          "Future Information in only ~3% of headlines",
          "News volume concentrated in 2016–2018",
          "Positive -> Price Up alignment ~85%",
          "Negative -> Price Down alignment ~83%",
          "Structural regime shift after 2013",
          "Past<->Future Info: r = −0.998 (mutually exclusive)",
          "Price Up<->Down: r = −0.61 (directional exclusivity)",
          "Future Info concentrates in positive-up framing"
        ),
        Implication = c(
          "Class imbalance — handle in modelling",
          "Minimal marginal discriminatory power alone",
          "High-weight rare feature",
          "Temporal stratification essential",
          "Strong positive predictive signal",
          "Strong negative predictive signal",
          "Rolling-window retraining required",
          "Binary complement — simplifies feature space",
          "Directional flags largely non-overlapping",
          "High-order interaction — nonlinear model preferred"
        )
      )
      readr::write_csv(summary_df, file)
    }
  )
}

shinyApp(ui = ui, server = server)
