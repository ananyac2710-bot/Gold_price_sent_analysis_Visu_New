# =============================================================================
#  Gold Market Sentiment Analysis – EDA Plot Generator
#  Run this script in RStudio:  Ctrl + Shift + S  (Source)
#  All 12 plots are saved as PNG files to C:/Users/user/Visu/
# =============================================================================

# ── 0. Install missing packages (run once, comment out after) ─────────────────
# install.packages(c("tidyverse", "lubridate", "ggcorrplot",
#                    "patchwork", "scales", "RColorBrewer"))

# ── 1. Load libraries ─────────────────────────────────────────────────────────
library(tidyverse)
library(lubridate)
library(ggcorrplot)
library(scales)
library(RColorBrewer)

# ── 2. Configuration ──────────────────────────────────────────────────────────
DATA_PATH  <- "C:/Users/user/Downloads/gold-dataset-sinha-khandait.csv (2)/gold-dataset-sinha-khandait.csv"
SAVE_DIR   <- "C:/Users/user/Visu"          # folder where PNGs will be saved
IMG_WIDTH  <- 12                             # inches
IMG_HEIGHT <- 7                              # inches
IMG_DPI    <- 150                            # resolution

# Helper: save the last ggplot and print a console message
save_plot <- function(filename, width = IMG_WIDTH, height = IMG_HEIGHT, dpi = IMG_DPI) {
  full_path <- file.path(SAVE_DIR, filename)
  ggsave(full_path, width = width, height = height, dpi = dpi, bg = "white")
  cat("  [SAVED]", full_path, "\n")
}

# ── 3. Load & tidy data ───────────────────────────────────────────────────────
cat("\n========================================\n")
cat(" Loading data ...\n")
cat("========================================\n")

raw <- read.csv(DATA_PATH, stringsAsFactors = FALSE)

gold <- raw %>%
  rename(
    Date             = Dates,
    Price_Up         = Price.Direction.Up,
    Price_Constant   = Price.Direction.Constant,
    Price_Down       = Price.Direction.Down,
    Asset_Comparison = Asset.Comparision,
    Past_Info        = Past.Information,
    Future_Info      = Future.Information,
    Sentiment        = Price.Sentiment
  ) %>%
  mutate(
    Date      = dmy(Date),
    Year      = year(Date),
    Month     = month(Date, label = TRUE),
    Sentiment = factor(Sentiment, levels = c("positive", "neutral", "none", "negative"))
  ) %>%
  filter(!is.na(Date))

bin_vars <- c("Price_Up", "Price_Constant", "Price_Down",
              "Asset_Comparison", "Past_Info", "Future_Info")

cat("  Rows loaded :", nrow(gold), "\n")
cat("  Date range  :", format(min(gold$Date)), "to", format(max(gold$Date)), "\n")

# Shared colour palette for sentiment
sentiment_palette <- c(
  "positive" = "#27ae60",
  "neutral"  = "#f39c12",
  "none"     = "#95a5a6",
  "negative" = "#c0392b"
)

# =============================================================================
#  UNIVARIATE PLOTS
# =============================================================================
cat("\n----------------------------------------\n")
cat(" UNIVARIATE PLOTS (Figures 1–4)\n")
cat("----------------------------------------\n")

# ── Figure 1: Sentiment Distribution ─────────────────────────────────────────
cat("Rendering Figure 1 – Sentiment Distribution ...\n")

sent_counts <- gold %>%
  count(Sentiment) %>%
  mutate(
    pct   = n / sum(n) * 100,
    label = paste0(format(n, big.mark = ","), "\n(", round(pct, 1), "%)")
  )

ggplot(sent_counts, aes(x = Sentiment, y = n, fill = Sentiment)) +
  geom_col(width = 0.65, colour = "white", linewidth = 0.4) +
  geom_text(aes(label = label), vjust = -0.4, size = 4, fontface = "bold") +
  scale_fill_manual(values = sentiment_palette, guide = "none") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
  labs(
    title    = "Figure 1 – Distribution of Price Sentiment in Gold-Market Headlines",
    subtitle = "Positive and negative sentiments dominate; very few neutral headlines",
    x        = "Price Sentiment",
    y        = "Number of Headlines",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title         = element_text(face = "bold", size = 15),
    plot.subtitle      = element_text(colour = "grey40"),
    axis.title         = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  )

save_plot("Fig01_Univariate_Sentiment_Distribution.png")

# ── Figure 2: Annual Headline Volume ─────────────────────────────────────────
cat("Rendering Figure 2 – Annual Headline Volume ...\n")

annual_counts <- gold %>% count(Year)

ggplot(annual_counts, aes(x = Year, y = n)) +
  geom_area(fill = "#f0c040", alpha = 0.35, colour = "#c8960c", linewidth = 0.9) +
  geom_point(colour = "#c8960c", size = 2.8) +
  annotate("rect", xmin = 2007.5, xmax = 2009.5,
           ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "#c0392b") +
  annotate("text", x = 2008.5, y = max(annual_counts$n) * 0.92,
           label = "GFC", colour = "#c0392b", fontface = "bold", size = 4) +
  annotate("rect", xmin = 2010.5, xmax = 2012.5,
           ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "#27ae60") +
  annotate("text", x = 2011.5, y = max(annual_counts$n) * 0.92,
           label = "Gold\nPeak", colour = "#27ae60", fontface = "bold", size = 3.5) +
  scale_x_continuous(breaks = seq(2000, 2019, 2)) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Figure 2 – Annual Volume of Gold-Market News Headlines (2000–2019)",
    subtitle = "Sharp growth from 2016 onward; notable spikes during major market events",
    x        = "Year",
    y        = "Number of Headlines",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(colour = "grey40"),
    axis.title    = element_text(face = "bold")
  )

save_plot("Fig02_Univariate_Annual_Volume.png")

# ── Figure 3: Binary Indicator Prevalence ─────────────────────────────────────
cat("Rendering Figure 3 – Binary Indicator Prevalence ...\n")

binary_long <- gold %>%
  select(all_of(bin_vars)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable, Value) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(
    Value    = factor(Value, labels = c("Absent (0)", "Present (1)")),
    Variable = recode(Variable,
      Price_Up         = "Price Direction Up",
      Price_Constant   = "Price Direction Constant",
      Price_Down       = "Price Direction Down",
      Asset_Comparison = "Asset Comparison",
      Past_Info        = "Past Information",
      Future_Info      = "Future Information"
    )
  )

ggplot(binary_long, aes(x = Variable, y = n, fill = Value)) +
  geom_col(position = "fill", width = 0.7, colour = "white") +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c("Absent (0)" = "#bdc3c7", "Present (1)" = "#2980b9")) +
  coord_flip() +
  labs(
    title    = "Figure 3 – Prevalence of Binary Indicator Variables",
    subtitle = "Proportion of headlines where each indicator is present vs. absent",
    x        = NULL,
    y        = "Proportion of Headlines",
    fill     = NULL,
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title      = element_text(face = "bold", size = 15),
    plot.subtitle   = element_text(colour = "grey40"),
    axis.title.x    = element_text(face = "bold"),
    legend.position = "bottom"
  )

save_plot("Fig03_Univariate_Binary_Prevalence.png")

# ── Figure 4: Monthly Seasonality ─────────────────────────────────────────────
cat("Rendering Figure 4 – Monthly Seasonality ...\n")

gold %>%
  count(Month) %>%
  ggplot(aes(x = Month, y = n, group = 1)) +
  geom_area(fill = "#f0c040", alpha = 0.22) +
  geom_line(colour = "#c8960c", linewidth = 1.3) +
  geom_point(colour = "#c8960c", size = 4.5, fill = "#f0c040", shape = 21, stroke = 1.6) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Figure 4 – Monthly Distribution of Gold-Market Headlines",
    subtitle = "Aggregated across all years (2000–2019)",
    x        = "Month",
    y        = "Number of Headlines",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(colour = "grey40"),
    axis.title    = element_text(face = "bold")
  )

save_plot("Fig04_Univariate_Monthly_Seasonality.png")

# =============================================================================
#  BIVARIATE PLOTS
# =============================================================================
cat("\n----------------------------------------\n")
cat(" BIVARIATE PLOTS (Figures 5–8)\n")
cat("----------------------------------------\n")

# ── Figure 5: Price Direction by Sentiment ────────────────────────────────────
cat("Rendering Figure 5 – Price Direction by Sentiment ...\n")

dir_sent <- gold %>%
  pivot_longer(cols = c(Price_Up, Price_Constant, Price_Down),
               names_to = "Direction", values_to = "Flag") %>%
  filter(Flag == 1) %>%
  count(Sentiment, Direction) %>%
  group_by(Sentiment) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup() %>%
  mutate(Direction = recode(Direction,
    Price_Up       = "Up",
    Price_Constant = "Constant",
    Price_Down     = "Down"
  ))

ggplot(dir_sent, aes(x = Sentiment, y = prop, fill = Direction)) +
  geom_col(width = 0.7, colour = "white") +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c("Up" = "#27ae60", "Constant" = "#f39c12", "Down" = "#c0392b")) +
  labs(
    title    = "Figure 5 – Price Direction Composition by Sentiment Class",
    subtitle = "Positive headlines heavily skew toward 'Up'; negative toward 'Down'",
    x        = "Price Sentiment",
    y        = "Proportion Within Sentiment",
    fill     = "Price Direction",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title      = element_text(face = "bold", size = 15),
    plot.subtitle   = element_text(colour = "grey40"),
    axis.title      = element_text(face = "bold"),
    legend.position = "right"
  )

save_plot("Fig05_Bivariate_Direction_by_Sentiment.png")

# ── Figure 6: Sentiment Trend Over Time ───────────────────────────────────────
cat("Rendering Figure 6 – Sentiment Trend Over Time ...\n")

sent_year <- gold %>%
  count(Year, Sentiment) %>%
  group_by(Year) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

ggplot(sent_year, aes(x = Year, y = prop, colour = Sentiment, group = Sentiment)) +
  geom_line(linewidth = 1.2, alpha = 0.9) +
  geom_point(size = 2.2, alpha = 0.85) +
  scale_colour_manual(values = sentiment_palette) +
  scale_y_continuous(labels = percent_format()) +
  scale_x_continuous(breaks = seq(2000, 2019, 2)) +
  labs(
    title    = "Figure 6 – Annual Sentiment Composition of Gold-Market Headlines",
    subtitle = "Positive vs. negative tone shifts markedly after the 2013 gold price correction",
    x        = "Year",
    y        = "Proportion of Headlines",
    colour   = "Sentiment",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title      = element_text(face = "bold", size = 15),
    plot.subtitle   = element_text(colour = "grey40"),
    axis.title      = element_text(face = "bold"),
    legend.position = "bottom"
  )

save_plot("Fig06_Bivariate_Sentiment_Over_Time.png")

# ── Figure 7: Asset Comparison by Sentiment ───────────────────────────────────
cat("Rendering Figure 7 – Asset Comparison by Sentiment ...\n")

asset_sent <- gold %>%
  count(Sentiment, Asset_Comparison) %>%
  group_by(Sentiment) %>%
  mutate(prop = n / sum(n)) %>%
  filter(Asset_Comparison == 1) %>%
  ungroup()

ggplot(asset_sent, aes(x = Sentiment, y = prop, fill = Sentiment)) +
  geom_col(width = 0.6, colour = "white") +
  geom_text(aes(label = paste0(round(prop * 100, 1), "%")),
            vjust = -0.6, fontface = "bold", size = 4.5) +
  scale_fill_manual(values = sentiment_palette, guide = "none") +
  scale_y_continuous(labels = percent_format(),
                     expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Figure 7 – Asset Comparison Prevalence by Sentiment Class",
    subtitle = "Proportion of headlines with Asset Comparison = 1 within each sentiment group",
    x        = "Sentiment",
    y        = "Proportion with Asset Comparison",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title         = element_text(face = "bold", size = 15),
    plot.subtitle      = element_text(colour = "grey40"),
    axis.title         = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  )

save_plot("Fig07_Bivariate_AssetComparison_by_Sentiment.png")

# ── Figure 8: Price Direction Rate by Year ────────────────────────────────────
cat("Rendering Figure 8 – Price Direction Rate by Year ...\n")

dir_year <- gold %>%
  pivot_longer(cols = c(Price_Up, Price_Constant, Price_Down),
               names_to = "Direction", values_to = "Flag") %>%
  group_by(Year, Direction) %>%
  summarise(rate = mean(Flag), .groups = "drop") %>%
  mutate(Direction = recode(Direction,
    Price_Up       = "Up",
    Price_Constant = "Constant",
    Price_Down     = "Down"
  ))

ggplot(dir_year, aes(x = Year, y = rate, colour = Direction, group = Direction)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = c("Up" = "#27ae60", "Constant" = "#f39c12", "Down" = "#c0392b")) +
  scale_y_continuous(labels = percent_format()) +
  scale_x_continuous(breaks = seq(2000, 2019, 2)) +
  labs(
    title    = "Figure 8 – Annual Rate of Price Direction Indicators",
    subtitle = "Proportion of headlines flagged for each directional cue per year",
    x        = "Year",
    y        = "Rate (proportion of headlines)",
    colour   = "Direction",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title      = element_text(face = "bold", size = 15),
    plot.subtitle   = element_text(colour = "grey40"),
    axis.title      = element_text(face = "bold"),
    legend.position = "bottom"
  )

save_plot("Fig08_Bivariate_Direction_Rate_by_Year.png")

# =============================================================================
#  MULTIVARIATE PLOTS
# =============================================================================
cat("\n----------------------------------------\n")
cat(" MULTIVARIATE PLOTS (Figures 9–12)\n")
cat("----------------------------------------\n")

# ── Figure 9: Correlation Heatmap ─────────────────────────────────────────────
cat("Rendering Figure 9 – Correlation Heatmap ...\n")

cor_mat <- gold %>%
  select(all_of(bin_vars)) %>%
  rename(
    `Price Up`       = Price_Up,
    `Price Constant` = Price_Constant,
    `Price Down`     = Price_Down,
    `Asset Comp.`    = Asset_Comparison,
    `Past Info`      = Past_Info,
    `Future Info`    = Future_Info
  ) %>%
  cor()

p_corr <- ggcorrplot(
  cor_mat,
  method   = "square",
  type     = "lower",
  lab      = TRUE,
  lab_size = 4.5,
  colors   = c("#c0392b", "white", "#27ae60"),
  title    = "Figure 9 – Correlation Heat-Map of Binary Indicator Variables",
  ggtheme  = theme_minimal(base_size = 13)
) +
  theme(
    plot.title   = element_text(face = "bold", size = 15),
    legend.title = element_text(face = "bold")
  )

# save directly (ggcorrplot returns a ggplot object)
ggsave(file.path(SAVE_DIR, "Fig09_Multivariate_Correlation_Heatmap.png"),
       plot = p_corr, width = IMG_WIDTH, height = IMG_HEIGHT,
       dpi = IMG_DPI, bg = "white")
cat("  [SAVED]", file.path(SAVE_DIR, "Fig09_Multivariate_Correlation_Heatmap.png"), "\n")

# ── Figure 10: Faceted Sentiment × Direction × Info-Type ──────────────────────
cat("Rendering Figure 10 – Faceted Sentiment × Direction × Info-Type ...\n")

multi_df <- gold %>%
  pivot_longer(cols = c(Price_Up, Price_Constant, Price_Down),
               names_to = "Direction", values_to = "Dir_Flag") %>%
  filter(Dir_Flag == 1) %>%
  pivot_longer(cols = c(Past_Info, Future_Info),
               names_to = "Info_Type", values_to = "Info_Flag") %>%
  count(Sentiment, Direction, Info_Type, Info_Flag) %>%
  group_by(Sentiment, Direction, Info_Type) %>%
  mutate(prop = n / sum(n)) %>%
  filter(Info_Flag == 1) %>%
  ungroup() %>%
  mutate(
    Direction = recode(Direction,
      Price_Up       = "Up",
      Price_Constant = "Constant",
      Price_Down     = "Down"
    ),
    Info_Type = recode(Info_Type,
      Past_Info   = "Past Information",
      Future_Info = "Future Information"
    )
  )

ggplot(multi_df, aes(x = Direction, y = prop, fill = Info_Type)) +
  geom_col(position = "dodge", width = 0.7, colour = "white") +
  facet_wrap(~ Sentiment, nrow = 1, labeller = label_both) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c("Past Information" = "#2980b9",
                                "Future Information" = "#e67e22")) +
  labs(
    title    = "Figure 10 – Information Time-Horizon by Price Direction and Sentiment",
    subtitle = "Each facet = one sentiment class; bars show presence rate of Past vs. Future info cues",
    x        = "Price Direction",
    y        = "Proportion with Information Cue",
    fill     = "Information Type",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title         = element_text(face = "bold", size = 15),
    plot.subtitle      = element_text(colour = "grey40"),
    strip.text         = element_text(face = "bold", size = 11),
    axis.title         = element_text(face = "bold"),
    legend.position    = "bottom",
    panel.grid.major.x = element_blank()
  )

save_plot("Fig10_Multivariate_Sentiment_Direction_InfoType.png", width = 14, height = 7)

# ── Figure 11: Annual Stacked Sentiment Bar ────────────────────────────────────
cat("Rendering Figure 11 – Annual Stacked Sentiment Bar ...\n")

ridge_df <- gold %>%
  count(Year, Sentiment) %>%
  mutate(Year = factor(Year))

ggplot(ridge_df, aes(x = n, y = Year, fill = Sentiment)) +
  geom_col(position = "stack", width = 0.75, alpha = 0.88, colour = "white") +
  scale_fill_manual(values = sentiment_palette) +
  scale_x_continuous(labels = comma) +
  labs(
    title    = "Figure 11 – Annual Headline Volume by Sentiment (2000–2019)",
    subtitle = "Stacked bars show absolute headline counts, coloured by sentiment polarity",
    x        = "Number of Headlines",
    y        = "Year",
    fill     = "Sentiment",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold", size = 15),
    plot.subtitle   = element_text(colour = "grey40"),
    axis.title      = element_text(face = "bold"),
    legend.position = "bottom"
  )

save_plot("Fig11_Multivariate_Annual_Stacked_Sentiment.png", width = 12, height = 9)

# ── Figure 12: Month × Sentiment Heatmap ──────────────────────────────────────
cat("Rendering Figure 12 – Month × Sentiment Heatmap ...\n")

heat_df <- gold %>%
  count(Sentiment, Month) %>%
  group_by(Sentiment) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

ggplot(heat_df, aes(x = Month, y = Sentiment, fill = prop)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  geom_text(aes(label = paste0(round(prop * 100, 1), "%")),
            size = 3.5, colour = "white", fontface = "bold") +
  scale_fill_gradientn(
    colours = c("#f7fbff", "#6baed6", "#08519c"),
    labels  = percent_format(),
    name    = "Proportion\nWithin Sentiment"
  ) +
  labs(
    title    = "Figure 12 – Seasonal Sentiment Pattern: Month × Sentiment Heatmap",
    subtitle = "Row-normalised proportions — each row sums to 100%",
    x        = "Month",
    y        = "Sentiment",
    caption  = "Source: Gold Dataset – Sinha & Khandait"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(colour = "grey40"),
    axis.title    = element_text(face = "bold"),
    panel.grid    = element_blank()
  )

save_plot("Fig12_Multivariate_Month_Sentiment_Heatmap.png")

# ── Done ──────────────────────────────────────────────────────────────────────
cat("\n========================================\n")
cat(" All 12 plots saved to:\n")
cat(" ", SAVE_DIR, "\n")
cat("========================================\n")
cat("\nFiles created:\n")
png_files <- list.files(SAVE_DIR, pattern = "^Fig\\d+.*\\.png$", full.names = FALSE)
for (f in sort(png_files)) cat("  -", f, "\n")
