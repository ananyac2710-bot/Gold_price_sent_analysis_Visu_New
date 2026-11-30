# ==============================================================================
# Dynamic Insights & Dynamic Chart Descriptions Generator Module
# ==============================================================================

fmt_r <- function(val) {
  if (is.na(val) || is.null(val)) return("N/A")
  gsub("-", "−", sprintf("%.3f", val))
}

safe_pair_cor <- function(df, col_a, col_b) {
  if (!(col_a %in% names(df)) || !(col_b %in% names(df)) || nrow(df) < 3) return(NA_real_)
  xa <- as.numeric(df[[col_a]])
  xb <- as.numeric(df[[col_b]])
  sa <- stats::sd(xa, na.rm = TRUE)
  sb <- stats::sd(xb, na.rm = TRUE)
  if (is.na(sa) || is.na(sb) || sa == 0 || sb == 0) return(NA_real_)
  stats::cor(xa, xb, use = "pairwise.complete.obs")
}

generate_dynamic_insights <- function(df, market_stats = NULL) {
  if (is.null(df) || nrow(df) == 0) {
    return(list(
      uni_findings   = list(c("No Data Available", "Load or upload a valid dataset to generate univariate insights.")),
      biv_findings   = list(c("No Data Available", "Load or upload a valid dataset to generate bivariate insights.")),
      multi_findings = list(c("No Data Available", "Load or upload a valid dataset to generate multivariate insights.")),
      implications   = list(c("No Data Available", "Upload a dataset to compute modelling implications.")),
      corr_summary_tbl = tibble(Relationship = character(), `Observed Rate` = character(), Implication = character()),
      corr_tbl         = tibble(`Variable Pair` = character(), `Pearson r` = character(), Interpretation = character()),
      export_df        = tibble(`Finding Type` = character(), `Key Finding` = character(), Implication = character())
    ))
  }

  n_tot <- nrow(df)
  sent_counts <- df %>%
    count(Sentiment, name = "n") %>%
    mutate(pct = n / sum(n) * 100)
  get_pct <- function(s) {
    v <- sent_counts$pct[as.character(sent_counts$Sentiment) == s]
    if (length(v) == 0) 0 else v[1]
  }
  pos_pct  <- get_pct("positive")
  neg_pct  <- get_pct("negative")
  neu_pct  <- get_pct("neutral")
  none_pct <- get_pct("none")

  dom_row  <- sent_counts %>% arrange(desc(n)) %>% dplyr::slice(1)
  rare_row <- sent_counts %>% arrange(n) %>% dplyr::slice(1)

  past_pct   <- mean(df$Past_Info == 1, na.rm = TRUE) * 100
  future_pct <- mean(df$Future_Info == 1, na.rm = TRUE) * 100
  const_pct  <- mean(df$Price_Constant == 1, na.rm = TRUE) * 100

  fut_sub <- df %>% filter(Future_Info == 1)
  fut_pos_pct <- if (nrow(fut_sub) > 0) mean(as.character(fut_sub$Sentiment) == "positive", na.rm = TRUE) * 100 else NA_real_
  fut_up_pct  <- if (nrow(fut_sub) > 0) mean(fut_sub$Price_Up == 1, na.rm = TRUE) * 100 else NA_real_

  yr_counts <- df %>% count(Year, name = "n") %>% arrange(desc(n))
  peak_yr   <- yr_counts$Year[1]
  peak_n    <- yr_counts$n[1]
  top3_yrs  <- head(yr_counts$Year, 3)
  top3_share <- sum(head(yr_counts$n, 3)) / n_tot * 100
  yr_min <- min(df$Year, na.rm = TRUE)
  yr_max <- max(df$Year, na.rm = TRUE)

  # Bivariate alignments (computed directly on active df)
  pos_df <- df %>% filter(as.character(Sentiment) == "positive")
  neg_df <- df %>% filter(as.character(Sentiment) == "negative")
  neu_df <- df %>% filter(as.character(Sentiment) == "neutral")
  non_df <- df %>% filter(as.character(Sentiment) == "none")

  pos_up_rate <- if (nrow(pos_df) > 0) mean(pos_df$Price_Up == 1, na.rm = TRUE) * 100 else NA_real_
  neg_dn_rate <- if (nrow(neg_df) > 0) mean(neg_df$Price_Down == 1, na.rm = TRUE) * 100 else NA_real_

  # Directional cue share within positive / negative (Price_Up / sum of directional flags)
  pos_dir_tot <- sum(pos_df$Price_Up + pos_df$Price_Constant + pos_df$Price_Down, na.rm = TRUE)
  pos_dir_up_share <- if (pos_dir_tot > 0) sum(pos_df$Price_Up, na.rm = TRUE) / pos_dir_tot * 100 else NA_real_
  neg_dir_tot <- sum(neg_df$Price_Up + neg_df$Price_Constant + neg_df$Price_Down, na.rm = TRUE)
  neg_dir_dn_share <- if (neg_dir_tot > 0) sum(neg_df$Price_Down, na.rm = TRUE) / neg_dir_tot * 100 else NA_real_

  # Regime split (use 2013 if inside range, otherwise median year)
  cutoff_yr <- if (yr_min < 2013 && yr_max > 2013) 2013L else as.integer(stats::median(df$Year, na.rm = TRUE))
  pre_df  <- df %>% filter(Year <= cutoff_yr)
  post_df <- df %>% filter(Year > cutoff_yr)
  pre_pos  <- if (nrow(pre_df) > 0) mean(as.character(pre_df$Sentiment) == "positive", na.rm = TRUE) * 100 else NA_real_
  pre_neg  <- if (nrow(pre_df) > 0) mean(as.character(pre_df$Sentiment) == "negative", na.rm = TRUE) * 100 else NA_real_
  post_pos <- if (nrow(post_df) > 0) mean(as.character(post_df$Sentiment) == "positive", na.rm = TRUE) * 100 else NA_real_
  post_neg <- if (nrow(post_df) > 0) mean(as.character(post_df$Sentiment) == "negative", na.rm = TRUE) * 100 else NA_real_

  # Asset comparison by sentiment
  ac_overall <- mean(df$Asset_Comparison == 1, na.rm = TRUE) * 100
  ac_neu_non <- df %>% filter(as.character(Sentiment) %in% c("neutral", "none"))
  ac_neu_rate <- if (nrow(ac_neu_non) > 0) mean(ac_neu_non$Asset_Comparison == 1, na.rm = TRUE) * 100 else NA_real_
  ac_dir_sub <- df %>% filter(as.character(Sentiment) %in% c("positive", "negative"))
  ac_dir_rate <- if (nrow(ac_dir_sub) > 0) mean(ac_dir_sub$Asset_Comparison == 1, na.rm = TRUE) * 100 else NA_real_

  # Correlations (handling constant columns safely)
  r_ud <- safe_pair_cor(df, "Price_Up", "Price_Down")
  r_pf <- safe_pair_cor(df, "Past_Info", "Future_Info")
  r_uc <- safe_pair_cor(df, "Price_Up", "Price_Constant")
  r_dc <- safe_pair_cor(df, "Price_Down", "Price_Constant")

  # Univariate findings (HTML + plain)
  uni_findings <- list(
    c(
      "Sentiment Class Distribution",
      sprintf(
        "Across <span class='hl-gold'>%s</span> valid headlines (<span class='hl-blue'>%d–%d</span>), <span class='hl-gold'>%s</span> is the largest class (<span class='hl-gold'>%.1f%%</span>), while <span class='hl-pos'>positive (%.1f%%)</span>, <span class='hl-neg'>negative (%.1f%%)</span>, 'none' (<span class='hl-blue'>%.1f%%</span>), and <span class='hl-amber'>neutral (%.1f%%)</span> show clear class imbalance (rarest: <span class='hl-amber'>%s</span>).",
        scales::comma(n_tot), yr_min, yr_max,
        as.character(dom_row$Sentiment), dom_row$pct,
        pos_pct, neg_pct, none_pct, neu_pct, as.character(rare_row$Sentiment)
      )
    ),
    c(
      "Information Time-Horizon Prevalence",
      sprintf(
        "<span class='hl-blue'>Past Information</span> appears in <span class='hl-gold'>%.1f%%</span> of headlines, making it nearly ubiquitous, whereas <span class='hl-amber'>Future Information</span> appears in only <span class='hl-gold'>%.1f%%</span> (%s headlines) and warrants dedicated treatment.",
        past_pct, future_pct, scales::comma(nrow(fut_sub))
      )
    ),
    c(
      "Future Information Polarity Skew",
      if (!is.na(fut_pos_pct)) {
        sprintf(
          "Among the <span class='hl-gold'>%s</span> Future Information headlines, <span class='hl-pos'>%.1f%%</span> carry positive sentiment and <span class='hl-pos'>%.1f%%</span> carry a Price Up annotation.",
          scales::comma(nrow(fut_sub)), fut_pos_pct, fut_up_pct
        )
      } else {
        "No Future Information headlines are present in the current dataset."
      }
    ),
    c(
      "Temporal Volume Concentration",
      sprintf(
        "Headline volume peaks in <span class='hl-gold'>%d</span> (<span class='hl-gold'>%s</span> headlines). The top 3 years (%s) account for <span class='hl-gold'>%.1f%%</span> of all records, making chronological train/test splitting essential.",
        peak_yr, scales::comma(peak_n), paste(sort(top3_yrs), collapse = ", "), top3_share
      )
    )
  )

  # Bivariate findings
  biv_findings <- list(
    c(
      "Headline Annotation Alignment (Not Market Accuracy)",
      sprintf(
        "Within the headline corpus, <span class='hl-pos'>positive</span> headlines carry Price Up in <span class='hl-gold'>%s</span> of cases (<span class='hl-gold'>%s</span> of positive directional cues) and <span class='hl-neg'>negative</span> headlines carry Price Down in <span class='hl-gold'>%s</span> of cases (<span class='hl-gold'>%s</span> of negative directional cues). Note: this measures internal text-annotation consistency, not realized market returns.",
        ifelse(is.na(pos_up_rate), "N/A", sprintf("%.1f%%", pos_up_rate)),
        ifelse(is.na(pos_dir_up_share), "N/A", sprintf("%.1f%%", pos_dir_up_share)),
        ifelse(is.na(neg_dn_rate), "N/A", sprintf("%.1f%%", neg_dn_rate)),
        ifelse(is.na(neg_dir_dn_share), "N/A", sprintf("%.1f%%", neg_dir_dn_share))
      )
    ),
    c(
      sprintf("Temporal Regime Shift Around %d", cutoff_yr),
      if (!is.na(pre_pos) && !is.na(post_neg)) {
        sprintf(
          "Up to <span class='hl-blue'>%d</span>, positive sentiment averaged <span class='hl-pos'>%.1f%%</span> vs. <span class='hl-neg'>%.1f%%</span> negative; after <span class='hl-gold'>%d</span>, shares shifted to <span class='hl-pos'>%.1f%%</span> positive vs. <span class='hl-neg'>%.1f%%</span> negative — confirming temporal non-stationarity.",
          cutoff_yr, pre_pos, pre_neg, cutoff_yr, post_pos, post_neg
        )
      } else {
        "All records fall on one side of the temporal midpoint, so cross-regime comparison is not applicable."
      }
    ),
    c(
      "Asset Comparison Framing",
      sprintf(
        "<span class='hl-gold'>Asset Comparison</span> appears in <span class='hl-gold'>%.1f%%</span> of all headlines (<span class='hl-amber'>%s</span> in neutral/none vs. <span class='hl-blue'>%s</span> in positive/negative), indicating whether comparative framing dilutes directional clarity.",
        ac_overall,
        ifelse(is.na(ac_neu_rate), "N/A", sprintf("%.1f%%", ac_neu_rate)),
        ifelse(is.na(ac_dir_rate), "N/A", sprintf("%.1f%%", ac_dir_rate))
      )
    )
  )

  # Optional real market finding appended to Bivariate/Market insights
  if (!is.null(market_stats) && !is.null(market_stats$sig_tests)) {
    sd_row <- market_stats$sig_tests %>% filter(Horizon == "Same-Day")
    nd_row <- market_stats$sig_tests %>% filter(Horizon == "1-Day Forward")
    fmt_pp <- function(v) if (length(v) == 0 || is.na(v[1])) "N/A" else sprintf("%+.3f pp", v[1])
    fmt_pv <- function(v) if (length(v) == 0 || is.na(v[1])) "N/A" else as.character(v[1])
    acc_str <- if (is.null(market_stats$next_day_acc) || is.na(market_stats$next_day_acc)) "N/A" else sprintf("%.1f%%", market_stats$next_day_acc)
    biv_findings[[4]] <- c(
      "Observed Market Returns: Same-Day vs. Next-Day",
      sprintf(
        "Joined against <span class='hl-gold'>%s</span> historical trading days, positive vs. negative headlines differ by <span class='hl-gold'>%s</span> on the <span class='hl-blue'>same day</span> (t p = <span class='hl-gold'>%s</span>), whereas the <span class='hl-amber'>1-day forward</span> spread is <span class='hl-gold'>%s</span> (t p = <span class='hl-gold'>%s</span>; next-day directional accuracy: <span class='hl-gold'>%s</span>).",
        scales::comma(market_stats$matched_count),
        fmt_pp(sd_row$`Diff (pp)`), fmt_pv(sd_row$`t p-value`),
        fmt_pp(nd_row$`Diff (pp)`), fmt_pv(nd_row$`t p-value`),
        acc_str
      )
    )
  }

  # Multivariate findings
  multi_findings <- list(
    c(
      "Temporal Framing Exclusivity (Past vs. Future)",
      sprintf(
        "In the active dataset, Past Information and Future Information exhibit Pearson <span class='hl-gold'>r = %s</span>%s.",
        fmt_r(r_pf),
        if (!is.na(r_pf) && r_pf <= -0.9) " — confirming near-complete mutual exclusivity" else ""
      )
    ),
    c(
      "Directional Flag Exclusivity (Up vs. Down)",
      sprintf(
        "Price Up and Price Down show Pearson <span class='hl-gold'>r = %s</span>%s.",
        fmt_r(r_ud),
        if (!is.na(r_ud) && r_ud <= -0.4) " — confirming strong directional separation across headlines" else ""
      )
    ),
    c(
      "Future Information × Sentiment × Direction Interaction",
      if (!is.na(fut_pos_pct)) {
        sprintf(
          "Even though Future Information appears in only <span class='hl-gold'>%.1f%%</span> of headlines, <span class='hl-pos'>%.1f%%</span> of those records are positive and <span class='hl-pos'>%.1f%%</span> carry Price Up cues.",
          future_pct, fut_pos_pct, fut_up_pct
        )
      } else {
        "No Future Information records exist in the active dataset to measure interaction effects."
      }
    )
  )

  corr_summary_tbl <- tibble(
    Relationship = c(
      "Positive Sentiment -> Price_Up Flag",
      "Negative Sentiment -> Price_Down Flag",
      "Neutral/None -> Asset_Comparison Rate",
      "Positive/Negative -> Asset_Comparison Rate"
    ),
    `Observed Rate` = c(
      ifelse(is.na(pos_up_rate), "N/A", sprintf("%.1f%%", pos_up_rate)),
      ifelse(is.na(neg_dn_rate), "N/A", sprintf("%.1f%%", neg_dn_rate)),
      ifelse(is.na(ac_neu_rate), "N/A", sprintf("%.1f%%", ac_neu_rate)),
      ifelse(is.na(ac_dir_rate), "N/A", sprintf("%.1f%%", ac_dir_rate))
    ),
    Implication = c(
      "Internal positive text-label alignment",
      "Internal negative text-label alignment",
      "Comparative framing prevalence in non-directional headlines",
      "Comparative framing prevalence in directional headlines"
    )
  )

  interp_cor <- function(r, msg_strong_neg, msg_mod) {
    if (is.na(r)) return("Constant column in active dataset (variance = 0)")
    if (r <= -0.9) return(msg_strong_neg)
    if (r <= -0.4) return(msg_mod)
    sprintf("Measured linear association (r = %s)", fmt_r(r))
  }

  corr_tbl <- tibble(
    `Variable Pair` = c(
      "Price_Up <-> Price_Down",
      "Past_Info <-> Future_Info",
      "Price_Up <-> Price_Constant",
      "Price_Down <-> Price_Constant"
    ),
    `Pearson r` = c(fmt_r(r_ud), fmt_r(r_pf), fmt_r(r_uc), fmt_r(r_dc)),
    Interpretation = c(
      interp_cor(r_ud, "Near-total directional exclusivity", "Strong directional exclusivity"),
      interp_cor(r_pf, "Near-perfect temporal exclusivity", "Moderate temporal trade-off"),
      interp_cor(r_uc, "Inverse directional pairing", "Moderate inverse pairing with Constant"),
      interp_cor(r_dc, "Inverse directional pairing", "Moderate inverse pairing with Constant")
    )
  )

  implications <- list(
    c(
      sprintf("Annotation vs. Market Separation (%s)", ifelse(is.null(market_stats), "N/A", sprintf("%.1f%% next-day", market_stats$next_day_acc))),
      "Separate internal headline label alignment from actual next-day market predictability using historical prices."
    ),
    c(
      sprintf("Rare Future Info Cues (%.1f%%)", future_pct),
      "Future-oriented headlines are uncommon; evaluate non-linear interaction models (Random Forest / XGBoost) to capture them."
    ),
    c(
      sprintf("Temporal Shift (cutoff %d)", cutoff_yr),
      "Use strict chronological train/test splits and rolling retraining to avoid future-data leakage."
    ),
    c(
      sprintf("Class Imbalance (neutral %.1f%%, constant %.1f%%)", neu_pct, const_pct),
      "Report Macro F1-score and PR-AUC alongside raw Accuracy so minority classes are evaluated fairly."
    )
  )

  # Plain-text dynamic export dataframe
  export_rows <- list(
    c("Univariate", sprintf("Active corpus: %s valid headlines (%d-%d); dominant class: %s (%.1f%%), positive %.1f%%, negative %.1f%%, neutral %.1f%%, none %.1f%%",
                            scales::comma(n_tot), yr_min, yr_max, as.character(dom_row$Sentiment), dom_row$pct, pos_pct, neg_pct, neu_pct, none_pct),
      "Address class imbalance with Macro F1 and class weighting"),
    c("Univariate", sprintf("Past Information: %.1f%%; Future Information: %.1f%% (%s records)",
                            past_pct, future_pct, scales::comma(nrow(fut_sub))),
      "Low-frequency future cues require careful feature selection"),
    c("Univariate", sprintf("Peak volume year: %d (%s headlines); top 3 years account for %.1f%% of volume",
                            peak_yr, scales::comma(peak_n), top3_share),
      "Use chronological train/test splitting"),
    c("Bivariate", sprintf("Headline label alignment: Positive->Price_Up %.1f%%; Negative->Price_Down %.1f%%",
                           ifelse(is.na(pos_up_rate), 0, pos_up_rate), ifelse(is.na(neg_dn_rate), 0, neg_dn_rate)),
      "Measures headline annotation consistency rather than future market accuracy"),
    c("Bivariate", sprintf("Regime comparison (<=%d vs >%d): Positive %.1f%%->%.1f%%; Negative %.1f%%->%.1f%%",
                           cutoff_yr, cutoff_yr, ifelse(is.na(pre_pos), 0, pre_pos), ifelse(is.na(post_pos), 0, post_pos),
                           ifelse(is.na(pre_neg), 0, pre_neg), ifelse(is.na(post_neg), 0, post_neg)),
      "Requires adaptive or rolling-window retraining"),
    c("Multivariate", sprintf("Correlations: Past<->Future r = %s; Price_Up<->Price_Down r = %s", fmt_r(r_pf), fmt_r(r_ud)),
      "Avoid redundant collinear predictors in linear models")
  )
  if (!is.null(market_stats) && !is.null(market_stats$sig_tests)) {
    sd_row <- market_stats$sig_tests %>% filter(Horizon == "Same-Day")
    nd_row <- market_stats$sig_tests %>% filter(Horizon == "1-Day Forward")
    fmt_pp <- function(v) if (length(v) == 0 || is.na(v[1])) "N/A" else sprintf("%+.3f pp", v[1])
    fmt_pv <- function(v) if (length(v) == 0 || is.na(v[1])) "N/A" else as.character(v[1])
    acc_str <- if (is.null(market_stats$next_day_acc) || is.na(market_stats$next_day_acc)) "N/A" else sprintf("%.1f%%", market_stats$next_day_acc)
    export_rows[[length(export_rows) + 1]] <- c(
      "Market Returns",
      sprintf("Same-day Pos-Neg return diff: %s (p=%s); 1-day forward diff: %s (p=%s); next-day accuracy: %s",
              fmt_pp(sd_row$`Diff (pp)`), fmt_pv(sd_row$`t p-value`),
              fmt_pp(nd_row$`Diff (pp)`), fmt_pv(nd_row$`t p-value`),
              acc_str),
      "Sentiment reflects contemporaneous moves strongly; forward edge must be tested out-of-sample"
    )
  }

  export_df <- tibble(
    `Finding Type` = purrr::map_chr(export_rows, 1),
    `Key Finding`  = purrr::map_chr(export_rows, 2),
    Implication    = purrr::map_chr(export_rows, 3)
  )

  list(
    uni_findings     = uni_findings,
    biv_findings     = biv_findings,
    multi_findings   = multi_findings,
    implications     = implications,
    corr_summary_tbl = corr_summary_tbl,
    corr_tbl         = corr_tbl,
    export_df        = export_df
  )
}

# ── Dynamic plot notes computed strictly from filtered_df() ────────────────────
generate_dynamic_plot_notes <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    empty_msg <- "No records match the active filters."
    return(setNames(as.list(rep(empty_msg, 12)), paste0("fig", 1:12)))
  }

  n_tot <- nrow(df)
  yr_min <- min(df$Year, na.rm = TRUE)
  yr_max <- max(df$Year, na.rm = TRUE)

  # Fig 1
  sc <- df %>% count(Sentiment, name = "n") %>% mutate(pct = n / sum(n) * 100) %>% arrange(desc(n))
  fig1_parts <- paste(
    sprintf("<span class='hl-gold'>%s: %.1f%%</span> (%s)", as.character(sc$Sentiment), sc$pct, scales::comma(sc$n)),
    collapse = ", "
  )
  fig1_note <- sprintf("Across <span class='hl-gold'>%s</span> filtered headlines: %s.", scales::comma(n_tot), fig1_parts)

  # Fig 2
  ann <- df %>% count(Year, name = "n") %>% arrange(Year)
  pk <- ann %>% arrange(desc(n)) %>% dplyr::slice(1)
  lo <- ann %>% arrange(n) %>% dplyr::slice(1)
  fig2_note <- sprintf(
    "From <span class='hl-blue'>%d to %d</span>, annual volume peaks in <span class='hl-gold'>%d (%s headlines)</span> and is lowest in <span class='hl-blue'>%d (%s)</span>.",
    yr_min, yr_max, pk$Year[1], scales::comma(pk$n[1]), lo$Year[1], scales::comma(lo$n[1])
  )

  # Fig 3
  past_r <- mean(df$Past_Info == 1, na.rm = TRUE) * 100
  fut_r  <- mean(df$Future_Info == 1, na.rm = TRUE) * 100
  up_r   <- mean(df$Price_Up == 1, na.rm = TRUE) * 100
  dn_r   <- mean(df$Price_Down == 1, na.rm = TRUE) * 100
  fig3_note <- sprintf(
    "In this selection, <span class='hl-blue'>Past Info</span> appears in <span class='hl-gold'>%.1f%%</span> and <span class='hl-amber'>Future Info</span> in <span class='hl-amber'>%.1f%%</span>; <span class='hl-pos'>Price Up</span> is flagged in <span class='hl-pos'>%.1f%%</span> vs. <span class='hl-neg'>Price Down %.1f%%</span>.",
    past_r, fut_r, up_r, dn_r
  )

  # Fig 4
  mo <- df %>%
    count(Year, Month_Name, name = "n") %>%
    group_by(Year) %>%
    mutate(ann_pct = n / sum(n) * 100) %>%
    ungroup() %>%
    group_by(Month_Name) %>%
    summarise(mean_pct = mean(ann_pct, na.rm = TRUE), total_n = sum(n), .groups = "drop") %>%
    arrange(desc(mean_pct))
  fig4_note <- sprintf(
    "Controlling for annual volume, the highest mean annual share is <span class='hl-gold'>%s (%.2f%%/yr</span>, %s total) and lowest is <span class='hl-blue'>%s (%.2f%%/yr</span>, %s total).",
    as.character(mo$Month_Name[1]), mo$mean_pct[1], scales::comma(mo$total_n[1]),
    as.character(mo$Month_Name[nrow(mo)]), mo$mean_pct[nrow(mo)], scales::comma(mo$total_n[nrow(mo)])
  )

  # Fig 5
  dir_sub <- df %>%
    select(Sentiment, Price_Up, Price_Constant, Price_Down) %>%
    pivot_longer(cols = c("Price_Up", "Price_Constant", "Price_Down"), names_to = "Dir", values_to = "Flag") %>%
    filter(Flag == 1)
  if (nrow(dir_sub) > 0) {
    pos_sub <- dir_sub %>% filter(as.character(Sentiment) == "positive")
    neg_sub <- dir_sub %>% filter(as.character(Sentiment) == "negative")
    p_up <- if (nrow(pos_sub) > 0) sprintf("%.1f%%", mean(pos_sub$Dir == "Price_Up") * 100) else "N/A"
    n_dn <- if (nrow(neg_sub) > 0) sprintf("%.1f%%", mean(neg_sub$Dir == "Price_Down") * 100) else "N/A"
    fig5_note <- sprintf(
      "Within directional flags (<span class='hl-gold'>%s</span> total cues), <span class='hl-pos'>positive</span> cues are Up in <span class='hl-pos'>%s</span> and <span class='hl-neg'>negative</span> cues are Down in <span class='hl-neg'>%s</span> of annotations.",
      scales::comma(nrow(dir_sub)), p_up, n_dn
    )
  } else {
    fig5_note <- "No directional cue flags (Price Up / Constant / Down) are active in this filtered subset."
  }

  # Fig 6
  sy <- df %>% count(Year, Sentiment, name = "n") %>% group_by(Year) %>% mutate(prop = n / sum(n) * 100) %>% ungroup()
  sy_pos <- sy %>% filter(as.character(Sentiment) == "positive")
  sy_neg <- sy %>% filter(as.character(Sentiment) == "negative")
  fig6_note <- sprintf(
    "Annual sentiment share across <span class='hl-blue'>%d–%d</span>: %s %s.",
    yr_min, yr_max,
    if (nrow(sy_pos) > 0) sprintf("<span class='hl-pos'>positive ranges %.1f%%–%.1f%%</span>", min(sy_pos$prop), max(sy_pos$prop)) else "positive not selected",
    if (nrow(sy_neg) > 0) sprintf("and <span class='hl-neg'>negative ranges %.1f%%–%.1f%%</span>", min(sy_neg$prop), max(sy_neg$prop)) else "and negative not selected"
  )

  # Fig 7
  ac_by <- df %>% group_by(Sentiment) %>% summarise(r = mean(Asset_Comparison, na.rm = TRUE) * 100, .groups = "drop") %>% arrange(desc(r))
  fig7_note <- sprintf(
    "Overall Asset Comparison rate is <span class='hl-gold'>%.1f%%</span>; highest in <span class='hl-gold'>%s (%.1f%%)</span> and lowest in <span class='hl-blue'>%s (%.1f%%)</span>.",
    mean(df$Asset_Comparison == 1, na.rm = TRUE) * 100,
    as.character(ac_by$Sentiment[1]), ac_by$r[1],
    as.character(ac_by$Sentiment[nrow(ac_by)]), ac_by$r[nrow(ac_by)]
  )

  # Fig 8
  dy <- df %>% group_by(Year) %>% summarise(up = mean(Price_Up) * 100, dn = mean(Price_Down) * 100, .groups = "drop")
  pk_up_yr <- dy$Year[which.max(dy$up)]
  pk_dn_yr <- dy$Year[which.max(dy$dn)]
  fig8_note <- sprintf(
    "Filtered annual cue rates: <span class='hl-pos'>Price Up</span> peaks in <span class='hl-pos'>%d (%.1f%%)</span>, while <span class='hl-neg'>Price Down</span> peaks in <span class='hl-neg'>%d (%.1f%%)</span>.",
    pk_up_yr, max(dy$up), pk_dn_yr, max(dy$dn)
  )

  # Fig 9
  r_pf <- safe_pair_cor(df, "Past_Info", "Future_Info")
  r_ud <- safe_pair_cor(df, "Price_Up", "Price_Down")
  fig9_note <- sprintf(
    "Filtered correlations: <span class='hl-blue'>Past vs. Future Info</span> <span class='hl-gold'>r = %s</span>; <span class='hl-pos'>Price Up</span> vs. <span class='hl-neg'>Price Down</span> <span class='hl-gold'>r = %s</span> (constant columns excluded automatically).",
    fmt_r(r_pf), fmt_r(r_ud)
  )

  # Fig 10
  fut_sel <- df %>% filter(Future_Info == 1)
  if (nrow(fut_sel) > 0) {
    fut_pos_s <- mean(as.character(fut_sel$Sentiment) == "positive", na.rm = TRUE) * 100
    fig10_note <- sprintf(
      "Among <span class='hl-amber'>%s</span> Future Information headlines in this filter, <span class='hl-pos'>%.1f%%</span> belong to positive sentiment.",
      scales::comma(nrow(fut_sel)), fut_pos_s
    )
  } else {
    fig10_note <- "No Future Information headlines are present in the active filter selection."
  }

  # Fig 11
  fig11_note <- sprintf(
    "Stacked annual counts (<span class='hl-gold'>%s</span> total headlines across <span class='hl-blue'>%d–%d</span>), peaking in <span class='hl-gold'>%d (%s)</span>.",
    scales::comma(n_tot), yr_min, yr_max, pk$Year[1], scales::comma(pk$n[1])
  )

  # Fig 12
  hm <- df %>% count(Sentiment, Month_Name, name = "n") %>% group_by(Sentiment) %>% mutate(prop = n / sum(n) * 100) %>% ungroup() %>% arrange(desc(prop))
  fig12_note <- sprintf(
    "Row-normalised monthly distribution across <span class='hl-gold'>%d</span> selected sentiment class(es); highest single cell is <span class='hl-gold'>%s in %s (%.1f%%)</span>.",
    n_distinct(df$Sentiment), as.character(hm$Sentiment[1]), as.character(hm$Month_Name[1]), hm$prop[1]
  )

  list(
    fig1  = fig1_note,  fig2  = fig2_note,  fig3  = fig3_note,  fig4  = fig4_note,
    fig5  = fig5_note,  fig6  = fig6_note,  fig7  = fig7_note,  fig8  = fig8_note,
    fig9  = fig9_note,  fig10 = fig10_note, fig11 = fig11_note, fig12 = fig12_note
  )
}
