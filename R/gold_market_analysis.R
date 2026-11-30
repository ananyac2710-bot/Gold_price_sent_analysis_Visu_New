# ==============================================================================
# Historical Gold Price Movement & Market Alignment Analysis Module
# ==============================================================================

load_gold_prices <- function(app_dir = ".") {
  candidates <- c(
    file.path(app_dir, "data", "gold_prices_historical.csv")
  )
  for (p in candidates) {
    if (file.exists(p)) {
      px <- readr::read_csv(p, show_col_types = FALSE) %>%
        mutate(Date = as.Date(Date)) %>%
        filter(!is.na(Date), !is.na(Close)) %>%
        arrange(Date) %>%
        distinct(Date, .keep_all = TRUE) %>%
        mutate(
          Prev_Close    = lag(Close, 1),
          Same_Day_Ret  = (Close / Prev_Close - 1) * 100,
          Ret_1d        = (lead(Close, 1) / Close - 1) * 100,
          Ret_3d        = (lead(Close, 3) / Close - 1) * 100,
          Ret_7d        = (lead(Close, 7) / Close - 1) * 100,
          Actual_Dir_Same = case_when(
            Same_Day_Ret > 0 ~ "Up",
            Same_Day_Ret < 0 ~ "Down",
            TRUE             ~ "Flat"
          ),
          Actual_Dir_1d = case_when(
            Ret_1d > 0 ~ "Up",
            Ret_1d < 0 ~ "Down",
            TRUE       ~ "Flat"
          )
        )
      return(px)
    }
  }
  NULL
}

join_headlines_with_prices <- function(news_df, price_df) {
  if (is.null(news_df) || nrow(news_df) == 0 || is.null(price_df) || nrow(price_df) == 0) {
    return(NULL)
  }
  # Forward rolling match to nearest trading day within 5 calendar days
  px_dates <- price_df$Date
  n_px <- length(px_dates)
  news_dates <- as.Date(news_df$Date)

  # Find index of largest px_date < news_date, so idx + 1 is smallest px_date >= news_date
  idx <- findInterval(as.numeric(news_dates) - 0.5, as.numeric(px_dates)) + 1L
  valid_idx <- ifelse(idx >= 1L & idx <= n_px, idx, NA_integer_)
  matched_date <- as.Date(rep(NA_character_, length(news_dates)))
  has_cand <- !is.na(valid_idx)
  matched_date[has_cand] <- px_dates[valid_idx[has_cand]]

  diff_days <- as.numeric(matched_date - news_dates)
  within_tol <- !is.na(diff_days) & diff_days >= 0 & diff_days <= 5
  final_idx <- ifelse(within_tol, valid_idx, NA_integer_)

  out <- news_df
  out$Trading_Date    <- as.Date(NA)
  out$Gold_Close      <- NA_real_
  out$Same_Day_Ret    <- NA_real_
  out$Ret_1d          <- NA_real_
  out$Ret_3d          <- NA_real_
  out$Ret_7d          <- NA_real_
  out$Actual_Dir_Same <- NA_character_
  out$Actual_Dir_1d   <- NA_character_

  ok <- !is.na(final_idx)
  if (any(ok)) {
    matched_px <- price_df[final_idx[ok], , drop = FALSE]
    out$Trading_Date[ok]    <- matched_px$Date
    out$Gold_Close[ok]      <- matched_px$Close
    out$Same_Day_Ret[ok]    <- matched_px$Same_Day_Ret
    out$Ret_1d[ok]          <- matched_px$Ret_1d
    out$Ret_3d[ok]          <- matched_px$Ret_3d
    out$Ret_7d[ok]          <- matched_px$Ret_7d
    out$Actual_Dir_Same[ok] <- matched_px$Actual_Dir_Same
    out$Actual_Dir_1d[ok]   <- matched_px$Actual_Dir_1d
  }
  out
}

compute_market_return_stats <- function(merged_df) {
  if (is.null(merged_df) || nrow(merged_df) == 0) return(NULL)
  matched <- merged_df %>% filter(!is.na(Gold_Close))
  if (nrow(matched) == 0) return(NULL)

  # 1. Returns by sentiment
  by_sentiment <- matched %>%
    group_by(Sentiment) %>%
    summarise(
      Headlines         = n(),
      `Same-Day Mean %` = round(mean(Same_Day_Ret, na.rm = TRUE), 3),
      `1-Day Mean %`    = round(mean(Ret_1d, na.rm = TRUE), 3),
      `3-Day Mean %`    = round(mean(Ret_3d, na.rm = TRUE), 3),
      `7-Day Mean %`    = round(mean(Ret_7d, na.rm = TRUE), 3),
      `1-Day Up Rate %` = round(mean(Ret_1d > 0, na.rm = TRUE) * 100, 1),
      `Same-Day Up %`   = round(mean(Same_Day_Ret > 0, na.rm = TRUE) * 100, 1),
      .groups = "drop"
    )

  # 2. Long format for horizon plotting
  ret_long <- matched %>%
    select(Sentiment, Same_Day_Ret, Ret_1d, Ret_3d, Ret_7d) %>%
    pivot_longer(
      cols      = c("Same_Day_Ret", "Ret_1d", "Ret_3d", "Ret_7d"),
      names_to  = "Horizon",
      values_to = "Return_Pct"
    ) %>%
    filter(!is.na(Return_Pct)) %>%
    mutate(
      Horizon = recode(
        Horizon,
        "Same_Day_Ret" = "Same-Day",
        "Ret_1d"       = "1-Day Forward",
        "Ret_3d"       = "3-Day Forward",
        "Ret_7d"       = "7-Day Forward"
      ),
      Horizon = factor(Horizon, levels = c("Same-Day", "1-Day Forward", "3-Day Forward", "7-Day Forward"))
    )

  # 3. Statistical significance tests: Positive vs Negative across horizons
  pos_df <- matched %>% filter(as.character(Sentiment) == "positive")
  neg_df <- matched %>% filter(as.character(Sentiment) == "negative")

  horizon_cols <- c(
    "Same-Day"      = "Same_Day_Ret",
    "1-Day Forward" = "Ret_1d",
    "3-Day Forward" = "Ret_3d",
    "7-Day Forward" = "Ret_7d"
  )

  sig_tests <- purrr::imap_dfr(horizon_cols, function(col_nm, label) {
    x_pos <- pos_df[[col_nm]]
    x_neg <- neg_df[[col_nm]]
    x_pos <- x_pos[!is.na(x_pos)]
    x_neg <- x_neg[!is.na(x_neg)]

    if (length(x_pos) < 5 || length(x_neg) < 5) {
      return(tibble(
        Horizon        = label,
        `Pos Mean (%)` = NA_real_,
        `Neg Mean (%)` = NA_real_,
        `Diff (pp)`    = NA_real_,
        `t-stat`       = NA_real_,
        `t p-value`    = NA_character_,
        `Wilcox p-val` = NA_character_,
        `Significant`  = "Insufficient N"
      ))
    }

    tt <- stats::t.test(x_pos, x_neg)
    wt <- stats::wilcox.test(x_pos, x_neg)
    p_t <- tt$p.value
    p_w <- wt$p.value

    tibble(
      Horizon        = label,
      `Pos Mean (%)` = round(mean(x_pos), 4),
      `Neg Mean (%)` = round(mean(x_neg), 4),
      `Diff (pp)`    = round(mean(x_pos) - mean(x_neg), 4),
      `t-stat`       = round(unname(tt$statistic), 2),
      `t p-value`    = ifelse(p_t < 0.0001, "< 0.0001", sprintf("%.4f", p_t)),
      `Wilcox p-val` = ifelse(p_w < 0.0001, "< 0.0001", sprintf("%.4f", p_w)),
      `Significant`  = ifelse(p_t < 0.05, "Yes (p < 0.05)", "No (p >= 0.05)")
    )
  })

  # 4. Headline annotation alignment vs actual market accuracy
  pos_neg <- matched %>% filter(as.character(Sentiment) %in% c("positive", "negative"))
  ann_align <- if (nrow(pos_neg) > 0) {
    mean(
      (as.character(pos_neg$Sentiment) == "positive" & pos_neg$Price_Up == 1) |
      (as.character(pos_neg$Sentiment) == "negative" & pos_neg$Price_Down == 1),
      na.rm = TRUE
    ) * 100
  } else NA_real_

  same_day_acc <- if (nrow(pos_neg) > 0) {
    sub_sd <- pos_neg %>% filter(!is.na(Same_Day_Ret))
    if (nrow(sub_sd) > 0) {
      mean(
        (as.character(sub_sd$Sentiment) == "positive" & sub_sd$Same_Day_Ret > 0) |
        (as.character(sub_sd$Sentiment) == "negative" & sub_sd$Same_Day_Ret < 0),
        na.rm = TRUE
      ) * 100
    } else NA_real_
  } else NA_real_

  next_day_acc <- if (nrow(pos_neg) > 0) {
    sub_nd <- pos_neg %>% filter(!is.na(Ret_1d))
    if (nrow(sub_nd) > 0) {
      mean(
        (as.character(sub_nd$Sentiment) == "positive" & sub_nd$Ret_1d > 0) |
        (as.character(sub_nd$Sentiment) == "negative" & sub_nd$Ret_1d < 0),
        na.rm = TRUE
      ) * 100
    } else NA_real_
  } else NA_real_

  validity_tbl <- tibble(
    Metric = c(
      "Headline Annotation Alignment (Sentiment vs. Price_Up/Down)",
      "Actual Same-Day Market Match (Sentiment vs. Same-Day Gold Return)",
      "Actual Next-Day Market Accuracy (Sentiment vs. 1-Day Forward Return)"
    ),
    `Observed Rate` = c(
      ifelse(is.na(ann_align), "N/A", sprintf("%.1f%%", ann_align)),
      ifelse(is.na(same_day_acc), "N/A", sprintf("%.1f%%", same_day_acc)),
      ifelse(is.na(next_day_acc), "N/A", sprintf("%.1f%%", next_day_acc))
    ),
    Interpretation = c(
      "Internal text-label consistency, NOT future trading accuracy",
      "Contemporaneous market move reflected in the day's news",
      "True out-of-sample directional signal for the following trading day"
    )
  )

  list(
    matched_count = nrow(matched),
    total_count   = nrow(merged_df),
    by_sentiment  = by_sentiment,
    ret_long      = ret_long,
    sig_tests     = sig_tests,
    validity_tbl  = validity_tbl,
    ann_align     = ann_align,
    same_day_acc  = same_day_acc,
    next_day_acc  = next_day_acc
  )
}
