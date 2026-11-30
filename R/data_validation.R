# ==============================================================================
# Data Loading, Standardisation, and Validation Module
# ==============================================================================

SENTIMENT_LEVELS <- c("positive", "neutral", "none", "negative")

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

REQUIRED_STANDARD_COLS <- c(
  "Date", "News", "Price_Up", "Price_Constant", "Price_Down",
  "Asset_Comparison", "Past_Info", "Future_Info", "Sentiment"
)

BINARY_INDICATOR_COLS <- c(
  "Price_Up", "Price_Constant", "Price_Down",
  "Asset_Comparison", "Past_Info", "Future_Info"
)

standardise_col_names <- function(df) {
  for (old_nm in names(COL_RENAME_MAP)) {
    new_nm <- COL_RENAME_MAP[[old_nm]]
    if (old_nm %in% names(df) && !(new_nm %in% names(df))) {
      names(df)[names(df) == old_nm] <- new_nm
    }
  }
  df
}

parse_flexible_date <- function(x) {
  x_chr <- str_trim(as.character(x))
  parsed <- suppressWarnings(lubridate::dmy(x_chr))
  # Also try strict ISO YYYY-MM-DD (4-digit year >= 1900) for custom CSVs
  iso_mask <- is.na(parsed) & grepl("^(19|20)[0-9]{2}-[0-9]{2}-[0-9]{2}$", x_chr)
  if (any(iso_mask)) {
    parsed[iso_mask] <- suppressWarnings(lubridate::ymd(x_chr[iso_mask]))
  }
  parsed
}

validate_and_clean_gold_df <- function(raw_df, source_name = "Dataset") {
  df <- standardise_col_names(raw_df)
  raw_rows <- nrow(df)

  # 1. Required-column validation
  missing_cols <- setdiff(REQUIRED_STANDARD_COLS, names(df))
  if (length(missing_cols) > 0) {
    return(list(
      valid  = FALSE,
      data   = NULL,
      errors = paste0("Missing required column(s): ", paste(missing_cols, collapse = ", ")),
      report = list(
        source_name   = source_name,
        raw_rows      = raw_rows,
        missing_cols  = missing_cols
      )
    ))
  }

  # 2. Missing values in raw columns before cleaning
  raw_missing_tbl <- tibble(
    Column      = names(df),
    Missing     = purrr::map_int(names(df), ~ sum(is.na(df[[.x]]) | trimws(as.character(df[[.x]])) == "")),
    `Missing %` = round(Missing / max(raw_rows, 1) * 100, 2)
  )

  # 3. Date parsing & invalid-date removal report
  raw_dates <- as.character(df$Date)
  parsed_dates <- parse_flexible_date(raw_dates)
  invalid_date_idx <- which(is.na(parsed_dates))
  invalid_date_count <- length(invalid_date_idx)
  invalid_date_samples <- unique(raw_dates[invalid_date_idx])
  invalid_date_samples <- invalid_date_samples[!is.na(invalid_date_samples)][seq_len(min(5, sum(!is.na(invalid_date_samples))))]

  # 4. Sentiment normalisation & invalid sentiment detection
  raw_sent <- str_trim(tolower(as.character(df$Sentiment)))
  invalid_sent_mask <- is.na(raw_sent) | !(raw_sent %in% SENTIMENT_LEVELS)
  invalid_sent_count <- sum(invalid_sent_mask)
  invalid_sent_values <- unique(raw_sent[invalid_sent_mask])
  invalid_sent_values <- invalid_sent_values[!is.na(invalid_sent_values)]

  # 5. Coerce binary indicators and check for non-binary values
  non_binary_counts <- purrr::map_int(BINARY_INDICATOR_COLS, function(col) {
    vals <- suppressWarnings(as.numeric(df[[col]]))
    sum(is.na(vals) | !(vals %in% c(0, 1)))
  })
  names(non_binary_counts) <- BINARY_INDICATOR_COLS

  for (col in BINARY_INDICATOR_COLS) {
    vals <- suppressWarnings(as.numeric(df[[col]]))
    vals[is.na(vals)] <- 0L
    df[[col]] <- as.integer(vals != 0)
  }

  # 6. Duplicate headline detection (on raw valid-date records)
  df_clean <- df %>%
    mutate(
      Date      = parsed_dates,
      News      = as.character(News),
      Sentiment = raw_sent
    ) %>%
    filter(!is.na(Date), Sentiment %in% SENTIMENT_LEVELS) %>%
    mutate(
      Year       = as.integer(lubridate::year(Date)),
      Month      = as.integer(lubridate::month(Date)),
      Month_Num  = as.integer(lubridate::month(Date)),
      Month_Name = factor(lubridate::month(Date, label = TRUE, abbr = TRUE),
                          levels = month.abb, ordered = TRUE),
      Sentiment  = factor(Sentiment, levels = SENTIMENT_LEVELS)
    )

  dup_date_news <- sum(duplicated(df_clean[, c("Date", "News")]))
  dup_news_only <- sum(duplicated(tolower(str_trim(df_clean$News))))

  warnings_vec <- character(0)
  if (invalid_date_count > 0) {
    warnings_vec <- c(warnings_vec, sprintf("%s record(s) removed due to invalid dates.", scales::comma(invalid_date_count)))
  }
  if (invalid_sent_count > 0) {
    warnings_vec <- c(warnings_vec, sprintf("%s record(s) removed due to invalid sentiment labels.", scales::comma(invalid_sent_count)))
  }
  if (dup_date_news > 0) {
    warnings_vec <- c(warnings_vec, sprintf("%s exact duplicate (Date + Headline) record(s) detected.", scales::comma(dup_date_news)))
  }

  list(
    valid    = nrow(df_clean) > 0,
    data     = df_clean,
    errors   = if (nrow(df_clean) == 0) "No valid rows remain after date and sentiment validation." else NULL,
    warnings = warnings_vec,
    report   = list(
      source_name          = source_name,
      raw_rows             = raw_rows,
      clean_rows           = nrow(df_clean),
      invalid_date_count   = invalid_date_count,
      invalid_date_samples = invalid_date_samples,
      invalid_sent_count   = invalid_sent_count,
      invalid_sent_values  = invalid_sent_values,
      dup_date_news        = dup_date_news,
      dup_news_only        = dup_news_only,
      non_binary_counts    = non_binary_counts,
      raw_missing_tbl      = raw_missing_tbl
    )
  )
}

safe_cor_matrix <- function(df, cols, nice_names = NULL) {
  present <- intersect(cols, names(df))
  if (length(present) < 2 || nrow(df) < 2) {
    return(list(cor_mat = NULL, constant_cols = present, used_cols = character(0)))
  }
  sds <- purrr::map_dbl(present, ~ stats::sd(as.numeric(df[[.x]]), na.rm = TRUE))
  is_const <- is.na(sds) | sds == 0
  constant_cols <- present[is_const]
  used_cols <- present[!is_const]
  if (length(used_cols) < 2) {
    return(list(cor_mat = NULL, constant_cols = constant_cols, used_cols = used_cols))
  }
  mat_df <- df[, used_cols, drop = FALSE]
  if (!is.null(nice_names)) {
    names(mat_df) <- ifelse(names(mat_df) %in% names(nice_names),
                            unname(nice_names[names(mat_df)]),
                            names(mat_df))
  }
  cor_mat <- round(stats::cor(mat_df, use = "pairwise.complete.obs"), 3)
  list(cor_mat = cor_mat, constant_cols = constant_cols, used_cols = used_cols)
}
