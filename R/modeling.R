# ==============================================================================
# Chronological ML Modeling & Evaluation Module
# Logistic Regression, Random Forest, XGBoost (No Future-Data Leakage)
# ==============================================================================

STOPWORDS_BASIC <- c(
  "the", "and", "for", "with", "that", "this", "from", "are", "was", "were",
  "into", "over", "after", "amid", "near", "ahead", "says", "gold", "prices",
  "price", "futures", "market", "ounce", "oz", "as", "on", "in", "to", "of",
  "at", "by", "an", "is", "it", "be", "has", "have", "had", "will", "not"
)

build_text_vocab <- function(train_texts, max_terms = 35) {
  tokens_list <- strsplit(tolower(gsub("[^a-z0-9 ]", " ", train_texts)), "\\s+")
  all_toks <- unlist(tokens_list, use.names = FALSE)
  all_toks <- all_toks[nchar(all_toks) >= 3 & !(all_toks %in% STOPWORDS_BASIC) & !grepl("^[0-9]+$", all_toks)]
  if (length(all_toks) == 0) return(character(0))
  freq <- sort(table(all_toks), decreasing = TRUE)
  # Keep terms appearing at least 5 times and take top max_terms
  freq <- freq[freq >= 5]
  head(names(freq), max_terms)
}

build_dtm_features <- function(texts, vocab) {
  if (length(vocab) == 0) return(matrix(nrow = length(texts), ncol = 0))
  tokens_list <- strsplit(tolower(gsub("[^a-z0-9 ]", " ", texts)), "\\s+")
  mat <- matrix(0, nrow = length(texts), ncol = length(vocab))
  colnames(mat) <- paste0("kw_", vocab)
  for (i in seq_along(tokens_list)) {
    hits <- match(unique(tokens_list[[i]]), vocab)
    hits <- hits[!is.na(hits)]
    if (length(hits) > 0) mat[i, hits] <- 1
  }
  mat
}

compute_binary_metrics <- function(y_true, prob_pos, threshold = 0.5) {
  y_pred <- as.integer(prob_pos >= threshold)
  tp <- sum(y_true == 1 & y_pred == 1)
  tn <- sum(y_true == 0 & y_pred == 0)
  fp <- sum(y_true == 0 & y_pred == 1)
  fn <- sum(y_true == 1 & y_pred == 0)

  acc <- (tp + tn) / length(y_true)
  prec_1 <- if ((tp + fp) > 0) tp / (tp + fp) else 0
  rec_1  <- if ((tp + fn) > 0) tp / (tp + fn) else 0
  f1_1   <- if ((prec_1 + rec_1) > 0) 2 * prec_1 * rec_1 / (prec_1 + rec_1) else 0

  prec_0 <- if ((tn + fn) > 0) tn / (tn + fn) else 0
  rec_0  <- if ((tn + fp) > 0) tn / (tn + fp) else 0
  f1_0   <- if ((prec_0 + rec_0) > 0) 2 * prec_0 * rec_0 / (prec_0 + rec_0) else 0

  macro_f1 <- (f1_0 + f1_1) / 2

  roc_obj <- tryCatch(pROC::roc(y_true, prob_pos, quiet = TRUE, direction = "<"), error = function(e) NULL)
  roc_auc <- if (!is.null(roc_obj)) as.numeric(pROC::auc(roc_obj)) else NA_real_

  pr_obj <- tryCatch(
    PRROC::pr.curve(scores.class0 = prob_pos[y_true == 1],
                    scores.class1 = prob_pos[y_true == 0], curve = TRUE),
    error = function(e) NULL
  )
  pr_auc <- if (!is.null(pr_obj)) pr_obj$auc.integral else NA_real_

  roc_df <- if (!is.null(roc_obj)) {
    tibble(FPR = 1 - roc_obj$specificities, TPR = roc_obj$sensitivities) %>% arrange(FPR, TPR)
  } else {
    tibble(FPR = c(0, 1), TPR = c(0, 1))
  }

  pr_df <- if (!is.null(pr_obj) && !is.null(pr_obj$curve)) {
    tibble(Recall = pr_obj$curve[, 1], Precision = pr_obj$curve[, 2])
  } else {
    tibble(Recall = c(0, 1), Precision = c(mean(y_true), mean(y_true)))
  }

  cm <- matrix(c(tn, fp, fn, tp), nrow = 2, byrow = TRUE,
               dimnames = list(Actual = c("Down (0)", "Up (1)"),
                               Predicted = c("Down (0)", "Up (1)")))

  list(
    accuracy = acc,
    macro_f1 = macro_f1,
    roc_auc  = roc_auc,
    pr_auc   = pr_auc,
    cm       = cm,
    roc_df   = roc_df,
    pr_df    = pr_df
  )
}

run_chronological_models <- function(merged_df, target_mode = "next_day_market", train_frac = 0.8) {
  if (is.null(merged_df) || nrow(merged_df) < 100) {
    return(list(valid = FALSE, message = "At least 100 valid records are required to train and evaluate models."))
  }

  if (target_mode == "next_day_market") {
    model_df <- merged_df %>%
      filter(!is.na(Ret_1d), Ret_1d != 0) %>%
      arrange(Date) %>%
      mutate(
        Target       = as.integer(Ret_1d > 0),
        Sent_Pos     = as.integer(as.character(Sentiment) == "positive"),
        Sent_Neg     = as.integer(as.character(Sentiment) == "negative"),
        Sent_Neu     = as.integer(as.character(Sentiment) == "neutral")
      )
    struct_cols <- c("Price_Up", "Price_Constant", "Price_Down",
                     "Asset_Comparison", "Past_Info", "Future_Info",
                     "Sent_Pos", "Sent_Neg", "Sent_Neu")
    target_desc <- "Actual Next-Day Gold Return Direction (Close[t+1] > Close[t])"
  } else {
    # Headline Implied Direction (Up vs Down), excluding Sentiment to avoid trivial label leakage
    model_df <- merged_df %>%
      filter((Price_Up == 1 & Price_Down == 0) | (Price_Up == 0 & Price_Down == 1)) %>%
      arrange(Date) %>%
      mutate(Target = as.integer(Price_Up == 1))
    struct_cols <- c("Asset_Comparison", "Past_Info", "Future_Info")
    target_desc <- "Headline Implied Direction (Price_Up vs. Price_Down, from headline text & framing)"
  }

  if (nrow(model_df) < 100 || length(unique(model_df$Target)) < 2) {
    return(list(valid = FALSE, message = "Insufficient binary class diversity for chronological modeling."))
  }

  n_tot <- nrow(model_df)
  split_idx <- floor(n_tot * train_frac)
  train_df <- model_df[1:split_idx, , drop = FALSE]
  test_df  <- model_df[(split_idx + 1):n_tot, , drop = FALSE]

  if (length(unique(train_df$Target)) < 2 || length(unique(test_df$Target)) < 2) {
    return(list(valid = FALSE, message = "Train or test chronological split lacks both positive and negative classes."))
  }

  # Vocabulary built strictly on training headlines (no future-data leakage)
  vocab <- build_text_vocab(train_df$News, max_terms = 35)
  x_train_txt <- build_dtm_features(train_df$News, vocab)
  x_test_txt  <- build_dtm_features(test_df$News, vocab)

  x_train_struct <- as.matrix(train_df[, struct_cols, drop = FALSE])
  x_test_struct  <- as.matrix(test_df[, struct_cols, drop = FALSE])

  X_train <- cbind(x_train_struct, x_train_txt)
  X_test  <- cbind(x_test_struct, x_test_txt)

  # Drop zero-variance columns based ONLY on training set
  keep_cols <- apply(X_train, 2, function(col) stats::sd(col) > 0)
  X_train <- X_train[, keep_cols, drop = FALSE]
  X_test  <- X_test[, keep_cols, drop = FALSE]

  y_train <- train_df$Target
  y_test  <- test_df$Target

  # 1. Logistic Regression
  glm_train_df <- as.data.frame(X_train)
  glm_train_df$Target <- y_train
  glm_fit <- suppressWarnings(stats::glm(Target ~ ., data = glm_train_df, family = stats::binomial()))
  glm_prob <- suppressWarnings(as.numeric(stats::predict(glm_fit, newdata = as.data.frame(X_test), type = "response")))
  glm_prob[is.na(glm_prob)] <- mean(y_train)
  glm_res <- compute_binary_metrics(y_test, glm_prob)

  # 2. Random Forest
  set.seed(42)
  rf_fit <- randomForest::randomForest(
    x = X_train,
    y = factor(y_train, levels = c(0, 1)),
    ntree = 150,
    nodesize = 10,
    importance = TRUE
  )
  rf_prob <- as.numeric(stats::predict(rf_fit, newdata = X_test, type = "prob")[, "1"])
  rf_res <- compute_binary_metrics(y_test, rf_prob)

  # 3. XGBoost
  set.seed(42)
  dtrain <- xgboost::xgb.DMatrix(data = X_train, label = y_train)
  dtest  <- xgboost::xgb.DMatrix(data = X_test, label = y_test)
  xgb_fit <- xgboost::xgb.train(
    params  = list(
      objective   = "binary:logistic",
      eval_metric = "logloss",
      max_depth   = 4,
      eta         = 0.08,
      subsample   = 0.8,
      colsample_bytree = 0.8
    ),
    data    = dtrain,
    nrounds = 80,
    verbose = 0
  )
  xgb_prob <- as.numeric(stats::predict(xgb_fit, dtest))
  xgb_res <- compute_binary_metrics(y_test, xgb_prob)

  # Comparison summary table
  metrics_tbl <- tibble(
    Model      = c("Logistic Regression", "Random Forest", "XGBoost"),
    Accuracy   = round(c(glm_res$accuracy, rf_res$accuracy, xgb_res$accuracy) * 100, 2),
    `Macro F1` = round(c(glm_res$macro_f1, rf_res$macro_f1, xgb_res$macro_f1) * 100, 2),
    `ROC-AUC`  = round(c(glm_res$roc_auc,  rf_res$roc_auc,  xgb_res$roc_auc), 4),
    `PR-AUC`   = round(c(glm_res$pr_auc,   rf_res$pr_auc,   xgb_res$pr_auc), 4)
  )

  # Feature importance (XGBoost Gain + RF MeanDecreaseGini)
  xgb_imp <- tryCatch(
    xgboost::xgb.importance(model = xgb_fit) %>%
      as_tibble() %>%
      select(Feature, Gain) %>%
      head(15),
    error = function(e) tibble(Feature = character(), Gain = numeric())
  )

  rf_imp_mat <- randomForest::importance(rf_fit)
  rf_imp <- tibble(
    Feature = rownames(rf_imp_mat),
    MeanDecreaseGini = as.numeric(rf_imp_mat[, "MeanDecreaseGini"])
  ) %>%
    arrange(desc(MeanDecreaseGini)) %>%
    head(15)

  list(
    valid       = TRUE,
    target_desc = target_desc,
    n_train     = nrow(train_df),
    n_test      = nrow(test_df),
    train_range = paste0(min(train_df$Date), " to ", max(train_df$Date)),
    test_range  = paste0(min(test_df$Date), " to ", max(test_df$Date)),
    test_base_rate = round(mean(y_test) * 100, 2),
    n_features  = ncol(X_train),
    metrics_tbl = metrics_tbl,
    models = list(
      "Logistic Regression" = glm_res,
      "Random Forest"       = rf_res,
      "XGBoost"             = xgb_res
    ),
    xgb_imp = xgb_imp,
    rf_imp  = rf_imp
  )
}
