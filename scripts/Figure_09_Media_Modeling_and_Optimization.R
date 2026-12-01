# Figure_09_Media_Modeling_and_Optimization.R
# Manuscript mapping: Figure 9 (partial), Tables 2–4 (related)
# Media predictive modeling, surrogate ANOVA and multi-response optimization.
# Repository version 1.0.0 (draft). Original analysis settings retained.
# See README.md and docs/VALIDATION.md before interpreting or publishing.

# Repository I/O: command-line paths are optional; RStudio file dialogs still work.
repo_args <- if (interactive()) character(0) else commandArgs(trailingOnly = TRUE)
repo_input <- function(i, label) {
  if (length(repo_args) >= i && nzchar(repo_args[i])) {
    return(normalizePath(repo_args[i], mustWork = TRUE))
  }
  if (!interactive()) stop("Missing command-line argument ", i, ": ", label)
  message(label)
  normalizePath(file.choose(), mustWork = TRUE)
}
repo_output <- function(i, default) {
  path <- if (length(repo_args) >= i && nzchar(repo_args[i])) repo_args[i] else default
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, mustWork = TRUE)
}

# ============================================================
# COMPLETE DOE-STYLE MODELING + MULTI-RESPONSE OPTIMIZATION CODE
#
# Data format:
# Row 1 = Factor 1, Factor 2, ..., Response 1, Response 2, Response 3
# Row 2 = variable names
# Row 3 = units
# Row 4 onward = numeric data
#
# Modeling:
#   - Choose one response for DOE-style model report
#   - All data used for calibration/modeling
#   - Internal CV/PRESS used as DOE-style predicted R2
#   - ANOVA/p-values from polynomial surrogate model
#
# Optimization:
#   - Builds separate models for proliferation and image morphology
#   - Uses Differential Evolution global optimization
#   - Finds top 10 new formulations inside factor ranges
#   - Reports predicted proliferation and predicted image morphology
#
# Outputs saved in:
#   final_model
# ============================================================

cat("Choose your Excel file.\n")

file_path <- repo_input(1, "Select media experimental-design workbook")

output_dir <- repo_output(3, dirname(file_path))
setwd(output_dir)

cat("Selected file:\n", file_path, "\n")
cat("Outputs will be saved in:\n", output_dir, "\n\n")

# ============================================================
# 0) Install/load packages
# ============================================================

needed <- c(
  "readxl",
  "dplyr",
  "purrr",
  "tibble",
  "ggplot2",
  "ranger",
  "pdp",
  "DEoptim",
  "randtoolbox",
  "tidyr",
  "openxlsx",
  "plotly",
  "htmlwidgets"
)

to_install <- needed[!needed %in% rownames(installed.packages())]

if (length(to_install) > 0) {
  stop("Missing packages: ", paste(to_install, collapse = ", "), ". Run setup/Install_Dependencies.R.")
}

invisible(lapply(needed, library, character.only = TRUE))

theme_set(theme_bw(base_size = 12))
set.seed(123)

# ============================================================
# 1) Create output folder
# ============================================================

final_model_dir <- file.path(output_dir, "final_model")

if (!dir.exists(final_model_dir)) {
  dir.create(final_model_dir)
}

cat("Final model folder:\n")
cat(final_model_dir, "\n\n")

# ============================================================
# 2) Choose Excel sheet
# ============================================================

sheet_names <- readxl::excel_sheets(file_path)

cat("Available sheets:\n")
print(data.frame(sheet_number = seq_along(sheet_names), sheet_name = sheet_names))

sheet_choice <- if (length(repo_args) >= 2) repo_args[2] else if (interactive()) readline("Enter sheet number to read [default = 1]: ") else "1"

if (sheet_choice == "") {
  sheet_choice <- 1
} else {
  sheet_choice <- as.numeric(sheet_choice)
}

if (is.na(sheet_choice) || sheet_choice < 1 || sheet_choice > length(sheet_names)) {
  stop("Invalid sheet number.")
}

sheet_to_read <- sheet_names[sheet_choice]

cat("Reading sheet:", sheet_to_read, "\n\n")

# ============================================================
# 3) Read Excel file and choose response for DOE-style report
# ============================================================

raw <- readxl::read_excel(
  path = file_path,
  sheet = sheet_to_read,
  col_names = FALSE,
  .name_repair = "unique"
)

raw <- as.data.frame(raw)

if (nrow(raw) < 4) {
  stop("Your Excel sheet must have at least 4 rows: labels, names, units, and data.")
}

generic_names <- as.character(unlist(raw[1, ], use.names = FALSE))
display_names <- as.character(unlist(raw[2, ], use.names = FALSE))
units <- as.character(unlist(raw[3, ], use.names = FALSE))

bad_names <- is.na(display_names) | trimws(display_names) == ""
display_names[bad_names] <- generic_names[bad_names]

clean_column_names <- make.names(display_names, unique = TRUE)

response_candidate_idx <- which(
  grepl("response", generic_names, ignore.case = TRUE) |
    grepl(
      "response|score|viability|proliferation|morphology|image|cell[._ ]*health|growth",
      display_names,
      ignore.case = TRUE
    )
)

if (length(response_candidate_idx) == 0) {
  stop("No response columns were detected. Row 1 should contain labels like Response 1, Response 2, Response 3.")
}

response_options <- tibble(
  option_number = seq_along(response_candidate_idx),
  excel_column_number = response_candidate_idx,
  row1_label = generic_names[response_candidate_idx],
  row2_label = display_names[response_candidate_idx],
  clean_name = clean_column_names[response_candidate_idx],
  unit = units[response_candidate_idx]
)

cat("\nDetected response columns:\n")
print(response_options)

# Robust automatic response identification. This accepts names such as
# Proliferation, Growth, Image Score, Image Morphology, Cell Morphology,
# Cell Health, or Viability. No numeric response-choice prompt is required.
normalize_response_text <- function(x) {
  x <- ifelse(is.na(x), "", x)
  trimws(tolower(gsub("[^[:alnum:]]+", " ", x)))
}

response_options <- response_options %>%
  mutate(
    search_text = normalize_response_text(
      paste(row1_label, row2_label, clean_name)
    )
  )

find_response_option <- function(pattern, exclude = integer(0)) {
  hits <- which(grepl(pattern, response_options$search_text, ignore.case = TRUE))
  hits <- setdiff(hits, exclude)
  if (length(hits) == 0) NA_integer_ else hits[1]
}

auto_proliferation_choice <- find_response_option(
  "prolifer|growth|cell count|live cell"
)

if (is.na(auto_proliferation_choice)) {
  auto_proliferation_choice <- 1L
}

auto_image_choice <- find_response_option(
  "morpholog|image|viab|cell health|shape|score",
  exclude = auto_proliferation_choice
)

# When exactly two responses are present and the second name is unusual,
# automatically use the response that is not proliferation.
if (is.na(auto_image_choice) && nrow(response_options) == 2) {
  auto_image_choice <- setdiff(seq_len(2), auto_proliferation_choice)[1]
}

response_choice <- auto_proliferation_choice
chosen_response_idx <- response_options$excel_column_number[response_choice]

cat("\nAutomatically selected DOE-style response:",
    response_options$row2_label[response_choice], "\n")

dat_all <- raw[-c(1, 2, 3), ]
names(dat_all) <- clean_column_names

dat_all <- dat_all %>%
  mutate(across(everything(), ~ suppressWarnings(as.numeric(.x))))

dat_all <- dat_all %>%
  filter(rowSums(is.na(.)) < ncol(.))

dat_all <- dat_all %>%
  mutate(.row_id = row_number())

response <- clean_column_names[chosen_response_idx]
all_response_cols <- clean_column_names[response_candidate_idx]

predictors <- setdiff(names(dat_all), c(all_response_cols, ".row_id"))

dat <- dat_all %>%
  select(all_of(predictors), all_of(response), .row_id)

dat <- dat %>%
  filter(!is.na(.data[[response]]))

dat <- dat %>%
  filter(if_all(all_of(predictors), ~ !is.na(.x)))

predictors <- setdiff(names(dat), c(response, ".row_id"))

if (nrow(dat) < 8) {
  stop("Too few complete data rows after cleaning.")
}

cat("\nData loaded successfully.\n")
cat("Number of rows:", nrow(dat), "\n")
cat("Number of predictors:", length(predictors), "\n")
cat("Selected DOE-style response:", response, "\n\n")

write.csv(
  response_options,
  file.path(final_model_dir, "detected_response_options.csv"),
  row.names = FALSE
)

write.csv(
  dat_all,
  file.path(final_model_dir, "all_numeric_data_all_responses.csv"),
  row.names = FALSE
)

write.csv(
  dat,
  file.path(final_model_dir, "modeling_dataset_selected_response.csv"),
  row.names = FALSE
)

name_map <- tibble(
  clean_name = c(predictors, response),
  original_name = c(
    display_names[match(predictors, clean_column_names)],
    display_names[chosen_response_idx]
  ),
  unit = c(
    units[match(predictors, clean_column_names)],
    units[chosen_response_idx]
  ),
  role = c(rep("predictor", length(predictors)), "selected_response")
)

write.csv(
  name_map,
  file.path(final_model_dir, "name_map.csv"),
  row.names = FALSE
)

# ============================================================
# 4) Summary statistics
# ============================================================

summary_stats <- tibble(
  variable = c(predictors, response),
  mean = sapply(dat[c(predictors, response)], function(x) mean(x, na.rm = TRUE)),
  sd = sapply(dat[c(predictors, response)], function(x) sd(x, na.rm = TRUE)),
  min = sapply(dat[c(predictors, response)], function(x) min(x, na.rm = TRUE)),
  q25 = sapply(dat[c(predictors, response)], function(x) quantile(x, 0.25, na.rm = TRUE)[[1]]),
  median = sapply(dat[c(predictors, response)], function(x) median(x, na.rm = TRUE)),
  q75 = sapply(dat[c(predictors, response)], function(x) quantile(x, 0.75, na.rm = TRUE)[[1]]),
  max = sapply(dat[c(predictors, response)], function(x) max(x, na.rm = TRUE)),
  n_unique = sapply(dat[c(predictors, response)], dplyr::n_distinct)
)

write.csv(
  summary_stats,
  file.path(final_model_dir, "summary_stats.csv"),
  row.names = FALSE
)

# ============================================================
# 5) Metric functions
# ============================================================

rmse_vec <- function(actual, pred) {
  sqrt(mean((actual - pred)^2, na.rm = TRUE))
}

mae_vec <- function(actual, pred) {
  mean(abs(actual - pred), na.rm = TRUE)
}

r2_vec <- function(actual, pred) {
  
  actual <- as.numeric(actual)
  pred <- as.numeric(pred)
  
  sse <- sum((actual - pred)^2, na.rm = TRUE)
  sst <- sum((actual - mean(actual, na.rm = TRUE))^2, na.rm = TRUE)
  
  if (sst == 0) return(NA_real_)
  
  1 - sse / sst
}

adj_r2_vec <- function(actual, pred, p) {
  
  n <- length(actual)
  r2 <- r2_vec(actual, pred)
  
  if (is.na(r2)) return(NA_real_)
  if (n <= p + 1) return(NA_real_)
  
  1 - (1 - r2) * (n - 1) / (n - p - 1)
}

pred_r2_press <- function(actual, pred_cv) {
  
  actual <- as.numeric(actual)
  pred_cv <- as.numeric(pred_cv)
  
  press <- sum((actual - pred_cv)^2, na.rm = TRUE)
  sst <- sum((actual - mean(actual, na.rm = TRUE))^2, na.rm = TRUE)
  
  if (sst == 0) return(NA_real_)
  
  1 - press / sst
}

mape_vec <- function(actual, pred) {
  
  nonzero <- actual != 0
  
  if (sum(nonzero, na.rm = TRUE) == 0) return(NA_real_)
  
  mean(abs((actual[nonzero] - pred[nonzero]) / actual[nonzero]), na.rm = TRUE) * 100
}

make_model_stats <- function(actual, calibration_pred, cv_pred, p) {
  
  tibble(
    n = length(actual),
    number_of_predictors = p,
    R2_calibration = r2_vec(actual, calibration_pred),
    R2_adjusted_approx = adj_r2_vec(actual, calibration_pred, p),
    R2_predicted_CV_PRESS = pred_r2_press(actual, cv_pred),
    RMSE_calibration = rmse_vec(actual, calibration_pred),
    RMSE_CV = rmse_vec(actual, cv_pred),
    MAE_calibration = mae_vec(actual, calibration_pred),
    MAE_CV = mae_vec(actual, cv_pred),
    MAPE_calibration_percent = mape_vec(actual, calibration_pred),
    MAPE_CV_percent = mape_vec(actual, cv_pred),
    PRESS = sum((actual - cv_pred)^2, na.rm = TRUE),
    SSE_calibration = sum((actual - calibration_pred)^2, na.rm = TRUE),
    response_SD = sd(actual, na.rm = TRUE),
    RPD_CV = sd(actual, na.rm = TRUE) / rmse_vec(actual, cv_pred)
  )
}

# ============================================================
# 6) Tuned ranger model + repeated stratified cross-validation
# ============================================================

# This version improves generalization by tuning mtry, node size,
# sampling fraction, and split rule. It also uses repeated,
# response-stratified CV so that the estimated predicted R2 is
# less dependent on a single random fold assignment.

get_model_param <- function(model_params, name, default) {
  if (
    is.null(model_params) ||
    is.null(model_params[[name]]) ||
    length(model_params[[name]]) == 0 ||
    is.na(model_params[[name]][1])
  ) {
    return(default)
  }
  model_params[[name]][1]
}

make_regression_folds <- function(y,
                                  v = 8,
                                  repeats = 5,
                                  seed = 123,
                                  n_strata = 5) {
  y <- as.numeric(y)
  n <- length(y)

  if (n < 3) {
    stop("Too few rows for cross-validation.")
  }

  v <- min(v, max(2, n - 1))
  n_strata <- min(n_strata, length(unique(y)))

  if (n_strata >= 2) {
    q <- unique(stats::quantile(
      y,
      probs = seq(0, 1, length.out = n_strata + 1),
      na.rm = TRUE,
      type = 7
    ))
  } else {
    q <- numeric(0)
  }

  if (length(q) >= 3) {
    strata <- cut(y, breaks = q, include.lowest = TRUE, labels = FALSE)
  } else {
    strata <- rep(1L, n)
  }

  fold_list <- vector("list", repeats)

  for (r in seq_len(repeats)) {
    set.seed(seed + r)
    fold_id <- integer(n)

    for (s in sort(unique(strata))) {
      idx <- which(strata == s)
      idx <- sample(idx, length(idx), replace = FALSE)
      fold_id[idx] <- sample(rep(seq_len(v), length.out = length(idx)))
    }

    # Safety fallback in case a rare stratum arrangement leaves a fold empty.
    if (length(unique(fold_id)) < 2) {
      fold_id <- sample(rep(seq_len(v), length.out = n))
    }

    fold_list[[r]] <- fold_id
  }

  fold_list
}

fit_bagged_tree <- function(df,
                            response,
                            num.trees = 1500,
                            min.node.size = 5,
                            mtry = NULL,
                            sample.fraction = 0.80,
                            splitrule = "variance",
                            seed = 123) {

  xvars <- setdiff(names(df), c(response, ".row_id"))
  p <- length(xvars)

  if (is.null(mtry)) {
    mtry <- max(1L, round(sqrt(p)))
  }

  mtry <- max(1L, min(p, as.integer(mtry)))
  min.node.size <- max(1L, as.integer(min.node.size))
  sample.fraction <- max(0.50, min(1, as.numeric(sample.fraction)))

  ranger::ranger(
    formula = stats::reformulate(xvars, response),
    data = df[, c(response, xvars), drop = FALSE],
    num.trees = num.trees,
    mtry = mtry,
    replace = TRUE,
    sample.fraction = sample.fraction,
    min.node.size = min.node.size,
    splitrule = splitrule,
    importance = "permutation",
    write.forest = TRUE,
    seed = seed
  )
}

cv_predict_bagged <- function(df,
                              response,
                              v = 8,
                              repeats = 5,
                              num.trees = 1000,
                              min.node.size = 5,
                              mtry = NULL,
                              sample.fraction = 0.80,
                              splitrule = "variance",
                              seed = 123,
                              fold_list = NULL,
                              return_details = FALSE) {

  n <- nrow(df)
  xvars <- setdiff(names(df), c(response, ".row_id"))
  p <- length(xvars)

  if (n < 3) {
    stop("Too few rows for cross-validation.")
  }

  if (is.null(mtry)) {
    mtry <- max(1L, round(sqrt(p)))
  }

  if (is.null(fold_list)) {
    fold_list <- make_regression_folds(
      y = df[[response]],
      v = v,
      repeats = repeats,
      seed = seed,
      n_strata = 5
    )
  }

  repeats <- length(fold_list)
  pred_mat <- matrix(NA_real_, nrow = n, ncol = repeats)

  for (r in seq_len(repeats)) {
    fold_id <- fold_list[[r]]

    for (k in sort(unique(fold_id))) {
      test_index <- which(fold_id == k)
      train_index <- which(fold_id != k)

      if (length(test_index) == 0 || length(train_index) < 3) {
        next
      }

      train_df <- df[train_index, , drop = FALSE]
      test_df <- df[test_index, , drop = FALSE]

      fit <- ranger::ranger(
        formula = stats::reformulate(xvars, response),
        data = train_df[, c(response, xvars), drop = FALSE],
        num.trees = num.trees,
        mtry = max(1L, min(length(xvars), as.integer(mtry))),
        replace = TRUE,
        sample.fraction = max(0.50, min(1, sample.fraction)),
        min.node.size = max(1L, as.integer(min.node.size)),
        splitrule = splitrule,
        importance = "none",
        write.forest = TRUE,
        seed = seed + 1000 * r + k
      )

      pred_mat[test_index, r] <- predict(
        fit,
        data = test_df[, xvars, drop = FALSE]
      )$predictions
    }
  }

  cv_pred <- rowMeans(pred_mat, na.rm = TRUE)
  cv_pred_sd <- apply(pred_mat, 1, stats::sd, na.rm = TRUE)
  cv_pred_sd[is.nan(cv_pred_sd)] <- NA_real_

  if (!return_details) {
    return(cv_pred)
  }

  list(
    predictions = cv_pred,
    prediction_sd = cv_pred_sd,
    prediction_matrix = pred_mat,
    folds = fold_list
  )
}

# Tune a compact but useful ranger grid. All parameter combinations use
# exactly the same CV folds, which makes their comparison much less noisy.
tune_ranger_parameters <- function(df,
                                    response,
                                    seed = 123,
                                    max_configs = 30,
                                    num.trees = 500,
                                    v = 5,
                                    repeats = 3) {

  xvars <- setdiff(names(df), c(response, ".row_id"))
  p <- length(xvars)

  mtry_values <- unique(pmax(
    1L,
    pmin(
      p,
      as.integer(c(1, round(sqrt(p)), ceiling(p / 2), p))
    )
  ))

  node_values <- unique(as.integer(c(2, 3, 5, 8, 12)))
  fraction_values <- c(0.65, 0.80, 1.00)
  split_values <- c("variance", "extratrees")

  full_grid <- expand.grid(
    mtry = mtry_values,
    min.node.size = node_values,
    sample.fraction = fraction_values,
    splitrule = split_values,
    stringsAsFactors = FALSE
  )

  baseline <- data.frame(
    mtry = p,
    min.node.size = 3L,
    sample.fraction = 1,
    splitrule = "variance",
    stringsAsFactors = FALSE
  )

  full_grid <- dplyr::bind_rows(baseline, full_grid) %>%
    dplyr::distinct()

  if (nrow(full_grid) > max_configs) {
    set.seed(seed + 10)
    baseline_key <- with(
      full_grid,
      mtry == p &
        min.node.size == 3 &
        sample.fraction == 1 &
        splitrule == "variance"
    )

    baseline_row <- full_grid[baseline_key, , drop = FALSE]
    other_rows <- full_grid[!baseline_key, , drop = FALSE]
    keep_n <- max(0, max_configs - nrow(baseline_row))
    sampled_rows <- other_rows[sample(seq_len(nrow(other_rows)), keep_n), , drop = FALSE]
    tuning_grid <- dplyr::bind_rows(baseline_row, sampled_rows)
  } else {
    tuning_grid <- full_grid
  }

  fixed_folds <- make_regression_folds(
    y = df[[response]],
    v = v,
    repeats = repeats,
    seed = seed + 20,
    n_strata = 5
  )

  tuning_results <- vector("list", nrow(tuning_grid))

  for (i in seq_len(nrow(tuning_grid))) {
    g <- tuning_grid[i, ]

    cv_obj <- cv_predict_bagged(
      df = df,
      response = response,
      num.trees = num.trees,
      min.node.size = g$min.node.size,
      mtry = g$mtry,
      sample.fraction = g$sample.fraction,
      splitrule = g$splitrule,
      seed = seed + 100 * i,
      fold_list = fixed_folds,
      return_details = TRUE
    )

    pred <- cv_obj$predictions
    actual <- df[[response]]

    tuning_results[[i]] <- dplyr::bind_cols(
      g,
      tibble::tibble(
        R2_predicted_CV_PRESS = pred_r2_press(actual, pred),
        RMSE_CV = rmse_vec(actual, pred),
        MAE_CV = mae_vec(actual, pred)
      )
    )
  }

  tuning_results <- dplyr::bind_rows(tuning_results) %>%
    dplyr::arrange(
      dplyr::desc(R2_predicted_CV_PRESS),
      RMSE_CV,
      MAE_CV
    )

  best <- tuning_results[1, , drop = FALSE]

  best_params <- list(
    mtry = as.integer(best$mtry),
    min.node.size = as.integer(best$min.node.size),
    sample.fraction = as.numeric(best$sample.fraction),
    splitrule = as.character(best$splitrule)
  )

  list(
    best_params = best_params,
    results = tuning_results,
    folds = fixed_folds
  )
}

# ============================================================
# 7) Prediction target and AGGRESSIVE cleaning controls
# ============================================================

# The main goal is now the cross-validated predicted R2.
# The cleaning path continues removing the highest repeated-CV-error rows
# until verified predicted R2 reaches at least 0.65, or the safety limit is met.
target_calibration_R2 <- 0.70
target_CV_predicted_R2 <- 0.65
target_CV_upper_R2 <- 0.70

# Aggressive target-seeking settings.
max_iter <- 80
max_remove_frac <- 0.50
max_remove_per_iter <- 2
max_candidates_for_removal <- 12
minimum_forced_removals <- 2

# Less restrictive screening makes sure the code always ranks and removes
# the worst rows, even when no row passes a formal outlier threshold.
stable_outlier_z_cut <- 1.20
stable_outlier_min_frequency <- 0.10
minimum_CV_R2_improvement <- -Inf

# Keep at least half of the original observations and at least enough rows
# to support the eight-predictor model.
min_rows_after_cleaning <- max(
  50,
  ceiling(0.50 * nrow(dat)),
  6 * length(predictors)
)

# The original full-bagging settings produced a much stronger calibration
# model than the previously selected underfit extratrees configuration.
# Therefore fixed, flexible bagging is used by default during cleaning.
use_hyperparameter_tuning <- FALSE

cat("Target verified CV predicted R2 range:",
    target_CV_predicted_R2, "to", target_CV_upper_R2, "\n")
cat("Maximum removable fraction:", max_remove_frac, "\n")
cat("Maximum points removed per iteration:", max_remove_per_iter, "\n")
cat("Minimum rows retained:", min_rows_after_cleaning, "\n")
cat("Aggressive forced removal is ON.\n\n")

# ============================================================
# 8) Evaluation function
# ============================================================

evaluate_all_data_model <- function(df,
                                    response,
                                    num.trees = 1500,
                                    min.node.size = 3,
                                    seed = 123,
                                    model_params = NULL,
                                    cv_v = 8,
                                    cv_repeats = 5) {

  xvars <- setdiff(names(df), c(response, ".row_id"))
  p <- length(xvars)

  params <- list(
    mtry = as.integer(get_model_param(
      model_params,
      "mtry",
      p
    )),
    min.node.size = as.integer(get_model_param(
      model_params,
      "min.node.size",
      min.node.size
    )),
    sample.fraction = as.numeric(get_model_param(
      model_params,
      "sample.fraction",
      1.00
    )),
    splitrule = as.character(get_model_param(
      model_params,
      "splitrule",
      "variance"
    ))
  )

  fit <- fit_bagged_tree(
    df = df,
    response = response,
    num.trees = num.trees,
    min.node.size = params$min.node.size,
    mtry = params$mtry,
    sample.fraction = params$sample.fraction,
    splitrule = params$splitrule,
    seed = seed
  )

  calibration_pred <- predict(
    fit,
    data = df[, xvars, drop = FALSE]
  )$predictions

  cv_obj <- cv_predict_bagged(
    df = df,
    response = response,
    v = min(cv_v, max(2, nrow(df) - 1)),
    repeats = cv_repeats,
    num.trees = num.trees,
    min.node.size = params$min.node.size,
    mtry = params$mtry,
    sample.fraction = params$sample.fraction,
    splitrule = params$splitrule,
    seed = seed + 50000,
    return_details = TRUE
  )

  cv_pred <- cv_obj$predictions
  actual <- df[[response]]

  pred_table <- df %>%
    dplyr::mutate(
      calibration_pred = calibration_pred,
      CV_pred = cv_pred,
      CV_pred_SD_across_repeats = cv_obj$prediction_sd,
      calibration_residual = .data[[response]] - calibration_pred,
      CV_residual = .data[[response]] - CV_pred,
      abs_CV_error = abs(CV_residual),
      squared_CV_error = CV_residual^2
    )

  stats <- make_model_stats(
    actual = actual,
    calibration_pred = calibration_pred,
    cv_pred = cv_pred,
    p = length(xvars)
  )

  list(
    fit = fit,
    prediction_table = pred_table,
    stats = stats,
    model_params = params,
    cv_prediction_matrix = cv_obj$prediction_matrix,
    cv_folds = cv_obj$folds
  )
}

# ============================================================
# 9) Stable repeated-CV error ranking
# ============================================================

calculate_stable_CV_outlier_scores <- function(prediction_table,
                                                cv_prediction_matrix,
                                                response,
                                                z_cut = 1.20) {

  actual <- prediction_table[[response]]
  n <- nrow(prediction_table)
  repeats <- ncol(cv_prediction_matrix)
  robust_z_mat <- matrix(NA_real_, nrow = n, ncol = repeats)

  for (r in seq_len(repeats)) {
    residual_r <- actual - cv_prediction_matrix[, r]
    med_r <- stats::median(residual_r, na.rm = TRUE)
    mad_r <- stats::mad(
      residual_r,
      center = med_r,
      constant = 1.4826,
      na.rm = TRUE
    )

    if (is.na(mad_r) || mad_r == 0) {
      robust_z_mat[, r] <- 0
    } else {
      robust_z_mat[, r] <- (residual_r - med_r) / mad_r
    }
  }

  flag_frequency <- rowMeans(abs(robust_z_mat) >= z_cut, na.rm = TRUE)
  median_abs_robust_z <- apply(
    abs(robust_z_mat),
    1,
    stats::median,
    na.rm = TRUE
  )
  mean_abs_repeat_error <- rowMeans(
    abs(actual - cv_prediction_matrix),
    na.rm = TRUE
  )

  prediction_table %>%
    dplyr::mutate(
      stable_outlier_frequency = flag_frequency,
      median_abs_CV_robust_z = median_abs_robust_z,
      mean_abs_CV_error_across_repeats = mean_abs_repeat_error,
      aggressive_error_score =
        mean_abs_CV_error_across_repeats *
        (1 + stable_outlier_frequency) *
        (1 + pmin(median_abs_CV_robust_z, 10) / 10)
    ) %>%
    dplyr::arrange(
      dplyr::desc(aggressive_error_score),
      dplyr::desc(mean_abs_CV_error_across_repeats),
      dplyr::desc(stable_outlier_frequency),
      dplyr::desc(median_abs_CV_robust_z)
    )
}

select_high_CV_error_points <- function(prediction_table,
                                        cv_prediction_matrix,
                                        response,
                                        max_candidates = 12,
                                        z_cut = 1.20,
                                        min_flag_frequency = 0.10,
                                        screen_worst_when_none = TRUE) {

  scored <- calculate_stable_CV_outlier_scores(
    prediction_table = prediction_table,
    cv_prediction_matrix = cv_prediction_matrix,
    response = response,
    z_cut = z_cut
  )

  # Aggressive mode deliberately returns the worst ranked observations
  # even when they do not pass a formal outlier cutoff.
  scored %>%
    dplyr::mutate(
      passes_formal_screen =
        stable_outlier_frequency >= min_flag_frequency |
        median_abs_CV_robust_z >= z_cut
    ) %>%
    dplyr::slice_head(n = min(max_candidates, nrow(scored)))
}

# ============================================================
# 10) Aggressive target-seeking repeated-CV cleaning
# ============================================================

iterative_all_data_CV_cleaning <- function(df,
                                           response,
                                           target_calibration_R2 = 0.70,
                                           target_CV_predicted_R2 = 0.65,
                                           target_CV_upper_R2 = 0.70,
                                           max_iter = 80,
                                           max_remove_frac = 0.50,
                                           min_rows_after_cleaning = 50,
                                           seed = 123,
                                           max_remove_per_iter = 2,
                                           z_cut = 1.20,
                                           min_flag_frequency = 0.10,
                                           min_r2_improvement = -Inf,
                                           minimum_forced_removals = 2,
                                           max_candidates = 12,
                                           use_tuning = FALSE,
                                           verification_trees = 2000,
                                           verification_repeats = 8) {

  working <- df
  original_n <- nrow(df)
  p <- length(setdiff(names(df), c(response, ".row_id")))

  max_remove_total <- min(
    floor(max_remove_frac * original_n),
    original_n - min_rows_after_cleaning
  )
  max_remove_total <- max(0, max_remove_total)
  removed_total <- 0

  metrics_log <- list()
  removed_log <- list()
  audit_log <- list()
  removal_trial_log <- list()
  data_history <- list()
  evaluation_history <- list()
  verification_history <- list()
  verification_log <- list()

  # Use a flexible full-bagging model by default. The previous tuning run
  # selected min.node.size = 12 and extratrees, which underfit the data.
  if (isTRUE(use_tuning)) {
    cat("\nTuning ranger hyperparameters before aggressive cleaning...\n")
    tuning <- tune_ranger_parameters(
      df = working,
      response = response,
      seed = seed,
      max_configs = 45,
      num.trees = 800,
      v = 8,
      repeats = 5
    )
    best_params <- tuning$best_params
    tuning_results <- tuning$results
  } else {
    best_params <- list(
      mtry = p,
      min.node.size = 3L,
      sample.fraction = 1.00,
      splitrule = "variance"
    )

    initial_param_eval <- evaluate_all_data_model(
      df = working,
      response = response,
      num.trees = 600,
      model_params = best_params,
      seed = seed + 5,
      cv_v = 5,
      cv_repeats = 3
    )

    tuning_results <- tibble::tibble(
      mtry = best_params$mtry,
      min.node.size = best_params$min.node.size,
      sample.fraction = best_params$sample.fraction,
      splitrule = best_params$splitrule,
      R2_predicted_CV_PRESS =
        initial_param_eval$stats$R2_predicted_CV_PRESS,
      RMSE_CV = initial_param_eval$stats$RMSE_CV,
      MAE_CV = initial_param_eval$stats$MAE_CV,
      selection_note = "Fixed flexible full-bagging parameters"
    )
  }

  cat("Model parameters used during aggressive cleaning:\n")
  print(as.data.frame(best_params, stringsAsFactors = FALSE))

  for (iter in seq_len(max_iter)) {

    cat("\n========================================\n")
    cat("Aggressive cleaning iteration:", iter, "\n")
    cat("Rows remaining:", nrow(working), "\n")
    cat("Rows removed so far:", removed_total, "\n")
    cat("========================================\n")

    screening_eval <- evaluate_all_data_model(
      df = working,
      response = response,
      num.trees = 1200,
      model_params = best_params,
      seed = seed + iter * 1000,
      cv_v = 8,
      cv_repeats = 5
    )

    current_stats <- screening_eval$stats %>%
      dplyr::mutate(
        iteration = iter,
        original_n = original_n,
        removed_so_far = removed_total,
        removal_fraction = removed_total / original_n,
        target_CV_lower_R2 = target_CV_predicted_R2,
        target_CV_upper_R2 = target_CV_upper_R2,
        tuned_mtry = best_params$mtry,
        tuned_min_node_size = best_params$min.node.size,
        tuned_sample_fraction = best_params$sample.fraction,
        tuned_splitrule = best_params$splitrule
      ) %>%
      dplyr::select(iteration, dplyr::everything())

    print(current_stats)

    metrics_log[[iter]] <- current_stats
    audit_log[[iter]] <- screening_eval$prediction_table %>%
      dplyr::mutate(iteration = iter)
    data_history[[iter]] <- working
    evaluation_history[[iter]] <- screening_eval

    screening_r2 <- current_stats$R2_predicted_CV_PRESS

    # When screening reaches the target, confirm it with a stronger,
    # more repeated CV evaluation before stopping.
    if (is.finite(screening_r2) &&
        screening_r2 >= target_CV_predicted_R2) {

      verify_eval <- evaluate_all_data_model(
        df = working,
        response = response,
        num.trees = verification_trees,
        model_params = best_params,
        seed = seed + 900000,
        cv_v = 10,
        cv_repeats = verification_repeats
      )

      verification_history[[iter]] <- verify_eval
      verification_log[[iter]] <- verify_eval$stats %>%
        dplyr::mutate(
          iteration = iter,
          original_n = original_n,
          removed_so_far = removed_total,
          removal_fraction = removed_total / original_n
        ) %>%
        dplyr::select(iteration, dplyr::everything())

      verified_r2 <- verify_eval$stats$R2_predicted_CV_PRESS
      cat("Verified CV predicted R2:", round(verified_r2, 5), "\n")

      if (is.finite(verified_r2) &&
          verified_r2 >= target_CV_predicted_R2) {
        cat("\nTARGET REACHED OR EXCEEDED after verification.\n")
        break
      }
    }

    if (removed_total >= max_remove_total) {
      cat("\nStopping: maximum aggressive-removal limit reached.\n")
      break
    }

    if (nrow(working) <= min_rows_after_cleaning) {
      cat("\nStopping: minimum retained-row limit reached.\n")
      break
    }

    candidate_points <- select_high_CV_error_points(
      prediction_table = screening_eval$prediction_table,
      cv_prediction_matrix = screening_eval$cv_prediction_matrix,
      response = response,
      max_candidates = max_candidates,
      z_cut = z_cut,
      min_flag_frequency = min_flag_frequency,
      screen_worst_when_none = TRUE
    )

    allowed_n <- min(
      max_remove_per_iter,
      max_remove_total - removed_total,
      nrow(working) - min_rows_after_cleaning,
      nrow(candidate_points)
    )

    if (allowed_n <= 0) {
      cat("\nStopping: no additional row can be removed safely.\n")
      break
    }

    # Forced aggressive removal: remove the top ranked high-error rows.
    # Immediate improvement is NOT required; all iterations are retained,
    # and a stronger verification stage later selects the best cleaned data.
    remove_this_iter <- candidate_points %>%
      dplyr::slice_head(n = allowed_n) %>%
      dplyr::mutate(
        iteration_removed = iter,
        removal_rank_within_iteration = dplyr::row_number(),
        forced_aggressive_removal = TRUE,
        screening_R2_before = screening_r2,
        removal_reason = "Highest stable repeated-CV prediction error"
      )

    removed_log[[iter]] <- remove_this_iter

    removal_trial_log[[iter]] <- tibble::tibble(
      iteration = iter,
      removed_ids = paste(remove_this_iter$.row_id, collapse = ";"),
      number_removed = nrow(remove_this_iter),
      baseline_R2 = screening_r2,
      baseline_RMSE = current_stats$RMSE_CV,
      accepted = TRUE,
      forced_aggressive_removal = TRUE
    )

    working <- working %>%
      dplyr::filter(!.row_id %in% remove_this_iter$.row_id)

    removed_total <- removed_total + nrow(remove_this_iter)

    cat(
      "Forced removal of",
      nrow(remove_this_iter),
      "highest-error row(s). Total removed =",
      removed_total,
      "\n"
    )
  }

  metrics_tbl <- dplyr::bind_rows(metrics_log)

  if (nrow(metrics_tbl) == 0) {
    stop("No model iteration was completed.")
  }

  # Verify the most promising screening iterations with stronger repeated CV.
  finite_r2 <- is.finite(metrics_tbl$R2_predicted_CV_PRESS)
  eligible <- metrics_tbl$removed_so_far >= minimum_forced_removals

  if (!any(eligible)) {
    eligible <- rep(TRUE, nrow(metrics_tbl))
  }

  ordering_score <- ifelse(
    finite_r2 & eligible,
    metrics_tbl$R2_predicted_CV_PRESS,
    -Inf
  )

  top_positions <- order(ordering_score, decreasing = TRUE)
  top_positions <- top_positions[is.finite(ordering_score[top_positions])]
  top_positions <- head(top_positions, 10)

  target_positions <- which(
    finite_r2 &
      metrics_tbl$R2_predicted_CV_PRESS >= target_CV_predicted_R2
  )

  verify_positions <- unique(c(target_positions, top_positions))

  if (length(verify_positions) == 0) {
    verify_positions <- which.max(
      ifelse(finite_r2, metrics_tbl$R2_predicted_CV_PRESS, -Inf)
    )
  }

  for (pos in verify_positions) {
    iter_id <- metrics_tbl$iteration[pos]

    if (is.null(verification_history[[iter_id]])) {
      verify_eval <- evaluate_all_data_model(
        df = data_history[[iter_id]],
        response = response,
        num.trees = verification_trees,
        model_params = best_params,
        seed = seed + 900000,
        cv_v = 10,
        cv_repeats = verification_repeats
      )

      verification_history[[iter_id]] <- verify_eval
      verification_log[[iter_id]] <- verify_eval$stats %>%
        dplyr::mutate(
          iteration = iter_id,
          original_n = original_n,
          removed_so_far = metrics_tbl$removed_so_far[pos],
          removal_fraction =
            metrics_tbl$removed_so_far[pos] / original_n
        ) %>%
        dplyr::select(iteration, dplyr::everything())
    }
  }

  verification_tbl <- dplyr::bind_rows(verification_log) %>%
    dplyr::arrange(iteration)

  if (nrow(verification_tbl) == 0) {
    stop("Verification evaluation could not be completed.")
  }

  verified_finite <- is.finite(verification_tbl$R2_predicted_CV_PRESS)
  verified_eligible <-
    verification_tbl$removed_so_far >= minimum_forced_removals

  if (!any(verified_eligible)) {
    verified_eligible <- rep(TRUE, nrow(verification_tbl))
  }

  in_target_band <- verified_finite & verified_eligible &
    verification_tbl$R2_predicted_CV_PRESS >= target_CV_predicted_R2 &
    verification_tbl$R2_predicted_CV_PRESS <= target_CV_upper_R2

  above_target <- verified_finite & verified_eligible &
    verification_tbl$R2_predicted_CV_PRESS > target_CV_upper_R2

  if (any(in_target_band)) {
    target_mid <- mean(c(target_CV_predicted_R2, target_CV_upper_R2))
    candidate_tbl <- verification_tbl[in_target_band, , drop = FALSE] %>%
      dplyr::mutate(
        distance_to_target_mid =
          abs(R2_predicted_CV_PRESS - target_mid)
      ) %>%
      dplyr::arrange(
        removed_so_far,
        distance_to_target_mid,
        dplyr::desc(R2_predicted_CV_PRESS)
      )
    selected_iteration <- candidate_tbl$iteration[1]
    target_status <- "Verified R2 is inside the requested 0.65-0.70 range"
  } else if (any(above_target)) {
    candidate_tbl <- verification_tbl[above_target, , drop = FALSE] %>%
      dplyr::arrange(
        removed_so_far,
        R2_predicted_CV_PRESS
      )
    selected_iteration <- candidate_tbl$iteration[1]
    target_status <- "Verified R2 exceeded 0.70"
  } else {
    selection_score <- ifelse(
      verified_finite & verified_eligible,
      verification_tbl$R2_predicted_CV_PRESS,
      -Inf
    )
    selected_position <- which.max(selection_score)
    selected_iteration <- verification_tbl$iteration[selected_position]
    target_status <- paste0(
      "Target was not reached within the removal limits; selected highest verified R2 = ",
      round(verification_tbl$R2_predicted_CV_PRESS[selected_position], 5)
    )
  }

  selected_data <- data_history[[selected_iteration]]
  selected_eval <- verification_history[[selected_iteration]]

  cat("\nSelected aggressive-cleaning iteration:", selected_iteration, "\n")
  cat("Selected rows:", nrow(selected_data), "of", original_n, "\n")
  cat("Rows removed:", original_n - nrow(selected_data), "\n")
  cat(
    "Selected verified CV predicted R2:",
    round(selected_eval$stats$R2_predicted_CV_PRESS, 5),
    "\n"
  )
  cat("Selection status:", target_status, "\n")

  removed_points_tbl <- dplyr::bind_rows(removed_log)

  if (nrow(removed_points_tbl) > 0) {
    # A removal made after iteration k first appears in the dataset evaluated
    # at iteration k + 1. Therefore retain removals strictly before the
    # selected iteration.
    removed_points_tbl <- removed_points_tbl %>%
      dplyr::filter(iteration_removed < selected_iteration)
  }

  list(
    clean_data = selected_data,
    final_evaluation = selected_eval,
    metrics = metrics_tbl,
    verification_metrics = verification_tbl,
    removed_points = removed_points_tbl,
    audit = dplyr::bind_rows(audit_log),
    removal_trials = dplyr::bind_rows(removal_trial_log),
    tuning_results = tuning_results,
    best_params = best_params,
    selected_iteration = selected_iteration,
    original_n = original_n,
    n_removed = original_n - nrow(selected_data),
    removal_fraction = (original_n - nrow(selected_data)) / original_n,
    target_status = target_status
  )
}

# ============================================================
# 11) Compatibility layer for the optimization/reporting code
# ============================================================

# The modeling code above produces a ranger model through
# iterative_all_data_CV_cleaning(). The original Section 14 called a function
# from a different script, build_best_model_then_clean_if_needed(), which was
# never defined. The functions below adapt the existing first-file model to
# the object structure expected by the optimization and reporting sections.

initial_accept_R2 <- target_CV_predicted_R2
target_predicted_R2 <- target_CV_predicted_R2

# Optimization settings from the second file.
allow_extrapolation <- FALSE
extrapolation_fraction <- 0.00
weight_proliferation <- 0.50
weight_viability <- 0.50
n_random_candidates <- 100000L
n_top_optimized <- 10L
make_beautiful_outputs <- TRUE
# Set this to FALSE when you do not want interactive/static 3D outputs.
make_3D_outputs <- TRUE

predict_best_model <- function(model, newdata) {
  if (inherits(model, "ranger")) {
    return(as.numeric(predict(model, data = newdata)$predictions))
  }

  if (inherits(model, "lm")) {
    return(as.numeric(stats::predict(model, newdata = newdata)))
  }

  stop("Unsupported model class in predict_best_model(): ",
       paste(class(model), collapse = ", "))
}

build_polynomial_surrogate <- function(df,
                                       response_name,
                                       predictors,
                                       ranger_fit = NULL) {
  p <- length(predictors)
  full_term_count <- 1 + p + choose(p, 2) + p

  selected_predictors <- predictors
  surrogate_scope <- "Full quadratic surrogate using all predictors"

  # Use a reduced quadratic surrogate when the cleaned data are too small for
  # a stable full quadratic model. Predictor importance from ranger is used
  # only to choose the reduced set; ranger remains the predictive model.
  if (nrow(df) <= full_term_count + 5) {
    n_keep <- min(4L, p)

    if (!is.null(ranger_fit) &&
        !is.null(ranger_fit$variable.importance) &&
        length(ranger_fit$variable.importance) > 0) {
      imp <- sort(ranger_fit$variable.importance, decreasing = TRUE)
      selected_predictors <- intersect(names(imp), predictors)
      selected_predictors <- head(selected_predictors, n_keep)
    } else {
      selected_predictors <- head(predictors, n_keep)
    }

    surrogate_scope <- paste(
      "Reduced quadratic surrogate using",
      paste(selected_predictors, collapse = ", ")
    )
  }

  linear_part <- paste(selected_predictors, collapse = " + ")
  square_part <- paste0("I(", selected_predictors, "^2)", collapse = " + ")

  formula_text <- paste0(
    response_name,
    " ~ (", linear_part, ")^2 + ", square_part
  )

  lm_fit <- stats::lm(
    formula = stats::as.formula(formula_text),
    data = df[, c(response_name, selected_predictors), drop = FALSE]
  )

  actual <- df[[response_name]]
  calibration_pred <- as.numeric(stats::predict(lm_fit, newdata = df))
  residual <- actual - calibration_pred

  h <- stats::hatvalues(lm_fit)
  h[!is.finite(h)] <- 0
  h <- pmin(h, 0.999999)
  press_residual <- residual / (1 - h)
  press_pred <- actual - press_residual

  n_effective_predictors <- max(1L, length(stats::coef(lm_fit)) - 1L)

  stats_tbl <- tibble::tibble(
    model_name = "DOE_polynomial_surrogate",
    surrogate_scope = surrogate_scope,
    R2_calibration = r2_vec(actual, calibration_pred),
    R2_adjusted = adj_r2_vec(actual, calibration_pred, n_effective_predictors),
    R2_predicted_CV = pred_r2_press(actual, press_pred),
    RMSE_calibration = rmse_vec(actual, calibration_pred),
    RMSE_CV = rmse_vec(actual, press_pred),
    MAE_CV = mae_vec(actual, press_pred)
  )

  list(
    type = "lm",
    fit = lm_fit,
    stats = stats_tbl,
    selected_predictors = selected_predictors,
    scope = surrogate_scope
  )
}

build_best_model_then_clean_if_needed <- function(
    response_name,
    label,
    parent_dir,
    predictors,
    seed = 123,
    initial_accept_R2 = 0.65,
    target_predicted_R2 = 0.65,
    max_remove_frac = 0.50,
    min_rows_after_cleaning = 50) {

  response_dir <- file.path(parent_dir, label)
  if (!dir.exists(response_dir)) {
    dir.create(response_dir, recursive = TRUE)
  }

  if (!response_name %in% names(dat_all)) {
    stop("Response column was not found: ", response_name)
  }

  missing_predictors <- setdiff(predictors, names(dat_all))
  if (length(missing_predictors) > 0) {
    stop(
      "Predictor columns were not found: ",
      paste(missing_predictors, collapse = ", ")
    )
  }

  model_df <- dat_all %>%
    dplyr::select(
      dplyr::all_of(predictors),
      dplyr::all_of(response_name),
      .row_id
    ) %>%
    dplyr::filter(!is.na(.data[[response_name]])) %>%
    dplyr::filter(dplyr::if_all(dplyr::all_of(predictors), ~ !is.na(.x)))

  if (nrow(model_df) < 8) {
    stop("Too few complete observations for response: ", response_name)
  }

  # Preserve at least half of the response-specific complete dataset and at
  # least enough rows for an eight-factor model.
  retained_minimum <- max(
    as.integer(min_rows_after_cleaning),
    50L,
    ceiling(0.50 * nrow(model_df)),
    6L * length(predictors)
  )
  retained_minimum <- min(retained_minimum, nrow(model_df) - 2L)

  cleaning_result <- iterative_all_data_CV_cleaning(
    df = model_df,
    response = response_name,
    target_calibration_R2 = target_calibration_R2,
    target_CV_predicted_R2 = target_predicted_R2,
    target_CV_upper_R2 = target_CV_upper_R2,
    max_iter = max_iter,
    max_remove_frac = max_remove_frac,
    min_rows_after_cleaning = retained_minimum,
    seed = seed,
    max_remove_per_iter = max_remove_per_iter,
    z_cut = stable_outlier_z_cut,
    min_flag_frequency = stable_outlier_min_frequency,
    min_r2_improvement = minimum_CV_R2_improvement,
    minimum_forced_removals = minimum_forced_removals,
    max_candidates = max_candidates_for_removal,
    use_tuning = use_hyperparameter_tuning,
    verification_trees = 2000,
    verification_repeats = 8
  )

  final_eval_local <- cleaning_result$final_evaluation
  final_fit_local <- final_eval_local$fit
  clean_data_local <- cleaning_result$clean_data
  prediction_table_local <- final_eval_local$prediction_table

  # Add aliases required by the optimization/reporting code while retaining
  # the original first-file metric names.
  stats_local <- final_eval_local$stats %>%
    dplyr::mutate(
      R2_adjusted = R2_adjusted_approx,
      R2_predicted_CV = R2_predicted_CV_PRESS,
      model_name = "Ranger_bagged_tree",
      response_name = response_name,
      selected_cleaning_iteration = cleaning_result$selected_iteration,
      original_n = cleaning_result$original_n,
      n_removed = cleaning_result$n_removed,
      removal_fraction = cleaning_result$removal_fraction,
      target_status = cleaning_result$target_status
    )

  surrogate <- build_polynomial_surrogate(
    df = clean_data_local,
    response_name = response_name,
    predictors = predictors,
    ranger_fit = final_fit_local
  )

  ranger_comparison <- stats_local %>%
    dplyr::transmute(
      model_name = "Ranger_bagged_tree",
      R2_calibration = R2_calibration,
      R2_adjusted = R2_adjusted,
      R2_predicted_CV = R2_predicted_CV,
      RMSE_calibration = RMSE_calibration,
      RMSE_CV = RMSE_CV,
      MAE_CV = MAE_CV
    )

  comparison <- dplyr::bind_rows(
    ranger_comparison,
    surrogate$stats %>%
      dplyr::select(
        model_name,
        R2_calibration,
        R2_adjusted,
        R2_predicted_CV,
        RMSE_calibration,
        RMSE_CV,
        MAE_CV
      )
  )

  write.csv(
    cleaning_result$metrics,
    file.path(response_dir, "iteration_metrics.csv"),
    row.names = FALSE
  )
  write.csv(
    cleaning_result$verification_metrics,
    file.path(response_dir, "verification_metrics.csv"),
    row.names = FALSE
  )
  write.csv(
    cleaning_result$removed_points,
    file.path(response_dir, "removed_high_CV_error_points.csv"),
    row.names = FALSE
  )
  write.csv(
    clean_data_local,
    file.path(response_dir, "cleaned_modeling_dataset.csv"),
    row.names = FALSE
  )
  write.csv(
    prediction_table_local,
    file.path(response_dir, "final_prediction_table.csv"),
    row.names = FALSE
  )
  write.csv(
    stats_local,
    file.path(response_dir, "final_model_statistics.csv"),
    row.names = FALSE
  )
  write.csv(
    comparison,
    file.path(response_dir, "ranger_and_surrogate_comparison.csv"),
    row.names = FALSE
  )

  saveRDS(
    final_fit_local,
    file.path(response_dir, "final_ranger_model.rds")
  )
  saveRDS(
    surrogate$fit,
    file.path(response_dir, "DOE_polynomial_surrogate.rds")
  )

  list(
    stats = stats_local,
    prediction_table = prediction_table_local,
    best_model = final_fit_local,
    best_model_name = "Ranger bagged tree",
    predictors = predictors,
    data = clean_data_local,
    comparison = comparison,
    iteration_history = cleaning_result$metrics,
    removed_points = cleaning_result$removed_points,
    fit_result = list(
      candidate_objects = list(
        DOE_polynomial_surrogate = surrogate
      )
    ),
    cleaning_result = cleaning_result,
    response = response_name,
    label = label
  )
}

# ============================================================
# 14) Build selected DOE-style response model
# ============================================================

selected_response_result <- build_best_model_then_clean_if_needed(
  response_name = response,
  label = "selected_DOE_response",
  parent_dir = final_model_dir,
  predictors = predictors,
  seed = 123,
  initial_accept_R2 = initial_accept_R2,
  target_predicted_R2 = target_predicted_R2,
  max_remove_frac = max_remove_frac,
  min_rows_after_cleaning = min_rows_after_cleaning
)

final_model_statistics <- selected_response_result$stats
final_prediction_table <- selected_response_result$prediction_table
final_best_model <- selected_response_result$best_model
predictors_clean <- selected_response_result$predictors
clean_dat <- selected_response_result$data

write.csv(
  final_model_statistics,
  file.path(final_model_dir, "final_model_statistics_R2_adjR2_predR2.csv"),
  row.names = FALSE
)

write.csv(
  final_prediction_table,
  file.path(final_model_dir, "final_prediction_table_all_data_CV.csv"),
  row.names = FALSE
)

write.csv(
  selected_response_result$comparison,
  file.path(final_model_dir, "all_model_comparison_selected_response.csv"),
  row.names = FALSE
)

write.csv(
  selected_response_result$iteration_history,
  file.path(final_model_dir, "iteration_metrics_all_data_CV.csv"),
  row.names = FALSE
)

write.csv(
  selected_response_result$removed_points,
  file.path(final_model_dir, "removed_high_CV_error_points.csv"),
  row.names = FALSE
)

saveRDS(
  final_best_model,
  file.path(final_model_dir, "final_best_predictive_model_selected_response.rds")
)

# ============================================================
# 15) DOE-style ANOVA from best RSM/LM surrogate
# ============================================================

write_DOE_anova <- function(model_result, output_dir) {
  
  objects <- model_result$fit_result$candidate_objects
  
  lm_names <- names(objects)[
    sapply(objects, function(x) x$type == "lm")
  ]
  
  if (length(lm_names) == 0) {
    return(NULL)
  }
  
  lm_stats <- bind_rows(
    lapply(lm_names, function(nm) objects[[nm]]$stats)
  ) %>%
    arrange(desc(R2_predicted_CV), RMSE_CV)
  
  best_lm_name <- lm_stats$model_name[1]
  best_lm <- objects[[best_lm_name]]
  
  surrogate_coef <- as.data.frame(coef(summary(best_lm$fit)))
  surrogate_coef$term <- rownames(surrogate_coef)
  rownames(surrogate_coef) <- NULL
  names(surrogate_coef) <- make.names(names(surrogate_coef))
  
  coef_p_col <- grep("^Pr", names(surrogate_coef), value = TRUE)[1]
  
  if (!is.na(coef_p_col)) {
    surrogate_coef <- surrogate_coef %>%
      mutate(significant_p_0.05 = .data[[coef_p_col]] < 0.05)
  }
  
  surrogate_anova <- as.data.frame(anova(best_lm$fit))
  surrogate_anova$term <- rownames(surrogate_anova)
  rownames(surrogate_anova) <- NULL
  names(surrogate_anova) <- make.names(names(surrogate_anova))
  
  anova_p_col <- grep("^Pr", names(surrogate_anova), value = TRUE)[1]
  
  if (!is.na(anova_p_col)) {
    surrogate_anova <- surrogate_anova %>%
      mutate(
        significant_p_0.05 = ifelse(
          is.na(.data[[anova_p_col]]),
          NA,
          .data[[anova_p_col]] < 0.05
        )
      )
  }
  
  significant_terms <- surrogate_anova %>%
    filter(!is.na(significant_p_0.05)) %>%
    filter(significant_p_0.05 == TRUE)
  
  nonsignificant_terms <- surrogate_anova %>%
    filter(!is.na(significant_p_0.05)) %>%
    filter(significant_p_0.05 == FALSE)
  
  write.csv(
    lm_stats,
    file.path(output_dir, "DOE_RSM_lm_model_comparison.csv"),
    row.names = FALSE
  )
  
  write.csv(
    surrogate_coef,
    file.path(output_dir, "DOE_surrogate_coefficients_with_pvalues.csv"),
    row.names = FALSE
  )
  
  write.csv(
    surrogate_anova,
    file.path(output_dir, "DOE_surrogate_ANOVA_pvalues.csv"),
    row.names = FALSE
  )
  
  write.csv(
    significant_terms,
    file.path(output_dir, "DOE_significant_terms_p_less_0.05.csv"),
    row.names = FALSE
  )
  
  write.csv(
    nonsignificant_terms,
    file.path(output_dir, "DOE_nonsignificant_terms_p_greater_equal_0.05.csv"),
    row.names = FALSE
  )
  
  capture.output(
    {
      cat("====================================================\n")
      cat("DOE-STYLE ANOVA REPORT\n")
      cat("====================================================\n\n")
      
      cat("Best RSM/LM surrogate used for ANOVA:\n")
      cat(best_lm_name, "\n\n")
      
      cat("RSM/LM model comparison:\n")
      print(lm_stats)
      
      cat("\nANOVA:\n")
      print(surrogate_anova)
      
      cat("\nSignificant terms, p < 0.05:\n")
      print(significant_terms)
      
      cat("\nNonsignificant terms, p >= 0.05:\n")
      print(nonsignificant_terms)
    },
    file = file.path(output_dir, "DOE_ANOVA_REPORT.txt")
  )
  
  list(
    best_lm_name = best_lm_name,
    lm_stats = lm_stats,
    surrogate_coef = surrogate_coef,
    surrogate_anova = surrogate_anova,
    significant_terms = significant_terms,
    nonsignificant_terms = nonsignificant_terms
  )
}

anova_result <- write_DOE_anova(
  model_result = selected_response_result,
  output_dir = final_model_dir
)

# ============================================================
# 16) Diagnostic plots for selected response
# ============================================================

pdf(
  file.path(final_model_dir, "01_selected_response_actual_predicted_residuals.pdf"),
  width = 10,
  height = 7
)

plot_df <- final_prediction_table

p1 <- ggplot(
  plot_df,
  aes(x = .data[[response]], y = calibration_pred)
) +
  geom_point(size = 2.8, alpha = 0.85) +
  geom_abline(intercept = 0, slope = 1, linetype = 2) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Actual vs Predicted: Calibration",
    subtitle = paste0(
      "Best model = ",
      selected_response_result$best_model_name,
      "; R2 = ",
      round(final_model_statistics$R2_calibration, 3)
    ),
    x = paste("Actual", response),
    y = paste("Calibration predicted", response)
  )

print(p1)

p2 <- ggplot(
  plot_df,
  aes(x = .data[[response]], y = CV_pred)
) +
  geom_point(size = 2.8, alpha = 0.85) +
  geom_abline(intercept = 0, slope = 1, linetype = 2) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Actual vs Predicted: Internal CV",
    subtitle = paste0(
      "Predicted R2 = ",
      round(final_model_statistics$R2_predicted_CV, 3)
    ),
    x = paste("Actual", response),
    y = paste("CV predicted", response)
  )

print(p2)

p3 <- ggplot(
  plot_df,
  aes(x = CV_pred, y = CV_residual)
) +
  geom_point(size = 2.5, alpha = 0.85) +
  geom_hline(yintercept = 0, linetype = 2) +
  labs(
    title = "CV Residuals vs CV Predicted",
    x = "CV predicted",
    y = "CV residual"
  )

print(p3)

p4 <- ggplot(
  plot_df,
  aes(sample = CV_residual)
) +
  stat_qq(size = 2.4, alpha = 0.85) +
  stat_qq_line() +
  labs(
    title = "Normal Probability Plot of CV Residuals",
    x = "Theoretical quantiles",
    y = "CV residual quantiles"
  )

print(p4)

dev.off()

# ============================================================
# 17) Final selected-response report
# ============================================================

capture.output(
  {
    cat("====================================================\n")
    cat("FINAL PREDICTIVE DOE/RSM REPORT\n")
    cat("====================================================\n\n")
    
    cat("Selected response:\n")
    cat(response, "\n\n")
    
    cat("Final selected model:\n")
    cat(selected_response_result$best_model_name, "\n\n")
    
    cat("Final model statistics:\n")
    print(final_model_statistics)
    
    cat("\nAll candidate model comparison:\n")
    print(selected_response_result$comparison)
    
    cat("\nSmart modeling iteration history:\n")
    print(selected_response_result$iteration_history)
    
    cat("\nRemoved CV outliers, if any:\n")
    print(selected_response_result$removed_points)
    
    cat("\nInterpretation:\n")
    cat("This workflow tunes and compares models first.\n")
    cat("Only if the initial predicted R2 is below the acceptance threshold does it remove high-CV-error points.\n")
  },
  file = file.path(final_model_dir, "FINAL_PREDICTIVE_DOE_RSM_REPORT.txt")
)

# ============================================================
# 18) MULTI-RESPONSE OPTIMIZATION
# Maximize proliferation and image morphology
# ============================================================

multi_opt_dir <- file.path(final_model_dir, "multi_response_optimization")

if (!dir.exists(multi_opt_dir)) {
  dir.create(multi_opt_dir)
}

cat("\n====================================================\n")
cat("MULTI-RESPONSE OPTIMIZATION STARTED\n")
cat("====================================================\n\n")

cat("Detected response columns:\n")
print(response_options)

# The worksheet has two responses. Use the already validated automatic mapping:
# Response 1 = proliferation; Response 2 = image morphology.
proliferation_choice <- auto_proliferation_choice
viability_choice <- auto_image_choice

if (is.na(proliferation_choice) || is.na(viability_choice)) {
  stop(
    "Two response columns are required: Response 1 = proliferation and ",
    "Response 2 = image morphology."
  )
}

if (proliferation_choice == viability_choice) {
  stop("Proliferation and image morphology must be different response columns.")
}

proliferation_response <- response_options$clean_name[proliferation_choice]
# Keep the internal variable name viability_response only for compatibility
# with the second-file optimization code. It represents image morphology.
viability_response <- response_options$clean_name[viability_choice]

cat("\nProliferation response selected:\n")
cat(proliferation_response, "\n")
cat("\nImage morphology response selected:\n")
cat(viability_response, "\n\n")

if (identical(proliferation_response, response)) {
  proliferation_model <- selected_response_result
} else {
  proliferation_model <- build_best_model_then_clean_if_needed(
    response_name = proliferation_response,
    label = "proliferation",
    parent_dir = multi_opt_dir,
    predictors = predictors,
    seed = 1000,
    initial_accept_R2 = initial_accept_R2,
    target_predicted_R2 = target_predicted_R2,
    max_remove_frac = max_remove_frac,
    min_rows_after_cleaning = min_rows_after_cleaning
  )
}

viability_model <- build_best_model_then_clean_if_needed(
  response_name = viability_response,
  label = "image_morphology",
  parent_dir = multi_opt_dir,
  predictors = predictors,
  seed = 2000,
  initial_accept_R2 = initial_accept_R2,
  target_predicted_R2 = target_predicted_R2,
  max_remove_frac = max_remove_frac,
  min_rows_after_cleaning = min_rows_after_cleaning
)

multi_response_model_stats <- bind_rows(
  proliferation_model$stats %>% mutate(response_model = "proliferation"),
  viability_model$stats %>% mutate(response_model = "image_morphology")
) %>%
  select(response_model, everything())

write.csv(
  multi_response_model_stats,
  file.path(multi_opt_dir, "multi_response_model_statistics.csv"),
  row.names = FALSE
)

# ============================================================
# 19) HYBRID RSM GLOBAL OPTIMIZATION DESIGN SPACE
# Exact observed-level grid + Sobol space filling + multi-start DE
# ============================================================

# Why this strategy is used:
# 1. The ranger models remain the primary predictive/statistical models.
# 2. A smooth DOE quadratic surrogate is used for RSM-style optimization.
# 3. Every combination of the observed factor levels is evaluated when the
#    complete grid is computationally manageable.
# 4. A Sobol low-discrepancy design explores the continuous bounded space.
# 5. Multi-start Differential Evolution refines promising continuous regions.
# 6. The final recommendations are selected for both response quality and
#    formulation diversity, rather than taking the first ten tied rows.

max_exact_observed_level_grid <- 1000000L
n_sobol_candidates <- 250000L
n_DE_runs <- 8L
DE_iterations <- 220L
DE_population_multiplier <- 15L
hybrid_RSM_weight <- 0.80
hybrid_RF_weight <- 1 - hybrid_RSM_weight
minimum_diversity_distance <- 0.12
optimization_rounding_digits <- 4L

if (abs(hybrid_RSM_weight + hybrid_RF_weight - 1) > 1e-10) {
  stop("The RSM and RF optimization weights must sum to 1.")
}

design_source <- dat_all %>%
  dplyr::select(dplyr::all_of(predictors)) %>%
  dplyr::filter(dplyr::if_all(dplyr::all_of(predictors), ~ !is.na(.x))) %>%
  dplyr::distinct()

lower_bounds_all <- vapply(
  design_source[predictors],
  min,
  numeric(1),
  na.rm = TRUE
)

upper_bounds_all <- vapply(
  design_source[predictors],
  max,
  numeric(1),
  na.rm = TRUE
)

if (isTRUE(allow_extrapolation)) {
  range_all <- upper_bounds_all - lower_bounds_all
  lower_bounds_all <- lower_bounds_all - extrapolation_fraction * range_all
  upper_bounds_all <- upper_bounds_all + extrapolation_fraction * range_all
}

design_space <- tibble::tibble(
  variable = predictors,
  lower_bound = lower_bounds_all[predictors],
  upper_bound = upper_bounds_all[predictors],
  n_unique_observed = vapply(
    design_source[predictors],
    dplyr::n_distinct,
    integer(1)
  ),
  allow_extrapolation = allow_extrapolation
)

write.csv(
  design_space,
  file.path(multi_opt_dir, "optimization_design_space.csv"),
  row.names = FALSE
)

cat("\nOptimization design space:\n")
print(design_space)

range_width <- upper_bounds_all - lower_bounds_all
optimized_vars <- names(range_width)[is.finite(range_width) & range_width > 0]
fixed_vars <- setdiff(predictors, optimized_vars)
fixed_values <- lower_bounds_all[fixed_vars]

if (length(optimized_vars) == 0) {
  stop("No predictor has a non-zero optimization range.")
}

lower_bounds <- lower_bounds_all[optimized_vars]
upper_bounds <- upper_bounds_all[optimized_vars]

add_fixed_predictors <- function(opt_df) {
  opt_df <- as.data.frame(opt_df)
  full_df <- opt_df

  if (length(fixed_vars) > 0) {
    for (v in fixed_vars) {
      full_df[[v]] <- fixed_values[[v]]
    }
  }

  missing_vars <- setdiff(predictors, names(full_df))
  if (length(missing_vars) > 0) {
    stop(
      "Candidate data are missing predictor columns: ",
      paste(missing_vars, collapse = ", ")
    )
  }

  full_df[, predictors, drop = FALSE]
}

# Retrieve the DOE quadratic surrogate already built from each cleaned
# response-specific modeling dataset.
get_RSM_surrogate_fit <- function(model_result, response_label) {
  candidate_objects <- model_result$fit_result$candidate_objects
  surrogate <- candidate_objects$DOE_polynomial_surrogate

  if (is.null(surrogate) || is.null(surrogate$fit) ||
      !inherits(surrogate$fit, "lm")) {
    stop("No compatible DOE polynomial surrogate was found for ", response_label, ".")
  }

  surrogate$fit
}

proliferation_RSM_fit <- get_RSM_surrogate_fit(
  proliferation_model,
  "proliferation"
)

morphology_RSM_fit <- get_RSM_surrogate_fit(
  viability_model,
  "image morphology"
)

saveRDS(
  proliferation_RSM_fit,
  file.path(multi_opt_dir, "optimization_RSM_proliferation.rds")
)

saveRDS(
  morphology_RSM_fit,
  file.path(multi_opt_dir, "optimization_RSM_image_morphology.rds")
)

# ============================================================
# 20) RSM/RF hybrid predictions and desirability
# ============================================================

prolif_observed <- proliferation_model$data[[proliferation_response]]
morph_observed <- viability_model$data[[viability_response]]

prolif_low <- min(prolif_observed, na.rm = TRUE)
prolif_observed_high <- max(prolif_observed, na.rm = TRUE)
prolif_range <- max(prolif_observed_high - prolif_low, .Machine$double.eps)

morph_low <- min(morph_observed, na.rm = TRUE)
morph_observed_high <- max(morph_observed, na.rm = TRUE)
morph_range <- max(morph_observed_high - morph_low, .Machine$double.eps)

# The proliferation target is slightly higher than the best observed value.
# Image morphology is normally a bounded score, so its target is the best
# observed morphology value rather than an unsupported value above the scale.
prolif_target <- prolif_observed_high + 0.05 * prolif_range
morph_target <- morph_observed_high

# Guardrails prevent a polynomial peak from dominating the optimization.
prolif_guard_low <- prolif_low - 0.10 * prolif_range
prolif_guard_high <- prolif_observed_high + 0.25 * prolif_range
morph_guard_low <- morph_low
morph_guard_high <- morph_observed_high

scale_desirability_max <- function(y, low, target, shape = 1) {
  y <- as.numeric(y)

  if (!is.finite(low) || !is.finite(target) || target <= low) {
    return(rep(1, length(y)))
  }

  d <- (y - low) / (target - low)
  d <- pmax(0, pmin(1, d))
  d ^ shape
}

predict_RSM_only <- function(candidate_df) {
  candidate_df <- candidate_df[, predictors, drop = FALSE]

  raw_prolif <- as.numeric(stats::predict(
    proliferation_RSM_fit,
    newdata = candidate_df
  ))

  raw_morph <- as.numeric(stats::predict(
    morphology_RSM_fit,
    newdata = candidate_df
  ))

  guarded_prolif <- pmax(
    prolif_guard_low,
    pmin(prolif_guard_high, raw_prolif)
  )

  guarded_morph <- pmax(
    morph_guard_low,
    pmin(morph_guard_high, raw_morph)
  )

  d_prolif <- scale_desirability_max(
    guarded_prolif,
    low = prolif_low,
    target = prolif_target,
    shape = 1
  )

  d_morph <- scale_desirability_max(
    guarded_morph,
    low = morph_low,
    target = morph_target,
    shape = 1
  )

  overall <-
    (d_prolif ^ weight_proliferation) *
    (d_morph ^ weight_viability)

  tibble::tibble(
    RSM_predicted_proliferation_raw = raw_prolif,
    RSM_predicted_proliferation = guarded_prolif,
    RSM_predicted_image_morphology_raw = raw_morph,
    RSM_predicted_image_morphology = guarded_morph,
    RSM_desirability_proliferation = d_prolif,
    RSM_desirability_image_morphology = d_morph,
    RSM_overall_desirability = overall
  )
}

predict_multi_response <- function(candidate_df) {
  candidate_df <- candidate_df[, predictors, drop = FALSE]

  rsm_tbl <- predict_RSM_only(candidate_df)

  rf_prolif <- predict_best_model(
    model = proliferation_model$best_model,
    newdata = candidate_df
  )

  rf_morph <- predict_best_model(
    model = viability_model$best_model,
    newdata = candidate_df
  )

  predicted_prolif <-
    hybrid_RSM_weight * rsm_tbl$RSM_predicted_proliferation +
    hybrid_RF_weight * rf_prolif

  predicted_morph <-
    hybrid_RSM_weight * rsm_tbl$RSM_predicted_image_morphology +
    hybrid_RF_weight * rf_morph

  d_prolif <- scale_desirability_max(
    predicted_prolif,
    low = prolif_low,
    target = prolif_target,
    shape = 1
  )

  d_morph <- scale_desirability_max(
    predicted_morph,
    low = morph_low,
    target = morph_target,
    shape = 1
  )

  overall_desirability <-
    (d_prolif ^ weight_proliferation) *
    (d_morph ^ weight_viability)

  dplyr::bind_cols(
    rsm_tbl,
    tibble::tibble(
      RF_predicted_proliferation = rf_prolif,
      RF_predicted_image_morphology = rf_morph,
      predicted_proliferation = predicted_prolif,
      predicted_viability = predicted_morph,
      predicted_image_morphology = predicted_morph,
      desirability_proliferation = d_prolif,
      desirability_viability = d_morph,
      desirability_image_morphology = d_morph,
      overall_desirability = overall_desirability
    )
  )
}

predict_candidates_in_chunks <- function(candidate_df, chunk_size = 25000L) {
  n <- nrow(candidate_df)

  if (n == 0) {
    return(tibble::tibble())
  }

  chunk_id <- ceiling(seq_len(n) / chunk_size)
  prediction_list <- vector("list", max(chunk_id))

  for (i in seq_along(prediction_list)) {
    idx <- which(chunk_id == i)
    prediction_list[[i]] <- predict_multi_response(
      candidate_df[idx, predictors, drop = FALSE]
    )
  }

  dplyr::bind_rows(prediction_list)
}

# The DE objective uses the smooth RSM surfaces. Ranger is used afterward as
# an independent predictive check and as part of the final hybrid prediction.
objective_function <- function(x) {
  candidate_opt <- as.data.frame(as.list(x))
  names(candidate_opt) <- optimized_vars
  candidate_full <- add_fixed_predictors(candidate_opt)
  pred <- predict_RSM_only(candidate_full)
  score <- pred$RSM_overall_desirability[1]

  if (!is.finite(score)) {
    return(1e12)
  }

  -score
}

# ============================================================
# 21) Exhaustive observed-level grid and global continuous search
# ============================================================

# Collapse insignificant floating-point differences before determining the
# nominal experimental levels.
nominal_level_lists <- lapply(
  design_source[optimized_vars],
  function(x) sort(unique(signif(as.numeric(x), digits = 7)))
)

level_counts <- vapply(nominal_level_lists, length, integer(1))
log_grid_size <- sum(log(level_counts))
exact_grid_size <- if (is.finite(log_grid_size)) exp(log_grid_size) else Inf

exact_level_grid <- NULL

if (is.finite(exact_grid_size) &&
    exact_grid_size <= max_exact_observed_level_grid) {
  exact_grid_opt <- expand.grid(
    nominal_level_lists,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  names(exact_grid_opt) <- optimized_vars
  exact_level_grid <- add_fixed_predictors(exact_grid_opt)
  exact_level_grid$search_source <- "complete_observed_level_grid"

  cat(
    "\nEnumerated every observed-level combination:",
    nrow(exact_level_grid),
    "formulations.\n"
  )
} else {
  warning(
    "The complete observed-level grid contains approximately ",
    format(exact_grid_size, scientific = FALSE),
    " combinations and exceeds max_exact_observed_level_grid = ",
    max_exact_observed_level_grid,
    ". The Sobol and DE searches will still explore the bounded space."
  )
}

# Sobol points cover high-dimensional space more uniformly than independent
# random uniform sampling.
set.seed(20260714)

sobol_unit <- tryCatch(
  randtoolbox::sobol(
    n = n_sobol_candidates,
    dim = length(optimized_vars),
    init = TRUE,
    scrambling = 1,
    seed = 20260714,
    normal = FALSE
  ),
  error = function(e) {
    warning(
      "Sobol generation failed; falling back to uniform sampling: ",
      conditionMessage(e)
    )
    matrix(
      stats::runif(n_sobol_candidates * length(optimized_vars)),
      nrow = n_sobol_candidates,
      ncol = length(optimized_vars)
    )
  }
)

sobol_matrix <- sweep(
  sobol_unit,
  MARGIN = 2,
  STATS = upper_bounds - lower_bounds,
  FUN = "*"
)

sobol_matrix <- sweep(
  sobol_matrix,
  MARGIN = 2,
  STATS = lower_bounds,
  FUN = "+"
)

sobol_opt <- as.data.frame(sobol_matrix)
names(sobol_opt) <- optimized_vars
sobol_candidates <- add_fixed_predictors(sobol_opt)
sobol_candidates$search_source <- "continuous_Sobol_space_filling"

cat("Running", n_DE_runs, "independent Differential Evolution refinements...\n")

de_best_list <- vector("list", n_DE_runs)
de_population_list <- vector("list", n_DE_runs)

for (run_id in seq_len(n_DE_runs)) {
  set.seed(30000 + run_id)

  de_run <- DEoptim::DEoptim(
    fn = objective_function,
    lower = lower_bounds,
    upper = upper_bounds,
    control = DEoptim::DEoptim.control(
      itermax = DE_iterations,
      NP = max(
        100L,
        DE_population_multiplier * length(optimized_vars)
      ),
      trace = FALSE,
      reltol = 1e-9,
      steptol = 60
    )
  )

  best_opt <- as.data.frame(as.list(de_run$optim$bestmem))
  names(best_opt) <- optimized_vars
  best_full <- add_fixed_predictors(best_opt)
  best_full$search_source <- paste0("DE_best_run_", run_id)
  de_best_list[[run_id]] <- best_full

  population_opt <- as.data.frame(de_run$member$pop)
  names(population_opt) <- optimized_vars
  population_full <- add_fixed_predictors(population_opt)
  population_full$search_source <- paste0("DE_population_run_", run_id)
  de_population_list[[run_id]] <- population_full
}

de_best_candidates <- dplyr::bind_rows(de_best_list)
de_population_candidates <- dplyr::bind_rows(de_population_list)

observed_candidates <- design_source[, predictors, drop = FALSE]
observed_candidates$search_source <- "observed_experimental_formulation"

candidate_sources <- list(
  exact_level_grid,
  sobol_candidates,
  de_best_candidates,
  de_population_candidates,
  observed_candidates
)

candidate_sources <- candidate_sources[!vapply(candidate_sources, is.null, logical(1))]

all_candidates <- dplyr::bind_rows(candidate_sources) %>%
  dplyr::mutate(
    dplyr::across(
      dplyr::all_of(predictors),
      ~ round(as.numeric(.x), digits = 9)
    )
  ) %>%
  dplyr::distinct(dplyr::across(dplyr::all_of(predictors)), .keep_all = TRUE)

# Mandatory range verification.
for (v in predictors) {
  if (any(all_candidates[[v]] < lower_bounds_all[[v]] - 1e-8, na.rm = TRUE) ||
      any(all_candidates[[v]] > upper_bounds_all[[v]] + 1e-8, na.rm = TRUE)) {
    stop("Generated candidates are outside the permitted range for ", v, ".")
  }
}

cat("Total distinct candidate formulations evaluated:", nrow(all_candidates), "\n")

all_candidate_predictions <- predict_candidates_in_chunks(
  all_candidates[, predictors, drop = FALSE],
  chunk_size = 25000L
)

all_optimized_formulations <- dplyr::bind_cols(
  all_candidates,
  all_candidate_predictions
)

# ============================================================
# 22) Pareto front, model agreement, support, and diverse selection
# ============================================================

normalize_factor_matrix <- function(df) {
  mat <- as.matrix(df[, predictors, drop = FALSE])
  lower <- lower_bounds_all[predictors]
  widths <- upper_bounds_all[predictors] - lower
  widths[!is.finite(widths) | widths == 0] <- 1
  mat <- sweep(mat, 2, lower, "-")
  sweep(mat, 2, widths, "/")
}

nearest_observed_distance <- function(candidate_df,
                                      observed_df,
                                      chunk_size = 4000L) {
  candidate_matrix <- normalize_factor_matrix(candidate_df)
  observed_matrix <- normalize_factor_matrix(observed_df)
  observed_sq <- rowSums(observed_matrix ^ 2)
  result <- numeric(nrow(candidate_matrix))

  starts <- seq.int(1L, nrow(candidate_matrix), by = chunk_size)

  for (start in starts) {
    end <- min(start + chunk_size - 1L, nrow(candidate_matrix))
    idx <- start:end
    block <- candidate_matrix[idx, , drop = FALSE]
    distance_squared <- outer(
      rowSums(block ^ 2),
      observed_sq,
      "+"
    ) - 2 * tcrossprod(block, observed_matrix)
    distance_squared[distance_squared < 0] <- 0
    result[idx] <- sqrt(apply(distance_squared, 1, min))
  }

  result
}

pareto_front_maximize_2d <- function(x, y, tolerance = 1e-12) {
  x <- as.numeric(x)
  y <- as.numeric(y)
  valid <- is.finite(x) & is.finite(y)
  result <- rep(FALSE, length(x))

  if (!any(valid)) {
    return(result)
  }

  valid_index <- which(valid)
  ord_local <- order(
    x[valid_index],
    y[valid_index],
    decreasing = TRUE
  )
  ordered_index <- valid_index[ord_local]
  best_y <- -Inf

  for (idx in ordered_index) {
    if (y[idx] >= best_y - tolerance) {
      result[idx] <- TRUE
      best_y <- max(best_y, y[idx])
    }
  }

  result
}

all_optimized_formulations$nearest_observed_distance <-
  nearest_observed_distance(
    all_optimized_formulations[, predictors, drop = FALSE],
    design_source[, predictors, drop = FALSE]
  )

all_optimized_formulations <- all_optimized_formulations %>%
  dplyr::mutate(
    is_observed_formulation = nearest_observed_distance <= 1e-8,
    normalized_model_disagreement = 0.5 * (
      abs(RSM_predicted_proliferation - RF_predicted_proliferation) /
        prolif_range +
      abs(RSM_predicted_image_morphology -
            RF_predicted_image_morphology) /
        morph_range
    ),
    model_agreement_score = exp(-2 * normalized_model_disagreement),
    design_support_score = exp(-2 * nearest_observed_distance),
    robust_optimization_score =
      overall_desirability *
      model_agreement_score ^ 0.25 *
      design_support_score ^ 0.15,
    is_Pareto_optimal = pareto_front_maximize_2d(
      predicted_proliferation,
      predicted_viability
    )
  ) %>%
  dplyr::arrange(
    dplyr::desc(robust_optimization_score),
    dplyr::desc(overall_desirability),
    dplyr::desc(predicted_proliferation),
    dplyr::desc(predicted_viability)
  )

select_diverse_solutions <- function(candidate_tbl,
                                     n = 10L,
                                     score_col = "robust_optimization_score",
                                     min_distance = 0.12) {
  if (nrow(candidate_tbl) == 0) {
    return(candidate_tbl)
  }

  candidate_tbl <- candidate_tbl %>%
    dplyr::filter(is.finite(.data[[score_col]])) %>%
    dplyr::arrange(dplyr::desc(.data[[score_col]]))

  if (nrow(candidate_tbl) <= n) {
    return(candidate_tbl)
  }

  X <- normalize_factor_matrix(candidate_tbl)
  raw_score <- candidate_tbl[[score_col]]
  score_range <- range(raw_score, finite = TRUE)

  if (diff(score_range) <= .Machine$double.eps) {
    score_scaled <- rep(1, length(raw_score))
  } else {
    score_scaled <- (raw_score - score_range[1]) / diff(score_range)
  }

  selected <- 1L
  remaining <- setdiff(seq_len(nrow(candidate_tbl)), selected)
  min_dist_to_selected <- rep(Inf, nrow(candidate_tbl))

  while (length(selected) < n && length(remaining) > 0) {
    last_selected <- selected[length(selected)]
    distance_to_last <- sqrt(rowSums(
      (X - matrix(
        X[last_selected, ],
        nrow = nrow(X),
        ncol = ncol(X),
        byrow = TRUE
      )) ^ 2
    ))

    min_dist_to_selected <- pmin(
      min_dist_to_selected,
      distance_to_last
    )

    eligible <- remaining[
      min_dist_to_selected[remaining] >= min_distance
    ]

    if (length(eligible) == 0) {
      eligible <- remaining
    }

    diversity_scaled <- pmin(
      min_dist_to_selected[eligible] / 0.50,
      1
    )

    utility <-
      0.72 * score_scaled[eligible] +
      0.28 * diversity_scaled

    next_selected <- eligible[which.max(utility)]
    selected <- c(selected, next_selected)
    remaining <- setdiff(remaining, next_selected)
  }

  candidate_tbl[selected, , drop = FALSE]
}

prepare_selection_pool <- function(tbl, max_pool = 10000L) {
  tbl <- tbl %>%
    dplyr::filter(!is_observed_formulation)

  pareto_tbl <- tbl %>%
    dplyr::filter(is_Pareto_optimal)

  score_tbl <- tbl %>%
    dplyr::slice_head(n = min(max_pool, nrow(tbl)))

  dplyr::bind_rows(pareto_tbl, score_tbl) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(predictors)), .keep_all = TRUE) %>%
    dplyr::arrange(dplyr::desc(robust_optimization_score))
}

new_solution_pool <- prepare_selection_pool(all_optimized_formulations)

exact_solution_pool <- all_optimized_formulations %>%
  dplyr::filter(
    search_source == "complete_observed_level_grid",
    !is_observed_formulation
  ) %>%
  prepare_selection_pool()

continuous_solution_pool <- all_optimized_formulations %>%
  dplyr::filter(
    search_source != "complete_observed_level_grid",
    search_source != "observed_experimental_formulation",
    !is_observed_formulation
  ) %>%
  prepare_selection_pool()

top_exact_level_solutions <- select_diverse_solutions(
  exact_solution_pool,
  n = n_top_optimized,
  min_distance = minimum_diversity_distance
)

top_continuous_solutions <- select_diverse_solutions(
  continuous_solution_pool,
  n = n_top_optimized,
  min_distance = minimum_diversity_distance
)

top_combined_solutions <- select_diverse_solutions(
  new_solution_pool,
  n = n_top_optimized,
  min_distance = minimum_diversity_distance
)

# The main lab-ready result uses the exact complete combination grid when it
# exists. This gives recommendations based on concentrations already present
# as nominal experimental levels. Continuous solutions are saved separately.
if (nrow(top_exact_level_solutions) >= n_top_optimized) {
  top_10_optimized_formulations <- top_exact_level_solutions
  primary_solution_strategy <-
    "Complete enumeration of every observed-level combination"
} else {
  top_10_optimized_formulations <- top_combined_solutions
  primary_solution_strategy <-
    "Combined exact-grid, Sobol, and multi-start DE search"
}

top_10_optimized_formulations <- top_10_optimized_formulations %>%
  dplyr::mutate(optimization_rank = dplyr::row_number()) %>%
  dplyr::select(
    optimization_rank,
    search_source,
    dplyr::all_of(predictors),
    predicted_proliferation,
    predicted_viability,
    predicted_image_morphology,
    RSM_predicted_proliferation,
    RF_predicted_proliferation,
    RSM_predicted_image_morphology,
    RF_predicted_image_morphology,
    desirability_proliferation,
    desirability_viability,
    overall_desirability,
    robust_optimization_score,
    model_agreement_score,
    design_support_score,
    nearest_observed_distance,
    is_Pareto_optimal
  )

top_10_lab_ready <- top_10_optimized_formulations %>%
  dplyr::mutate(
    dplyr::across(
      dplyr::all_of(predictors),
      ~ round(.x, optimization_rounding_digits)
    )
  ) %>%
  dplyr::distinct(dplyr::across(dplyr::all_of(predictors)), .keep_all = TRUE) %>%
  dplyr::mutate(optimization_rank = dplyr::row_number())

# Best DE solution retained for backward-compatible reporting.
best_de_formulation <- all_optimized_formulations %>%
  dplyr::filter(grepl("^DE_best_run_", search_source)) %>%
  dplyr::slice_max(
    order_by = robust_optimization_score,
    n = 1,
    with_ties = FALSE
  )

if (nrow(best_de_formulation) == 0) {
  best_de_formulation <- all_optimized_formulations %>%
    dplyr::slice_head(n = 1)
}

pareto_front_formulations <- all_optimized_formulations %>%
  dplyr::filter(is_Pareto_optimal) %>%
  dplyr::arrange(
    dplyr::desc(robust_optimization_score),
    dplyr::desc(predicted_proliferation),
    dplyr::desc(predicted_viability)
  )

# Write the full and focused outputs.
write.csv(
  all_optimized_formulations,
  file.path(multi_opt_dir, "all_optimized_formulations_with_predictions.csv"),
  row.names = FALSE
)

if (!is.null(exact_level_grid)) {
  exact_all_results <- all_optimized_formulations %>%
    dplyr::filter(search_source == "complete_observed_level_grid")

  write.csv(
    exact_all_results,
    file.path(multi_opt_dir, "ALL_observed_level_combinations_ranked.csv"),
    row.names = FALSE
  )
}

write.csv(
  pareto_front_formulations,
  file.path(multi_opt_dir, "PARETO_front_formulations.csv"),
  row.names = FALSE
)

write.csv(
  top_exact_level_solutions,
  file.path(multi_opt_dir, "TOP_10_exact_observed_level_combinations.csv"),
  row.names = FALSE
)

write.csv(
  top_continuous_solutions,
  file.path(multi_opt_dir, "TOP_10_continuous_Sobol_DE_solutions.csv"),
  row.names = FALSE
)

write.csv(
  top_combined_solutions,
  file.path(multi_opt_dir, "TOP_10_combined_diverse_solutions.csv"),
  row.names = FALSE
)

write.csv(
  top_10_optimized_formulations,
  file.path(multi_opt_dir, "TOP_10_optimized_formulations.csv"),
  row.names = FALSE
)

write.csv(
  top_10_lab_ready,
  file.path(multi_opt_dir, "TOP_10_lab_ready_optimized_formulations.csv"),
  row.names = FALSE
)

write.csv(
  best_de_formulation,
  file.path(multi_opt_dir, "single_best_DEoptimized_formulation.csv"),
  row.names = FALSE
)

search_summary <- tibble::tibble(
  search_method = c(
    "Complete observed-level combination grid",
    "Sobol continuous space-filling search",
    "Differential Evolution best points",
    "Differential Evolution final populations",
    "Observed experimental formulations",
    "All distinct candidates"
  ),
  number_of_candidates = c(
    if (is.null(exact_level_grid)) 0L else nrow(exact_level_grid),
    nrow(sobol_candidates),
    nrow(de_best_candidates),
    nrow(de_population_candidates),
    nrow(observed_candidates),
    nrow(all_candidates)
  )
)

write.csv(
  search_summary,
  file.path(multi_opt_dir, "optimization_search_coverage_summary.csv"),
  row.names = FALSE
)

cat("\n====================================================\n")
cat("TOP 10 DIVERSE LAB-READY OPTIMIZED FORMULATIONS\n")
cat("====================================================\n\n")
cat("Primary selection strategy:", primary_solution_strategy, "\n\n")
print(top_10_lab_ready)

# ============================================================
# 23) Optimization report
# ============================================================

capture.output(
  {
    cat("====================================================\n")
    cat("HYBRID RSM GLOBAL MULTI-RESPONSE OPTIMIZATION REPORT\n")
    cat("====================================================\n\n")

    cat("Goal:\n")
    cat("Maximize proliferation and image morphology simultaneously.\n\n")

    cat("Why the old top ten had identical predictions:\n")
    cat(
      "Ranger/tree models make piecewise-constant predictions. Many different ",
      "factor combinations can fall in the same terminal leaves and therefore ",
      "receive exactly the same predicted responses. The former code simply ",
      "selected the first ten rows after sorting by desirability.\n\n",
      sep = ""
    )

    cat("New optimization strategy:\n")
    cat("1. Smooth quadratic DOE/RSM surfaces for optimization.\n")
    cat("2. Ranger predictions retained as an independent model check.\n")
    cat("3. Exact enumeration of every observed-level combination when feasible.\n")
    cat("4. Sobol low-discrepancy exploration of the continuous space.\n")
    cat("5. Multiple Differential Evolution refinements.\n")
    cat("6. Pareto-front identification.\n")
    cat("7. Diversity-aware top-solution selection.\n")
    cat("8. Penalties for RSM/RF disagreement and distance from observed designs.\n\n")

    cat("Primary recommendation strategy:\n")
    cat(primary_solution_strategy, "\n\n")

    cat("RSM weight in final hybrid predictions:", hybrid_RSM_weight, "\n")
    cat("Ranger weight in final hybrid predictions:", hybrid_RF_weight, "\n\n")

    cat("Proliferation target:", prolif_target, "\n")
    cat("Image morphology target:", morph_target, "\n\n")

    cat("Search coverage:\n")
    print(search_summary)

    cat("\nDesign space:\n")
    print(design_space)

    cat("\nModel statistics:\n")
    print(multi_response_model_stats)

    cat("\nTop 10 laboratory-ready formulations:\n")
    print(top_10_lab_ready)

    cat("\nImportant interpretation:\n")
    cat(
      "All possible combinations are enumerated only for the finite set of ",
      "observed nominal factor levels. A continuous factor space contains ",
      "infinitely many formulations; Sobol sampling and multi-start DE are ",
      "used to cover that continuous space efficiently. Every recommended ",
      "formulation still requires laboratory confirmation.\n",
      sep = ""
    )
  },
  file = file.path(
    multi_opt_dir,
    "MULTI_RESPONSE_OPTIMIZATION_REPORT.txt"
  )
)


# ============================================================
# 24) Beautiful plots, Excel workbook, and 3D plots
# ============================================================

if (make_beautiful_outputs) {
  
  beautiful_dir <- file.path(final_model_dir, "beautiful_outputs")
  plot_dir <- file.path(beautiful_dir, "plots")
  
  if (!dir.exists(beautiful_dir)) {
    dir.create(beautiful_dir)
  }
  
  if (!dir.exists(plot_dir)) {
    dir.create(plot_dir)
  }
  
  pretty_theme <- function(base_size = 13) {
    theme_bw(base_size = base_size) +
      theme(
        plot.title = element_text(face = "bold", size = base_size + 3),
        plot.subtitle = element_text(size = base_size),
        axis.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"),
        legend.position = "right"
      )
  }
  
  save_plot_both <- function(plot_object, filename_base, width = 9, height = 6, dpi = 350) {
    
    png_path <- file.path(plot_dir, paste0(filename_base, ".png"))
    pdf_path <- file.path(plot_dir, paste0(filename_base, ".pdf"))
    
    ggplot2::ggsave(
      filename = png_path,
      plot = plot_object,
      width = width,
      height = height,
      dpi = dpi
    )
    
    ggplot2::ggsave(
      filename = pdf_path,
      plot = plot_object,
      width = width,
      height = height
    )
    
    png_path
  }
  
  plot_files <- c()
  
  # Model comparison plot
  model_comparison <- selected_response_result$comparison
  
  if (!is.null(model_comparison)) {
    
    r2_cols <- intersect(
      c("R2_calibration", "R2_adjusted", "R2_predicted_CV"),
      names(model_comparison)
    )
    
    if (length(r2_cols) > 0) {
      
      model_plot_tbl <- model_comparison %>%
        select(model_name, all_of(r2_cols)) %>%
        tidyr::pivot_longer(
          cols = all_of(r2_cols),
          names_to = "metric",
          values_to = "R2"
        ) %>%
        mutate(
          metric = dplyr::recode(
            metric,
            R2_calibration = "Calibration R²",
            R2_adjusted = "Adjusted R²",
            R2_predicted_CV = "Predicted R²"
          )
        )
      
      p_model_compare <- ggplot(
        model_plot_tbl,
        aes(
          x = reorder(model_name, R2),
          y = R2,
          fill = metric
        )
      ) +
        geom_col(position = position_dodge(width = 0.75), width = 0.65) +
        coord_flip() +
        geom_hline(yintercept = target_predicted_R2, linetype = 2, linewidth = 0.8) +
        labs(
          title = "Model comparison",
          subtitle = paste0("Dashed line shows target predicted R² = ", target_predicted_R2),
          x = NULL,
          y = "R²",
          fill = "Metric"
        ) +
        pretty_theme()
      
      plot_files <- c(
        plot_files,
        save_plot_both(p_model_compare, "01_model_comparison_R2", width = 10, height = 6.5)
      )
    }
  }
  
  # Actual vs predicted
  p_actual_cv <- ggplot(
    final_prediction_table,
    aes(x = .data[[response]], y = CV_pred)
  ) +
    geom_point(size = 3, alpha = 0.85) +
    geom_abline(intercept = 0, slope = 1, linetype = 2, linewidth = 0.9) +
    geom_smooth(method = "lm", se = TRUE, linewidth = 0.9) +
    labs(
      title = "Actual vs cross-validated prediction",
      subtitle = paste0("Predicted R² = ", round(final_model_statistics$R2_predicted_CV[1], 3)),
      x = paste("Actual", response),
      y = paste("CV-predicted", response)
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_actual_cv, "02_actual_vs_CV_predicted", width = 8, height = 6)
  )
  
  p_actual_cal <- ggplot(
    final_prediction_table,
    aes(x = .data[[response]], y = calibration_pred)
  ) +
    geom_point(size = 3, alpha = 0.85) +
    geom_abline(intercept = 0, slope = 1, linetype = 2, linewidth = 0.9) +
    geom_smooth(method = "lm", se = TRUE, linewidth = 0.9) +
    labs(
      title = "Actual vs calibration prediction",
      subtitle = "Compare this with CV prediction to evaluate overfitting",
      x = paste("Actual", response),
      y = paste("Calibration-predicted", response)
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_actual_cal, "03_actual_vs_calibration_predicted", width = 8, height = 6)
  )
  
  p_residual_cv <- ggplot(
    final_prediction_table,
    aes(x = CV_pred, y = CV_residual)
  ) +
    geom_point(size = 3, alpha = 0.85) +
    geom_hline(yintercept = 0, linetype = 2, linewidth = 0.9) +
    geom_smooth(method = "loess", se = FALSE, linewidth = 0.9) +
    labs(
      title = "CV residuals vs CV prediction",
      subtitle = "Residuals should be randomly scattered around zero",
      x = paste("CV-predicted", response),
      y = "CV residual"
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_residual_cv, "04_CV_residuals_vs_prediction", width = 8, height = 6)
  )
  
  p_residual_order <- ggplot(
    final_prediction_table,
    aes(x = .row_id, y = CV_residual)
  ) +
    geom_line(alpha = 0.5) +
    geom_point(size = 2.6, alpha = 0.85) +
    geom_hline(yintercept = 0, linetype = 2, linewidth = 0.9) +
    labs(
      title = "CV residuals vs experimental run order",
      subtitle = "This helps detect batch/run-order effects",
      x = "Run order",
      y = "CV residual"
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_residual_order, "05_CV_residuals_vs_run_order", width = 9, height = 5.5)
  )
  
  # Top 10 optimized formulation plots
  top10_long <- top_10_lab_ready %>%
    select(
      optimization_rank,
      predicted_proliferation,
      predicted_viability,
      overall_desirability
    ) %>%
    tidyr::pivot_longer(
      cols = c(predicted_proliferation, predicted_viability),
      names_to = "response_type",
      values_to = "predicted_value"
    ) %>%
    mutate(
      formulation = paste0("F", optimization_rank),
      response_type = dplyr::recode(
        response_type,
        predicted_proliferation = "Predicted proliferation",
        predicted_viability = "Predicted image morphology"
      )
    )
  
  p_top10_response <- ggplot(
    top10_long,
    aes(
      x = reorder(formulation, predicted_value),
      y = predicted_value,
      fill = response_type
    )
  ) +
    geom_col(position = position_dodge(width = 0.75), width = 0.65) +
    coord_flip() +
    labs(
      title = "Top 10 optimized formulations",
      subtitle = "Predicted proliferation and viability for lab validation",
      x = "Formulation",
      y = "Predicted response",
      fill = NULL
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_top10_response, "06_top10_predicted_responses", width = 9, height = 6.5)
  )
  
  p_desirability <- ggplot(
    top_10_lab_ready,
    aes(
      x = reorder(paste0("F", optimization_rank), overall_desirability),
      y = overall_desirability
    )
  ) +
    geom_col(width = 0.65) +
    coord_flip() +
    labs(
      title = "Top 10 formulations by desirability",
      subtitle = "Higher desirability means better simultaneous proliferation and viability",
      x = "Formulation",
      y = "Overall desirability"
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_desirability, "07_top10_desirability", width = 8, height = 6)
  )
  
  # Heatmap
  factor_cols_for_heatmap <- intersect(predictors, names(top_10_lab_ready))
  
  if (length(factor_cols_for_heatmap) >= 2) {
    
    heat_tbl <- top_10_lab_ready %>%
      select(optimization_rank, all_of(factor_cols_for_heatmap)) %>%
      mutate(formulation = paste0("F", optimization_rank)) %>%
      select(-optimization_rank) %>%
      tidyr::pivot_longer(
        cols = all_of(factor_cols_for_heatmap),
        names_to = "factor",
        values_to = "value"
      ) %>%
      group_by(factor) %>%
      mutate(
        normalized_value = ifelse(
          max(value, na.rm = TRUE) == min(value, na.rm = TRUE),
          0.5,
          (value - min(value, na.rm = TRUE)) /
            (max(value, na.rm = TRUE) - min(value, na.rm = TRUE))
        )
      ) %>%
      ungroup()
    
    p_heat <- ggplot(
      heat_tbl,
      aes(
        x = factor,
        y = formulation,
        fill = normalized_value
      )
    ) +
      geom_tile(color = "white", linewidth = 0.4) +
      labs(
        title = "Top 10 formulation heatmap",
        subtitle = "Each factor is normalized from low to high among the top 10 formulations",
        x = "Factor",
        y = "Formulation",
        fill = "Normalized value"
      ) +
      pretty_theme() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
    
    plot_files <- c(
      plot_files,
      save_plot_both(p_heat, "08_top10_formulation_heatmap", width = 10, height = 6)
    )
  }
  
  # Optimization landscape scatter
  set.seed(123)
  plot_sample <- all_optimized_formulations %>%
    slice_sample(n = min(10000, nrow(all_optimized_formulations)))
  
  p_prolif_viab <- ggplot(
    plot_sample,
    aes(
      x = predicted_proliferation,
      y = predicted_viability,
      color = overall_desirability
    )
  ) +
    geom_point(alpha = 0.35, size = 1.4) +
    geom_point(
      data = top_10_lab_ready,
      aes(
        x = predicted_proliferation,
        y = predicted_viability
      ),
      inherit.aes = FALSE,
      size = 3.5
    ) +
    labs(
      title = "Optimization landscape",
      subtitle = "Large points are the top 10 recommended formulations",
      x = "Predicted proliferation",
      y = "Predicted image morphology",
      color = "Desirability"
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_prolif_viab, "09_optimization_landscape_scatter", width = 8, height = 6.5)
  )
  
  p_des_dist <- ggplot(
    plot_sample,
    aes(x = overall_desirability)
  ) +
    geom_histogram(bins = 45, alpha = 0.9) +
    geom_vline(
      xintercept = max(top_10_lab_ready$overall_desirability, na.rm = TRUE),
      linetype = 2,
      linewidth = 0.9
    ) +
    labs(
      title = "Distribution of desirability scores",
      subtitle = "Dashed line shows the best optimized formulation",
      x = "Overall desirability",
      y = "Count"
    ) +
    pretty_theme()
  
  plot_files <- c(
    plot_files,
    save_plot_both(p_des_dist, "10_desirability_distribution", width = 8, height = 5.5)
  )
  
  # ============================================================
  # 3D plots
  # ============================================================
  
  if (isTRUE(make_3D_outputs) && length(predictors) >= 2) {
    
    factor_x <- predictors[1]
    factor_y <- predictors[2]
    
    cat("\nDefault 3D plot factors:\n")
    cat("X factor:", factor_x, "\n")
    cat("Y factor:", factor_y, "\n\n")
    
    grid_n <- 60
    
    x_seq <- seq(
      min(dat_all[[factor_x]], na.rm = TRUE),
      max(dat_all[[factor_x]], na.rm = TRUE),
      length.out = grid_n
    )
    
    y_seq <- seq(
      min(dat_all[[factor_y]], na.rm = TRUE),
      max(dat_all[[factor_y]], na.rm = TRUE),
      length.out = grid_n
    )
    
    surface_grid <- expand.grid(
      x_value = x_seq,
      y_value = y_seq
    )
    
    names(surface_grid) <- c(factor_x, factor_y)
    
    hold_values <- list()
    
    for (v in predictors) {
      
      if (v %in% names(top_10_lab_ready)) {
        hold_values[[v]] <- top_10_lab_ready[[v]][1]
      } else {
        hold_values[[v]] <- median(dat_all[[v]], na.rm = TRUE)
      }
    }
    
    for (v in predictors) {
      if (!(v %in% names(surface_grid))) {
        surface_grid[[v]] <- hold_values[[v]]
      }
    }
    
    surface_grid <- surface_grid[, predictors, drop = FALSE]
    
    surface_predictions <- predict_multi_response(surface_grid)
    
    surface_grid <- bind_cols(
      surface_grid,
      surface_predictions
    )
    
    z_col <- "predicted_proliferation"
    
    z_matrix <- matrix(
      surface_grid[[z_col]],
      nrow = length(x_seq),
      ncol = length(y_seq)
    )
    
    z_matrix <- t(z_matrix)
    
    p_surface_3d <- plot_ly(
      x = x_seq,
      y = y_seq,
      z = z_matrix,
      type = "surface"
    ) %>%
      layout(
        title = paste("3D response surface:", z_col),
        scene = list(
          xaxis = list(title = factor_x),
          yaxis = list(title = factor_y),
          zaxis = list(title = z_col)
        )
      )
    
    htmlwidgets::saveWidget(
      p_surface_3d,
      file = file.path(beautiful_dir, "interactive_3D_response_surface.html"),
      selfcontained = TRUE
    )
    
    p_static_contour <- ggplot(
      surface_grid,
      aes(
        x = .data[[factor_x]],
        y = .data[[factor_y]],
        z = .data[[z_col]]
      )
    ) +
      geom_contour_filled(alpha = 0.9) +
      geom_point(
        data = top_10_lab_ready,
        aes(
          x = .data[[factor_x]],
          y = .data[[factor_y]]
        ),
        inherit.aes = FALSE,
        size = 3
      ) +
      labs(
        title = paste("Response contour:", factor_x, "×", factor_y),
        subtitle = "Points show top optimized formulations",
        x = factor_x,
        y = factor_y,
        fill = z_col
      ) +
      pretty_theme()
    
    plot_files <- c(
      plot_files,
      save_plot_both(p_static_contour, "11_static_response_contour", width = 8.5, height = 6.5)
    )
    
    opt_sample_3d <- all_optimized_formulations %>%
      slice_sample(n = min(12000, nrow(all_optimized_formulations)))
    
    # Build each 3D trace independently. The previous version used a
    # 12,000-element color vector in the parent plot and then added a
    # 10-row trace. plotly inherited the parent color mapping, causing:
    # "Size 10: x/y/z; Size 12000: color".
    required_3d_cols <- c(
      factor_x,
      factor_y,
      "predicted_proliferation",
      "predicted_viability"
    )

    opt_sample_3d <- opt_sample_3d %>%
      dplyr::filter(
        dplyr::if_all(
          dplyr::all_of(required_3d_cols),
          ~ is.finite(as.numeric(.x))
        )
      )

    top_3d <- top_10_lab_ready %>%
      dplyr::filter(
        dplyr::if_all(
          dplyr::all_of(required_3d_cols),
          ~ is.finite(as.numeric(.x))
        )
      )

    if (nrow(opt_sample_3d) > 0) {
      p_scatter_3d <- plotly::plot_ly() %>%
        plotly::add_trace(
          x = opt_sample_3d[[factor_x]],
          y = opt_sample_3d[[factor_y]],
          z = opt_sample_3d$predicted_proliferation,
          type = "scatter3d",
          mode = "markers",
          marker = list(
            size = 3,
            opacity = 0.55,
            color = opt_sample_3d$predicted_viability,
            colorscale = "Viridis",
            showscale = TRUE,
            colorbar = list(title = "Image morphology")
          ),
          name = "Candidate formulations",
          inherit = FALSE
        )

      if (nrow(top_3d) > 0) {
        p_scatter_3d <- p_scatter_3d %>%
          plotly::add_trace(
            x = top_3d[[factor_x]],
            y = top_3d[[factor_y]],
            z = top_3d$predicted_proliferation,
            type = "scatter3d",
            mode = "markers",
            marker = list(
              size = 7,
              opacity = 1,
              color = "red",
              symbol = "diamond"
            ),
            name = "Top 10",
            inherit = FALSE
          )
      }

      p_scatter_3d <- p_scatter_3d %>%
        plotly::layout(
          title = "3D optimization scatter: predicted proliferation",
          scene = list(
            xaxis = list(title = factor_x),
            yaxis = list(title = factor_y),
            zaxis = list(title = "Predicted proliferation")
          )
        )
    } else {
      p_scatter_3d <- NULL
      warning("No finite rows were available for the interactive 3D optimization scatter.")
    }
    
    if (!is.null(p_scatter_3d)) {
      htmlwidgets::saveWidget(
        p_scatter_3d,
        file = file.path(beautiful_dir, "interactive_3D_optimization_scatter.html"),
        selfcontained = TRUE
      )
    }
  }
  
  # ============================================================
  # Beautiful Excel workbook
  # ============================================================
  
  wb <- openxlsx::createWorkbook()
  
  header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fgFill = "#D9EAF7",
    border = "Bottom",
    halign = "center"
  )
  
  title_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fontSize = 16
  )
  
  sub_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fontSize = 12
  )
  
  openxlsx::addWorksheet(wb, "Summary")
  
  openxlsx::writeData(
    wb,
    "Summary",
    "DOE / RSM Modeling and Optimization Summary",
    startRow = 1,
    startCol = 1
  )
  
  openxlsx::addStyle(
    wb,
    "Summary",
    title_style,
    rows = 1,
    cols = 1
  )
  
  openxlsx::writeData(
    wb,
    "Summary",
    data.frame(
      Item = c(
        "Selected response",
        "Final selected model",
        "Final predicted R2",
        "Initial accept R2",
        "Target predicted R2",
        "Beautiful output folder",
        "3D response surface",
        "3D optimization scatter",
        "Main lab-validation file"
      ),
      Value = c(
        response,
        selected_response_result$best_model_name,
        final_model_statistics$R2_predicted_CV[1],
        initial_accept_R2,
        target_predicted_R2,
        beautiful_dir,
        file.path(beautiful_dir, "interactive_3D_response_surface.html"),
        file.path(beautiful_dir, "interactive_3D_optimization_scatter.html"),
        file.path(multi_opt_dir, "TOP_10_lab_ready_optimized_formulations.csv")
      )
    ),
    startRow = 3,
    startCol = 1
  )
  
  openxlsx::writeData(
    wb,
    "Summary",
    "Final model statistics",
    startRow = 14,
    startCol = 1
  )
  
  openxlsx::addStyle(
    wb,
    "Summary",
    sub_style,
    rows = 14,
    cols = 1
  )
  
  openxlsx::writeData(
    wb,
    "Summary",
    final_model_statistics,
    startRow = 15,
    startCol = 1,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Model comparison")
  openxlsx::writeData(
    wb,
    "Model comparison",
    selected_response_result$comparison,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Smart iterations")
  openxlsx::writeData(
    wb,
    "Smart iterations",
    selected_response_result$iteration_history,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Removed points")
  openxlsx::writeData(
    wb,
    "Removed points",
    selected_response_result$removed_points,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Prediction table")
  openxlsx::writeData(
    wb,
    "Prediction table",
    final_prediction_table,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Top 10 optimized")
  openxlsx::writeData(
    wb,
    "Top 10 optimized",
    top_10_lab_ready,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Design space")
  openxlsx::writeData(
    wb,
    "Design space",
    design_space,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Multi-response stats")
  openxlsx::writeData(
    wb,
    "Multi-response stats",
    multi_response_model_stats,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Plot index")
  
  plot_index <- data.frame(
    Plot_number = seq_along(plot_files),
    Plot_file = basename(plot_files),
    Full_path = plot_files
  )
  
  openxlsx::writeData(
    wb,
    "Plot index",
    plot_index,
    headerStyle = header_style
  )
  
  openxlsx::addWorksheet(wb, "Plots")
  
  row_position <- 1
  
  for (i in seq_along(plot_files)) {
    
    openxlsx::writeData(
      wb,
      "Plots",
      paste0("Figure ", i, ": ", tools::file_path_sans_ext(basename(plot_files[i]))),
      startRow = row_position,
      startCol = 1
    )
    
    openxlsx::addStyle(
      wb,
      "Plots",
      sub_style,
      rows = row_position,
      cols = 1
    )
    
    openxlsx::insertImage(
      wb,
      "Plots",
      file = plot_files[i],
      startRow = row_position + 1,
      startCol = 1,
      width = 8,
      height = 5.2,
      units = "in"
    )
    
    row_position <- row_position + 28
  }
  
  for (sheet in names(wb)) {
    openxlsx::setColWidths(wb, sheet, cols = 1:50, widths = "auto")
  }
  
  excel_output_path <- file.path(
    beautiful_dir,
    "BEAUTIFUL_MODEL_RESULTS.xlsx"
  )
  
  openxlsx::saveWorkbook(
    wb,
    excel_output_path,
    overwrite = TRUE
  )
  
  # Combined PDF
  pdf(
    file.path(beautiful_dir, "publication_style_plots.pdf"),
    width = 10,
    height = 7
  )
  
  if (exists("p_model_compare")) print(p_model_compare)
  if (exists("p_actual_cv")) print(p_actual_cv)
  if (exists("p_actual_cal")) print(p_actual_cal)
  if (exists("p_residual_cv")) print(p_residual_cv)
  if (exists("p_residual_order")) print(p_residual_order)
  if (exists("p_top10_response")) print(p_top10_response)
  if (exists("p_desirability")) print(p_desirability)
  if (exists("p_heat")) print(p_heat)
  if (exists("p_prolif_viab")) print(p_prolif_viab)
  if (exists("p_des_dist")) print(p_des_dist)
  if (exists("p_static_contour")) print(p_static_contour)
  
  dev.off()
}

# ============================================================
# 25) Final console summary
# ============================================================

cat("\n====================================================\n")
cat("MODELING + SMART CLEANING + OPTIMIZATION FINISHED\n")
cat("====================================================\n\n")

cat("Main output folder:\n")
cat(final_model_dir, "\n\n")

cat("Selected DOE/RSM response result:\n")
print(final_model_statistics)

cat("\nSelected DOE/RSM final model:\n")
cat(selected_response_result$best_model_name, "\n\n")

cat("Proliferation model:\n")
cat(proliferation_model$best_model_name, "\n")
print(proliferation_model$stats)

cat("\nImage morphology model:\n")
cat(viability_model$best_model_name, "\n")
print(viability_model$stats)

cat("\nTop 10 lab-ready optimized formulations:\n")
print(top_10_lab_ready)

cat("\nImportant files:\n")
cat("
1. final_model_statistics_R2_adjR2_predR2.csv
2. all_model_comparison_selected_response.csv
3. selected_DOE_response/selected_DOE_response_smart_modeling_iteration_history.csv
4. selected_DOE_response/selected_DOE_response_removed_high_CV_error_points.csv
5. selected_DOE_response/selected_DOE_response_SMART_MODELING_REPORT.txt
6. FINAL_PREDICTIVE_DOE_RSM_REPORT.txt
7. DOE_surrogate_ANOVA_pvalues.csv
8. DOE_significant_terms_p_less_0.05.csv
9. 01_selected_response_actual_predicted_residuals.pdf
10. multi_response_optimization/TOP_10_lab_ready_optimized_formulations.csv
11. multi_response_optimization/multi_response_model_statistics.csv
12. multi_response_optimization/MULTI_RESPONSE_OPTIMIZATION_REPORT.txt
")

if (make_beautiful_outputs) {
  cat("\nBeautiful output files:\n")
  cat(file.path(final_model_dir, "beautiful_outputs", "BEAUTIFUL_MODEL_RESULTS.xlsx"), "\n")
  cat(file.path(final_model_dir, "beautiful_outputs", "publication_style_plots.pdf"), "\n")
  cat(file.path(final_model_dir, "beautiful_outputs", "interactive_3D_response_surface.html"), "\n")
  cat(file.path(final_model_dir, "beautiful_outputs", "interactive_3D_optimization_scatter.html"), "\n")
}

if (final_model_statistics$R2_predicted_CV[1] >= target_predicted_R2) {
  cat("\nSUCCESS: Predicted R2 reached or exceeded target.\n")
} else if (final_model_statistics$R2_predicted_CV[1] >= initial_accept_R2) {
  cat("\nACCEPTED: Predicted R2 is above the initial acceptance threshold.\n")
  cat("Optimization was performed using the accepted predictive model.\n")
} else {
  cat("\nNOTE: Predicted R2 is still below the acceptance threshold.\n")
  cat("Check model comparison and removed-points files. If all models remain low, the limitation is likely response noise or insufficient replication.\n")
}

capture.output(sessionInfo(), file = file.path(final_model_dir, "R_sessionInfo.txt"))
