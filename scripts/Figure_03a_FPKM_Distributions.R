# Figure_03a_FPKM_Distributions.R
# Manuscript mapping: Figure 3a
# Descriptive transcript abundance distributions.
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

# =========================================================
# Ovine adipose RNA-seq | Figure 3a
# Descriptive FPKM distributions and OPTIONAL exact sample-level test
# Select the original Excel workbook using a file dialog.
# =========================================================

# 1. Packages and settings -----------------------------------
packages <- c("readxl", "dplyr", "tidyr", "ggplot2")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) {
  stop("Missing packages: ", paste(missing_packages, collapse = ", "), ". Run setup/Install_Dependencies.R.")
}
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

sheet_name <- "gene_fpkm"
gene_id_col <- "gene_id"
max_fpkm_threshold <- 1
minimum_nonzero_samples <- 2
# Enable ONLY if the six cultures are independent and exchangeable
# under the null; not for paired, nested, or batch-confounded samples.
# Single-donor data do not support population-wide inference.
run_exploratory_test <- FALSE
quantile_probs <- seq(0.05, 0.95, by = 0.05)

sample_group_map <- data.frame(
  sample = c("FatControl1", "FatControl2", "FatTRT1_1", "FatTRT1_2",
             "FatTRT2_1", "FatTRT2_2"),
  sample_label = c("PLF1", "PLF2", "EPILF1", "EPILF2", "LPILF1", "LPILF2"),
  group = rep(c("PLF", "EPILF", "LPILF"), each = 2),
  stringsAsFactors = FALSE
)
sample_cols <- sample_group_map$sample
sample_levels <- sample_group_map$sample_label
group_levels <- c("PLF", "EPILF", "LPILF")
# Match Figure 3c and 3d: pink, blue, green.
my_cols <- c(PLF = "#F8766D", EPILF = "#409BCB", LPILF = "#568E3F")

# 2. Read and validate the workbook --------------------------
file_path <- repo_input(1, "Select gene FPKM workbook")
if (!sheet_name %in% excel_sheets(file_path)) {
  stop("Worksheet not found. Available sheets: ",
       paste(excel_sheets(file_path), collapse = ", "))
}
raw_data <- read_excel(file_path, sheet = sheet_name, .name_repair = "minimal")
names(raw_data) <- trimws(names(raw_data))
if (anyDuplicated(names(raw_data))) stop("Duplicate column names after trimming.")
print(names(raw_data))
missing_cols <- setdiff(c(gene_id_col, sample_cols), names(raw_data))
if (length(missing_cols) > 0) {
  stop("Missing columns: ", paste(missing_cols, collapse = ", "))
}

gene_ids <- trimws(as.character(raw_data[[gene_id_col]]))
if (anyNA(gene_ids) || any(!nzchar(gene_ids)) || anyDuplicated(gene_ids)) {
  stop("Gene IDs must be non-missing, nonempty and unique. Check workbook.")
}
# Do not silently convert missing or invalid expression values to zero.
mat <- vapply(sample_cols, function(nm) {
  v <- suppressWarnings(as.numeric(raw_data[[nm]]))
  if (any(!is.finite(v)) || any(v < 0)) {
    stop("Missing, nonnumeric, infinite or negative FPKM in column: ", nm,
         ". Resolve these entries before analysis.")
  }
  v
}, FUN.VALUE = numeric(nrow(raw_data)))
rownames(mat) <- gene_ids
colnames(mat) <- sample_cols

# 3. Apply the original common gene filter ------------------
# Filter is identical to the original for complete numeric data.
# Apply once across all six samples, not separately by group.
keep <- apply(mat, 1, max) >= max_fpkm_threshold &
  rowSums(mat > 0) >= minimum_nonzero_samples
if (sum(keep) < 2L) stop("Fewer than two genes retained. Check input/filter.")
filtered <- mat[keep, , drop = FALSE]
log_mat <- log2(filtered + 1)
message("Genes before filtering: ", nrow(mat))
message("Genes retained: ", nrow(filtered))

fpkm_long <- as.data.frame(filtered) %>%
  mutate(gene_id = rownames(filtered), .before = 1) %>%
  pivot_longer(cols = all_of(sample_cols), names_to = "sample", values_to = "fpkm") %>%
  left_join(sample_group_map, by = "sample") %>%
  mutate(sample_label = factor(sample_label, levels = sample_levels),
         group = factor(group, levels = group_levels),
         log2_fpkm = log2(fpkm + 1))

# 4. Per-sample summaries (one row per culture/library) -------
sample_summary <- fpkm_long %>%
  group_by(group, sample_label, sample) %>%
  summarise(n_genes = n(),
            median_expression = median(log2_fpkm),
            mean_expression = mean(log2_fpkm),
            Q1 = unname(quantile(log2_fpkm, 0.25)),
            Q3 = unname(quantile(log2_fpkm, 0.75)),
            IQR_expression = IQR(log2_fpkm),
            fraction_nonzero_retained = mean(fpkm > 0),
            .groups = "drop") %>%
  arrange(sample_label)
print(sample_summary)

# 5. Publication-style figures -----------------------------
# Each violin shows gene-level observations, NOT independent cultures.
# Boxplot whiskers follow ggplot2's default 1.5 x IQR rule.
base_theme <- theme_classic(base_size = 14) +
  theme(axis.title = element_text(colour = "black"),
        axis.text = element_text(colour = "black"),
        axis.text.x = element_text(face = "bold"),
        legend.position = "none",
        plot.margin = margin(8, 10, 8, 8))

ylab_expr <- expression(log[2](FPKM + 1))

p_sample <- ggplot(fpkm_long,
  aes(x = sample_label, y = log2_fpkm, fill = group, colour = group)) +
  geom_violin(trim = TRUE, scale = "width", adjust = 1.2,
              width = 0.90, alpha = 0.22, linewidth = 0.6) +
  geom_boxplot(width = 0.12, outlier.shape = NA, alpha = 0.30,
               linewidth = 0.6) +
  scale_fill_manual(values = my_cols) + scale_colour_manual(values = my_cols) +
  labs(x = NULL, y = ylab_expr) + base_theme

# Alternative: pooled gene values within each group (descriptive only).
p_group <- ggplot(fpkm_long,
  aes(x = group, y = log2_fpkm, fill = group, colour = group)) +
  geom_violin(trim = TRUE, scale = "width", adjust = 1.2,
              width = 0.90, alpha = 0.22, linewidth = 0.6) +
  geom_boxplot(width = 0.12, outlier.shape = NA, alpha = 0.30,
               linewidth = 0.6) +
  scale_fill_manual(values = my_cols) + scale_colour_manual(values = my_cols) +
  labs(x = NULL, y = ylab_expr) + base_theme

# Show the six actual sample medians separately, not significance brackets.
p_medians <- ggplot(sample_summary,
  aes(x = group, y = median_expression, colour = group)) +
  geom_point(position = position_dodge(width = 0.35),
             aes(group = sample_label), size = 3) +
  scale_colour_manual(values = my_cols) +
  labs(x = NULL, y = expression("Sample median of "*log[2](FPKM + 1))) +
  base_theme

print(p_sample)
print(p_group)
print(p_medians)

# 6. Optional exploratory exact permutation test -------------
# Each sample is represented by 19 quantiles (5th to 95th percentiles).
# Omnibus statistic: sum of squared deviations of group mean quantile
# profiles from the grand mean quantile profile, weighted by group size.
# Permute WHOLE sample labels, preserving within-sample gene dependence.
# 90 balanced allocations (including observed); min p = 6/90 = 1/15
# for this group-label-invariant statistic. This is not an equivalence test.
# It measures separation of marginal abundance profiles, not gene identity.
qmat <- t(vapply(seq_len(ncol(log_mat)), function(j) {
  quantile(log_mat[, j], probs = quantile_probs, names = FALSE, type = 7)
}, FUN.VALUE = numeric(length(quantile_probs))))
rownames(qmat) <- sample_levels
colnames(qmat) <- paste0("Q", round(100 * quantile_probs))

quantile_stat <- function(labels, profiles) {
  overall <- colMeans(profiles)
  sum(vapply(unique(labels), function(g) {
    sub <- profiles[labels == g, , drop = FALSE]
    nrow(sub) * sum((colMeans(sub) - overall)^2)
  }, FUN.VALUE = numeric(1)))
}

if (run_exploratory_test) {
  observed_labels <- sample_group_map$group
  observed_stat <- quantile_stat(observed_labels, qmat)
  idx <- seq_len(nrow(qmat))
  null_stats <- numeric(90L)
  k <- 0L
  for (a in combn(idx, 2, simplify = FALSE)) {
    remaining <- setdiff(idx, a)
    for (b in combn(remaining, 2, simplify = FALSE)) {
      lab <- rep("LPILF", length(idx))
      lab[a] <- "PLF"
      lab[b] <- "EPILF"
      k <- k + 1L
      null_stats[k] <- quantile_stat(lab, qmat)
    }
  }
  stopifnot(k == 90L)
  tolerance <- 1e-12 * max(abs(c(null_stats, observed_stat)), .Machine$double.xmin)
  exact_p <- mean(null_stats >= observed_stat - tolerance)
  test_results <- data.frame(
    method = "Exact omnibus permutation test of sample quantile profiles",
    statistic = observed_stat, p_value = exact_p,
    n_samples = nrow(qmat), n_allocations = k,
    min_possible_p = 1/15,
    quantiles = "5th to 95th percentile, in 5 percentile-point increments",
    interpretation = "Exploratory; conditional on independent exchangeable samples; not equivalence"
  )
  print(test_results)
} else {
  message("Exploratory permutation test skipped. Enable only after verifying sample independence and exchangeability.")
}

# 7. Export results in a new folder beside the workbook -------
output_folder <- repo_output(2, file.path(dirname(file_path), "Figure_03a_results"))
dir.create(output_folder, showWarnings = FALSE, recursive = TRUE)

save_figure <- function(plot, filename, width, height) {
  ggsave(file.path(output_folder, paste0(filename, ".pdf")), plot = plot,
         width = width, height = height, units = "in", device = "pdf", bg = "white")
  ggsave(file.path(output_folder, paste0(filename, ".png")), plot = plot,
         width = width, height = height, units = "in", dpi = 600, bg = "white")
}
save_figure(p_sample, "Figure_03a_FPKM_Distributions", 7.5, 5.2)
save_figure(p_group, "Figure_03a_Alternative_Pooled_Distributions", 5.3, 5.2)
save_figure(p_medians, "Sample_median_expression", 5.3, 4.5)
write.csv(sample_summary, file.path(output_folder, "Sample_expression_summary.csv"), row.names = FALSE)
write.csv(sample_group_map, file.path(output_folder, "Sample_group_assignment.csv"), row.names = FALSE)
write.csv(data.frame(sample = rownames(qmat), qmat, check.names = FALSE),
          file.path(output_folder, "Sample_quantile_profiles.csv"), row.names = FALSE)
write.csv(data.frame(gene_id = rownames(filtered)),
          file.path(output_folder, "Retained_gene_IDs.csv"), row.names = FALSE)
write.csv(data.frame(genes_input = nrow(mat), genes_retained = nrow(filtered),
                     max_fpkm_threshold = max_fpkm_threshold,
                     minimum_nonzero_samples = minimum_nonzero_samples,
                     n_samples = ncol(mat), exploratory_test_run = run_exploratory_test),
          file.path(output_folder, "Analysis_settings.csv"), row.names = FALSE)
if (run_exploratory_test) {
  write.csv(test_results, file.path(output_folder, "Exploratory_exact_permutation_test.csv"), row.names = FALSE)
  write.csv(data.frame(statistic = null_stats),
            file.path(output_folder, "Exploratory_permutation_null.csv"), row.names = FALSE)
} else {
  # Prevent old optional outputs from being mistaken for this run's results.
  if (file.exists(file.path(output_folder, "Exploratory_exact_permutation_test.csv"))) {
    warning("Optional test not run; any pre-existing permutation CSVs are from an earlier run.")
  }
}
capture.output(sessionInfo(), file = file.path(output_folder, "R_sessionInfo.txt"))
message("Analysis complete. Results saved in: ", output_folder)
