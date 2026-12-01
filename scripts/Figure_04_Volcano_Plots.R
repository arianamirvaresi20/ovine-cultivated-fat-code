# Figure_04_Volcano_Plots.R
# Manuscript mapping: Figure 4a–c
# Differential expression volcano plots.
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

## =========================================================
## Install required packages (run once if needed)
## =========================================================




## =========================================================
## Load libraries
## =========================================================

library(readxl)
library(ggplot2)
library(dplyr)

## =========================================================
## Load your data
## =========================================================

file_path <- repo_input(1, "Select differential expression workbook")
comparison <- if (length(repo_args) >= 2) repo_args[2] else if (interactive()) readline("Comparison (EPILF_vs_PLF, LPILF_vs_PLF, LPILF_vs_EPILF): ") else stop("Provide the comparison as argument 2.")
panel_map <- c(EPILF_vs_PLF = "04a", LPILF_vs_PLF = "04b", LPILF_vs_EPILF = "04c")
if (!comparison %in% names(panel_map)) stop("Invalid comparison: ", comparison)
output_folder <- repo_output(3, file.path(dirname(file_path), "Figure_04_results"))
data <- read_excel(file_path)
if (!all(c("log2FoldChange", "padj") %in% names(data))) stop("Expected log2FoldChange and padj columns.")
if (any(data$padj == 0, na.rm = TRUE)) warning("Zero adjusted p-values yield infinite -log10 values in the supplied plotting code. Confirm handling before publication.")
if (any(abs(data$log2FoldChange) > 10, na.rm = TRUE)) warning("Original x-axis limits (-10, 10) clip some genes; verify final manuscript labels and axis extent.")

## =========================================================
## Classify genes
## =========================================================

data <- data %>%
  mutate(
    category = case_when(
      log2FoldChange >= 1 & padj <= 0.05 ~ "Upregulated",
      log2FoldChange <= -1 & padj <= 0.05 ~ "Downregulated",
      TRUE ~ "Insignificant"
    )
  )

## =========================================================
## Volcano plot
## =========================================================

p <- ggplot(
  data,
  aes(
    x = log2FoldChange,
    y = -log10(padj),
    color = category
  )
) +
  geom_point(
    alpha = 0.7,
    size = 2
  ) +
  
  scale_color_manual(
    values = c(
      "Upregulated"   = "#8B2323",
      "Downregulated" = "#0072B2",
      "Insignificant" = "#BDBDBD"
    )
  ) +
  
  geom_vline(
    xintercept = c(-1, 1),
    linetype = "dashed",
    color = "black"
  ) +
  
  geom_hline(
    yintercept = -log10(0.05),
    linetype = "dashed",
    color = "black"
  ) +
  
  coord_cartesian(
    xlim = c(-10, 10)
  ) +
  
  labs(
    x = expression("Log"[2] * " (Fold Change)"),
    y = expression("-Log"[10] * " (Adjusted P-value)"),
    color = NULL,
    title = NULL
  ) +
  
  theme_minimal() +
  
  theme(
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    axis.text.x  = element_text(size = 12, face = "bold"),
    axis.text.y  = element_text(size = 12, face = "bold"),
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 1
    ),
    
    # Remove the legend completely
    legend.position = "none"
  )

## =========================================================
## Display plot
## =========================================================

print(p)
# Export a comparison-specific file; gene labels and composite layout are separate steps.
output_base <- file.path(output_folder, paste0("Figure_", panel_map[[comparison]], "_Volcano_", comparison))
ggsave(paste0(output_base, ".pdf"), p, width = 6, height = 6, bg = "white")
ggsave(paste0(output_base, ".png"), p, width = 6, height = 6, dpi = 600, bg = "white")
capture.output(sessionInfo(), file = paste0(output_base, "_sessionInfo.txt"))
