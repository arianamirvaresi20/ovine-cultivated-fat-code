# Figure_03b_DEG_Heatmap.R
# Manuscript mapping: Figure 3b
# Hierarchical clustering heatmap.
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
## Install packages (run once only)
## =========================================================


## =========================================================
## Load libraries
## =========================================================
library(readxl)
library(pheatmap)

## =========================================================
## Select and read your Excel file
## =========================================================
file_path <- repo_input(1, "Select DEG heatmap workbook")
output_folder <- repo_output(2, file.path(dirname(file_path), "Figure_03b_results"))
data <- read_excel(file_path)

## =========================================================
## Convert Excel data into a numeric matrix
## =========================================================
data_matrix <- as.matrix(data)

storage.mode(data_matrix) <- "numeric"

## =========================================================
## Keep all six samples in the intended order
## =========================================================
data_matrix <- data_matrix[, c(
  "PrimaryFat",
  "PrimaryFat2",
  "ImmFatEP",
  "ImmFatEP2",
  "ImmFatLP",
  "ImmFatLP2"
)]

## =========================================================
## Heatmap colors matching the volcano plot
## Blue = lower expression
## White = average expression
## Vermillion = higher expression
## =========================================================
heatmap_colors <- colorRampPalette(c(
  "#0072B2",
  "#F7F7F7",
  "#8B2323"
))(100)

## =========================================================
## Create and show heatmap
## =========================================================
heatmap_plot <- pheatmap(
  data_matrix,
  scale = "row",
  color = heatmap_colors,
  breaks = seq(-2, 2, length.out = 101),
  cluster_rows = TRUE,
  cluster_cols = TRUE,
  show_rownames = FALSE,
  show_colnames = TRUE,
  labels_col = c("PLF1", "PLF2", "EPILF1", "EPILF2", "LPILF1", "LPILF2"),
  border_color = NA,
  fontsize_col = 12,
  angle_col = 45
)

print(heatmap_plot)
# Export the plotted gtable without recomputing clustering.
grDevices::pdf(file.path(output_folder, "Figure_03b_DEG_Heatmap.pdf"), width = 7, height = 9)
grid::grid.newpage(); grid::grid.draw(heatmap_plot$gtable); grDevices::dev.off()
grDevices::png(file.path(output_folder, "Figure_03b_DEG_Heatmap.png"), width = 7, height = 9, units = "in", res = 600)
grid::grid.newpage(); grid::grid.draw(heatmap_plot$gtable); grDevices::dev.off()
capture.output(sessionInfo(), file = file.path(output_folder, "R_sessionInfo.txt"))
