# Figure_02g_Growth_Kinetics.R
# Manuscript mapping: Figure 2g
# Population doubling time by passage.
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

# Install once if needed
# install.packages(c("readxl", "ggplot2", "tidyr"))

library(readxl)
library(ggplot2)
library(tidyr)

# Choose the Excel file
file_path <- repo_input(1, "Select growth-kinetics workbook")
output_folder <- repo_output(2, file.path(dirname(file_path), "Figure_02g_results"))

# Read the data
data <- read_excel(file_path)

# Rename columns
colnames(data) <- c("Passage", "Primary", "Immortalized")

# Convert to long format
plot_data <- pivot_longer(
  data,
  cols = c(Primary, Immortalized),
  names_to = "Dataset",
  values_to = "Doubling_Time"
)

# Create plot
p <- ggplot(plot_data,
       aes(x = Passage,
           y = Doubling_Time,
           color = Dataset,
           group = Dataset)) +
  
  geom_line(linewidth = 1.0, na.rm = TRUE) +
  geom_point(size = 3, na.rm = TRUE) +
  
  scale_y_continuous(
    limits = c(15, 50),
    breaks = seq(0, 70, by = 10)
  ) +
  
  scale_x_continuous(
    breaks = seq(0, 100, by = 10)
  ) +
  
  labs(
    title = "Doubling Time by Passage",
    x = "Passage Number",
    y = "Doubling Time (h)",
    color = "Dataset"
  ) +
  
  theme_classic(base_size = 16) +
  
  theme(
    # Title
    plot.title = element_text(
      face = "bold",
      size = 22,
      hjust = 0.5
    ),
    
    # Axis titles
    axis.title.x = element_text(
      face = "bold",
      size = 18
    ),
    axis.title.y = element_text(
      face = "bold",
      size = 18
    ),
    
    # Axis numbers
    axis.text.x = element_text(
      face = "bold",
      size = 14,
      color = "black"
    ),
    axis.text.y = element_text(
      face = "bold",
      size = 14,
      color = "black"
    ),
    
    # Legend
    legend.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.text = element_text(
      face = "bold",
      size = 14
    ),
    legend.position = "right",
    
    # Axes
    axis.line = element_line(
      linewidth = 1.2,
      color = "black"
    ),
    
    axis.ticks = element_line(
      linewidth = 1.2,
      color = "black"
    ),
    
    axis.ticks.length = unit(0.25, "cm")
  ) +
  
  scale_color_manual(
    values = c(
      "Primary" = "#F8766D",
      "Immortalized" = "#00BFC4"
    )
  )

# Export the same plot in raster and vector formats.
print(p)
ggsave(file.path(output_folder, "Figure_02g_Growth_Kinetics.png"), p, width = 8, height = 6, dpi = 600, bg = "white")
ggsave(file.path(output_folder, "Figure_02g_Growth_Kinetics.pdf"), p, width = 8, height = 6, bg = "white")
capture.output(sessionInfo(), file = file.path(output_folder, "R_sessionInfo.txt"))
