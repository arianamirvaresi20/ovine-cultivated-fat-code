# Install CRAN dependencies for all seven supplied analysis scripts.
# No specific historical package versions were supplied; capture versions at execution.
packages <- c("readxl", "dplyr", "tidyr", "ggplot2", "pheatmap", "stringr", "svglite", "ragg", "scales", "purrr", "tibble", "ranger", "pdp", "DEoptim", "randtoolbox", "openxlsx", "plotly", "htmlwidgets")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
remaining <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(remaining)) stop("Installation incomplete: ", paste(remaining, collapse = ", "))
print(data.frame(package = packages, version = vapply(packages, function(p) as.character(packageVersion(p)), character(1))))
print(sessionInfo())
