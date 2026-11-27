
# Pick a CRAN mirror (non-interactive)
options(repos = c(CRAN = "https://cloud.r-project.org"))

# All packages used in the script (and their implicit deps)
pkgs <- c(
  # Data reading and manipulation
  "readxl",       # read_excel()
  "dplyr",        # mutate, group_by, summarise, across
  "tidyr",        # pivot_longer

  # Figures
  "ggplot2",      # all plots
  "naniar",       # vis_miss(), gg_miss_var()

  # Statistics
  "e1071",        # skewness()
  "mice",         # multiple imputation (MICE, pool)

  # Reporting (render the .Rmd to .docx / .html)
  "rmarkdown",
  "knitr"
)

# Install any packages not yet present
new_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(new_pkgs)) {
  install.packages(new_pkgs, dependencies = TRUE)
}

# Report
installed <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
cat("\n--- Package status ---\n")
for (p in pkgs) cat(sprintf("%-12s %s\n", p, if (installed[p]) "OK" else "MISSING"))
cat("\nAll packages present:", all(installed), "\n")