
user_lib <- Sys.getenv("R_LIBS_USER")

if (user_lib == "") {
  user_lib <- file.path(
    path.expand("~"), "R",
    paste0(
      R.version$major, ".",
      strsplit(R.version$minor, "\\.")[[1]][1]
    )
  )
}

dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)


.libPaths(c(user_lib, .libPaths()))

new_pkgs <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "tidyr",
  "lubridate",
  "stringr",
  "janitor",
  "forecast",
  "tseries",
  "corrplot",
  "naniar",
  "e1071",
  "mice",
  "knitr",
  "rmarkdown"
)

missing_pkgs <- new_pkgs[
  !vapply(new_pkgs, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_pkgs) > 0) {
  install.packages(
    missing_pkgs,
    lib = user_lib,
    repos = "https://cloud.r-project.org",
    dependencies = TRUE
  )
}


still_missing <- new_pkgs[
  !vapply(new_pkgs, requireNamespace, logical(1), quietly = TRUE)
]

if (length(still_missing) > 0) {
  stop(
    "These packages could not be installed: ",
    paste(still_missing, collapse = ", ")
  )
}

cat("\nAll required packages are installed successfully!\n")
