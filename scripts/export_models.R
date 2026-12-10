
# AvianScope - Trained Model Export Pipeline

options(repos = c(CRAN = "https://cloud.r-project.org"))

dir.create("models", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

analysis_env <- new.env()

knitr::opts_chunk$set(
  fig.path = "figures/",
  dpi = 300,
  dev = "png",
  error = FALSE
)

cat("Running AvianScope research pipeline...\n")

knitr::knit(
  input = "project3.Rmd",
  output = "AvianScope_Research_Report.md",
  quiet = FALSE,
  envir = analysis_env
)

model_names <- c(
  "fit",
  "fit_controlled",
  "fit_quality",
  "rf_fit",
  "fit_mixed",
  "fit_nb",
  "expanded_rf_fit"
)

for (model_name in model_names) {

  if (exists(model_name, envir = analysis_env,
             inherits = FALSE)) {

    model <- get(model_name, envir = analysis_env)

    file_path <- file.path(
      "models",
      paste0(model_name, ".rds")
    )

    saveRDS(model, file_path, compress = "gzip")

    cat("Exported:", file_path, "\n")

  } else {

    warning(paste("Model not found:", model_name))

  }
}

writeLines(
  capture.output(sessionInfo()),
  "results/session_info.txt"
)

cat("\nAvianScope model export finished.\n")
