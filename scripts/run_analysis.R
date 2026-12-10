
# AvianScope Research Reproduction Pipeline

options(repos = c(CRAN = "https://cloud.r-project.org"))

dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)
dir.create("models", showWarnings = FALSE)

knitr::opts_chunk$set(
  fig.path = "figures/",
  dpi = 300,
  dev = "png"
)

cat("Starting AvianScope research analysis...\n")

knitr::knit(
  input = "project3.Rmd",
  output = "AvianScope_Research_Report.md",
  quiet = FALSE,
  envir = new.env()
)

cat("\nResearch analysis execution finished.\n")
