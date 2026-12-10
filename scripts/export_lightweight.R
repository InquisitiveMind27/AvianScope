
# AvianScope Lightweight Model Export

dir.create("results", showWarnings = FALSE)

cat("Loading negative binomial model...\n")

nb_model <- readRDS("models/fit_nb.rds")

coefficients <- data.frame(
  term = names(coef(nb_model)),
  estimate = as.numeric(coef(nb_model))
)

write.csv(
  coefficients,
  "results/negative_binomial_coefficients.csv",
  row.names = FALSE
)

write.csv(
  data.frame(
    state = nb_model$xlevels[["state_name"]]
  ),
  "results/supported_states.csv",
  row.names = FALSE
)

write.csv(
  data.frame(
    year = nb_model$xlevels[["factor(Year)"]]
  ),
  "results/supported_years.csv",
  row.names = FALSE
)

metadata <- data.frame(
  model = "Negative Binomial",
  link = nb_model$family$link,
  theta = nb_model$theta,
  observations = nobs(nb_model)
)

write.csv(
  metadata,
  "results/model_metadata.csv",
  row.names = FALSE
)

cat("\nLightweight model files exported.\n")

print(metadata)
print(head(coefficients))

rm(nb_model)
invisible(gc())
