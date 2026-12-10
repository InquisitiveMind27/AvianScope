cat("\n===== NEGATIVE BINOMIAL MODEL =====\n")

m <- readRDS("models/fit_nb.rds")
print(formula(m))
print(coef(m))
print(m$family$link)

rm(m)
invisible(gc())

cat("\n===== EXPANDED RANDOM FOREST =====\n")

m <- readRDS("models/expanded_rf_fit.rds")
print(m$forest$independent.variable.names)
print(m$num.trees)
print(m$r.squared)

rm(m)
invisible(gc())

cat("\n===== ORIGINAL RANDOM FOREST =====\n")

m <- readRDS("models/rf_fit.rds")
print(m$forest$independent.variable.names)
print(m$num.trees)
print(m$r.squared)

rm(m)
invisible(gc())

cat("\nModel inspection complete.\n")