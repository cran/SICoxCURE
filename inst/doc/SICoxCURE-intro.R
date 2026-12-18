## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment  = "#>",
  fig.width  = 6,
  fig.height = 4
)

## ----data---------------------------------------------------------------------
library(SICoxCURE)

data(sicure_data)
str(sicure_data)

## ----data-summary-------------------------------------------------------------
cat("Sample size       :", nrow(sicure_data), "\n")
cat("Event rate        :", round(mean(sicure_data$FAILCENS) * 100, 1), "%\n")
cat("Treatment (TRT=1) :", sum(sicure_data$TRT), "subjects\n")
cat("Female (SEX=1)    :", sum(sicure_data$SEX), "subjects\n")
cat("Age range         :", range(sicure_data$AGE), "\n")

## ----fit----------------------------------------------------------------------
X <- as.matrix(sicure_data[, c("TRT", "SEX", "AGE")])
Z <- matrix(sicure_data$TRT, ncol = 1)

fit <- sic_fit(
  Y             = sicure_data$FAILTIME,
  delta         = sicure_data$FAILCENS,
  X             = X,
  Z             = Z,
  standardize_X = TRUE,
  h_step        = 0.05,
  verbose       = 1L
)

## ----print--------------------------------------------------------------------
print(fit)

## ----bootstrap, eval = FALSE--------------------------------------------------
# se <- bootstrap_se(
#   fit      = fit,
#   B        = 250L,
#   parallel = TRUE,
#   ncores   = 2L,
#   seed     = 2019L,
#   verbose  = TRUE
# )

## ----summary, eval = FALSE----------------------------------------------------
# summary(fit, se = se)

## ----predict------------------------------------------------------------------
# Predict on the first 5 subjects
pred <- predict(
  object = fit,
  newX   = X[1:5, ],
  newZ   = Z[1:5, , drop = FALSE],
  type   = "all"
)

# Estimated probability of being non-cured
round(pred$incidence, 3)

## ----plot-link----------------------------------------------------------------
plot_link(fit, main = "Estimated link function")

## ----plot-survival------------------------------------------------------------
plot_survival(
  fit,
  newZ         = matrix(c(0, 1), nrow = 2, ncol = 1),
  group_labels = c("TRT = 0 (untreated)", "TRT = 1 (treated)"),
  main         = "Estimated population survival by treatment group"
)

