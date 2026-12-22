## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse  = TRUE,
  comment   = "#>",
  fig.width = 7,
  fig.height = 4.5,
  dpi       = 150,
  out.width = "100%"
)
set.seed(42)

## ----simulate-----------------------------------------------------------------
library(bootlace)

set.seed(42)
n  <- 400
df <- data.frame(
  age = rnorm(n, mean = 55, sd = 12),
  bmi = rnorm(n, mean = 27, sd =  5),
  sex = factor(sample(c("Female", "Male"), n, replace = TRUE)),
  trt = factor(
    sample(c("Placebo", "Low", "High"), n, replace = TRUE,
           prob = c(0.33, 0.33, 0.34)),
    levels = c("Placebo", "Low", "High")
  )
)

df$y <- rbinom(n, 1, plogis(
  -3 +
  0.04 * df$age +
  0.06 * df$bmi +
  0.50 * (df$sex == "Male") +
  0.80 * (df$trt == "Low") +
  1.50 * (df$trt == "High")
))

table(df$y)

## ----fit----------------------------------------------------------------------
fit <- glm(y ~ age + bmi + sex + trt, data = df, family = binomial)
summary(fit)

## ----bootstrap----------------------------------------------------------------
bl <- bootstrap_logistic(fit, n_boot = 1000, seed = 42, conf_level = 0.95)
print(bl)

## ----summary------------------------------------------------------------------
summary(bl)

## ----plot-age, fig.cap = "Marginal response curve for age."-------------------
plots <- plot_logistic_curves(bl)
plots[["age"]]

## ----plot-bmi, fig.cap = "Marginal response curve for BMI."-------------------
plots[["bmi"]]

## ----plot-sex, fig.cap = "Predicted probability of response by sex."----------
plots[["sex"]]

## ----plot-trt, fig.cap = "Predicted probability of response by treatment group."----
plots[["trt"]]

## ----combine, fig.width = 12, fig.height = 8, fig.cap = "All response curves."----
# install.packages("patchwork")   # if needed
plot_logistic_curves(bl, combine = TRUE)

## ----probit-------------------------------------------------------------------
fit_probit <- glm(y ~ age + bmi + sex + trt, data = df,
                  family = binomial(link = "probit"))
bl_probit  <- bootstrap_logistic(fit_probit, n_boot = 500, seed = 1)
plot_logistic_curves(bl_probit)[["age"]]

## ----roc-comparison, fig.cap = "Overlaid ROC curves for two logistic regression models."----
fit_age <- glm(y ~ age, data = df, family = binomial)
fit_full <- glm(y ~ age + bmi + sex + trt, data = df, family = binomial)

compare_logistic_roc(
  list("Age only" = fit_age, "Full model" = fit_full)
)

## ----log-transform------------------------------------------------------------
fit_log <- glm(y ~ log(age) + bmi + sex, data = df, family = binomial)
bl_log  <- bootstrap_logistic(fit_log, n_boot = 500, seed = 1)
plot_logistic_curves(bl_log)[["age"]]

## ----custom, fig.cap = "Customised response curve for age."-------------------
library(ggplot2)

plot_logistic_curves(
  bl,
  palette        = c("#8B1A1A", "#2F4F8B"),
  ribbon_alpha   = 0.15,
  raw_alpha      = 0.15,
  raw_point_size = 1,
  jitter_height  = 0.015,
  base_theme     = theme_minimal(base_size = 13)
)[["age"]] +
  labs(title = "Custom theme: age response curve",
       caption = "Shading = 95% bootstrap CI")

