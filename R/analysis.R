#!/usr/bin/env Rscript
# ------------------------------------------------------------------
# analysis.R
#
# Statistical analysis of the Falcon Flex battery-drain fix options.
#
# Fits:
#   model_usage        lm()  pct_battery_per_shift ~ avg_power_w + shift_hours + battery_capacity_wh
#   model_health        lm()  battery_health_retained_pct_1yr ~ thermal_index_obs + shift_hours
#   model_complete      glm() shift_completed_without_recharge ~ avg_power_w + shift_hours + battery_capacity_wh
#                              (binomial / logistic - probability a 10h shift finishes on one charge)
#
#   model_usage_opt     lm()  pct_battery_per_shift ~ option            (per-option effect, vs A)
#   model_health_opt    lm()  battery_health_retained_pct_1yr ~ option  (per-option effect, vs A)
#   model_complete_opt  glm() shift_completed_without_recharge ~ option (per-option effect, vs A)
#
# Produces residual diagnostics (figures/*.png) and a dashboard-ready
# results/model_results.json (coefficients, fit statistics, sampled
# fitted/actual/residual points, and per-option group summaries).
# ------------------------------------------------------------------

suppressPackageStartupMessages({
  library(jsonlite)
})

source("R/simulate_data.R")

set.seed(123)
df <- simulate_dataset(n_per_option = 150, seed = 42)

dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

## ---------- helper: tidy a model's coefficient table ----------
tidy_coefs <- function(model) {
  cm <- summary(model)$coefficients
  data.frame(
    term      = rownames(cm),
    estimate  = unname(cm[, 1]),
    std_error = unname(cm[, 2]),
    statistic = unname(cm[, 3]),
    p_value   = unname(cm[, 4]),
    row.names = NULL
  )
}

sample_idx <- sample(seq_len(nrow(df)), size = min(250, nrow(df)))

## ================== 1. pct_battery_per_shift (lm) ==================
model_usage <- lm(pct_battery_per_shift ~ avg_power_w + shift_hours + battery_capacity_wh, data = df)
su <- summary(model_usage)

png("figures/residuals_usage.png", width = 1000, height = 500, res = 120)
par(mfrow = c(1, 2))
plot(model_usage, which = 1, main = "Usage model: Residuals vs Fitted")
plot(model_usage, which = 2, main = "Usage model: Normal Q-Q")
dev.off()

usage_json <- list(
  formula       = paste(deparse(formula(model_usage)), collapse = " "),
  n             = nobs(model_usage),
  r_squared     = su$r.squared,
  adj_r_squared = su$adj.r.squared,
  sigma         = su$sigma,
  coefficients  = tidy_coefs(model_usage),
  sample = data.frame(
    fitted   = fitted(model_usage)[sample_idx],
    actual   = df$pct_battery_per_shift[sample_idx],
    residual = resid(model_usage)[sample_idx],
    option   = as.character(df$option[sample_idx])
  )
)

## ================== 2. battery_health_retained_pct_1yr (lm) ==================
model_health <- lm(battery_health_retained_pct_1yr ~ thermal_index_obs + shift_hours, data = df)
sh <- summary(model_health)

png("figures/residuals_health.png", width = 1000, height = 500, res = 120)
par(mfrow = c(1, 2))
plot(model_health, which = 1, main = "Health model: Residuals vs Fitted")
plot(model_health, which = 2, main = "Health model: Normal Q-Q")
dev.off()

health_json <- list(
  formula       = paste(deparse(formula(model_health)), collapse = " "),
  n             = nobs(model_health),
  r_squared     = sh$r.squared,
  adj_r_squared = sh$adj.r.squared,
  sigma         = sh$sigma,
  coefficients  = tidy_coefs(model_health),
  sample = data.frame(
    fitted   = fitted(model_health)[sample_idx],
    actual   = df$battery_health_retained_pct_1yr[sample_idx],
    residual = resid(model_health)[sample_idx],
    option   = as.character(df$option[sample_idx])
  )
)

## ================== 3. shift completed without recharge (glm, binomial) ==================
model_complete <- glm(
  shift_completed_without_recharge ~ avg_power_w + shift_hours + battery_capacity_wh,
  data = df, family = binomial(link = "logit")
)
sc <- summary(model_complete)
mcfadden_r2 <- 1 - (model_complete$deviance / model_complete$null.deviance)

png("figures/residuals_complete.png", width = 1000, height = 500, res = 120)
par(mfrow = c(1, 2))
plot(model_complete, which = 1, main = "Completion model: Residuals vs Fitted")
plot(model_complete, which = 2, main = "Completion model: Normal Q-Q")
dev.off()

complete_json <- list(
  formula          = paste(deparse(formula(model_complete)), collapse = " "),
  n                = nobs(model_complete),
  null_deviance    = model_complete$null.deviance,
  residual_deviance = model_complete$deviance,
  df_null          = model_complete$df.null,
  df_residual      = model_complete$df.residual,
  aic              = model_complete$aic,
  mcfadden_r2      = mcfadden_r2,
  coefficients     = tidy_coefs(model_complete),
  sample = data.frame(
    fitted_prob = fitted(model_complete)[sample_idx],
    actual      = df$shift_completed_without_recharge[sample_idx],
    option      = as.character(df$option[sample_idx])
  )
)

## ================== 4. Per-option effect models (vs option A) ==================
model_usage_opt    <- lm(pct_battery_per_shift ~ option, data = df)
model_health_opt   <- lm(battery_health_retained_pct_1yr ~ option, data = df)
model_complete_opt <- glm(shift_completed_without_recharge ~ option, data = df, family = binomial)

png("figures/option_effects.png", width = 1100, height = 650, res = 120)
par(mfrow = c(1, 1))
usage_means <- aggregate(pct_battery_per_shift ~ option, data = df, FUN = function(x) c(mean = mean(x), se = sd(x) / sqrt(length(x))))
mu <- do.call(data.frame, usage_means)
bp <- barplot(mu$pct_battery_per_shift.mean, names.arg = mu$option,
              main = "Battery used per 10h shift, by option (mean +/- SE)",
              ylab = "% of battery used", col = "#4C78A8", ylim = c(0, max(mu$pct_battery_per_shift.mean) * 1.3))
arrows(bp, mu$pct_battery_per_shift.mean - mu$pct_battery_per_shift.se,
       bp, mu$pct_battery_per_shift.mean + mu$pct_battery_per_shift.se,
       angle = 90, code = 3, length = 0.05)
dev.off()

opt_coefs <- function(model) {
  cm <- summary(model)$coefficients
  data.frame(term = rownames(cm), estimate = unname(cm[, 1]),
             std_error = unname(cm[, 2]), p_value = unname(cm[, ncol(cm)]),
             row.names = NULL)
}

option_models_json <- list(
  usage_vs_option    = opt_coefs(model_usage_opt),
  health_vs_option   = opt_coefs(model_health_opt),
  complete_vs_option = opt_coefs(model_complete_opt)
)

## ================== Per-option descriptive summary (for dashboard) ==================
option_summary <- do.call(rbind, lapply(split(df, df$option), function(d) {
  data.frame(
    option = as.character(d$option[1]),
    option_label = d$option_label[1],
    n = nrow(d),
    mean_avg_power_w = mean(d$avg_power_w),
    mean_pct_battery_per_shift = mean(d$pct_battery_per_shift),
    sd_pct_battery_per_shift = sd(d$pct_battery_per_shift),
    mean_battery_health_1yr = mean(d$battery_health_retained_pct_1yr),
    sd_battery_health_1yr = sd(d$battery_health_retained_pct_1yr),
    mean_prob_complete_shift = mean(d$shift_completed_without_recharge),
    mean_thermal_index = mean(d$thermal_index_obs)
  )
}))
rownames(option_summary) <- NULL

## ================== Write results JSON ==================
results <- list(
  generated_at = as.character(Sys.time()),
  n_total = nrow(df),
  model_usage = usage_json,
  model_health = health_json,
  model_complete = complete_json,
  option_models = option_models_json,
  option_summary = option_summary
)

write_json(results, "results/model_results.json", pretty = TRUE, auto_unbox = TRUE, digits = 5, na = "null")

cat("Models fit. Key results:\n")
cat(sprintf("  usage model      R^2 = %.4f (n=%d)\n", su$r.squared, nobs(model_usage)))
cat(sprintf("  health model     R^2 = %.4f (n=%d)\n", sh$r.squared, nobs(model_health)))
cat(sprintf("  completion model McFadden R^2 = %.4f, AIC = %.1f (n=%d)\n",
            mcfadden_r2, model_complete$aic, nobs(model_complete)))
cat("Wrote results/model_results.json and figures/*.png\n")
