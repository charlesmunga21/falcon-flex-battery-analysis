#!/usr/bin/env Rscript
# Splits results/model_results.json into small flat row-array JSON files
# for the dashboard artifact (one file per dataset the dashboard attaches).
suppressPackageStartupMessages(library(jsonlite))

res <- fromJSON("results/model_results.json")
dir.create("dashboard_data", showWarnings = FALSE)

write_json(res$option_summary, "dashboard_data/option_summary.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 4)

write_json(res$model_usage$coefficients, "dashboard_data/coef_usage.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 5)
write_json(res$model_health$coefficients, "dashboard_data/coef_health.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 5)
write_json(res$model_complete$coefficients, "dashboard_data/coef_complete.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 5)

write_json(res$model_usage$sample, "dashboard_data/sample_usage.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 4)
write_json(res$model_health$sample, "dashboard_data/sample_health.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 4)
write_json(res$model_complete$sample, "dashboard_data/sample_complete.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 4)

fit_stats <- data.frame(
  n_total               = res$n_total,
  usage_r2              = res$model_usage$r_squared,
  usage_n               = res$model_usage$n,
  health_r2             = res$model_health$r_squared,
  health_n              = res$model_health$n,
  complete_mcfadden_r2  = res$model_complete$mcfadden_r2,
  complete_aic          = res$model_complete$aic,
  complete_n            = res$model_complete$n
)
write_json(fit_stats, "dashboard_data/fit_stats.json",
           dataframe = "rows", auto_unbox = TRUE, digits = 5)

cat("Wrote dashboard_data/*.json\n")
