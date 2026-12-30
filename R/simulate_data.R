#!/usr/bin/env Rscript
# ------------------------------------------------------------------
# simulate_data.R
#
# Generates a synthetic per-shift dataset for the six proposed fixes
# to Falcon Flex's "screen must stay on" driver-app problem:
#
#   A  Current behaviour   - screen on, full brightness, foreground poll
#   B  Android foreground service (screen allowed to sleep)
#   C  iOS background location mode (screen allowed to sleep)
#   D  Decoupled online status + push-to-wake order matching
#   E  Dark-theme / brightness-floor band-aid (screen stays on)
#   F  Periodic engagement-check proxy (screen mostly asleep)
#
# Baseline average power draw (W) and thermal stress index per option
# come from the first-pass engineering model (component power draw:
# screen + GPS + network + CPU + base system draw). This script adds
# realistic unit-to-unit and day-to-day noise (device battery wear,
# ambient temperature - Qatar operating climate, shift-length variance)
# so that lm()/glm() have genuine residual variation to analyse,
# instead of recovering a noiseless deterministic formula.
#
# Output:
#   data/dataset.json   (full simulated dataset)
#   data/dataset.csv    (same, as CSV)
# ------------------------------------------------------------------

suppressPackageStartupMessages(library(jsonlite))

simulate_dataset <- function(n_per_option = 150, seed = 42) {
  set.seed(seed)

  options_tbl <- data.frame(
    option       = c("A", "B", "C", "D", "E", "F"),
    option_label = c(
      "A: Current (screen-on required)",
      "B: Android foreground service",
      "C: iOS background location",
      "D: Decoupled status + push-to-wake",
      "E: Dark-theme / low-brightness band-aid",
      "F: Periodic engagement-check proxy"
    ),
    baseline_power_w   = c(2.70, 0.85, 0.73, 0.60, 1.22, 1.13),
    baseline_thermal   = c(10.0, 4.0, 3.5, 2.5, 7.0, 4.5),
    stringsAsFactors = FALSE
  )

  rows <- list()
  for (i in seq_len(nrow(options_tbl))) {
    opt <- options_tbl[i, ]
    n <- n_per_option

    battery_capacity_wh <- pmax(rnorm(n, mean = 17.3, sd = 1.5), 10)
    ambient_temp_C       <- rnorm(n, mean = 30, sd = 5)           # Qatar-like climate
    shift_hours           <- pmax(rnorm(n, mean = 10, sd = 1), 4)

    # average power draw: baseline, nudged up in heat, plus device/driver noise
    avg_power_w <- opt$baseline_power_w *
      (1 + 0.012 * (ambient_temp_C - 30)) *
      (1 + rnorm(n, mean = 0, sd = 0.12))
    avg_power_w <- pmax(avg_power_w, 0.05)

    wh_per_shift         <- avg_power_w * shift_hours
    pct_battery_per_shift <- wh_per_shift / battery_capacity_wh * 100

    thermal_index_obs <- opt$baseline_thermal *
      (1 + 0.015 * (ambient_temp_C - 30)) + rnorm(n, 0, 0.4)
    thermal_index_obs <- pmax(thermal_index_obs, 0.5)

    battery_health_retained_pct_1yr <- 100 -
      (8 + 1.1 * pmax(thermal_index_obs - 2.5, 0)) + rnorm(n, 0, 1.4)
    battery_health_retained_pct_1yr <- pmin(pmax(battery_health_retained_pct_1yr, 40), 99)

    # probability of finishing a shift on one charge (no opportunistic recharge)
    linpred       <- (100 - pct_battery_per_shift) / 12
    prob_complete <- plogis(linpred)
    shift_completed_without_recharge <- rbinom(n, 1, prob_complete)

    rows[[i]] <- data.frame(
      option = opt$option,
      option_label = opt$option_label,
      battery_capacity_wh,
      ambient_temp_C,
      shift_hours,
      avg_power_w,
      wh_per_shift,
      pct_battery_per_shift,
      thermal_index_obs,
      battery_health_retained_pct_1yr,
      prob_complete_true = prob_complete,
      shift_completed_without_recharge
    )
  }

  df <- do.call(rbind, rows)
  df$option <- factor(df$option, levels = options_tbl$option)
  rownames(df) <- NULL
  df
}

if (sys.nframe() == 0) {
  df <- simulate_dataset()
  dir.create("data", showWarnings = FALSE)
  write_json(df, "data/dataset.json", pretty = TRUE, auto_unbox = TRUE, digits = 5)
  write.csv(df, "data/dataset.csv", row.names = FALSE)
  cat(sprintf("Simulated %d rows across %d options -> data/dataset.json, data/dataset.csv\n",
              nrow(df), length(unique(df$option))))
}
