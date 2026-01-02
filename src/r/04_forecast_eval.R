#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(readr)
  library(ggplot2)
})

INPUT_FILE <- "data/processed/serie_daily_ca.csv"
MODEL_FILE <- "models/sarima_boxjenkins_log1p.rds"
FIG_DIR <- "reports/figures"
TABLE_DIR <- "reports/tables"

TRAIN_FRACTION <- 0.8
SEASONAL_PERIOD <- 7
EPSILON_MAPE <- 1e-6  # avoid division by zero when actuals are zero

compute_metrics <- function(actual, pred, eps = EPSILON_MAPE) {
  errors <- pred - actual
  mae <- mean(abs(errors))
  rmse <- sqrt(mean(errors^2))
  valid <- abs(actual) > eps
  mape <- if (any(valid)) mean(abs(errors[valid] / actual[valid])) * 100 else NA_real_
  smape <- mean(2 * abs(pred - actual) / pmax(abs(pred) + abs(actual), eps)) * 100
  list(mae = mae, rmse = rmse, mape = mape, smape = smape, mape_n = sum(valid))
}

safe_ci <- function(mat, level) {
  if (!is.null(mat) && level %in% colnames(mat)) {
    as.numeric(mat[, level])
  } else {
    rep(NA_real_, nrow(mat))
  }
}

main <- function() {
  if (!file.exists(INPUT_FILE)) {
    stop("Input file not found: ", INPUT_FILE)
  }
  if (!file.exists(MODEL_FILE)) {
    stop("Model file not found: ", MODEL_FILE, " (run 03_fit_sarima.R first)")
  }
  if (!requireNamespace("forecast", quietly = TRUE)) {
    stop("Package 'forecast' is required. Please install it (e.g. install.packages('forecast')).")
  }

  dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)
  dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)

  df <- readr::read_csv(INPUT_FILE, show_col_types = FALSE)
  df$date <- as.Date(df$date)
  df <- df[order(df$date), ]

  n <- nrow(df)
  train_end <- floor(n * TRAIN_FRACTION)
  if (train_end <= 1 || train_end >= n) {
    stop("Invalid train/validation split with TRAIN_FRACTION=", TRAIN_FRACTION)
  }

  validation_idx <- seq(train_end + 1, n)
  validation <- df[validation_idx, ]

  fit <- readRDS(MODEL_FILE)
  if (!inherits(fit, "Arima")) {
    stop("Loaded object is not an Arima model.")
  }

  h <- nrow(validation)
  fc <- forecast::forecast(fit, h = h)

  pred_mean <- as.numeric(expm1(fc$mean))
  lower_80 <- expm1(safe_ci(fc$lower, "80%"))
  upper_80 <- expm1(safe_ci(fc$upper, "80%"))
  lower_95 <- expm1(safe_ci(fc$lower, "95%"))
  upper_95 <- expm1(safe_ci(fc$upper, "95%"))

  results <- data.frame(
    date = validation$date,
    actual = validation$value,
    pred = pred_mean,
    lower_80 = lower_80,
    upper_80 = upper_80,
    lower_95 = lower_95,
    upper_95 = upper_95
  )

  # Baselines on validation window
  results$naive_pred <- df$value[validation_idx - 1]
  results$snaive_pred <- df$value[validation_idx - SEASONAL_PERIOD]

  metrics_sarima <- compute_metrics(results$actual, results$pred)
  metrics_naive <- compute_metrics(results$actual, results$naive_pred)
  metrics_snaive <- compute_metrics(results$actual, results$snaive_pred)

  metrics_df <- rbind(
    data.frame(
      model = "sarima",
      mae = metrics_sarima$mae,
      rmse = metrics_sarima$rmse,
      mape = metrics_sarima$mape,
      smape = metrics_sarima$smape,
      mape_n = metrics_sarima$mape_n,
      train_fraction = TRAIN_FRACTION,
      seasonal_period = SEASONAL_PERIOD,
      mape_epsilon = EPSILON_MAPE
    ),
    data.frame(
      model = "naive_lag1",
      mae = metrics_naive$mae,
      rmse = metrics_naive$rmse,
      mape = metrics_naive$mape,
      smape = metrics_naive$smape,
      mape_n = metrics_naive$mape_n,
      train_fraction = TRAIN_FRACTION,
      seasonal_period = SEASONAL_PERIOD,
      mape_epsilon = EPSILON_MAPE
    ),
    data.frame(
      model = "snaive_lag7",
      mae = metrics_snaive$mae,
      rmse = metrics_snaive$rmse,
      mape = metrics_snaive$mape,
      smape = metrics_snaive$smape,
      mape_n = metrics_snaive$mape_n,
      train_fraction = TRAIN_FRACTION,
      seasonal_period = SEASONAL_PERIOD,
      mape_epsilon = EPSILON_MAPE
    )
  )

  readr::write_csv(results, file.path(TABLE_DIR, "forecast_vs_actual.csv"))
  readr::write_csv(metrics_df, file.path(TABLE_DIR, "forecast_metrics.csv"))

  p <- ggplot(results, aes(x = date)) +
    geom_ribbon(aes(ymin = lower_95, ymax = upper_95), fill = "gray90") +
    geom_ribbon(aes(ymin = lower_80, ymax = upper_80), fill = "gray80") +
    geom_line(aes(y = actual, color = "Vérité"), linewidth = 0.7) +
    geom_line(aes(y = pred, color = "Prévision"), linewidth = 0.7, linetype = "dashed") +
    scale_color_manual(values = c("Vérité" = "#1b4f72", "Prévision" = "#d35400")) +
    labs(
      title = "Prévision SARIMA sur fenêtre de validation (20%)",
      subtitle = sprintf(
        "MAE=%.0f | RMSE=%.0f | MAPE (n=%d)=%.2f%% | sMAPE=%.2f%%",
        metrics_sarima$mae,
        metrics_sarima$rmse,
        metrics_sarima$mape_n,
        metrics_sarima$mape,
        metrics_sarima$smape
      ),
      x = "Date",
      y = "CA"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.title = element_blank(),
      plot.title = element_text(face = "bold")
    )

  ggsave(file.path(FIG_DIR, "forecast_vs_actual.png"), plot = p, width = 10, height = 4, dpi = 300)

  message("Evaluation terminée sur ", h, " jours de validation.")
  message(sprintf(
    "SARIMA: MAE=%.2f | RMSE=%.2f | MAPE=%.2f%% | sMAPE=%.2f%% (n=%d, epsilon=%.0e)",
    metrics_sarima$mae, metrics_sarima$rmse, metrics_sarima$mape, metrics_sarima$smape, metrics_sarima$mape_n, EPSILON_MAPE
  ))
  message(sprintf(
    "Naïf (t-1): MAE=%.2f | RMSE=%.2f | MAPE=%.2f%% | sMAPE=%.2f%%",
    metrics_naive$mae, metrics_naive$rmse, metrics_naive$mape, metrics_naive$smape
  ))
  message(sprintf(
    "Naïf saisonnier (t-7): MAE=%.2f | RMSE=%.2f | MAPE=%.2f%% | sMAPE=%.2f%%",
    metrics_snaive$mae, metrics_snaive$rmse, metrics_snaive$mape, metrics_snaive$smape
  ))
  message("Résultats sauvegardés :")
  message(" - ", file.path(TABLE_DIR, "forecast_vs_actual.csv"))
  message(" - ", file.path(TABLE_DIR, "forecast_metrics.csv"))
  message(" - ", file.path(FIG_DIR, "forecast_vs_actual.png"))
}

if (sys.nframe() == 0) {
  main()
}
