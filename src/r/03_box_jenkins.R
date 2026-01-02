#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(readr)
  library(ggplot2)
  library(forecast)
})

INPUT_FILE <- "data/processed/serie_daily_ca.csv"
MODEL_DIR <- "models"
FIG_DIR <- "reports/figures"
TABLE_DIR <- "reports/tables"

TRAIN_FRACTION <- 0.8
SEASONAL_PERIOD <- 7
RESID_LAG <- SEASONAL_PERIOD * 4

# Stabilise variance and keep zeros safe
transform_series <- function(x) log1p(x)

main <- function() {
  if (!file.exists(INPUT_FILE)) {
    stop("Input file not found: ", INPUT_FILE)
  }
  dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)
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

  train <- df$value[seq_len(train_end)]

  # Box-Jenkins: make the series more model-ready (variance stabilization + outlier smoothing)
  ts_train <- ts(transform_series(train), frequency = SEASONAL_PERIOD)
  ts_train <- forecast::tsclean(ts_train)

  d <- forecast::ndiffs(ts_train)
  D <- forecast::nsdiffs(ts_train)
  message(sprintf("Différences retenues: d=%d, D=%d (m=%d)", d, D, SEASONAL_PERIOD))

  fit <- forecast::auto.arima(
    ts_train,
    seasonal = TRUE,
    d = d,
    D = D,
    stepwise = TRUE,
    approximation = FALSE,
    max.p = 5,
    max.q = 5,
    max.P = 3,
    max.Q = 3,
    max.order = 10,
    seasonal.test = "seas",
    lambda = NULL
  )

  ord <- forecast::arimaorder(fit)
  order_label <- sprintf("(%d,%d,%d)(%d,%d,%d)[%d]", ord["p"], ord["d"], ord["q"], ord["P"], ord["D"], ord["Q"], SEASONAL_PERIOD)
  message("Choix (p,d,q)(P,D,Q)[s] = ", order_label, " | AICc = ", round(fit$aicc, 2))

  res <- residuals(fit)
  lb <- Box.test(res, lag = RESID_LAG, type = "Ljung-Box", fitdf = length(fit$coef))
  message(sprintf("Ljung-Box (lag=%d, df=%d) : X2=%.2f, p=%.4f", RESID_LAG, lb$parameter, lb$statistic, lb$p.value))

  p_resid_acf <- forecast::ggAcf(res, lag.max = RESID_LAG) +
    ggplot2::labs(
      title = "ACF des résidus du SARIMA (log1p)",
      subtitle = paste("Ordre", order_label),
      x = "Lag",
      y = "ACF"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  ggsave(file.path(FIG_DIR, "sarima_boxjenkins_resid_acf.png"), plot = p_resid_acf, width = 10, height = 4, dpi = 300)

  # Ljung-Box / diagnostics (checkresiduals) saved as a figure
  png(file.path(FIG_DIR, "sarima_boxjenkins_checkresiduals.png"), width = 1800, height = 1200, res = 200)
  invisible(forecast::checkresiduals(fit, lag = RESID_LAG))
  dev.off()

  diag <- data.frame(
    order = order_label,
    seasonal_period = SEASONAL_PERIOD,
    transform = "log1p + tsclean",
    d = ord["d"],
    D = ord["D"],
    train_points = length(train),
    aic = fit$aic,
    aicc = fit$aicc,
    bic = fit$bic,
    lb_stat = as.numeric(lb$statistic),
    lb_df = as.numeric(lb$parameter),
    lb_pvalue = lb$p.value
  )
  readr::write_csv(diag, file.path(TABLE_DIR, "sarima_boxjenkins_diagnostics.csv"))

  saveRDS(fit, file.path(MODEL_DIR, "sarima_boxjenkins_log1p.rds"))
  message("Modèle sauvegardé dans ", file.path(MODEL_DIR, "sarima_boxjenkins_log1p.rds"))
  message("Diagnostics sauvegardés :")
  message(" - ", file.path(FIG_DIR, "sarima_boxjenkins_resid_acf.png"))
  message(" - ", file.path(FIG_DIR, "sarima_boxjenkins_checkresiduals.png"))
  message(" - ", file.path(TABLE_DIR, "sarima_boxjenkins_diagnostics.csv"))
}

if (sys.nframe() == 0) {
  main()
}
