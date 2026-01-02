#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(readr)
  library(ggplot2)
})

INPUT_FILE <- "data/processed/serie_daily_ca.csv"
FIG_DIR <- "reports/figures"
TRAIN_FRACTION <- 0.8  # 80/20 chronological split
LAG_MAX <- 60

main <- function() {
  if (!file.exists(INPUT_FILE)) {
    stop("Input file not found: ", INPUT_FILE)
  }

  dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

  df <- readr::read_csv(INPUT_FILE, show_col_types = FALSE)
  df$date <- as.Date(df$date)
  df <- df[order(df$date), ]

  n <- nrow(df)
  train_end <- floor(n * TRAIN_FRACTION)
  if (train_end <= 1 || train_end >= n) {
    stop("Invalid train/validation split with TRAIN_FRACTION=", TRAIN_FRACTION)
  }

  train <- df[seq_len(train_end), ]
  validation <- df[seq(train_end + 1, n), ]

  message("Projet SC - observations: ", n, " | train: ", nrow(train), " | validation: ", nrow(validation))
  message("Train range: ", min(train$date), " -> ", max(train$date))

  p_series <- ggplot(train, aes(x = date, y = value)) +
    geom_line(color = "#1b4f72", linewidth = 0.5) +
    labs(
      title = "Projet SC - serie training (CA journalier)",
      subtitle = sprintf("Train: %s -> %s (%d points)", min(train$date), max(train$date), nrow(train)),
      x = "Date",
      y = "CA"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(color = "gray30")
    )

  ggsave(
    filename = file.path(FIG_DIR, "train_series.png"),
    plot = p_series,
    width = 10,
    height = 4,
    dpi = 300
  )

  png(file.path(FIG_DIR, "train_acf.png"), width = 1800, height = 900, res = 200)
  stats::acf(train$value, lag.max = LAG_MAX, main = "Projet SC - ACF (train)", xlab = "Lag", ylab = "ACF", na.action = na.pass)
  dev.off()

  png(file.path(FIG_DIR, "train_pacf.png"), width = 1800, height = 900, res = 200)
  stats::pacf(train$value, lag.max = LAG_MAX, main = "Projet SC - PACF (train)", xlab = "Lag", ylab = "PACF", na.action = na.pass)
  dev.off()
}

if (sys.nframe() == 0) {
  main()
}
