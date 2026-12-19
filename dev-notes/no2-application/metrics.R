# Held-out scoring for the historical annual-average NO2 threshold.
threshold <- 40
qrf_metrics <- list(rmse = "rmse",
  median_pinball = list(metric = "pinball", probability = .5),
  central80_coverage = list(metric = "interval_coverage", probability = .8),
  exceedance_brier = list(version = "no2-exceedance-v1", availability = "returned",
    args = list(threshold = threshold),
    eligible = function(data, args) {
      p <- data$auxiliary$p_exceed
      if (is.null(p)) {
        return(rep(FALSE, nrow(data$tasks)))
      }
      is.finite(data$tasks$observed) & is.finite(p) & p >= 0 & p <= 1
    },
    evaluate = function(data, mass, args) {
      outcome <- data$tasks$observed > args$threshold
      list(estimate = sum(mass * (data$auxiliary$p_exceed - outcome)^2) / sum(mass),
        status = "ok")
    }))
