# Hand-calculated examples shared by legacy and future weighted metric tests.
performance_reference <- function() {
  list(
    regression = data.frame(
      obs = c(1, 2, 5, 6), pred = 1:4, mass = c(1, 1, 3, 3),
      fold = factor(c("A", "B", "B", "B"))
    ),
    # The second level is the event, even when it sorts first alphabetically.
    binary = data.frame(
      obs = factor(c("well", "well", "case", "case"), levels = c("well", "case")),
      score = c(0.2, 0.5, 0.5, 0.9), mass = c(1, 3, 2, 1)
    ),
    # Squared errors 0, 0, 4, 4. Weighted sum 24 over mass 8.
    mse = 2, weighted_mse = 3,
    # Positive-negative pair credits: (1, 1/2), (1, 1).
    # Weighted credit: 2 * (1 + 3/2) + 1 * (1 + 3) = 9 over 12.
    auc = 7 / 8, weighted_auc = 3 / 4
  )
}

finite_summary_mean <- function(summary_table, metric) {
  expect_true(metric %in% rownames(summary_table), info = metric)
  value <- summary_table[metric, "mean"]
  expect_true(length(value) == 1L && is.finite(value), info = metric)
  value
}
