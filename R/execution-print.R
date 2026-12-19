# Printing helpers for validation runs and assessments. Keep the console
# preview short while retaining all returned rows in the result.

# Present the selected scientific estimates alongside their expected mass and
# status rather than printing raw prediction records.
print_performance_rows <- function(estimates, ...) {
  if (!is.null(estimates)) {
    columns <- c("model", "solution", "metric", "aggregation", "estimate", "status",
                 "expected_mass", "retained_mass", "retained_fraction")
    print_summary_rows(estimates[intersect(columns, names(estimates))], ...)
  }
}

# Limit displayed rows to a compact preview while indicating when further rows
# remain inspectable.
print_summary_rows <- function(rows, ...) {
  if (!is.null(rows) && nrow(rows)) {
    print(utils::head(rows, 12L), row.names = FALSE, ...)
    if (nrow(rows) > 12L) {
      cat(nrow(rows) - 12L, "more rows in the result.\n")
    }
  }
}
