library(testthat)
library(sperrorest)

result <- test_check("sperrorest")
if (identical(Sys.getenv("SPERROREST_TEST_TIMINGS"), "true")) {
  sessions <- as.data.frame(result)
  timing <- stats::aggregate(sessions[c("user", "system", "real")],
    list(file = sessions$file), sum)
  print(timing[order(timing$real, decreasing = TRUE), ], row.names = FALSE)
}
