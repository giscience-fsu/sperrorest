# Optional comparison against a complete sequential execution on the same RNG manifest.
source("dev-notes/no2-application/02-extension.R")
start <- proc.time()[["elapsed"]]
sequential <- run_validation(design, list(qrf = qrf), seed = seed)
elapsed <- proc.time()[["elapsed"]] - start
stopifnot(identical(latest$id, sequential$id), identical(latest$predictions, sequential$predictions))
print(c(elapsed_s = elapsed, collection_bytes = length(serialize(sequential$predictions, NULL))))
print(c(sequential$scheduling[c("preparation_s", "execution_s", "collection_s", "assembly_s")]))
saveRDS(list(elapsed_s = elapsed, scheduling = sequential$scheduling,
  collection_bytes = length(serialize(sequential$predictions, NULL))),
  file.path(out, "qrf-sequential-timings.rds"))
