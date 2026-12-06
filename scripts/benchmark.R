suppressPackageStartupMessages(library(dplyr))
source("R/project.R")
load_project()
set.seed(929)

measure <- function(run, calls, repeats = 5L) {
  run() # Warm up the code before timing.
  samples <- replicate(repeats, system.time(for (i in seq_len(calls)) run())["elapsed"])
  round(1000 * median(samples) / calls, 2)
}

bench_join <- function(n) {
  key <- sprintf("%014d", seq_len(n))
  lookup_rows <- seq_len((n * 3L) %/% 4L)
  lookup <- tibble(lookup_gtin = key[lookup_rows], nielsen_id = lookup_rows)
  products <- tibble(product_id = seq_len(n), eligible_key = sample(key))
  base_lookup <- function() lookup$nielsen_id[match(products$eligible_key, lookup$lookup_gtin)]
  guarded_join <- function() join_codes(products, lookup, "eligible_key")$nielsen_id
  stopifnot(identical(base_lookup(), guarded_join()), sum(!is.na(base_lookup())) == nrow(lookup))
  calls <- if (n < 100000L) 100L else 10L
  tibble(products = n, lookup_keys = nrow(lookup), repeats = 5L, calls_per_repeat = calls,
         base_match_ms = measure(base_lookup, calls), guarded_dplyr_join_ms = measure(guarded_join, calls))
}

dir.create("outputs", showWarnings = FALSE)
result <- bind_rows(lapply(c(5000L, 50000L, 250000L), bench_join))
readr::write_csv(result, "outputs/benchmark.csv")
print(result)
