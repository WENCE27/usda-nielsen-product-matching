suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})
source("R/project.R")
load_project()

check <- function(label, run) {
  force(run)
  cat("PASS ", label, "\n", sep = "")
}

expect_error <- function(expr) {
  result <- tryCatch({ force(expr); NULL }, error = identity)
  stopifnot(inherits(result, "error"))
}

check("GS1 known answers and widths", {
  stopifnot(identical(append_check_digit(c("0001234567890", "400638133393")),
                      c("00012345678905", "4006381333931")),
            identical(normalize_gtin(c("012345678905", "0012345678905", "00012345678905")),
                      rep("00012345678905", 3)),
            identical(normalize_gtin(append_check_digit("1001234567890")), "10012345678902"),
            identical(normalize_gtin(character()), character()),
            all(is.na(normalize_gtin(c(NA, "", "01234X678905", "012345678906", "000012345678905")))),
            all(is.na(append_check_digit(c(NA, "12", "000123456789x")))))
  expect_error(normalize_gtin(12345678905))
})

check("Nielsen identifier formats are explicit", {
  stopifnot(identical(nielsen_gtin(c("001234567890", "012345678905", "01234567890", "012345678905"),
                                 c("body12", "full_gtin", "body12", "unknown")),
                      c("00012345678905", "00012345678905", NA_character_, NA_character_)))
  expect_error(nielsen_gtin(c("123", "456"), "full_gtin"))
})

data <- core_context()
products <- data$products$products
lookup <- data$lookup$lookup
matches <- coverage_matches(products, lookup)
staged <- stage_matches(matches, lookup, data$lookup$conflicts)
summary <- coverage_summary(matches)
chart <- coverage_chart_data(summary)

check("CSV schema, character IDs, dates, sizes, and issue flags", {
  stopifnot(is.character(data$usda$gtin), is.character(data$nielsen$upc),
            inherits(data$usda$modified_date, "Date"), is.double(data$usda$size_g),
            sum(data$usda$invalid_date) == 1L, sum(data$usda$invalid_size) == 1L,
            identical(read_iso_date(c("2024-01-01", "2024-1-1", "2024-02-30", NA)),
                      as.Date(c("2024-01-01", NA, NA, NA))))
  bad <- tempfile(fileext = ".csv")
  writeLines(c("product_id,gtin", "x,0012345678905"), bad)
  expect_error(read_usda(bad))
  unlink(bad)
})

check("USDA latest records, ties, missing dates, missing IDs, and collisions", {
  stopifnot(!anyNA(products$product_id), !anyDuplicated(products$product_id),
            nrow(products) == n_distinct(data$usda$product_id, na.rm = TRUE),
            data$products$exact_duplicates == 1L, data$products$prior_records == 1L,
            all(filter(products, product_id %in% c("U-conflict", "U-missing-date"))$record_conflict),
            all(filter(products, grepl("^U-collision-", product_id))$key_collision),
            is.na(filter(products, product_id == "U-malformed")$gtin14),
            filter(products, product_id == "U001")$modified_date == as.Date("2024-06-01"))
  undated <- slice(filter(data$usda, product_id == "U-missing-date"), 1)
  stopifnot(!prepare_usda(undated)$products$record_conflict)
})

check("Lookup versions, duplicate rows, and many-to-one join contract", {
  stopifnot(!anyNA(lookup$lookup_gtin), !anyDuplicated(lookup$lookup_gtin),
            data$lookup$duplicates == 1L, length(data$lookup$conflicts) == 1L,
            !any(lookup$lookup_gtin %in% data$lookup$conflicts),
            is.na(filter(matches, product_id == "U-version")$nielsen_id),
            identical(matches$product_id, products$product_id),
            identical(filter(staged, product_id == "U-expired-exact")$reason, "identifier_outside_version_dates"))
  expect_error(join_codes(products, bind_rows(lookup, lookup[1, ]), "eligible_key"))
  broken <- mutate(lookup, lookup_gtin = NA_character_)
  expect_error(join_codes(products, broken, "eligible_key"))
})

check("Raw and canonical passes use different keys and preserve the GS1 indicator", {
  normalized_only <- filter(matches, !is.na(nielsen_id), is.na(raw_id))
  stopifnot(nrow(normalized_only) > 0,
            all(normalized_only$gtin != normalized_only$lookup_gtin),
            all(normalized_only$gtin14 == normalized_only$lookup_gtin),
            is.na(filter(matches, product_id == "U-indicator")$nielsen_id))
})

check("Fuzzy blocking, scores, margins, dates, and stable ranking", {
  expected <- c("U-fuzzy" = "accepted", "U-ambiguous" = "ambiguous_scores",
                "U-no-overlap" = "no_time_overlap", "U-version" = "ambiguous_nielsen_gtin")
  stopifnot(identical(staged$reason[match(names(expected), staged$product_id)], unname(expected)),
            filter(staged, product_id == "U-fuzzy")$matched_id == "N-fuzzy",
            filter(staged, product_id == "U-fuzzy")$matched_version == "01",
            identical(staged, stage_matches(matches, lookup[rev(seq_len(nrow(lookup))), ],
                                            data$lookup$conflicts)),
            filter(stage_matches(matches, lookup, data$lookup$conflicts, max_candidates = 1),
                   product_id == "U-fuzzy")$reason == "candidate_limit")
  product <- filter(matches, product_id == "U-fuzzy")
  decoy <- filter(lookup, nielsen_id == "N-fuzzy-decoy")
  stopifnot(fuzzy_candidates(product, decoy, .93, .04, 50)$reason == "below_threshold")
  contested <- bind_rows(matches, mutate(product, product_id = "U-fuzzy-copy"))
  contested <- stage_matches(contested, lookup, data$lookup$conflicts)
  stopifnot(all(filter(contested, product_id %in% c("U-fuzzy", "U-fuzzy-copy"))$reason ==
                  "contested_fuzzy_candidate"))
})

check("No-match groups, empty input, and chart reconciliation", {
  validate_results(products, matches, staged, summary, chart)
  stopifnot(filter(summary, category == "Unspecified")$normalized == 0L,
            nrow(chart) == nrow(summary) * 2L,
            identical(chart$coverage[chart$pass == "Raw USDA GTIN"], summary$raw_pct),
            identical(chart$coverage[chart$pass == "Validated GTIN-14"], summary$normalized_pct))
  empty <- prepare_usda(data$usda[0, ])$products
  empty <- coverage_matches(empty, lookup[0, ])
  stopifnot(nrow(empty) == 0L, is.na(coverage(empty)$raw_pct),
            nrow(coverage_chart_data(coverage_summary(empty))) == 0L)
})

check("Diagnostics reconcile to matches and eligibility", {
  diagnostics <- quality_diagnostics(data$usda, data$nielsen, data$products, data$lookup, matches, staged)
  count <- setNames(diagnostics$count, diagnostics$metric)
  overall <- tail(summary, 1)
  stopifnot(count[["eligible_usda_products"]] == overall$products,
            count[["normalized_matched"]] + count[["normalized_unmatched"]] == overall$products,
            count[["normalized_unmatched"]] == count[["fuzzy_additional"]] + count[["final_unmatched"]],
            count[["raw_matched"]] == overall$raw,
            count[["usda_products_with_colliding_gtin"]] == 2L,
            count[["normalized_date_rejections"]] == 1L,
            identical(supplement_report(summary, diagnostics),
                      supplement_report(summary, quality_diagnostics(data$usda, data$nielsen,
                                        data$products, data$lookup, matches))))
})
