# https://github.com/WENCE27/usda-nielsen-product-matching
library(dplyr)
library(ggplot2)
source("R/project.R")
load_project()

# Apply GS1 weights from the right to compute a check digit.
append_check_digit <- function(body) {
  stopifnot(is.character(body))
  valid <- grepl("^[0-9]{11,13}$", body)
  result <- rep(NA_character_, length(body))
  result[valid] <- vapply(body[valid], function(code) {
    digits <- rev(utf8ToInt(code) - utf8ToInt("0"))
    weights <- rep(c(3L, 1L), length.out = length(digits))
    paste0(code, (10L - sum(digits * weights) %% 10L) %% 10L)
  }, character(1), USE.NAMES = FALSE)
  result
}

# Left-pad to a common width and verify the original check digit.
normalize_gtin <- function(x) {
  stopifnot(is.character(x))
  x <- trimws(x)
  valid <- grepl("^[0-9]{12,14}$", x)
  result <- rep(NA_character_, length(x))
  key <- paste0(strrep("0", 14L - nchar(x[valid])), x[valid], recycle0 = TRUE)
  expected <- append_check_digit(substr(key, 1L, 13L))
  result[valid] <- ifelse(key == expected, key, NA_character_)
  result
}
# Test a known check digit, leading-zero padding, and a corrupted code.
stopifnot(append_check_digit("0001234567890") == "00012345678905",
          normalize_gtin("012345678905") == "00012345678905",
          is.na(normalize_gtin("012345678906")))
# Rank dated records ahead of undated ones and keep ties for review.
rank_usda_records <- function(records) {
  records |> filter(!is.na(product_id)) |> distinct() |>
    mutate(date_rank = coalesce(as.numeric(modified_date), -Inf)) |>
    group_by(product_id) |>
    mutate(is_latest = date_rank == max(c(-Inf, date_rank)))
}

usda <- read_usda("data/usda_demo.csv")
nielsen <- read_nielsen("data/nielsen_demo.csv")
products <- prepare_usda(usda) # Uses the ranking above and flags ties.
lookup <- prepare_lookup(nielsen) # Withholds conflicting GTIN keys.
# A unique lookup and a left join preserve the eligible products.
join_codes <- function(products, lookup, column) {
  stopifnot(!anyNA(lookup$lookup_gtin), !anyDuplicated(lookup$lookup_gtin))
  joined <- left_join(products, lookup, by = setNames("lookup_gtin", column),
                      relationship = "many-to-one", na_matches = "never", keep = TRUE,
                      suffix = c("", "_nielsen"))
  stopifnot(identical(joined$product_id, products$product_id),
            !anyDuplicated(joined$product_id))
  joined
}

# Compare raw USDA strings with validated keys under the same date rules.
coverage_matches <- function(products, lookup) {
  products <- mutate(products, raw_key = if_else(!is.na(eligible_key), gtin, NA))
  raw <- join_codes(products, lookup, "raw_key") |> apply_date_guard()
  normalized <- join_codes(products, lookup, "eligible_key") |> apply_date_guard()
  mutate(normalized, raw_id = raw$nielsen_id)
}
# Keep every eligible product in the denominator, including unmatched rows.
coverage <- function(rows) {
  n <- nrow(rows)
  raw <- sum(!is.na(rows$raw_id))
  normalized <- sum(!is.na(rows$nielsen_id))
  tibble(products = n, raw = raw, normalized = normalized,
         raw_pct = if (n) 100 * raw / n else NA_real_,
         normalized_pct = if (n) 100 * normalized / n else NA_real_,
         gain_pp = normalized_pct - raw_pct)
}
# Group bars by category to compare the two passes side by side.
plot_coverage <- function(chart_data) {
  ggplot(chart_data, aes(category, coverage, fill = pass)) +
    geom_col(position = "dodge", width = .72) +
    scale_fill_manual(values = c("#667D8A", "#126B66")) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                       labels = function(x) paste0(x, "%"), expand = expansion()) +
    labs(x = NULL, y = NULL, fill = NULL, caption = "Synthetic demonstration data") +
    theme_minimal(10) + theme(legend.position = "top", legend.key.size = unit(10, "pt"),
      panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())
}

matches <- coverage_matches(products$products, lookup$lookup)
summary <- coverage_summary(matches)
# Report missing keys, conflicts, and date rejections alongside coverage.
qc <- quality_diagnostics(usda, nielsen, products, lookup, matches)
cat(supplement_report(summary, qc), sep = "\n")
chart_data <- coverage_chart_data(summary)
chart <- plot_coverage(chart_data)

if (sys.nframe() == 0L) {
  dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
  ggsave("outputs/figures/supplement_coverage.png", chart,
         width = 7, height = 3.3, dpi = 160, bg = "white")
}
