coverage <- function(rows) {
  n <- nrow(rows)
  raw <- sum(!is.na(rows$raw_id))
  normalized <- sum(!is.na(rows$nielsen_id))
  tibble(products = n, raw = raw, normalized = normalized,
         raw_pct = if (n) 100 * raw / n else NA_real_,
         normalized_pct = if (n) 100 * normalized / n else NA_real_,
         gain_pp = normalized_pct - raw_pct)
}

coverage_summary <- function(matches) {
  groups <- split(matches, matches$category, drop = TRUE)
  grouped <- bind_rows(lapply(groups, coverage), .id = "category")
  bind_rows(grouped, mutate(coverage(matches), category = "Overall (all products)")) |>
    select(category, everything())
}

coverage_chart_data <- function(summary) {
  bind_rows(transmute(summary, category, pass = "Raw USDA GTIN", coverage = raw_pct),
            transmute(summary, category, pass = "Validated GTIN-14", coverage = normalized_pct)) |>
    filter(!is.na(coverage)) |>
    mutate(category = factor(sub("Overall (all products)", "Overall", category, fixed = TRUE),
                             levels = unique(sub("Overall (all products)", "Overall", summary$category,
                                                 fixed = TRUE))),
           pass = factor(pass, levels = c("Raw USDA GTIN", "Validated GTIN-14")))
}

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

quality_diagnostics <- function(usda, nielsen, products, lookup, matches, staged = NULL) {
  core <- tibble(metric = c("usda_input_records", "usda_records_missing_product_id",
                    "usda_exact_duplicate_records_removed", "usda_superseded_records",
                    "usda_input_records_invalid_date", "usda_input_records_invalid_size",
                    "eligible_usda_products", "eligible_unspecified_category", "usda_tied_record_conflicts",
                    "eligible_missing_gtin", "eligible_malformed_or_invalid_gtin", "usda_colliding_gtin_keys",
                    "usda_products_with_colliding_gtin", "normalized_date_rejections",
                    "nielsen_input_records", "nielsen_missing_product_id", "nielsen_invalid_or_missing_code",
                    "nielsen_malformed_or_invalid_code", "nielsen_input_records_invalid_date",
                    "nielsen_input_records_invalid_size", "nielsen_duplicate_lookup_observations",
                    "nielsen_conflicting_lookup_keys", "raw_matched", "normalized_matched",
                    "normalized_unmatched"),
         count = c(nrow(usda), sum(is.na(usda$product_id)), products$exact_duplicates, products$prior_records,
                   sum(usda$invalid_date), sum(usda$invalid_size), nrow(matches),
                   sum(matches$category == "Unspecified"), sum(matches$record_conflict),
                   sum(!matches$record_conflict & is.na(clean_text(matches$gtin))),
                   sum(!matches$record_conflict & !is.na(clean_text(matches$gtin)) & is.na(matches$gtin14)),
                   length(products$collisions), sum(matches$key_collision), sum(matches$date_rejected),
                   nrow(nielsen), sum(is.na(nielsen$nielsen_id)),
                   lookup$invalid_code, lookup$malformed_code, sum(nielsen$invalid_date),
                   sum(nielsen$invalid_size), lookup$duplicates, length(lookup$conflicts),
                   sum(!is.na(matches$raw_id)), sum(!is.na(matches$nielsen_id)), sum(is.na(matches$nielsen_id))))
  if (is.null(staged)) return(core)
  bind_rows(core, tibble(metric = c("fuzzy_additional", "final_unmatched"),
                        count = c(sum(staged$method == "fuzzy"), sum(staged$method == "unmatched"))))
}

supplement_report <- function(summary, qc) {
  count <- setNames(qc$count, qc$metric)
  overall <- tail(summary, 1)
  c(with(overall, sprintf("Raw %d/%d (%.1f%%) | Validated %d/%d (%.1f%%) | %+.1f pp",
                          raw, products, raw_pct, normalized, products, normalized_pct, gain_pp)),
    sprintf("USDA %d rows | Nielsen %d rows | %d eligible USDA products",
            count[["usda_input_records"]], count[["nielsen_input_records"]], overall$products),
    sprintf("USDA products: %d missing/invalid GTINs, %d tied, %d sharing a key",
            count[["eligible_missing_gtin"]] + count[["eligible_malformed_or_invalid_gtin"]],
            count[["usda_tied_record_conflicts"]], count[["usda_products_with_colliding_gtin"]]),
    sprintf("Validated pass: %d unmatched, %d rejected by date | Conflicting lookup keys: %d",
            count[["normalized_unmatched"]], count[["normalized_date_rejections"]],
            count[["nielsen_conflicting_lookup_keys"]]))
}
