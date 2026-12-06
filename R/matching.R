keep_consensus <- function(x) {
  if (dplyr::n_distinct(x) == 1L) x[1] else x[NA_integer_]
}

rank_usda_records <- function(records) {
  records |> filter(!is.na(product_id)) |> distinct() |>
    mutate(date_rank = coalesce(as.numeric(modified_date), -Inf)) |>
    group_by(product_id) |>
    mutate(is_latest = date_rank == max(c(-Inf, date_rank)))
}

prepare_usda <- function(records) {
  ranked <- rank_usda_records(records)
  products <- ranked |> filter(is_latest) |>
    summarise(record_conflict = n() > 1L,
              across(c(gtin, modified_date, category, description, size_g), keep_consensus),
              .groups = "drop") |>
    mutate(gtin14 = normalize_gtin(gtin), category = coalesce(category, "Unspecified"))
  collisions <- products |>
    filter(!record_conflict, !is.na(gtin14)) |>
    count(gtin14) |>
    filter(n > 1L)
  products <- products |>
    mutate(key_collision = gtin14 %in% collisions$gtin14,
           eligible_key = if_else(record_conflict | key_collision, NA_character_, gtin14))
  list(products = products, exact_duplicates = sum(!is.na(records$product_id)) - nrow(ranked),
       prior_records = sum(!ranked$is_latest), collisions = collisions$gtin14)
}

prepare_lookup <- function(records) {
  candidates <- records |>
    mutate(lookup_gtin = nielsen_gtin(upc, code_format))
  all_keys <- candidates |> filter(!is.na(lookup_gtin), !is.na(nielsen_id)) |>
    select(-upc, -code_format)
  unique_keys <- distinct(all_keys)
  conflicts <- unique_keys |> count(lookup_gtin) |> filter(n > 1L) |> pull(lookup_gtin)
  lookup <- unique_keys |> filter(!lookup_gtin %in% conflicts)
  stopifnot(!anyNA(lookup$lookup_gtin), !anyDuplicated(lookup$lookup_gtin))
  list(lookup = lookup, conflicts = conflicts, duplicates = nrow(all_keys) - nrow(unique_keys),
       invalid_code = sum(is.na(candidates$lookup_gtin)),
       malformed_code = sum(!is.na(clean_text(candidates$upc)) & is.na(candidates$lookup_gtin)))
}

join_codes <- function(products, lookup, column) {
  stopifnot(!anyNA(lookup$lookup_gtin), !anyDuplicated(lookup$lookup_gtin))
  joined <- left_join(products, lookup, by = setNames("lookup_gtin", column),
                      relationship = "many-to-one", na_matches = "never", keep = TRUE,
                      suffix = c("", "_nielsen"))
  stopifnot(identical(joined$product_id, products$product_id),
            !anyDuplicated(joined$product_id))
  joined
}

apply_date_guard <- function(rows) {
  rows |> mutate(
    date_rejected = !is.na(nielsen_id) & (coalesce(invalid_date, FALSE) |
      coalesce(modified_date < valid_from, FALSE) | coalesce(modified_date > valid_to, FALSE)),
    nielsen_id = if_else(date_rejected, NA_character_, nielsen_id))
}

coverage_matches <- function(products, lookup) {
  products <- mutate(products, raw_key = if_else(!is.na(eligible_key), gtin, NA))
  raw <- join_codes(products, lookup, "raw_key") |> apply_date_guard()
  normalized <- join_codes(products, lookup, "eligible_key") |> apply_date_guard()
  mutate(normalized, raw_id = raw$nielsen_id)
}
