description_key <- function(x) {
  trimws(gsub("[^a-z0-9]+", " ", tolower(x)))
}

fuzzy_candidates <- function(product, block, threshold, margin, max_candidates) {
  result <- tibble(fuzzy_id = NA_character_, fuzzy_version = NA_character_,
                   fuzzy_key = NA_character_, score = NA_real_, score_margin = NA_real_,
                   candidates = 0L, reason = "no_compatible_block")
  if (is.null(block) || nrow(block) == 0L) return(result)
  result$reason <- "no_time_overlap"
  block <- filter(block, valid_from <= product$modified_date, valid_to >= product$modified_date)
  result$candidates <- nrow(block)
  if (!result$candidates) return(result)
  if (result$candidates > max_candidates) {
    result$reason <- "candidate_limit"
    return(result)
  }
  scores <- stringdist::stringsim(description_key(product$description),
                                  description_key(block$description), method = "jw", p = .1)
  ranking <- order(-scores, block$lookup_gtin)
  best <- ranking[1L]
  result$score <- scores[best]
  if (length(ranking) > 1L) result$score_margin <- scores[best] - scores[ranking[2L]]
  if (result$score < threshold) {
    result$reason <- "below_threshold"
  } else if (!is.na(result$score_margin) && result$score_margin < margin) {
    result$reason <- "ambiguous_scores"
  } else {
    result$fuzzy_id <- block$nielsen_id[best]
    result$fuzzy_version <- block$version[best]
    result$fuzzy_key <- block$lookup_gtin[best]
    result$reason <- "accepted"
  }
  result
}

stage_matches <- function(matches, lookup, conflicts, threshold = .93, margin = .04,
                          max_candidates = 50L) {
  stopifnot(threshold >= 0, threshold <= 1, margin > 0, margin <= 1, max_candidates >= 1)
  staged <- matches |>
    transmute(product_id, category, raw_gtin = gtin, canonical_gtin = gtin14,
              method = case_when(!is.na(raw_id) ~ "exact", !is.na(nielsen_id) ~ "canonical",
                                 TRUE ~ "unmatched"),
              matched_id = nielsen_id, matched_version = if_else(is.na(nielsen_id), NA_character_, version),
              matched_gtin = if_else(is.na(nielsen_id), NA_character_, lookup_gtin),
              score = NA_real_, score_margin = NA_real_, candidates = 0L,
              reason = case_when(!is.na(nielsen_id) ~ "accepted",
                                 record_conflict ~ "ambiguous_usda_record",
                                 key_collision ~ "ambiguous_usda_gtin",
                                 gtin14 %in% conflicts ~ "ambiguous_nielsen_gtin",
                                 date_rejected ~ "identifier_outside_version_dates",
                                 is.na(gtin14) ~ "invalid_or_missing_gtin",
                                 is.na(modified_date) | is.na(description) | is.na(size_g) |
                                   category == "Unspecified" ~ "missing_fuzzy_fields",
                                 description_key(description) == "" ~ "missing_fuzzy_fields",
                                 TRUE ~ "try_fuzzy"))
  pending <- which(staged$reason == "try_fuzzy")
  if (!length(pending)) return(staged)
  # The fixture uses harmonized gram weights and category names on both sides.
  available <- lookup |>
    filter(!is.na(category), !is.na(size_g), !is.na(description), description_key(description) != "",
           !invalid_date, !is.na(valid_from), !is.na(valid_to),
           !lookup_gtin %in% staged$matched_gtin)
  block_key <- function(rows) paste(rows$category, rows$size_g, sep = "\t")
  blocks <- split(available, block_key(available))
  wanted <- block_key(matches[pending, ])
  guesses <- bind_rows(lapply(seq_along(pending), function(i) {
    fuzzy_candidates(matches[pending[i], ], blocks[[wanted[i]]], threshold, margin, max_candidates)
  }))
  # If several products select the same version key, quarantine all of them.
  claimed <- guesses$fuzzy_key[!is.na(guesses$fuzzy_key)]
  contested <- guesses$fuzzy_key %in% claimed[duplicated(claimed)]
  guesses[contested, c("fuzzy_id", "fuzzy_version", "fuzzy_key")] <- NA_character_
  guesses$reason[contested] <- "contested_fuzzy_candidate"
  staged[pending, c("matched_id", "matched_version", "matched_gtin", "score",
                    "score_margin", "candidates", "reason")] <- guesses
  staged$method[pending[!is.na(guesses$fuzzy_id)]] <- "fuzzy"
  staged
}
