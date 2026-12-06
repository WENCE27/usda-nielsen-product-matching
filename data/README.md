# Synthetic fixtures

These synthetic fixtures stand in for the USDA Branded Food and Nielsen RMS product records in my Boston College research workflow. `Rscript scripts/generate_demo_data.R` generates both CSVs locally with seed `2701`. Brand and description strings are illustrative, and the inputs contain no source product records or sales values. The fixtures preserve the matching problems the workflow is designed to handle, including repeated records, version conflicts, leading zeros and meaningful packaging indicators. They also exercise malformed or missing values, date rules and ambiguous fallback candidates. IDs and versions remain strings.

## `usda_demo.csv`

| Column | Meaning |
| --- | --- |
| `product_id` | Stable synthetic product identity, which can repeat across revisions. Missing IDs are excluded from the product population and counted in diagnostics. |
| `gtin` | Original USDA-style complete GTIN string. Valid complete widths are 12, 13 or 14 digits. |
| `modified_date` | ISO `YYYY-MM-DD` record date. Invalid entries are flagged and treated as unknown. |
| `category` | Shared demo category. Unavailable or unresolved values are reported as `Unspecified`. |
| `description` | Synthetic description used for fuzzy matching. |
| `size_g` | Positive package weight in grams. Nonpositive, nonnumeric and nonfinite weights are invalid. |

## `nielsen_demo.csv`

| Column | Meaning |
| --- | --- |
| `nielsen_id` | Synthetic lookup product ID. A missing identity prevents lookup use. |
| `upc` | Original source string interpreted using `code_format`. |
| `code_format` | `body12` for the demo's 12-digit body without check digit, or `full_gtin` for a complete 12-, 13- or 14-digit code. |
| `version` | Optional version string. Conflicting rows using the same canonical key, including differing versions, are withheld from the unique lookup. |
| `category`, `description`, `size_g` | Comparable category, description and positive gram weight used in the fuzzy stage. |
| `valid_from`, `valid_to` | Inclusive version bounds as ISO dates. The fuzzy stage requires both bounds. |

`outputs/product_match_status.csv` carries the product's final method, linked lookup ID and version, evidence and rejection reason. `outputs/coverage_summary.csv` compares the two identifier passes on equal denominators. Neither fixture is designed to reproduce any research or résumé percentage.
