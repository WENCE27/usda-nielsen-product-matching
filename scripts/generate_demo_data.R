source("R/gtin.R")
set.seed(2701)
digits <- function(i) append_check_digit(sprintf("000%010.0f", 7310021000 + i))
usda_rows <- function(id, code, category, description, size, date = "2024-06-01") {
  data.frame(product_id = id, gtin = code, modified_date = date, category = category,
             description = description, size_g = as.character(size))
}
nielsen_rows <- function(id, code, category, description, size, format = "full_gtin",
                         version = NA_character_, start = "2024-01-01", end = "2024-12-31") {
  data.frame(nielsen_id = id, upc = code, code_format = format, version = version,
             category = category, description = description, size_g = as.character(size),
             valid_from = start, valid_to = end)
}

categories <- rep(c("Beverages", "Dairy", "Frozen", "Snacks"), c(17, 19, 22, 26))
i <- seq_along(categories)
items <- c("apple soda", "plain yogurt", "vegetable stew", "sesame crackers")
descriptions <- paste(c("Clover", "Mason", "Harvest", "Orchard")[1 + (i %% 4)],
                      items[match(categories, unique(categories))], sprintf("lot %02d", i))
size <- sample(c(160, 220, 310, 405), length(i), replace = TRUE)
canonical <- digits(i)
usda_width <- sample(12:14, length(i), replace = TRUE)
usda <- usda_rows(sprintf("U%03d", i), substr(canonical, 15L - usda_width, 14L),
                  categories, descriptions, size)
found <- which(runif(length(i)) < .82)
format <- sample(c("full_gtin", "body12"), length(found), replace = TRUE)
ncode <- ifelse(format == "body12", substr(canonical[found], 2L, 13L), canonical[found])
nielsen <- nielsen_rows(sprintf("N%03d", found), ncode, categories[found],
                        descriptions[found], size[found], format)

extra_usda <- rbind(
  usda_rows("U-conflict", digits(101), "Dairy", "Stone plain kefir", 480),
  usda_rows("U-conflict", digits(102), "Dairy", "Stone unsweetened kefir", 480),
  usda_rows("U-collision-A", digits(103), "Frozen", "Cedar red beans", 500),
  usda_rows("U-collision-B", substr(digits(103), 3, 14), "Frozen", "Cedar white beans", 500),
  usda_rows("U-version", digits(104), "Snacks", "Tide olive chips", 170),
  usda_rows("U-missing", NA_character_, NA_character_, "Mint seltzer", 250),
  usda_rows("U-invalid", paste0(substr(digits(105), 1, 13), (as.integer(substr(digits(105), 14, 14)) + 1L) %% 10L),
            "Dairy", "Sunrise cream", "large", "2024-02-30"),
  usda_rows(NA_character_, digits(106), "Snacks", "Garden chips", 170),
  usda_rows("U-fuzzy", digits(107), "Snacks", "Cedar rosemary sea salt crisps", 195),
  usda_rows("U-ambiguous", digits(108), "Snacks", "Orchard honey oat bar", 196),
  usda_rows("U-no-overlap", digits(109), "Snacks", "River sesame pretzels", 197),
  usda_rows("U-expired-exact", digits(110), "Beverages", "Pear fizz", 198),
  usda_rows("U-indicator", append_check_digit(paste0("1", substr(digits(111), 2, 13))),
            "Frozen", "Bulk case of basil pasta", 910),
  usda_rows("U-missing-date", digits(112), "Beverages", "Date-less lemonade", 250, NA_character_),
  usda_rows("U-missing-date", digits(113), "Beverages", "Date-less limeade", 250, NA_character_),
  usda_rows("U-malformed", "000 123X567905", "Beverages", "Bottled tea", 310),
  usda_rows(usda$product_id[1], digits(114), categories[1], descriptions[1], size[1], "2023-12-01"),
  usda[2, ]
)
extra_nielsen <- rbind(
  nielsen_rows("N-conflict-A", digits(101), "Dairy", "Stone plain kefir", 480),
  nielsen_rows("N-collision", digits(103), "Frozen", "Cedar red beans", 500),
  nielsen_rows("N-version", digits(104), "Snacks", "Tide olive chips", 170, version = "01", end = "2024-06-30"),
  nielsen_rows("N-version", digits(104), "Snacks", "Tide garlic chips", 170, version = "02", start = "2024-07-01"),
  nielsen_rows("N-fuzzy", digits(201), "Snacks", "Cedar rosemary sea-salt crisp", 195, version = "01"),
  nielsen_rows("N-fuzzy-decoy", digits(202), "Snacks", "Chocolate raisin clusters", 195),
  nielsen_rows("N-tie-1", digits(203), "Snacks", "Orchard honey oat bar", 196),
  nielsen_rows("N-tie-2", digits(204), "Snacks", "Orchard honey oat bar", 196),
  nielsen_rows("N-no-overlap", digits(205), "Snacks", "River sesame pretzels", 197, end = "2024-03-31"),
  nielsen_rows("N-expired", digits(110), "Beverages", "Pear fizz", 198, end = "2024-03-31"),
  nielsen_rows("N-indicator", digits(111), "Frozen", "Single basil pasta", 910),
  nielsen_rows("N-invalid", "01234X678905", "Snacks", "Caramel corn", -2, start = "2024-15-01"),
  nielsen_rows("N-missing", NA_character_, "Snacks", "Berry chips", 170),
  nielsen_rows(NA_character_, digits(206), "Snacks", "Fennel crackers", 170),
  nielsen[1, ]
)
usda <- rbind(usda, extra_usda)
nielsen <- rbind(nielsen, extra_nielsen)
readr::write_csv(usda[sample.int(nrow(usda)), ], "data/usda_demo.csv", na = "")
readr::write_csv(nielsen[sample.int(nrow(nielsen)), ], "data/nielsen_demo.csv", na = "")
