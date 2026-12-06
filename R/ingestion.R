read_schema <- function(path, required) {
  # Read identifiers literally, then type the date and weight fields below.
  types <- readr::cols(.default = readr::col_character())
  data <- readr::read_csv(path, col_types = types, trim_ws = FALSE, na = "",
                          name_repair = "check_unique")
  readr::stop_for_problems(data)
  absent <- setdiff(required, names(data))
  if (length(absent)) {
    stop("Missing columns in ", basename(path), ": ", toString(absent))
  }
  data[required]
}

clean_text <- function(x) dplyr::na_if(trimws(x), "")

read_iso_date <- function(x) {
  date <- suppressWarnings(readr::parse_date(x, format = "%Y-%m-%d"))
  attr(date, "problems") <- NULL
  valid <- !is.na(x) & !is.na(date) & format(date, "%Y-%m-%d") == x
  date[!valid] <- as.Date(NA)
  date
}

read_size <- function(x) {
  size <- suppressWarnings(readr::parse_double(x))
  attr(size, "problems") <- NULL
  replace(size, !is.finite(size) | size <= 0, NA_real_)
}

read_usda <- function(path) {
  fields <- c("product_id", "gtin", "modified_date", "category", "description", "size_g")
  x <- read_schema(path, fields)
  date <- read_iso_date(x$modified_date)
  size <- read_size(x$size_g)
  dplyr::mutate(x, product_id = clean_text(product_id), category = clean_text(category),
                description = clean_text(description),
                invalid_date = !is.na(modified_date) & is.na(date),
                invalid_size = !is.na(size_g) & is.na(size),
                modified_date = date, size_g = size)
}

read_nielsen <- function(path) {
  fields <- c("nielsen_id", "upc", "code_format", "version", "category", "description",
              "size_g", "valid_from", "valid_to")
  x <- read_schema(path, fields)
  start <- read_iso_date(x$valid_from)
  end <- read_iso_date(x$valid_to)
  size <- read_size(x$size_g)
  dplyr::mutate(x, dplyr::across(c(nielsen_id, code_format, version, category, description), clean_text),
                invalid_date = (!is.na(valid_from) & is.na(start)) |
                  (!is.na(valid_to) & is.na(end)) | (!is.na(start) & !is.na(end) & start > end),
                invalid_size = !is.na(size_g) & is.na(size),
                valid_from = start, valid_to = end, size_g = size)
}
