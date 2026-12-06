# GS1 weights alternate from the rightmost body digit.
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

nielsen_gtin <- function(code, format) {
  stopifnot(is.character(code), is.character(format), length(code) == length(format))
  code <- trimws(code)
  result <- rep(NA_character_, length(code))
  complete <- format %in% "full_gtin"
  body <- format %in% "body12" & grepl("^[0-9]{12}$", code)
  result[complete] <- normalize_gtin(code[complete])
  result[body] <- append_check_digit(paste0("0", code[body], recycle0 = TRUE))
  result
}
