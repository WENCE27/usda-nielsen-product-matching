library(grid)

# Copy complete functions into the excerpt so the displayed code is executed.
function_source <- function(path, name) {
  lines <- readLines(path, warn = FALSE)
  start <- grep(paste0("^", name, " <- function"), lines)
  stopifnot(length(start) == 1L)
  finish <- min(which(lines == "}" & seq_along(lines) > start))
  lines[start:finish]
}

page1 <- c(
  '# https://github.com/WENCE27/usda-nielsen-product-matching',
  'library(dplyr)', 'library(ggplot2)',
  'source("R/project.R")', 'load_project()', '',
  '# Apply GS1 weights from the right to compute a check digit.',
  function_source("R/gtin.R", "append_check_digit"), '',
  '# Left-pad to a common width and verify the original check digit.',
  function_source("R/gtin.R", "normalize_gtin"),
  '# Test a known check digit, leading-zero padding, and a corrupted code.',
  'stopifnot(append_check_digit("0001234567890") == "00012345678905",',
  '          normalize_gtin("012345678905") == "00012345678905",',
  '          is.na(normalize_gtin("012345678906")))',
  '# Rank dated records ahead of undated ones and keep ties for review.',
  function_source("R/matching.R", "rank_usda_records"), '',
  'usda <- read_usda("data/usda_demo.csv")',
  'nielsen <- read_nielsen("data/nielsen_demo.csv")',
  'products <- prepare_usda(usda) # Uses the ranking above and flags ties.',
  'lookup <- prepare_lookup(nielsen) # Withholds conflicting GTIN keys.',
  '# A unique lookup and a left join preserve the eligible products.',
  function_source("R/matching.R", "join_codes")
)

page2 <- c(
  '# Compare raw USDA strings with validated keys under the same date rules.',
  function_source("R/matching.R", "coverage_matches"),
  '# Keep every eligible product in the denominator, including unmatched rows.',
  function_source("R/coverage.R", "coverage"),
  '# Group bars by category to compare the two passes side by side.',
  function_source("R/coverage.R", "plot_coverage"), '',
  'matches <- coverage_matches(products$products, lookup$lookup)',
  'summary <- coverage_summary(matches)',
  '# Report missing keys, conflicts, and date rejections alongside coverage.',
  'qc <- quality_diagnostics(usda, nielsen, products, lookup, matches)',
  'cat(supplement_report(summary, qc), sep = "\\n")',
  'chart_data <- coverage_chart_data(summary)',
  'chart <- plot_coverage(chart_data)'
)

# The command-line entry point exports the same chart the PDF builder draws.
export_chart <- c(
  '', 'if (sys.nframe() == 0L) {',
  '  dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)',
  '  ggsave("outputs/figures/supplement_coverage.png", chart,',
  '         width = 7, height = 3.3, dpi = 160, bg = "white")',
  '}'
)
writeLines(c(page1, "", page2, export_chart), "supplement/supplement.R", useBytes = TRUE)
output <- capture.output(source("supplement/supplement.R"))
check_output <- function(value, file) {
  path <- file.path("outputs", file)
  if (!file.exists(path)) stop("Run Rscript run_pipeline.R before building the PDF.")
  saved <- readr::read_csv(path, show_col_types = FALSE)
  value <- mutate(value, across(where(is.factor), as.character))
  if (file == "quality_diagnostics.csv") saved <- filter(saved, metric %in% value$metric)
  stopifnot(isTRUE(all.equal(as.data.frame(value), as.data.frame(saved), check.attributes = FALSE)))
}
check_output(summary, "coverage_summary.csv")
check_output(qc, "quality_diagnostics.csv")
check_output(chart_data, "coverage_chart_data.csv")

ink <- "#17242B"
muted <- "#42555D"
accent <- "#126B66"
code_font <- if (.Platform$OS.type == "windows") "Consolas" else "monospace"
label <- function(text, x, y, size = 11, face = "plain", color = ink, family = "sans") {
  grid.text(text, unit(x, "pt"), unit(y, "pt"), just = c("left", "centre"),
            gp = gpar(fontfamily = family, fontsize = size, fontface = face, col = color))
}

rule <- function(y) {
  grid.lines(unit(c(47, 567), "pt"), unit(c(y, y), "pt"), gp = gpar(col = "#C9D5D8", lwd = .55))
}

header <- function(title, detail, title_size = 23) {
  label("UChicago MS in Applied Data Science | Programming Supplement", 47, 754, 10, "bold", accent)
  label(title, 47, 719, title_size, "bold")
  label(detail[1], 47, 691, 10.3, color = muted)
  label(detail[2], 47, 676, 10.3, color = muted)
  rule(661)
}

footer <- function(page) {
  rule(48)
  label("Chi Long (Charles) Wen  |  Synthetic demonstration data", 47, 31, 9, color = muted)
  label(paste(page, "/ 2"), 540, 31, 9, color = muted)
}

code_panel <- function(code, top, spacing, size) {
  height <- 22 + spacing * (length(code) - 1)
  stopifnot(top - height > 53)
  grid.roundrect(x = unit(47, "pt"), y = unit(top - height, "pt"), just = c("left", "bottom"),
                 width = unit(520, "pt"), height = unit(height, "pt"), r = unit(5, "pt"),
                 gp = gpar(fill = "#F2F6F6", col = NA))
  for (i in seq_along(code)) {
    color <- if (startsWith(code[i], "#")) accent else ink
    if (nchar(code[i]) * size * .56 >= 495) stop("Code line is too wide: ", code[i])
    label(code[i], 58, top - 11 - (i - 1) * spacing, size, color = color, family = code_font)
  }
  invisible(top - height)
}

if (!capabilities("cairo")) stop("The PDF build needs an R installation with Cairo graphics support.")
cairo_pdf("supplement/UChicago_MSADS_Programming_Supplement.pdf", width = 8.5, height = 11)
grid.newpage()
header("Product Matching and Data Quality Validation in R",
       c("This excerpt adapts a USDA-Nielsen research workflow to synthetic product records.",
         "CSV readers keep identifiers as text and parse dates and weights. Run from the project root."),
       title_size = 20.5)
code_panel(page1, 648, 10.25, 9.7)
footer(1)

grid.newpage()
header("Joining records and measuring coverage",
       c("Both passes use the same validated Nielsen GTIN-14 lookup and apply its version-date rules.",
         "Coverage measures the share of eligible USDA products linked under each rule."))
end_code <- code_panel(page2, 648, 9.9, 9.5)
label("R output and quality checks", 47, end_code - 14, 10, "bold", accent)
for (i in seq_along(output)) {
  label(output[i], 58, end_code - 19 - 12 * i, 9.7, family = code_font)
}
divider <- end_code - 29 - 12 * length(output)
rule(divider)
label("Share of eligible USDA products matched", 47, divider - 15, 11.3, "bold")
chart_height <- divider - 91
stopifnot(chart_height >= 105)
pushViewport(viewport(x = unit(49, "pt"), y = unit(65, "pt"), just = c("left", "bottom"),
                      width = unit(515, "pt"), height = unit(chart_height, "pt")))
grid.draw(ggplotGrob(chart))
popViewport()
footer(2)
invisible(dev.off())
