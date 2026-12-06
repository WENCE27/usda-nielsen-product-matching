load_project <- function(include_gtin = TRUE) {
  files <- c("ingestion", "matching", "coverage", "fuzzy")
  if (include_gtin) files <- c("gtin", files)
  for (file in files) sys.source(file.path("R", paste0(file, ".R")), envir = globalenv())
}

core_context <- function() {
  usda <- read_usda("data/usda_demo.csv")
  nielsen <- read_nielsen("data/nielsen_demo.csv")
  list(usda = usda, nielsen = nielsen, products = prepare_usda(usda), lookup = prepare_lookup(nielsen))
}

validate_results <- function(products, matches, staged, summary, chart) {
  overall <- tail(summary, 1)
  stopifnot(identical(products$product_id, matches$product_id),
            identical(matches$product_id, staged$product_id),
            nrow(matches) == overall$products,
            all(colSums(head(summary[c("products", "raw", "normalized")], -1)) ==
                  as.numeric(overall[1, c("products", "raw", "normalized")])),
            all(is.na(matches$raw_id) |
                  (!is.na(matches$nielsen_id) & matches$raw_id == matches$nielsen_id)),
            all(is.na(staged$matched_id) == (staged$method == "unmatched")),
            sum(staged$method %in% c("exact", "canonical")) == overall$normalized,
            identical(chart, coverage_chart_data(summary)))
}

write_plot <- function(chart, filename, width = 7, height = 3.3) {
  ggsave(filename, plot_coverage(chart), width = width, height = height, device = "pdf",
         useDingbats = FALSE, bg = "white")
}
