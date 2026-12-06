# USDA–Nielsen product matching

[![Reproduce R analysis](https://github.com/WENCE27/usda-nielsen-product-matching/actions/workflows/reproduce.yml/badge.svg?branch=main)](https://github.com/WENCE27/usda-nielsen-product-matching/actions/workflows/reproduce.yml)

Product identifiers in branded food and retail catalogs can differ in width, encoding and version. When a lookup silently duplicates rows or links an incompatible product, downstream food reformulation and sales analysis can assign sales to the wrong records. This R project demonstrates how to normalize identifiers, control join cardinality and report how much of a product sample could be linked.

This repository presents the R product-matching workflow from my research assistantship with Professor Youngeun Lee at Boston College on food reformulation and retail sales. The demonstration follows my research methodology for UPC/GTIN normalization, product joins, and post-join validation. I use **synthetic USDA-style and Nielsen-style records** in place of the original research data. I packaged the workflow with portable CSV inputs, automated checks, and reproducible outputs. The documented fallback thresholds and benchmark are specific to this demonstration.

## Start here

- [Two-page programming supplement](supplement/UChicago_MSADS_Programming_Supplement.pdf) and [runnable R excerpt](supplement/supplement.R)
- [Coverage summary](outputs/coverage_summary.csv), [quality diagnostics](outputs/quality_diagnostics.csv), and [data dictionary](data/README.md)

To reproduce the analysis, use **Code → Download ZIP** and extract it, or clone the repository. Run the commands below from the folder containing `run_pipeline.R`.

## Run the project

Use R 4.5.x or a later compatible release. From the project root, install the four packages once, then run the pipeline and tests.

```sh
Rscript -e 'install.packages(c("dplyr", "readr", "ggplot2", "stringdist"), repos = "https://cloud.r-project.org")'
Rscript run_pipeline.R
Rscript tests/run_tests.R
Rscript supplement/build.R
Rscript supplement/supplement.R
```

The install line uses POSIX shell quoting. In R or RStudio, run the `install.packages(...)` expression directly. The project was tested on Windows with R 4.5.2, dplyr 1.2.1, readr 2.2.0, ggplot2 4.0.5 and stringdist 0.9.17. The join uses `relationship` from dplyr 1.1.1 or newer. The PDF build uses `grid` and R with Cairo graphics support (`capabilities("cairo")`). It generates the runnable `supplement/supplement.R` and the two-page PDF. Run `Rscript supplement/supplement.R` from the project root to execute the excerpt and export `outputs/figures/supplement_coverage.png`. [Tested R session](outputs/session-info.txt)

The R build prints the repository URL in the PDF. To reproduce the clickable link in the distributed PDF, run these commands after the R build. Python is used only for the PDF link.

```sh
python -m pip install pypdf==6.21.4
python supplement/link_pdf.py
```

The CSV fixtures are included. Running `Rscript scripts/generate_demo_data.R` regenerates them deterministically and replaces the demo CSV copies. Run `Rscript scripts/benchmark.R` to reproduce the separate join timing experiment.

For pinned R dependencies, install `renv` from CRAN and run `renv::restore(prompt = FALSE)` in the project root. Run `renv::activate()` to use the restored project library in subsequent `Rscript` processes. The GitHub Actions workflow uses `renv.lock` and runs the fixture generator, analysis, tests, PDF build, and chart export on Windows.

## Matching and validation

1. **Type and validate inputs.** Read source strings literally so leading zeros survive. Parse ISO dates and positive gram weights and flag malformed values. [Demo data dictionary](data/README.md)
2. **Resolve records and normalize keys.** Keep the latest dated USDA record per product ID and collapse identical observations. An undated record ranks below any dated record. Conflicting records tied for latest, including undated ties, stay eligible but cannot match. Distinct USDA products sharing a normalized key also stay eligible but cannot match. On the lookup side, collapse identical observations and quarantine keys with inconsistent data or multiple versions.
3. **Run comparable joins.** Compare the original USDA string and the validated USDA GTIN-14 separately to the same canonical Nielsen lookup. Both passes apply the same exclusions and version-date guards. The lookup must have unique, nonmissing keys. The left joins preserve the USDA product identities and attach Nielsen ID, version and other lookup columns. With a known USDA date, an available Nielsen date bound can rule out a candidate. A malformed Nielsen date interval rules it out independently. A missing bound provides no evidence for that side of the interval. A missing USDA date cannot establish or rule out overlap for an otherwise unique identifier.
4. **Try a bounded fuzzy fallback.** For eligible, unresolved products with a valid GTIN and complete matching fields, block by shared category and exact gram weight and require the USDA record date to fall inside the Nielsen version dates. Exclude previously claimed lookup keys and blocks with more than 50 in-window candidates. Score cleaned descriptions using Jaro-Winkler similarity. A score of at least 0.93 and a lead of at least 0.04 over the runner-up are required. A sole candidate must still meet the score threshold. Reject ties, conflicting claims and weak candidates. Exact category and weight blocking limits comparisons but can miss candidates with inconsistent labels or weights. Scores rank candidates and are not calibrated probabilities.

The Nielsen demo has an explicit `code_format` field. `body12` means a 12-digit body from which the demo constructs a GTIN-14 by prepending a zero and calculating the check digit. `full_gtin` means a complete GTIN-12, GTIN-13 or GTIN-14 with its existing check digit. Zero-padding preserves the complete code, including any nonzero GTIN-14 indicator. The research notebook applied the body convention to its imported field. Its selected downstream records support that interpretation for the inspected matches. Upstream definitions and cross-year coverage remain unverified, so this demo does not infer source conventions from code width alone.

## Results on the included fixtures

The demo has **97 eligible USDA products**. The raw USDA code linked 23 (23.7%), and validated GTIN-14 linked 72 (74.2%), a difference of **50.5 percentage points**. The final staged output contains 23 exact matches, 49 additional canonical matches, one fuzzy candidate accepted on the synthetic data and 24 unmatched products. The main coverage chart excludes the fuzzy stage so the two identifier comparisons use the same lookup and denominator.

![R-generated chart of raw and validated match coverage](outputs/figures/coverage.png)

The eligible population includes every known USDA product identity, including invalid or missing GTINs and ambiguous records. Missing categories appear as `Unspecified`. Overall coverage is calculated from counts. Diagnostic counts refer to the unit in each metric name and can overlap, so they should not be added. For example, one record can have both an invalid date and an invalid weight. Coverage measures the share linked under these rules. Estimating match accuracy would require independently established truth for the population being evaluated.

The optional benchmark times two ways to return the same lookup IDs in product input order, including unmatched rows. The dplyr path includes key and identity assertions and relational join overhead. The base path uses `match()` on the benchmark's already unique lookup. It times only this operation on synthetic character keys and excludes file I/O, GTIN validation, plotting and fuzzy matching. Results are a local comparison of two implementations under different safeguards. [Benchmark timings](outputs/benchmark.csv)

## Repository map

| Path | Contents |
| --- | --- |
| `R/` | Ingestion, GTIN normalization, relational joins, coverage and diagnostics, fuzzy fallback |
| `data/` | Regenerable fixture CSVs and data dictionary |
| `scripts/` | Deterministic fixture generator and optional benchmark |
| `tests/run_tests.R` | Base R assertions for known answers, data rules and end-to-end reconciliation |
| `outputs/` | Coverage, diagnostics, stage counts, per-product status, figures and session information |
| `supplement/` | PDF, exact runnable excerpt and automated build source |
| `renv.lock`, `.github/workflows/` | Locked package versions and automated build checks |
