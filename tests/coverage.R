#!/usr/bin/env Rscript

# Keep source references for dependencies imported by the entry points, so covr can
# instrument their functions before the in-process standard suite executes.
coverage <- withr::with_options(list(keep.source = TRUE), {
  covr::file_coverage(c("analyse.R", "validate.R"), "tests/coverage-tests.R")
})
stopifnot(covr::percent_coverage(coverage) > 0)
# A passing suite must not hide a fresh, uninstrumented copy of the reporting functions.
report_files <- c(
  "validate.R", "pipeline/run-report.R", "validation/schema.R", "validation/crossfile.R",
  "validation/snapshot.R", "validation/project-report.R"
)
hits <- as.data.frame(coverage)
for (file in report_files) {
  stopifnot(any(endsWith(hits$filename, file) & hits$value > 0))
}
covr::to_cobertura(coverage, filename = "coverage.xml")
print(coverage)
