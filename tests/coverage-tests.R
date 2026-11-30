# Reuse this private instrumented environment instead of loading uncounted validator copies.
.coverage_validator <- environment()
testthat::test_dir("tests/testthat", reporter = "summary", env = environment())
