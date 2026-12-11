#!/usr/bin/env Rscript

source(file.path("pipeline", "io.R"), local = TRUE)
source(file.path("pipeline", "params.R"), local = TRUE)
source(file.path("preprocessing", "helpers.R"), local = TRUE)
source(file.path("preprocessing", "prune.R"), local = TRUE)
source(file.path("preprocessing", "allowlists.R"), local = TRUE)
source(file.path("preprocessing", "standardise.R"), local = TRUE)
source(file.path("preprocessing", "export.R"), local = TRUE)
source(file.path("preprocessing", "land-cover-summaries.R"), local = TRUE)
source(file.path("preprocessing", "workflow.R"), local = TRUE)
source(file.path("analysis", "main.R"), local = TRUE)

parse_cli_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  parser <- optparse::OptionParser(
    usage = "usage: %prog --project-root <path> --assessment <name> [--seed <integer>]",
    option_list = list(
      optparse::make_option(c("-d", "--project-root"), type = "character"),
      optparse::make_option(c("-a", "--assessment"), type = "character"),
      optparse::make_option("--version",
        action = "store_true", default = FALSE,
        help = "Print the OpenVQA version and exit."
      ),
      optparse::make_option("--seed", type = "character", help = "Randomization seed (integer)."),
      optparse::make_option("--no-figures", action = "store_true", default = FALSE)
    ),
    description = "Prepare validated inputs and run the VQA analysis."
  )
  options <- optparse::parse_args(parser, args = args)
  if (isTRUE(options$version)) {
    return(list(version = readLines("VERSION", n = 1L, warn = FALSE)))
  }
  if (is.null(options$`project-root`) || !nzchar(options$`project-root`) ||
    is.null(options$assessment) || !nzchar(options$assessment)) {
    stop("Both --project-root and --assessment are required.", call. = FALSE)
  }
  list(
    data_root = normalizePath(options$`project-root`, mustWork = TRUE),
    assessment = options$assessment,
    seed = resolve_seed(options$seed),
    generate_figures = !options$`no-figures`
  )
}

run_analysis <- function(data_root, assessment, seed = NULL, generate_figures = TRUE) {
  context <- load_preprocessing_context(data_root, assessment, seed = seed)
  context <- prepare_analysis_inputs(context)

  run_vqa_analysis(
    context,
    config = context$config,
    seed = context$config$seed, generate_figures = generate_figures
  )
}

main <- function() {
  cli <- parse_cli_args()
  if (!is.null(cli$version)) {
    cat("OpenVQA ", cli$version, "\n", sep = "")
    return(invisible(NULL))
  }
  run_analysis(cli$data_root, cli$assessment,
    seed = cli$seed,
    generate_figures = cli$generate_figures
  )
}

if (sys.nframe() == 0L) main()
