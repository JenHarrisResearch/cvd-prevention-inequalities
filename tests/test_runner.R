# Base-R workflow tests. All test inputs and outputs are synthetic.
# The statistical scripts are replaced in a temporary fixture, not in the project.
local({
  file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  root <- if (length(file_arg)) {
    script_path <- sub("^--file=", "", file_arg[1])
    if (!file.exists(script_path)) script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
    dirname(dirname(normalizePath(script_path, mustWork = TRUE)))
  } else getwd()
  fixture <- tempfile("cvd runner tests ")
  dir.create(fixture)
  fixture <- normalizePath(fixture)
  on.exit(unlink(fixture, recursive = TRUE), add = TRUE)
  for (directory in c("R", "docs", "data", "authored_tables")) {
    dir.create(file.path(fixture, directory))
  }
  files <- c("run_analysis.R", "config.R", "CVD_analysis.Rproj",
    "R/preflight.R", "R/07_collect_outputs.R", "docs/output_map.csv", "docs/manuscript_notes.csv")
  for (file in files) stopifnot(file.copy(file.path(root, file), file.path(fixture, file)))
  authored <- list.files(file.path(root, "authored_tables"), full.names = TRUE)
  stopifnot(all(file.copy(authored, file.path(fixture, "authored_tables"))))
  write.csv(data.frame(package = character(), purpose = character(),
    historical_version = character(), requirement = character()),
    file.path(fixture, "docs/dependencies.csv"), row.names = FALSE)
  writeLines(c(
    'OUT <- getOption("cvd.primary_out")',
    'dir.create(file.path(OUT, "internal"), recursive = TRUE)',
    'saveRDS(data.frame(id = "synthetic"), file.path(OUT, "internal/classified.rds"))',
    'root <- dirname(dirname(dirname(OUT)))',
    'mapping <- read.csv(file.path(root, "docs/output_map.csv"))',
    'for (path in mapping$source_relative[mapping$source_group == "primary" & mapping$id != "Figure S2"]) {',
    '  file <- file.path(OUT, path)',
    '  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)',
    '  writeLines("synthetic primary output", file)',
    '}'
  ), file.path(fixture, "R/01_primary.R"))
  for (name in c("02_supplementary.R", "03_inequality_validation.R", "06_map.R")) {
    writeLines("# Synthetic test fixture.", file.path(fixture, "R", name))
  }
  writeLines(c(
    'run_cvd_revision_checks <- function(input_dir, output_dir, B, seed) {',
    '  dir.create(output_dir, recursive = TRUE)',
    '  saveRDS(list(input_dir = input_dir, B = B, seed = seed), file.path(output_dir, "run_record.rds"))',
    '}'
  ), file.path(fixture, "R/04_sensitivity.R"))
  writeLines(c(
    'run_cvd_revision_exports <- function(input_dir, checks_dir, output_dir, table_engine, export_tiff) {',
    '  root <- dirname(dirname(dirname(output_dir)))',
    '  mapping <- read.csv(file.path(root, "docs/output_map.csv"))',
    '  for (path in mapping$source_relative[mapping$source_group == "exports"]) {',
    '    file <- file.path(output_dir, path)',
    '    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)',
    '    writeLines("synthetic export output", file)',
    '  }',
    '}'
  ), file.path(fixture, "R/05_publication_exports.R"))
  run <- function(args, expected = 0L, pattern = NULL) {
    result <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", shQuote(file.path(fixture, "run_analysis.R")), args),
      stdout = TRUE, stderr = TRUE))
    status <- attr(result, "status")
    if (is.null(status)) status <- 0L
    if (expected == 0L && status != 0L || expected != 0L && status == 0L) {
      stop("Unexpected exit status: ", paste(result, collapse = "\n"))
    }
    if (!is.null(pattern) && !any(grepl(pattern, result, fixed = TRUE))) {
      stop("Expected message missing: ", pattern, "\n", paste(result, collapse = "\n"))
    }
    invisible(result)
  }
  inputs <- c("Copy of CVD fingertips data.xlsx", "CVD Raw data.xlsx", "practice_deprivation")
  add_inputs <- function() {
    for (name in inputs) writeLines("synthetic input", file.path(fixture, "data", name))
  }

  run("--mode=check", pattern = "Prepared inputs present: 0/3")
  run("--mode=full", expected = 1L, pattern = "Missing prepared inputs")
  stopifnot(!dir.exists(file.path(fixture, "outputs/full")))
  add_inputs()
  run("--mode=full", pattern = "Completed full")
  stopifnot(!dir.exists(file.path(fixture, "reference")))
  index <- read.csv(file.path(fixture, "outputs/full/manuscript/output_index.csv"))
  stopifnot(nrow(index) == 36L, sum(index$collection_status == "collected") == 35L,
    index$collection_status[index$id == "Figure S2"] == "not generated: map disabled")
  record <- readRDS(file.path(fixture, "outputs/full/sensitivity/run_record.rds"))
  stopifnot(record$B == 5000L, record$seed == 20261113L)

  unlink(file.path(fixture, "data", inputs))
  run(c("--mode=exports", "--input-run=full", "--run-name=exports_no_data"), pattern = "Completed exports")
  before <- tools::md5sum(file.path(fixture, "outputs/exports_no_data/manuscript/output_index.csv"))
  run(c("--mode=exports", "--input-run=full", "--run-name=exports_no_data"),
      expected = 1L, pattern = "Output folder already exists")
  stopifnot(identical(before, tools::md5sum(names(before))))
  run(c("--mode=sensitivities", "--input-run=full", "--run-name=sensitivity_again"),
      pattern = "Completed sensitivities")
  record <- readRDS(file.path(fixture, "outputs/sensitivity_again/sensitivity/run_record.rds"))
  stopifnot(record$input_dir == file.path(fixture, "outputs/full/primary"))

  collector <- new.env(parent = globalenv())
  sys.source(file.path(fixture, "R/07_collect_outputs.R"), envir = collector)
  mapping <- read.csv(file.path(fixture, "docs/output_map.csv"))
  figure <- mapping[mapping$id == "Figure 1", ]
  path <- file.path(fixture, "outputs/full/primary", figure$source_relative)
  unlink(path)
  error <- tryCatch({
    collector$cvd_collect_outputs(fixture, file.path(fixture, "outputs/full/primary"),
      file.path(fixture, "outputs/full/sensitivity"), file.path(fixture, "outputs/full/exports"),
      file.path(fixture, "outputs/missing_output"))
    NULL
  }, error = identity)
  stopifnot(inherits(error, "error"), grepl("Missing output for Figure 1", conditionMessage(error), fixed = TRUE))
  writeLines("synthetic primary output", path)
  map <- file.path(fixture, "outputs/full/primary", mapping$source_relative[mapping$id == "Figure S2"])
  dir.create(dirname(map), recursive = TRUE, showWarnings = FALSE)
  writeLines("synthetic map", map)
  collector$cvd_collect_outputs(fixture, file.path(fixture, "outputs/full/primary"),
    file.path(fixture, "outputs/full/sensitivity"), file.path(fixture, "outputs/full/exports"),
    file.path(fixture, "outputs/with_map"), include_map = TRUE)
  index <- read.csv(file.path(fixture, "outputs/with_map/output_index.csv"))
  stopifnot(sum(index$collection_status == "collected") == 36L)

  add_inputs()
  config <- readLines(file.path(fixture, "config.R"))
  writeLines(sub("include_map = FALSE", "include_map = TRUE", config, fixed = TRUE), file.path(fixture, "config.R"))
  run(c("--mode=full", "--run-name=map_missing"), expected = 1L, pattern = "Map inputs missing")
  stopifnot(!dir.exists(file.path(fixture, "outputs/map_missing")))
  message("Runner tests passed: no reference archive required; exports reuse local runs; missing outputs and map inputs are reported.")
})
