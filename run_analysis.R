# Run with Rscript from the project folder or use the absolute script path.
cvd_main <- function(args = commandArgs(trailingOnly = TRUE)) {
  help <- "Use --mode=check|exports|sensitivities|full, optional --run-name=NAME and --input-run=NAME (default full)."
  allowed <- c("mode", "run-name", "input-run")
  if (any(!grepl("^--(mode|run-name|input-run)=", args))) stop(help)
  values <- lapply(allowed, function(key) {
    prefix <- paste0("--", key, "=")
    sub(paste0("^", prefix), "", args[startsWith(args, prefix)])
  })
  names(values) <- allowed
  if (any(lengths(values) > 1L)) stop("Each argument may be supplied once.")
  value <- function(key, default) if (length(values[[key]])) values[[key]] else default
  mode <- value("mode", "check")
  if (!mode %in% c("check", "exports", "sensitivities", "full")) stop(help)
  run_name <- value("run-name", mode)
  input_run <- value("input-run", "full")
  valid_name <- function(x) grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", x)
  if (!valid_name(run_name) || !valid_name(input_run)) {
    stop("Run names may contain letters, digits, underscores and hyphens.")
  }
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  root <- if (length(file_arg)) {
    script_path <- sub("^--file=", "", file_arg[1])
    # R can encode spaces in --file paths as ~+~.
    if (!file.exists(script_path)) script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
    dirname(normalizePath(script_path, mustWork = TRUE))
  } else getwd()
  if (!file.exists(file.path(root, "CVD_analysis.Rproj"))) {
    stop("Run from the project root or use Rscript /path/to/run_analysis.R.")
  }
  settings <- new.env(parent = baseenv())
  sys.source(file.path(root, "config.R"), envir = settings)
  cfg <- settings$cvd_config
  source_env <- new.env(parent = globalenv())
  sys.source(file.path(root, "R/preflight.R"), envir = source_env)
  sys.source(file.path(root, "R/07_collect_outputs.R"), envir = source_env)
  input_dir <- file.path(root, cfg$outputs_dir, input_run)
  primary <- file.path(input_dir, "primary")
  sensitivity <- file.path(input_dir, "sensitivity")
  source_env$cvd_preflight(root, file.path(root, cfg$outputs_dir, "preflight"),
                         cfg, mode, primary, sensitivity)
  if (mode == "check") return(invisible(TRUE))
  run_dir <- file.path(root, cfg$outputs_dir, run_name)
  if (dir.exists(run_dir)) stop("Output folder already exists. Choose another --run-name.")
  dir.create(run_dir, recursive = TRUE)
  on.exit(capture.output(sessionInfo(), file = file.path(run_dir, "sessionInfo.txt")), add = TRUE)
  run_step <- function(label, expression) {
    withCallingHandlers(force(expression),
      warning = function(w) cat(paste0("WARNING [", label, "] ", conditionMessage(w), "\n"),
        file = file.path(run_dir, "warnings.log"), append = TRUE),
      error = function(e) cat(paste0("ERROR [", label, "] ", conditionMessage(e), "\n"),
        file = file.path(run_dir, "errors.log"), append = TRUE))
  }
  notes <- read.csv(file.path(root, "docs/manuscript_notes.csv"), stringsAsFactors = FALSE)
  opts <- options(cvd.data_dir = file.path(root, cfg$data_dir),
    cvd.primary_out = file.path(run_dir, "primary"),
    cvd.export_tiff = cfg$export_tiff, cvd.allow_downloads = cfg$allow_downloads,
    cvd.manuscript_notes = setNames(notes$text, notes$id))
  on.exit(options(opts), add = TRUE)
  if (mode == "full") {
    primary <- file.path(run_dir, "primary")
    analytical_env <- new.env(parent = globalenv())
    for (script in c("01_primary.R", "02_supplementary.R", "03_inequality_validation.R")) {
      run_step(script, sys.source(file.path(root, "R", script), envir = analytical_env))
    }
    if (isTRUE(cfg$include_map)) {
      cache <- file.path(root, cfg$map_cache_dir)
      destination <- file.path(primary, "validation/map_cache")
      dir.create(destination, recursive = TRUE, showWarnings = FALSE)
      cached <- list.files(cache, full.names = TRUE)
      if (length(cached) && !all(file.copy(cached, destination, overwrite = FALSE))) {
        stop("Could not copy the local map cache.")
      }
      run_step("map", sys.source(file.path(root, "R/06_map.R"), envir = analytical_env))
    } else message("Supplementary Figure S2 omitted: include_map is FALSE.")
  }
  if (mode %in% c("sensitivities", "full")) {
    sensitivity <- file.path(run_dir, "sensitivity")
    sys.source(file.path(root, "R/04_sensitivity.R"), envir = source_env)
    run_step("sensitivities", source_env$run_cvd_revision_checks(
      input_dir = primary, output_dir = sensitivity,
      B = cfg$sensitivity_replicates, seed = cfg$sensitivity_seed))
  }
  exports <- file.path(run_dir, "exports")
  sys.source(file.path(root, "R/05_publication_exports.R"), envir = source_env)
  run_step("publication exports", source_env$run_cvd_revision_exports(
    input_dir = primary, checks_dir = sensitivity, output_dir = exports,
    table_engine = cfg$table_engine, export_tiff = cfg$export_tiff))
  run_step("output collection", source_env$cvd_collect_outputs(
    root, primary, sensitivity, exports, file.path(run_dir, "manuscript"),
    include_map = isTRUE(cfg$include_map)))
  writeLines(c(paste("Mode:", mode), paste("Primary input:", primary),
    paste("Sensitivity input:", sensitivity),
    paste("Sensitivity replicates:", cfg$sensitivity_replicates),
    paste("Sensitivity seed:", cfg$sensitivity_seed),
    paste("Map included:", isTRUE(cfg$include_map)),
    "Primary 1,000-replicate results and 5,000-replicate sensitivities are separate."),
    file.path(run_dir, "run_record.txt"))
  message("Completed ", mode, ": ", run_dir)
  invisible(run_dir)
}
cvd_main()
