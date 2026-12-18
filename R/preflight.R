cvd_preflight <- function(root, report_dir, cfg, mode, primary_dir, sensitivity_dir) {
  if (getRversion() < "4.3.0") stop("Use R 4.3 or later.")
  dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)
  code <- c(file.path(root, "run_analysis.R"), file.path(root, "config.R"),
    list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE))
  for (path in code) parse(file = path)
  mapping <- read.csv(file.path(root, "docs/output_map.csv"), stringsAsFactors = FALSE)
  if (nrow(mapping) != 36L || anyDuplicated(mapping$id)) stop("The output map must contain 36 distinct entries.")
  notes <- read.csv(file.path(root, "docs/manuscript_notes.csv"), stringsAsFactors = FALSE)
  if (anyDuplicated(notes$id) || !setequal(notes$id, mapping$id)) stop("The notes and legends must match the output map.")
  authored <- mapping[mapping$source_group == "authored", ]
  paths <- file.path(root, "authored_tables", authored$source_relative)
  if (!all(file.exists(paths))) stop("Missing authored tables: ", paste(paths[!file.exists(paths)], collapse = ", "))

  inputs <- c("Copy of CVD fingertips data.xlsx", "CVD Raw data.xlsx", "practice_deprivation")
  paths <- file.path(root, cfg$data_dir, inputs)
  present <- file.exists(paths)
  checks <- data.frame(file = inputs, present = present, md5 = NA_character_)
  checks$md5[present] <- unname(tools::md5sum(paths[present]))
  checksum_file <- file.path(root, "docs/study_input_checksums.csv")
  if (file.exists(checksum_file)) {
    study <- read.csv(checksum_file, stringsAsFactors = FALSE)
    checks$study_md5 <- study$md5[match(inputs, basename(study$file))]
    checks$matches_study <- ifelse(present, checks$md5 == checks$study_md5, NA)
  }
  write.csv(checks, file.path(report_dir, "input_checksums.csv"), row.names = FALSE)
  if (mode == "full" && !all(present)) {
    stop("Missing prepared inputs: ", paste(inputs[!present], collapse = ", "),
      ". See data/README.md and docs/DATA_SOURCES.md.")
  }
  if (mode == "full" && isTRUE(cfg$verify_study_checksums)) {
    if (!"matches_study" %in% names(checks) || anyNA(checks$matches_study) || !all(checks$matches_study)) {
      stop("Inputs do not match the recorded study checksums; inspect the preflight report.")
    }
  }
  if (mode %in% c("exports", "sensitivities")) {
    if (!file.exists(file.path(primary_dir, "internal/classified.rds"))) {
      stop("No completed primary analysis at ", primary_dir,
        ". Run full mode first, or select an existing --input-run.")
    }
    if (mode == "exports" && !file.exists(file.path(sensitivity_dir, "run_record.rds"))) {
      stop("No completed sensitivity analysis at ", sensitivity_dir,
        ". Run full/sensitivities mode first, or select another --input-run.")
    }
    if (isTRUE(cfg$include_map) && !file.exists(file.path(primary_dir, "validation/Core20_supplementary_maps_R.png"))) {
      stop("The selected run has no map. Disable the map or select a run containing Figure S2.")
    }
  }
  if (mode == "full" && isTRUE(cfg$include_map) && !isTRUE(cfg$allow_downloads)) {
    cache <- file.path(root, cfg$map_cache_dir)
    required <- c("retrieval_date.txt", "epraccur.csv", "study_postcode_coordinates.rds",
      "study_icbs_2022.geojson", "official_imd2025.csv", "core20_lsoa_01.geojson", "core20_lsoa_02.geojson")
    missing <- required[!file.exists(file.path(cache, required))]
    if (length(missing)) stop("Map inputs missing: ", paste(missing, collapse = ", "),
      ". Supply the local cache, enable downloads, or set include_map = FALSE.")
  }

  dependencies <- read.csv(file.path(root, "docs/dependencies.csv"), stringsAsFactors = FALSE)
  dependencies$installed <- vapply(dependencies$package, requireNamespace, logical(1), quietly = TRUE)
  dependencies$installed_version <- vapply(dependencies$package, function(package) {
    if (requireNamespace(package, quietly = TRUE)) as.character(utils::packageVersion(package)) else NA_character_
  }, character(1))
  dependencies$required_now <- mode == "full" &
    (isTRUE(cfg$include_map) | !dependencies$package %in% c("sf", "httr", "jsonlite"))
  if (mode %in% c("exports", "sensitivities") && cfg$table_engine == "gt") {
    dependencies$required_now <- dependencies$package == "gt"
  }
  write.csv(dependencies, file.path(report_dir, "dependencies.csv"), row.names = FALSE)
  capture.output(sessionInfo(), file = file.path(report_dir, "sessionInfo.txt"))
  if (any(dependencies$required_now & !dependencies$installed)) {
    stop("Install missing packages marked required_now in the preflight dependencies.csv.")
  }
  if (mode == "full" && "PHEindicatormethods" %in% dependencies$package &&
      as.character(utils::packageVersion("PHEindicatormethods")) != "2.1.1") {
    stop("The study inequality analysis requires PHEindicatormethods 2.1.1.")
  }
  if (mode == "check") {
    message("R syntax and output metadata checked. Prepared inputs present: ", sum(present), "/", length(inputs),
      ". Input and dependency reports: ", report_dir)
  } else message("Preflight completed. Reports: ", report_dir)
  invisible(dependencies)
}
