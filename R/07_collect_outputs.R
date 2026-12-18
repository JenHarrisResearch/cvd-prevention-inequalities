cvd_collect_outputs <- function(root, primary_dir, sensitivity_dir, exports_dir,
                                destination, include_map = FALSE) {
  mapping <- read.csv(file.path(root, "docs/output_map.csv"), stringsAsFactors = FALSE)
  dir.create(destination, recursive = TRUE, showWarnings = FALSE)
  sources <- list(primary = primary_dir, sensitivity = sensitivity_dir,
    exports = exports_dir, authored = file.path(root, "authored_tables"))
  result <- mapping
  result$collected_file <- NA_character_
  result$md5 <- NA_character_
  result$collection_status <- "pending"
  for (i in seq_len(nrow(mapping))) {
    if (mapping$id[i] == "Figure S2" && !include_map) {
      result$collection_status[i] <- "not generated: map disabled"
      next
    }
    from <- file.path(sources[[mapping$source_group[i]]], mapping$source_relative[i])
    if (!file.exists(from)) stop("Missing output for ", mapping$id[i], ": ", from)
    to <- file.path(destination, mapping$delivery_name[i])
    if (!file.copy(from, to, overwrite = FALSE)) stop("Could not collect ", to)
    result$collected_file[i] <- basename(to)
    result$md5[i] <- unname(tools::md5sum(to))
    result$collection_status[i] <- "collected"
  }
  write.csv(result, file.path(destination, "output_index.csv"), row.names = FALSE)
  file.copy(file.path(root, "docs/manuscript_notes.csv"), destination, overwrite = FALSE)
  writeLines(c(
    "Outputs use manuscript numbering; output_index.csv records collection status.",
    "Authored tables are copied separately from calculated results.",
    "Some CSVs contain numerical results rather than the final Word layout.",
    "Use manuscript_notes.csv for the table notes and figure legends.",
    if (include_map) "Figure S2 included." else "Figure S2 omitted because include_map is FALSE."
  ), file.path(destination, "READ_ME.txt"))
  invisible(result)
}
