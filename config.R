# Paths are relative to this project.
cvd_config <- list(
  data_dir = "data",
  outputs_dir = "outputs",
  sensitivity_replicates = 5000L,
  sensitivity_seed = 20261113L,
  export_tiff = FALSE,
  table_engine = "base",
  include_map = FALSE,
  map_cache_dir = "data/map_cache",
  allow_downloads = FALSE,
  verify_study_checksums = FALSE
)
# Primary analysis: 1,000 replicates; PHEindicatormethods 2.1.1.
# Enable the map when its local inputs or online retrieval are available.
