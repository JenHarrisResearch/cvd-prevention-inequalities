# Cached map reconstruction, called by run_analysis.R --mode=full.
local({
  suppressPackageStartupMessages({
    library(dplyr)
    library(sf)
    library(ggplot2)
    library(httr)
    library(jsonlite)
    library(patchwork)
  })
  publication_out <- if (exists("OUT", inherits = TRUE)) get("OUT", inherits = TRUE) else "outputs"
  validation_out <- file.path(publication_out, "validation")
  cache_dir <- file.path(validation_out, "map_cache")
  required_files <- file.path(publication_out, "internal",
                              c("classified.rds", "classification_membership.csv", "sample_membership.csv"))
  if (!all(file.exists(required_files))) {
    stop("Cannot find saved publication inputs in ", getwd(), ". Open CVD_analysis.Rproj. Missing files: ",
         paste(required_files[!file.exists(required_files)], collapse = ", "))
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(validation_out, recursive = TRUE, showWarnings = FALSE)
  retrieval_date_file <- file.path(cache_dir, "retrieval_date.txt")
  if (!file.exists(retrieval_date_file)) writeLines(format(Sys.Date()), retrieval_date_file)
  retrieval_date <- readLines(retrieval_date_file, n = 1L)

  fetch_file <- function(url, file, query = NULL) {
    if (!file.exists(file)) {
      if (!isTRUE(getOption("cvd.allow_downloads", FALSE))) stop("Missing archived map input: ", file, ". Online retrieval requires an explicit cvd.allow_downloads option.")
      response <- RETRY("GET", url, query = query, times = 3, timeout(90), quiet = TRUE)
      stop_for_status(response)
      writeBin(content(response, as = "raw"), file)
    }
    file
  }

  # Read the 253-practice analysis dataset and classification.
  practices <- as.data.frame(readRDS(file.path(publication_out, "internal/classified.rds")))
  membership <- read.csv(file.path(publication_out, "internal/classification_membership.csv"))
  sample <- read.csv(file.path(publication_out, "internal/sample_membership.csv"))
  stopifnot(nrow(practices) == 253L, !anyDuplicated(practices$PRACTICE_CODE),
            setequal(practices$PRACTICE_CODE, membership$PRACTICE_CODE),
            setequal(practices$PRACTICE_CODE, sample$PRACTICE_CODE[sample$sample == "gradient"]))
  ordered <- order(practices$imd_mean, practices$PRACTICE_CODE)
  practices$less_deprived_half <- FALSE
  practices$less_deprived_half[ordered[seq_len(floor(nrow(practices) / 2))]] <- TRUE
  practices$masked_pocket <- practices$less_deprived_half & practices$pct_top_quintile >= 5
  stopifnot(sum(practices$masked_pocket) == 3L, sum(practices$pct_top_quintile >= 5) == 65L,
            sum(practices$quadrant == "Priority desert") == 64L,
            sum(practices$list_size[practices$quadrant == "Priority desert"]) == 837324)

  ods_file <- fetch_file("https://www.odsdatasearchandexport.nhs.uk/api/getReport",
                         file.path(cache_dir, "epraccur.csv"), list(report = "epraccur"))
  ods <- read.csv(ods_file, header = FALSE, stringsAsFactors = FALSE, fileEncoding = "latin1")
  ods <- data.frame(PRACTICE_CODE = ods[[1]], directory_name = ods[[2]], postcode = ods[[10]],
                    directory_status = ods[[13]])
  ods <- ods[ods$PRACTICE_CODE %in% practices$PRACTICE_CODE, ]
  stopifnot(nrow(ods) == 253L, !anyDuplicated(ods$PRACTICE_CODE))
  practices <- left_join(practices, ods, by = "PRACTICE_CODE")
  postcodes <- unique(gsub(" ", "", practices$postcode))
  coordinates_file <- file.path(cache_dir, "study_postcode_coordinates.rds")
  if (!file.exists(coordinates_file)) {
    if (!isTRUE(getOption("cvd.allow_downloads", FALSE))) stop("Missing archived postcode coordinates: ", coordinates_file)
    batches <- split(postcodes, ceiling(seq_along(postcodes) / 95))
    locations <- list()
    for (batch in batches) {
      response <- RETRY("POST", "https://api.postcodes.io/postcodes", times = 3, timeout(90),
                        body = list(postcodes = unname(batch)), encode = "json", quiet = TRUE)
      stop_for_status(response)
      parsed <- fromJSON(content(response, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
      for (item in parsed$result) {
        stopifnot(!is.null(item$result))
        locations[[item$query]] <- data.frame(postcode_key = item$query,
                                              longitude = item$result$longitude,
                                              latitude = item$result$latitude)
      }
    }
    saveRDS(bind_rows(locations), coordinates_file)
  }
  coordinates <- readRDS(coordinates_file)
  practices$postcode_key <- gsub(" ", "", practices$postcode)
  practices <- left_join(practices, coordinates, by = "postcode_key")
  stopifnot(nrow(practices) == 253L, all(is.finite(practices$longitude)), all(is.finite(practices$latitude)))
  points <- st_as_sf(practices, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
    st_transform(27700)

  icb_service <- "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/ICB_JUL_2022_EN_BGC_V3/FeatureServer/0/query"
  icb_file <- fetch_file(icb_service, file.path(cache_dir, "study_icbs_2022.geojson"), list(
    where = "ICB22CD IN ('E54000052','E54000053')", outFields = "ICB22CD,ICB22NM",
    outSR = 4326, f = "geojson", returnGeometry = "true"))
  icbs <- st_read(icb_file, quiet = TRUE) |> st_transform(27700) |> st_make_valid()
  stopifnot(nrow(icbs) == 2L)
  footprint <- st_union(icbs)
  stopifnot(all(lengths(st_intersects(points, footprint)) > 0))

  # National Core20 membership comes directly from official IMD 2025 deciles.
  # The regional half-sample definition above is used only for masked pockets.
  imd_file <- fetch_file("https://assets.publishing.service.gov.uk/media/691ded56d140bbbaa59a2a7d/File_7_IoD2025_All_Ranks_Scores_Deciles_Population_Denominators.csv",
                         file.path(cache_dir, "official_imd2025.csv"))
  national <- read.csv(imd_file, check.names = FALSE)
  national <- data.frame(LSOA21CD = national[[1]], LSOA21NM = national[[2]],
                         district = national[[4]], imd_score = national[[5]],
                         imd_rank = national[[6]], imd_decile = national[[7]])
  stopifnot(nrow(national) == 33755L, !anyDuplicated(national$LSOA21CD))
  districts <- c("Elmbridge", "Epsom and Ewell", "Guildford", "Mole Valley", "Reigate and Banstead",
                 "Runnymede", "Spelthorne", "Surrey Heath", "Tandridge", "Waverley", "Woking",
                 "Adur", "Arun", "Chichester", "Crawley", "Horsham", "Mid Sussex", "Worthing",
                 "Eastbourne", "Hastings", "Lewes", "Rother", "Wealden", "Brighton and Hove")
  core20 <- national[national$district %in% districts & national$imd_decile <= 2, ]
  stopifnot(all(districts %in% national$district), nrow(core20) > 0L)
  # Public LSOA geometry redistributed by the Marine Management Organisation.
  # The direct ONS BGC V5 endpoint required a token on the retrieval date.
  # Check the complete area-code set, deciles and ranks against official File 7.
  lsoa_service <- "https://services.arcgis.com/JJzESW51TqeY9uat/ArcGIS/rest/services/Indices_of_Multiple_Deprivation_2025/FeatureServer/0/query"
  batches <- split(core20$LSOA21CD, ceiling(seq_len(nrow(core20)) / 60))
  polygons <- list()
  for (i in seq_along(batches)) {
    where <- paste0("LSOA21CD IN ('", paste(batches[[i]], collapse = "','"), "')")
    file <- fetch_file(lsoa_service, file.path(cache_dir, sprintf("core20_lsoa_%02d.geojson", i)), list(
      where = where, outFields = "LSOA21CD,LSOA21NM,IMDRank,IMDDecil", outSR = 4326,
      f = "geojson", returnGeometry = "true"))
    part <- st_read(file, quiet = TRUE)
    stopifnot(setequal(part$LSOA21CD, batches[[i]]))
    official_rows <- match(part$LSOA21CD, national$LSOA21CD)
    stopifnot(all(part$IMDRank == national$imd_rank[official_rows]),
              all(part$IMDDecil == national$imd_decile[official_rows]))
    polygons[[i]] <- part
  }
  polygons <- bind_rows(polygons) |> st_transform(27700) |> st_make_valid()
  stopifnot(!anyDuplicated(polygons$LSOA21CD), setequal(polygons$LSOA21CD, core20$LSOA21CD))
  polygons <- left_join(polygons, core20[, c("LSOA21CD", "imd_decile")], by = "LSOA21CD")
  clipped <- suppressWarnings(st_intersection(polygons, footprint))

  base_theme <- theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold", size = 12, margin = margin(b = 10)),
          legend.position = "bottom", plot.margin = margin(8, 8, 8, 8))
  extent <- st_bbox(footprint)
  extent[c("xmin", "xmax")] <- extent[c("xmin", "xmax")] + c(-2500, 2500)
  extent[c("ymin", "ymax")] <- extent[c("ymin", "ymax")] + c(-2500, 2500)
  icbs$short_name <- ifelse(icbs$ICB22CD == "E54000052", "Surrey Heartlands", "Sussex")
  map_a <- ggplot() +
    geom_sf(data = icbs, fill = "#eff1f2", colour = NA) +
    geom_sf(data = clipped, fill = "#215e87", colour = NA) +
    geom_sf(data = icbs, fill = NA, colour = "#52616c", linewidth = 0.3) +
    geom_sf_text(data = icbs, aes(label = short_name), fun.geometry = st_point_on_surface,
                 size = 3.3, colour = "#304b60") +
    coord_sf(xlim = extent[c("xmin", "xmax")], ylim = extent[c("ymin", "ymax")], expand = FALSE) +
    labs(title = "A  Core20 neighbourhoods", subtitle = "National IMD 2025 deciles 1 and 2") + base_theme
  map_b <- ggplot() +
    geom_sf(data = icbs, fill = "#eff1f2", colour = "#52616c", linewidth = 0.3) +
    geom_sf(data = points, aes(fill = pct_top_quintile), shape = 21, colour = "#304b60", size = 1.7, stroke = 0.25) +
    geom_sf(data = points[points$masked_pocket, ], shape = 21, fill = NA,
            colour = "#c33b29", size = 3.4, stroke = 0.8) +
    scale_fill_gradient(low = "#e3edf4", high = "#103f65", limits = c(0, 65),
                        breaks = c(0, 20, 40, 60), name = "Patients living in Core20 areas (%)") +
    coord_sf(xlim = extent[c("xmin", "xmax")], ylim = extent[c("ymin", "ymax")], expand = FALSE) +
    labs(title = "B  Core20 share of practice populations",
         subtitle = "Red rings identify the three masked-pocket practices") + base_theme
  scale_x <- unname(extent["xmin"]) + 5000
  scale_y <- unname(extent["ymin"]) + 3000
  scale_bar <- list(
    annotate("segment", x = scale_x, xend = scale_x + 10000, y = scale_y, yend = scale_y,
             colour = "#304b60", linewidth = 0.6),
    annotate("text", x = scale_x + 5000, y = scale_y + 1800, label = "10 km", size = 2.8, colour = "#304b60")
  )
  map_a <- map_a + scale_bar
  map_b <- map_b + scale_bar
  combined <- map_a + map_b + plot_layout(widths = c(1, 1)) +
    plot_annotation(title = "Core20 neighbourhoods and registered practice populations",
      caption = paste0("253 practices; ", length(unique(practices$postcode_key)), " distinct postcodes. Points mark practice premises; colours describe registered patients' residential deprivation.\n",
                       "Sources: official IMD 2025; 2021 LSOAs (MMO redistribution) and ONS July 2022 ICB boundaries; NHS ODS and ONS postcode coordinates, ", retrieval_date, ".\n",
                       "Contains Ordnance Survey and ONS data © Crown copyright and database right."),
      theme = theme(plot.title = element_text(face = "bold", size = 16),
                    plot.caption = element_text(size = 8, hjust = 0), plot.margin = margin(12, 12, 8, 12)))
  ggsave(file.path(validation_out, "Core20_supplementary_maps_R.png"), combined, width = 12.5, height = 6.5, dpi = 400, bg = "white")
  ggsave(file.path(validation_out, "Core20_supplementary_maps_R.pdf"), combined, width = 12.5, height = 6.5, bg = "white")
  st_write(icbs, file.path(validation_out, "map_data.gpkg"), layer = "study_icbs", delete_dsn = TRUE, quiet = TRUE)
  st_write(clipped, file.path(validation_out, "map_data.gpkg"), layer = "core20_neighbourhoods", quiet = TRUE)
  st_write(points, file.path(validation_out, "map_data.gpkg"), layer = "study_practices", quiet = TRUE)
  write.csv(st_drop_geometry(points), file.path(validation_out, "practice_map_data.csv"), row.names = FALSE)
  audit <- data.frame(check = c("Practices mapped", "Distinct postcodes", "Patients in classified practices",
                                "Priority practices", "Patients in priority practices", "Core20 share at least 5%",
                                "Practices in less deprived half", "Masked-pocket practices", "Median Core20 share, %",
                                "Maximum Core20 share, %", "Non-active directory records"),
                      value = c(nrow(points), length(unique(practices$postcode_key)), sum(practices$list_size),
                                sum(practices$quadrant == "Priority desert"),
                                sum(practices$list_size[practices$quadrant == "Priority desert"]),
                                sum(practices$pct_top_quintile >= 5), sum(practices$less_deprived_half),
                                sum(practices$masked_pocket), median(practices$pct_top_quintile),
                                max(practices$pct_top_quintile), sum(practices$directory_status != "ACTIVE")))
  write.csv(audit, file.path(validation_out, "map_alignment_checks.csv"), row.names = FALSE)
  write.csv(practices[practices$directory_status != "ACTIVE", c("PRACTICE_CODE", "PRACTICE_NAME", "postcode", "directory_status")],
            file.path(validation_out, "practice_addresses_to_confirm.csv"), row.names = FALSE)
  writeLines(capture.output(sessionInfo()), file.path(validation_out, "map_sessionInfo.txt"))
  print(audit, row.names = FALSE)
})
