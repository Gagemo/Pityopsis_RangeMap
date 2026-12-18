# FLORIDA LIATRIS: iNaturalist observations and county richness
# Requires: geojson-fl-counties-fips.json in the working directory.
# Unrecognized varieties are skipped with warning, NOT replaced by parent taxa.
# Run in RStudio, or source("florida_liatris_map_complete.R").
# Data source: public iNaturalist API v1, research-grade observations.

# 1. Packages -------------------------------------------------------------
packages <- c("sf", "dplyr", "tidyr", "leaflet", "htmlwidgets", "httr", "jsonlite", "htmltools")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) install.packages(missing)
invisible(lapply(packages, library, character.only = TRUE))

# 2. Settings -------------------------------------------------------------
county_file <- "geojson-fl-counties-fips.json"
cache_dir <- "liatris_cache"
output_dir <- "liatris_outputs"
refresh_downloads <- FALSE  # FALSE uses existing .rds files; TRUE refreshes all taxa
exclude_obscured <- TRUE    # Recommended for accurate county assignment
max_accuracy_m <- NA_real_ # Optional: e.g., 1000; NA keeps all accuracies
per_page <- 200             # iNaturalist API maximum
request_pause <- 1          # Seconds between API page requests

if (!file.exists(county_file)) stop("County file not found: ", county_file)
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

species_list <- c(
  "L.aspera", "L.chapmanii", "L.elegans",
  "L.elegans var. elegans", "L.elegans var. kralii", "L.elegantula",
  "L.garberi", "L.gholsonii", "L.gracilis", "L.laevigata",
  "L.ohlingerae", "L.patens", "L.pauciflora", "L.provincialis",
  "L.quadriflora", "L.spicata var. resinosa", "L.savannensis",
  "L.secunda", "L.squarrosa", "L.squarrulosa", "L.tenuifolia"
)

# Qualitative palette: contrasting hues, with no white or very pale markers.
# The dark outline on markers also helps distinguish adjacent points.
species_colors <- c(
  "L.aspera"               = "#E41A1C", # red
  "L.chapmanii"            = "#377EB8", # blue
  "L.elegans"              = "#E7298A", # magenta
  "L.elegans var. elegans" = "#00FFCC", # bright turquoise
  "L.elegans var. kralii"  = "#FFFF66", # yellow
  "L.elegantula"           = "#4DAF4A", # green
  "L.garberi"              = "#984EA3", # purple
  "L.gholsonii"            = "#FF7F00", # orange
  "L.gracilis"             = "#6A3D9A", # dark violet
  "L.laevigata"            = "#FFD700", # gold
  "L.ohlingerae"           = "#A65628", # brown
  "L.patens"               = "#F781BF", # pink
  "L.pauciflora"           = "#666666", # slate gray
  "L.provincialis"         = "#7CAE00", # lime green
  "L.quadriflora"          = "#00A9CF", # cyan
  "L.spicata var. resinosa"= "#8B4513", # saddle brown
  "L.savannensis"          = "#00A087", # teal
  "L.secunda"              = "#1F78B4", # deep azure
  "L.squarrosa"            = "#D95F02", # rust
  "L.squarrulosa"          = "#B79F00", # olive mustard
  "L.tenuifolia"           = "#1B9E77"  # sea green
)
stopifnot(!anyDuplicated(species_list), setequal(names(species_colors), species_list))
species_names <- stats::setNames(
  paste0("Liatris ", sub("^L\\.", "", species_list)), species_list
)

# iNaturalist uses "Liatris spicata resinosa" for this variety.
# Verified iNaturalist taxon ID from its taxon search response.
taxon_id_overrides <- c("L.spicata var. resinosa" = 241368L)

# 3. Florida county polygons ----------------------------------------------
counties <- sf::st_read(county_file, quiet = TRUE) |>
  sf::st_transform(4326) |>
  sf::st_make_valid()
# Extract polygon components only if geometry collections are present.
if (any(sf::st_geometry_type(counties) == "GEOMETRYCOLLECTION")) {
  counties <- sf::st_collection_extract(counties, "POLYGON", warn = FALSE)
}
if (!nrow(counties)) stop("No county polygon geometries found.")

# Automatically locate a county-name column in your GeoJSON
name_candidates <- c("NAME", "name", "NAMELSAD", "Name", "COUNTY", "county")
name_column <- intersect(name_candidates, names(counties))
if (!length(name_column)) {
  warning("Could not find county name field; using numbered labels.")
  counties$county_name <- paste("County", seq_len(nrow(counties)))
} else {
  counties$county_name <- as.character(counties[[name_column[1]]])
}
counties$county_id <- seq_len(nrow(counties))
counties <- dplyr::select(counties, county_id, county_name)
fl_bbox <- sf::st_bbox(counties)

# 4. API helpers -----------------------------------------------------------
api_get <- function(endpoint, query = list()) {
  url <- paste0("https://api.inaturalist.org/v1/", endpoint)
  response <- httr::RETRY(
    "GET", url, query = query,
    httr::user_agent("Florida Liatris distribution mapping (R; academic research)"),
    times = 4, pause_base = 2, pause_cap = 20,
    quiet = TRUE
  )
  httr::stop_for_status(response)
  jsonlite::fromJSON(httr::content(response, "text", encoding = "UTF-8"),
                     simplifyVector = FALSE)
}

# Extract scalar values from the nested JSON without errors on NULLs
scalar <- function(x, missing = NA_character_) {
  if (is.null(x) || length(x) == 0L) return(missing)
  value <- x[[1]]
  if (length(value) == 0L || is.na(value[1])) return(missing)
  as.character(value[1])
}

# iNaturalist often omits "var." in its displayed scientific name.
# Search both the requested name and its parent binomial, then require
# a unique, normalized EXACT match. Never substitute the parent species.
normalize_taxon_name <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("\\b(var\\.|variety|subsp\\.|ssp\\.)\\s+", "", x, perl = TRUE)
  gsub("\\s+", " ", x)
}

resolve_taxon_id <- function(scientific_name) {
  no_rank <- normalize_taxon_name(scientific_name)
  parent_name <- paste(head(strsplit(no_rank, " ")[[1]], 2L), collapse = " ")
  queries <- unique(c(scientific_name, no_rank, parent_name))
  
  matches <- list()
  for (query_text in queries) {
    answer <- api_get("taxa", list(q = query_text, per_page = 100))
    found <- Filter(function(x) {
      identical(normalize_taxon_name(scalar(x$name)), no_rank) &&
        scalar(x$rank) %in% c("species", "variety", "subspecies")
    }, answer$results)
    matches <- c(matches, found)
    if (length(matches)) break
    Sys.sleep(request_pause)
  }
  ids <- unique(vapply(matches, function(x) as.integer(x$id), integer(1)))
  if (length(ids) == 1L) return(ids[[1]])
  
  warning("No unique exact iNaturalist taxon found for ", scientific_name,
          ". This layer will be skipped; no parent-species substitution was made.")
  NA_integer_
}

# Preserve a consistent table shape for unavailable taxa or empty results.
empty_observations <- function() {
  data.frame(
    observation_id = character(), species_code = character(),
    requested_name = character(), identified_name = character(),
    identified_taxon_id = integer(), observed_on = character(),
    observer = character(), longitude = numeric(), latitude = numeric(),
    positional_accuracy = numeric(), coordinates_obscured = logical(),
    photo_url = character(), observation_url = character(),
    stringsAsFactors = FALSE
  )
}

parse_observation <- function(o, species_code, requested_name) {
  # Public iNaturalist GeoJSON coordinates are [longitude, latitude]
  coords <- o$geojson$coordinates
  if (is.null(coords) || length(coords) < 2) coords <- c(NA_real_, NA_real_)
  photo_url <- NA_character_
  if (length(o$photos)) photo_url <- scalar(o$photos[[1]]$url)
  data.frame(
    observation_id = scalar(o$id),
    species_code = species_code,
    requested_name = requested_name,
    identified_name = scalar(o$taxon$name),
    identified_taxon_id = suppressWarnings(as.integer(scalar(o$taxon$id))),
    observed_on = scalar(o$observed_on),
    observer = scalar(o$user$login),
    longitude = suppressWarnings(as.numeric(coords[[1]])),
    latitude = suppressWarnings(as.numeric(coords[[2]])),
    positional_accuracy = suppressWarnings(as.numeric(scalar(o$positional_accuracy))),
    coordinates_obscured = isTRUE(o$coordinates_obscured) ||
      identical(scalar(o$geoprivacy), "obscured") ||
      identical(scalar(o$taxon_geoprivacy), "obscured"),
    photo_url = photo_url,
    observation_url = paste0("https://www.inaturalist.org/observations/", scalar(o$id)),
    stringsAsFactors = FALSE
  )
}

# 5. Download all accessible pages per species ----------------------------
# Cache behavior: each species gets a separate .rds file in liatris_cache/.
# If refresh_downloads is FALSE, an existing file is loaded without calling
# the API. Newly added species download once; previously cached taxa are reused.
# Delete a single .rds file to refresh just that taxon, or set
# refresh_downloads <- TRUE to download them all again.
# Caches made with earlier versions still work (name-based validation).
# The API has a 10,000-result deep-pagination ceiling for a single query.
# Stop rather than silently making an incomplete map if it is exceeded.
fetch_species <- function(species_code) {
  path <- file.path(cache_dir, paste0(species_code, ".rds"))
  if (file.exists(path) && !refresh_downloads) {
    message("Using cache: ", species_code)
    return(readRDS(path))
  }
  scientific_name <- unname(species_names[species_code])
  message("Downloading ", scientific_name)
  # Bypass name matching for taxa whose iNaturalist spelling differs.
  if (species_code %in% names(taxon_id_overrides)) {
    taxon_id <- unname(as.integer(taxon_id_overrides[species_code]))
    message("Using verified taxon ID ", taxon_id, " for ", scientific_name)
  } else {
    taxon_id <- resolve_taxon_id(scientific_name)
  }
  if (is.na(taxon_id)) return(empty_observations())
  
  base_query <- list(
    taxon_id = taxon_id,
    quality_grade = "research",
    geo = "true",
    swlat = as.numeric(fl_bbox["ymin"]),
    swlng = as.numeric(fl_bbox["xmin"]),
    nelat = as.numeric(fl_bbox["ymax"]),
    nelng = as.numeric(fl_bbox["xmax"]),
    per_page = per_page,
    order_by = "id", order = "asc"
  )
  first <- api_get("observations", c(base_query, list(page = 1)))
  total <- as.integer(first$total_results)
  if (is.na(total)) stop("API did not report total_results for ", scientific_name)
  if (total > 10000L) {
    stop(scientific_name, " has ", total,
         " results within Florida's bounding box, exceeding the 10,000-result API window. ",
         "Use iNaturalist's observation export or split requests by date before mapping.")
  }
  results <- first$results
  pages <- ceiling(total / per_page)
  if (pages > 1) {
    for (p in 2:pages) {
      Sys.sleep(request_pause)
      next_page <- api_get("observations", c(base_query, list(page = p)))
      results <- c(results, next_page$results)
    }
  }
  if (length(results) != total) {
    stop("Pagination returned ", length(results), " of ", total,
         " records for ", scientific_name, ". Please rerun; no incomplete cache was saved.")
  }
  if (!length(results)) {
    dat <- empty_observations()
  } else {
    dat <- dplyr::bind_rows(lapply(results, parse_observation,
                                   species_code = species_code,
                                   requested_name = scientific_name))
  }
  saveRDS(dat, path)
  dat
}

raw_data <- dplyr::bind_rows(lapply(species_list, fetch_species))

# 6. Validate records -----------------------------------------------------
# Keep exact taxon IDs when available. Old cached .rds files did not have the
# identified_taxon_id column; for these we fall back to exact names instead.
# In particular, "Liatris spicata resinosa" is the iNaturalist spelling of
# the requested "Liatris spicata var. resinosa".
# Note: missing accuracy is retained unless another filter excludes the record.
if (!"identified_taxon_id" %in% names(raw_data)) {
  raw_data$identified_taxon_id <- NA_integer_
}
validated <- raw_data |>
  dplyr::mutate(
    target_taxon_id = as.integer(unname(taxon_id_overrides[species_code])),
    valid_species = dplyr::if_else(
      !is.na(target_taxon_id) & !is.na(identified_taxon_id),
      identified_taxon_id == target_taxon_id,
      !is.na(identified_name) & !is.na(requested_name) &
        normalize_taxon_name(identified_name) == normalize_taxon_name(requested_name)
    ),
    # Collapse varieties to the binomial for TRUE species richness.
    binomial = sub("^([^ ]+ [^ ]+).*", "\\1", requested_name),
    valid_coords = is.finite(longitude) & is.finite(latitude) &
      longitude >= -180 & longitude <= 180 &
      latitude >= -90 & latitude <= 90,
    keep_record = valid_species & valid_coords &
      (!exclude_obscured | !coordinates_obscured) &
      (is.na(max_accuracy_m) | is.na(positional_accuracy) |
         positional_accuracy <= max_accuracy_m)
  )

quality_report <- validated |>
  dplyr::group_by(species_code) |>
  dplyr::summarise(
    downloaded = dplyr::n(),
    identification_mismatch = sum(!valid_species),
    missing_or_invalid_coords = sum(!valid_coords),
    obscured = sum(coordinates_obscured),
    filtered = sum(keep_record),
    .groups = "drop"
  ) |>
  dplyr::right_join(data.frame(species_code = species_list), by = "species_code") |>
  dplyr::mutate(dplyr::across(
    c(downloaded, identification_mismatch, missing_or_invalid_coords,
      obscured, filtered), ~tidyr::replace_na(.x, 0L)
  ))

# Drop any repeated IDs, then construct sf POINT geometry
clean <- validated |>
  dplyr::filter(keep_record) |>
  dplyr::distinct(observation_id, .keep_all = TRUE) |>
  dplyr::select(-valid_species, -valid_coords, -keep_record, -target_taxon_id)

if (!nrow(clean)) stop("No valid observations to map under current filters.")

points_sf <- sf::st_as_sf(clean, coords = c("longitude", "latitude"),
                          crs = 4326, remove = FALSE)

# Join to counties. A point exactly on a border could match multiple
# polygons: retain one record per observation to avoid double counting.
points_sf <- sf::st_join(
  points_sf, dplyr::select(counties, county_id, county_name),
  join = sf::st_intersects, left = FALSE
) |>
  dplyr::distinct(observation_id, .keep_all = TRUE)

if (!nrow(points_sf)) stop("No downloaded points intersect Florida counties.")

# 7. County richness: DISTINCT BINOMIAL species, not taxa/observations --
# The two L. elegans varieties must not count as additional species.
county_counts <- points_sf |>
  sf::st_drop_geometry() |>
  dplyr::group_by(county_id) |>
  dplyr::summarise(
    richness = dplyr::n_distinct(binomial),
    observations = dplyr::n(), .groups = "drop"
  )
county_richness <- counties |>
  dplyr::left_join(county_counts, by = "county_id") |>
  dplyr::mutate(
    richness = dplyr::coalesce(richness, 0L),
    observations = dplyr::coalesce(observations, 0L),
    county_popup = paste0(
      "<b>", htmltools::htmlEscape(county_name), "</b><br/>",
      "Recorded species: ", richness, " of ",
      length(unique(sub("^([^ ]+ [^ ]+).*", "\\1", unname(species_names)))), "<br/>",
      "Mapped observations: ", observations,
      "<br/><small>Presence reflects iNaturalist sampling, not a complete inventory.</small>"
    )
  )

# 8. Prepare point popups and layer names ---------------------------------
escape <- function(x) {
  x[is.na(x)] <- "Not available"
  htmltools::htmlEscape(as.character(x))
}

make_popup <- function(row) {
  photo <- if (!is.na(row$photo_url) && nzchar(row$photo_url)) {
    paste0('<p><img alt="Observation photo" src="', escape(row$photo_url),
           '" style="max-width:240px;width:100%;"/></p>')
  } else ""
  paste0(
    "<b><i>", escape(row$identified_name), "</i></b><br/>",
    "Observed: ", escape(row$observed_on), "<br/>",
    "Observer: ", escape(row$observer), "<br/>",
    "County: ", escape(row$county_name), "<br/>",
    "Positional accuracy: ",
    if (is.na(row$positional_accuracy)) "Unknown" else
      paste0(round(row$positional_accuracy), " m"), "<br/>",
    photo,
    '<a target="_blank" rel="noopener noreferrer" href="',
    escape(row$observation_url), '">View original iNaturalist record</a>'
  )
}
point_rows <- sf::st_drop_geometry(points_sf)
points_sf$popup_html <- vapply(seq_len(nrow(point_rows)), function(i) {
  make_popup(point_rows[i, , drop = FALSE])
}, character(1))

species_counts <- table(factor(points_sf$species_code, levels = species_list))
layer_names <- stats::setNames(
  paste0(unname(species_names), " (n = ", as.integer(species_counts), ")"),
  species_list
)
active_species <- species_list[as.integer(species_counts) > 0]

# 9. Interactive Leaflet map ----------------------------------------------
richness_palette <- leaflet::colorNumeric(
  palette = "YlGnBu",
  domain = c(0, length(unique(sub("^([^ ]+ [^ ]+).*", "\\1", unname(species_names))))),
  na.color = "#eeeeee"
)

Liatris_map <- leaflet::leaflet(options = leaflet::leafletOptions(
  preferCanvas = TRUE
)) |>
  leaflet::addProviderTiles(leaflet::providers$OpenStreetMap.Mapnik,
                            group = "Street Map") |>
  leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery,
                            group = "Satellite") |>
  leaflet::addPolygons(
    data = county_richness, group = "County Species Richness",
    color = "#555555", weight = 0.6, opacity = 0.8,
    fillColor = ~richness_palette(richness),
    fillOpacity = 0.75, popup = ~county_popup
  ) |>
  leaflet::addPolylines(
    data = sf::st_boundary(counties),
    group = "County Boundaries", color = "#444444", weight = 0.9,
    opacity = 0.8
  )

# Markers are inserted AFTER polygons and boundaries so they stay visible.
for (sp in active_species) {
  one_species <- dplyr::filter(points_sf, species_code == sp)
  Liatris_map <- leaflet::addCircleMarkers(
    Liatris_map, data = one_species,
    group = unname(layer_names[sp]),
    radius = 5, stroke = TRUE, color = "#202020", weight = 0.8,
    fillColor = unname(species_colors[sp]), fillOpacity = 0.85,
    popup = ~popup_html,
    label = ~paste0(identified_name, " — ", county_name)
  )
}

Liatris_map <- Liatris_map |>
  leaflet::addLayersControl(
    baseGroups = c("Street Map", "Satellite"),
    overlayGroups = c("County Boundaries", "County Species Richness",
                      unname(layer_names[active_species])),
    options = leaflet::layersControlOptions(collapsed = FALSE)
  ) |>
  leaflet::addLegend(
    position = "bottomright", pal = richness_palette,
    values = county_richness$richness,
    title = "Species per county", group = "County Species Richness",
    opacity = 0.8
  ) |>
  leaflet::addScaleBar(position = "bottomleft") |>
  leaflet::fitBounds(
    lng1 = as.numeric(fl_bbox["xmin"]),
    lat1 = as.numeric(fl_bbox["ymin"]),
    lng2 = as.numeric(fl_bbox["xmax"]),
    lat2 = as.numeric(fl_bbox["ymax"])
  )

# Hide richness by default; show county outlines and the first species.
Liatris_map <- leaflet::hideGroup(Liatris_map, "County Species Richness")
if (length(active_species) > 1L) {
  Liatris_map <- leaflet::hideGroup(
    Liatris_map, unname(layer_names[active_species[-1]]))
}

# A compact, always-visible species color key, independent of overlays
legend_items <- paste(vapply(species_list, function(sp) {
  paste0(
    '<div style="white-space:nowrap;line-height:1.5">',
    '<span style="display:inline-block;background:', species_colors[[sp]],
    ';border:1px solid #444;width:11px;height:11px;margin-right:6px;"></span>',
    '<i>', escape(unname(species_names[sp])), '</i></div>'
  )
}, character(1)), collapse = "")
Liatris_map <- leaflet::addControl(
  Liatris_map,
  html = paste0(
    '<div style="background:rgba(255,255,255,.95);padding:9px;',
    'border-radius:5px;max-height:240px;overflow-y:auto;',
    'box-shadow:0 1px 6px #777;font-size:11px">',
    '<b>Florida Liatris — species colors</b><br/>',
    legend_items, '</div>'
  ),
  position = "bottomleft"
)

# 10. Save map and research tables ----------------------------------------
# Record taxa that produced no observations (including unresolved names).
taxon_status <- data.frame(
  species_code = species_list,
  scientific_name = unname(species_names),
  downloaded_records = vapply(species_list, function(x) {
    sum(raw_data$species_code == x)
  }, integer(1))
)
utils::write.csv(taxon_status,
                 file.path(output_dir, "taxon_download_status.csv"),
                 row.names = FALSE)

# selfcontained=FALSE is generally more reliable; KEEP the accompanying
# florida_liatris_map_files folder when moving/sharing the HTML map.
htmlwidgets::saveWidget(
  Liatris_map,
  file = file.path(output_dir, "florida_liatris_map.html"),
  selfcontained = FALSE
)
utils::write.csv(sf::st_drop_geometry(points_sf),
                 file.path(output_dir, "liatris_observations.csv"),
                 row.names = FALSE)
utils::write.csv(sf::st_drop_geometry(county_richness) |>
                   dplyr::select(county_name, richness, observations),
                 file.path(output_dir, "county_species_richness.csv"),
                 row.names = FALSE)
utils::write.csv(quality_report,
                 file.path(output_dir, "data_quality_report.csv"),
                 row.names = FALSE)
saveRDS(points_sf, file.path(output_dir, "liatris_points_sf.rds"))

message("Complete: ", nrow(points_sf), " mapped observations across ",
        length(active_species), " species.")
message("Outputs saved to: ", normalizePath(output_dir))
print(quality_report)
print(Liatris_map)
