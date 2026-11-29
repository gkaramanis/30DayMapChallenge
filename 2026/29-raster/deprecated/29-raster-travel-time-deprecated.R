library(tidyverse)
library(sf)
library(terra)
library(camcorder)

options(java.parameters = "-Xmx6G")
library(r5r)

source(here::here("2026/R/helpers.R"))

dir_data <- file.path(dir_2026, "data")
dir.create(dir_data, showWarnings = FALSE, recursive = TRUE)

bb_kommun <- c(17.15, 59.60, 18.15, 60.20)

# Evaluate expr once and cache the result as rds in data/
cached <- function(name, expr) {
  path <- file.path(dir_data, paste0(name, ".rds"))
  if (file.exists(path)) return(readRDS(path))
  out <- expr
  saveRDS(out, path)
  out
}

# features: named list of key = values, e.g. list(amenity = "cafe", shop = "bakery").
# Each key is queried separately and the results combined (OR). NA means any value.
osm_get <- function(name, bb, features) {
  cached(paste0("osm-", name), {
    res <- imap(features, function(value, key) {
      q <- osmdata::opq(bb, timeout = 600)
      q <- if (all(is.na(value))) osmdata::add_osm_feature(q, key) else osmdata::add_osm_feature(q, key, value)
      osmdata::osmdata_sf(q)
    })
    do.call(c, unname(res))
  })
}

osm_boundary <- function(name, admin_level, bb) {
  cached(paste0("boundary-", janitor::make_clean_names(name)), {
    osmdata::opq(bb, timeout = 300) |>
      osmdata::add_osm_feature("boundary", "administrative") |>
      osmdata::add_osm_feature("admin_level", admin_level) |>
      osmdata::add_osm_feature("name", name) |>
      osmdata::osmdata_sf() |>
      pluck("osm_multipolygons") |>
      select(name) |>
      st_make_valid()
  })
}

uppsala_kommun <- function() osm_boundary("Uppsala kommun", "7", bb_kommun)

# Water and roads for base maps
osm_water <- function(bb = bb_city, name = "water-city") {
  w <- osm_get(name, bb, list(natural = "water", waterway = "river"))
  bind_rows(w$osm_polygons |> select(osm_id), w$osm_multipolygons |> select(osm_id), w$osm_lines |> filter(waterway == "river") |> st_transform(crs_se) |> st_buffer(8) |> st_transform(4326) |> select(osm_id)) |>
    st_transform(crs_se)
}

# Keys from https://developer.trafiklab.se, stored in ~/.Renviron:
# TRAFIKLAB_GTFS_REGIONAL_KEY, TRAFIKLAB_GTFS_SWEDEN_KEY
gtfs_download <- function(url, file) {
  path <- file.path(dir_data, file)
  if (!file.exists(path)) {
    download.file(url, path, mode = "wb", headers = c("Accept-Encoding" = "gzip"))
  }
  path
}

ul_gtfs_path <- function() {
  key <- Sys.getenv("TRAFIKLAB_GTFS_REGIONAL_KEY")
  stopifnot("Set TRAFIKLAB_GTFS_REGIONAL_KEY" = key != "" || file.exists(file.path(dir_data, "ul.zip")))
  gtfs_download(paste0("https://opendata.samtrafiken.se/gtfs/ul/ul.zip?key=", key), "ul.zip")
}

ul_gtfs <- function() tidytransit::read_gtfs(ul_gtfs_path())

# service_ids running on a date, from calendar and calendar_dates
services_on <- function(gtfs, on) {
  day <- c("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")[lubridate::wday(on, week_start = 1)]
  ids <- character()
  if (!is.null(gtfs$calendar) && nrow(gtfs$calendar) > 0) {
    ids <- gtfs$calendar |>
      filter(start_date <= on, end_date >= on, .data[[day]] == 1) |>
      pull(service_id)
  }
  if (!is.null(gtfs$calendar_dates)) {
    cd <- gtfs$calendar_dates |> filter(date == on)
    ids <- union(setdiff(ids, cd$service_id[cd$exception_type == 2]), cd$service_id[cd$exception_type == 1])
  }
  ids
}


gg_record(here::here("30daymap-temp"), width = map_box$width, height = map_box$height, units = "in", dpi = 320)

# Same r5r folder as day 3: data/r5 with uppsala.osm.pbf and ul.zip
dir_r5 <- file.path(dir_data, "r5")
file.copy(ul_gtfs_path(), file.path(dir_r5, "ul.zip"), overwrite = FALSE)
stopifnot("Put uppsala.osm.pbf in data/r5" = file.exists(file.path(dir_r5, "uppsala.osm.pbf")))
r5 <- build_network(dir_r5)

kommun <- uppsala_kommun() |> st_transform(crs_se)

# 250 m pixels over the kommun
template <- rast(ext(vect(kommun)), resolution = 250, crs = paste0("EPSG:", crs_se))
cells <- as_tibble(xyFromCell(template, seq_len(ncell(template)))) |>
  mutate(id = as.character(row_number())) |>
  st_as_sf(coords = c("x", "y"), crs = crs_se, remove = FALSE) |>
  st_filter(kommun)

dest <- cells |>
  st_transform(4326) |>
  mutate(lon = st_coordinates(geometry)[, 1], lat = st_coordinates(geometry)[, 2]) |>
  st_drop_geometry() |>
  select(id, lon, lat)

origin <- data.frame(id = "centralen", lat = 59.8586, lon = 17.6459)
# The subtitle says weekday, and Sunday 29 is not one, so the Friday before
departure <- as.POSIXct("2026-11-27 08:00:00", tz = "Europe/Stockholm")

tt <- travel_time_matrix(r5, origins = origin, destinations = dest, mode = c("WALK", "TRANSIT"), departure_datetime = departure, max_trip_duration = 120)

cells <- cells |>
  st_drop_geometry() |>
  left_join(tt |> select(id = to_id, minutes = travel_time_p50), by = "id")

water <- osm_water(bb_kommun, "water-kommun")

p <- ggplot() +
  geom_raster(data = cells |> filter(!is.na(minutes)), aes(x, y, fill = minutes)) +
  geom_sf(data = st_crop(water, kommun), fill = clr_water, color = NA) +
  geom_sf(data = kommun, fill = NA, color = clr_text2, linewidth = 0.3) +
  scale_fill_steps(low = clr_accent, high = clr_accent2, breaks = seq(15, 105, 15), limits = c(0, 120), guide = guide_coloursteps(theme = theme(legend.key.width = unit(5, "in"), legend.key.height = unit(0.8, "lines")))) +
  coord_map_box(st_bbox(kommun)) +
  labs(fill = "Minutes") +
  theme_map() +
  theme(panel.background = element_rect(fill = clr_land, color = NA))

save_map(p, here::here("2026/29-raster/29-raster-travel-time.png"), title = "Minutes from Uppsala C", subtitle = "Travel time by bus and on foot, leaving at 08:00 \\ on a weekday, in 250 m pixels", caption = caption_src("UL GTFS via Trafiklab, OpenStreetMap"))

stop_r5(r5)
