library(tidyverse)
library(sf)
library(terra)
library(camcorder)

source(here::here("2026/R/helpers.R"))

dir_data <- file.path(dir_2026, "data")

view <- map_box_view(c(648185, 6638624), 12000)
view_sf <- st_as_sfc(view)

# One NYKO 2023 layer from Uppsala kommun's map service, cached by day 28
nyko_layer <- function(layer, file) {
  path <- file.path(dir_data, file)
  if (!file.exists(path)) download.file(str_glue("https://kartportal.uppsala.se/mapping/rest/services/iExternaKartan/BefolkningPolitik/MapServer/{layer}/query?where=1%3D1&outFields=*&outSR=3006&f=geojson"), path, quiet = TRUE)
  st_set_crs(read_sf(path), crs_se)
}

# Footways and paths signed for bikes, which OSM tags apart from highway=cycleway
bike_paths_rds <- file.path(dir_data, "osm-bike-paths-city.rds")

if (!file.exists(bike_paths_rds)) {
  osmdata::opq(c(17.55, 59.8, 17.76, 59.9), timeout = 300) |>
    osmdata::add_osm_feature("highway", c("footway", "path")) |>
    osmdata::add_osm_feature("bicycle", "designated") |>
    osmdata::osmdata_sf() |>
    saveRDS(bike_paths_rds)
}

# Grade along each bike path: points every 25 m on the path, the height difference between
# neighbors on Lantmäteriet's 1 m ground model (tiles downloaded by day 5), written into
# 5 m cells. Bridges and tunnels are left out, since the ground model has the river or the
# street below them.
step <- 25
grade_tif <- file.path(dir_data, "bike-network-grade-uppsala-5m.tif")

if (!file.exists(grade_tif)) {
  dtm <- vrt(list.files(file.path(dir_data, "dem", "lm-dtm"), "tif$", full.names = TRUE))
  crs(dtm) <- "EPSG:3006"

  cycleways <- bind_rows(readRDS(file.path(dir_data, "osm-cycleways-city.rds"))$osm_lines, readRDS(bike_paths_rds)$osm_lines) |>
    select(osm_id, any_of(c("bridge", "tunnel"))) |>
    filter(!bridge %in% "yes", is.na(tunnel) | tunnel == "no") |>
    st_transform(crs_se) |>
    st_crop(view) |>
    st_cast("MULTILINESTRING") |>
    st_cast("LINESTRING") |>
    mutate(line = row_number()) |>
    filter(as.numeric(st_length(geometry)) >= step)

  points <- cycleways |>
    mutate(geometry = st_line_sample(geometry, density = 1 / step)) |>
    st_cast("POINT") |>
    mutate(z = terra::extract(dtm, vect(geometry))[, 2])

  segments <- points |>
    mutate(x = st_coordinates(geometry)[, 1], y = st_coordinates(geometry)[, 2]) |>
    st_drop_geometry() |>
    mutate(grade = abs(lead(z) - z) / step * 100, x_end = lead(x), y_end = lead(y), .by = line) |>
    filter(!is.na(grade))

  segment_lines <- st_sfc(pmap(select(segments, x, y, x_end, y_end), \(x, y, x_end, y_end) st_linestring(rbind(c(x, y), c(x_end, y_end)))), crs = crs_se)

  template <- rast(ext(view[["xmin"]], view[["xmax"]], view[["ymin"]], view[["ymax"]]), resolution = 5, crs = "EPSG:3006")
  grade <- rasterize(vect(st_sf(grade = segments$grade, geometry = segment_lines)), template, field = "grade", fun = "max", touches = TRUE)
  writeRaster(grade, grade_tif)
}

# Each path is widened to 35 m, seven cells, so it stays visible at full size
cells <- rast(grade_tif) |>
  focal(w = 7, fun = "max", na.policy = "all", na.rm = TRUE) |>
  as.data.frame(xy = TRUE, na.rm = TRUE) |>
  set_names(c("x", "y", "grade"))

roads <- readRDS(file.path(dir_data, "osm-roads-city.rds"))$osm_lines |>
  st_transform(crs_se) |>
  st_crop(view)

water_osm <- readRDS(file.path(dir_data, "osm-water-city.rds"))
river <- water_osm$osm_lines |>
  filter(waterway == "river") |>
  st_transform(crs_se) |>
  st_buffer(8) |>
  select(osm_id)
water <- bind_rows(select(water_osm$osm_polygons, osm_id), select(water_osm$osm_multipolygons, osm_id)) |>
  st_transform(crs_se) |>
  bind_rows(river) |>
  st_filter(view_sf)

# District names for orientation
districts <- c("Centrum", "Luthagen", "Svartbäcken", "Gränby", "Årsta", "Stenhagen", "Flogsta Ekeby", "Eriksberg", "Gottsunda", "Sävja")

labels <- nyko_layer(3, "nyko3-2023.geojson") |>
  filter(N3Namn23 %in% districts) |>
  st_point_on_surface() |>
  mutate(label = str_remove(N3Namn23, " Ekeby"))

clr_grade <- c("#ECD39E", "#E8B65A", clr_accent, "#B5541A", "#8A3A16")

# Rounded legend background, since element_rect has no corner radius
element_rect_round <- S7::new_class("element_rect_round", parent = element_rect, properties = list(r = S7::class_any))
S7::method(element_grob, element_rect_round) <- function(element, x = 0.5, y = 0.5, width = 1, height = 1, ...) grid::roundrectGrob(x, y, width, height, r = element@r, gp = grid::gpar(fill = element@fill, col = NA))

gg_record(here::here("30daymap-temp"), width = map_box$width, height = map_box$height, units = "in", dpi = 320)

p <- ggplot() +
  geom_sf(data = water, fill = clr_water, color = NA) +
  geom_sf(data = roads, color = clr_text2, linewidth = 0.1, alpha = 0.3) +
  geom_raster(data = cells, aes(x, y, fill = grade)) +
  shadowtext::geom_shadowtext(data = labels, aes(geometry = geometry, label = label), stat = "sf_coordinates", family = f1, size = 4.2, color = clr_text, bg.color = clr_bg, bg.r = 0.15) +
  scale_fill_stepsn(colors = clr_grade, breaks = c(1, 2, 3, 4, 6), limits = c(0, 8), oob = scales::squish, labels = \(x) str_c(x, "%"), name = "Grade along the path") +
  guides(fill = guide_colorsteps(barwidth = unit(14, "lines"), barheight = unit(0.6, "lines"), direction = "horizontal", even.steps = TRUE, show.limits = TRUE)) +
  coord_map_box(view) +
  theme_map() +
  theme(panel.background = element_rect(fill = clr_land, color = NA), legend.position.inside = c(0.98, 0.98), legend.justification.inside = c(1, 1), legend.background = element_rect_round(fill = alpha(clr_bg, 0.9), r = unit(10, "pt")), legend.margin = margin(8, 24, 8, 24))

save_map(p, here::here("2026/29-raster/29-raster-ride-effort.png"),
  title = "Uppsala's bike paths \\ are almost flat",
  subtitle = "Grade every 25 m along 374 km of bike paths. \\ Nearly four in five kilometers are under 2%",
  caption = caption_src("Lantmäteriet, OpenStreetMap")
)
