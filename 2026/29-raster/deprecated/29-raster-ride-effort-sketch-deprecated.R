library(tidyverse)
library(sf)
library(terra)

source(here::here("2026", "R", "helpers.R"))

dir_data <- file.path(dir_2026, "data")

centre <- c(648185, 6638624)
view <- map_box_view(centre, 12000)
view_ext <- ext(view[["xmin"]], view[["xmax"]], view[["ymin"]], view[["ymax"]])

# Slope in degrees from the 6 m Copernicus DEM, aggregated to 18 m
path_slope <- file.path(dir_data, "slope-uppsala-city-18m.tif")

if (!file.exists(path_slope)) {
  dem <- rast(file.path(dir_data, "dem", "copernicus-glo30-uppsala.tif")) |>
    crop(view_ext + 600) |>
    aggregate(fact = 3, fun = "mean")
  slope <- terrain(dem, v = "slope", unit = "degrees")
  writeRaster(slope, path_slope)
}

slope <- rast(path_slope) |>
  crop(view_ext)

cycleways <- readRDS(file.path(dir_data, "osm-cycleways-city.rds"))$osm_lines |>
  st_transform(crs_se) |>
  st_crop(view)

# Distance in metres to the nearest cycleway
lines_r <- rasterize(vect(cycleways), slope, field = 1)
dist_cycle <- distance(lines_r)

# Effort: slope, kept within 150 m of a cycleway
effort <- mask(slope, dist_cycle <= 150, maskvalues = FALSE)

cells <- as.data.frame(effort, xy = TRUE, na.rm = TRUE) |>
  set_names(c("x", "y", "slope"))

p <- ggplot() +
  geom_raster(data = cells, aes(x, y, fill = slope)) +
  geom_sf(data = cycleways, color = "black", linewidth = 0.1) +
  scale_fill_viridis_c(option = "magma", direction = -1, limits = c(0, 6), oob = scales::squish) +
  coord_map_box(view) +
  theme_map()

ggsave(here::here("2026", "29-raster", "alternatives", "29-raster-ride-effort.png"), p, width = map_box$width, height = map_box$height, dpi = 150)
