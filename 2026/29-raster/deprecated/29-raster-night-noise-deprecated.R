library(tidyverse)
library(sf)
library(terra)

source(here::here("2026", "R", "helpers.R"))

dir_data <- file.path(dir_2026, "data")

centre <- c(648185, 6638624)
view <- map_box_view(centre, 14000)
view_ext <- ext(view[["xmin"]], view[["xmax"]], view[["ymin"]], view[["ymax"]])

# Lower bound of each Lnight band in dB
bands <- c(LnightLowerThan40 = 35, Lnight4044 = 40, Lnight4549 = 45, Lnight5054 = 50, Lnight5559 = 55, Lnight6064 = 60, Lnight6569 = 65, LnightGreaterThan70 = 70)

path_noise <- file.path(dir_data, "eea-noise-2022-lnight-uppsala-city-20m.tif")

if (!file.exists(path_noise)) {
  noise <- readRDS(file.path(dir_data, "eea-noise-2022-lnight-uppsala-city-road.rds")) |>
    mutate(db = bands[category]) |>
    st_transform(crs_se) |>
    st_make_valid()
  template <- rast(view_ext, resolution = 20, crs = paste0("EPSG:", crs_se))
  noise_r <- rasterize(vect(noise), template, field = "db", fun = "max")
  names(noise_r) <- "db"
  writeRaster(noise_r, path_noise)
}

noise_r <- rast(path_noise)

cells <- as.data.frame(noise_r, xy = TRUE, na.rm = TRUE)

roads <- readRDS(file.path(dir_data, "osm-roads-city.rds"))$osm_lines |>
  st_transform(crs_se) |>
  st_crop(view)

p <- ggplot() +
  geom_raster(data = cells, aes(x, y, fill = db)) +
  geom_sf(data = roads, color = "white", linewidth = 0.15) +
  scale_fill_viridis_c(option = "inferno", direction = -1, limits = c(35, 70)) +
  coord_map_box(view) +
  theme_map() +
  theme(panel.background = element_rect(fill = "grey20", color = NA))

ggsave(here::here("2026", "29-raster", "alternatives", "29-raster-night-noise.png"), p, width = map_box$width, height = map_box$height, dpi = 150)
