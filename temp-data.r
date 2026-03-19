library(terra)
library(sf)
library(ggplot2)
library(dplyr)
library(tidyterra)
library(RStoolbox)

ottawa_boundary <- st_read("data/ottawa-boundary.geojson")
v_ottawa <- vect(ottawa_boundary)
v_ottawa <- project(v_ottawa, crs(rast("data/ST_B10-2.TIF")))

data_folder <- "data/downloads"

files <- dir(data_folder, pattern = "*_MTL.txt", full.names = TRUE)
prefixes <- gsub("_MTL.txt", "", files)

meta_fnames <- paste0(prefixes, "_MTL.txt")
data_fnames <- paste0(prefixes, "_ST_B10.TIF")

files_df <- data.frame(
  MTL = meta_fnames,
  TIF = data_fnames
)

fs <- files_df$MTL
fs <- lapply(fs, readMeta, raw = TRUE)

mt <- data.frame(
  spacecraft_id = sapply(fs, function(m) m$IMAGE_ATTRIBUTES["SPACECRAFT_ID", ]),
  cloud_cover = sapply(fs, function(m) m$IMAGE_ATTRIBUTES["CLOUD_COVER", ]),
  cloud_cover_land = sapply(fs, function(m) {
    m$IMAGE_ATTRIBUTES["CLOUD_COVER_LAND", ]
  }),
  date_acquired = sapply(fs, function(m) m$IMAGE_ATTRIBUTES["DATE_ACQUIRED", ]),
  scene_center_time = sapply(fs, function(m) {
    m$IMAGE_ATTRIBUTES["SCENE_CENTER_TIME", ]
  })
)

data <- data.frame(
  metadata_fname = files_df$MTL,
  data_fname = files_df$TIF,
  spacecraft_id = mt$spacecraft_id,
  cloud_cover = mt$cloud_cover,
  cloud_cover_land = mt$cloud_cover_land,
  timestamp = paste(mt$date_acquired, mt$scene_center_time)
)
data$timestamp <- as.POSIXct(data$timestamp, format = "%Y-%m-%d %H:%M:%OS")

min_year <- min(format(data$timestamp, "%Y"))
max_year <- max(format(data$timestamp, "%Y"))

y2020f <- data |>
  arrange(desc(timestamp)) |>
  filter(format(timestamp, "%Y") == "2020") |>
  select(data_fname, timestamp, cloud_cover, cloud_cover_land) |>
  head()

rasters <- sapply(y2020f$data_fname, rast)
rasters <- sapply(rasters, function(r) crop(r, v_ottawa))
rasters <- sapply(rasters, function(r) r * 0.00341802 + 149 - 273.15)

coll <- sprc(rasters)
m <- mosaic(coll) |>
  mask(v_ottawa)
plot(m)

coll

y2020f

m

varnames(m) <- "temperature"
names(m) <- "temperature"


plot(crop(m, v_ottawa, mask=TRUE))
plot(v_ottawa, add = TRUE)

head(m[1,])

y2020f$timestamp

ggplot() +
  geom_spatraster(data = m) +
  geom_sf(data = v_ottawa, color = "blue", fill = NA, alpha = 1) +
  labs(
    title = "Landsat 8 Surface Temperature (2020)",
    x = "Longitude",
    y = "Latitude"
  ) +
  scale_fill_viridis_c(name = "Temperature (°C)", option = "magma") +
  theme_minimal()
