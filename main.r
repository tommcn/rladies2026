library(terra)
library(sf)
library(ggplot2)

ottawa_boundary <- st_read("data/Region_de_la_Capitale_Nationale.geojson")
v_ottawa <- vect(ottawa_boundary)
temp <- rast("data/ST_B10-2.TIF")

temp

temp_kelvin <- temp * 0.00341802 + 149
temp_celsius <- temp_kelvin - 273.15

if (terra::crs(v_ottawa) != terra::crs(temp_celsius)) {
  v_ottawa <- terra::project(v_ottawa, terra::crs(temp_celsius))
}


temp_ottawa <- crop(temp_celsius, v_ottawa)

temp_df <- as.data.frame(temp_ottawa, xy = TRUE)
head(temp_df)
names(temp_df) <- c("x", "y", "temperature_celsius")

ggplot(temp_df) +
  geom_raster(aes(x = x, y = y, fill = temperature_celsius)) +
  scale_fill_viridis_c()

dir("data/downloads", pattern = "*_MTL.txt", full.names = TRUE)
