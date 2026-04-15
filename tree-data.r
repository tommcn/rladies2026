library(terra)
library(sf)
library(ggplot2)
library(dplyr)
library(tidyterra)
library(RStoolbox)

tree_inventory <- st_read("data/tree-inventory.geojson")

ottawa_boundary <- st_read("data/ottawa-boundary.geojson")
v_ottawa <- vect(ottawa_boundary)


tree_inventory |>
  group_by(SPECIES) |>
  summarise(count = n()) |>
  arrange(desc(count))

tv <- vect(tree_inventory) |>
  mask(v_ottawa)

plot(tv)

m

tv[1,]$X_COORD
tv

plot(tv[1,])
plot(v_ottawa)

class(tv)

crds(tv[1,])

tv <- tv |>
  select(c(DISRDCEN, SPECIES, DBH, PLNTDATE, REPLANT, TNOTES, TRUNCSTRCT, TREATMENT, TREATMENT_YEAR, PROGRAM))

head(tv)

ggplot() +
  geom_sf(data = v_ottawa, color = "blue", fill = NA, alpha = 1) +
  geom_spatvector(data = tv, color = "red", size = 0.5) +
  geom_spatraster(data = m, alpha = 0.5)

crds(tv[1,])

extract(m, tv[1:10,], xy = TRUE)

terra::cellFromXY(m, c(446700,5031120))

m

m <- merge(tv, m, filename = "data/merged.tif")
