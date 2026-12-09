# Workshop 4: Spatial Data in R
# Author: Amal Shahanas

library(tidyverse)
library(sf)
library(terra)
library(leaflet)
library(tmap)

# Import copepod data
copepods <- read_csv(
  "data/workshop4/data-for-course/copepods_raw.csv"
)

# Inspect the dataset
glimpse(copepods)
# Convert copepod data into spatial points
copepods_sf <- copepods %>%
  filter(!is.na(longitude), !is.na(latitude)) %>%
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326
  )

# Display spatial points
plot(st_geometry(copepods_sf))
# Create an interactive map
leaflet(copepods_sf) %>%
  addTiles() %>%
  addCircleMarkers(
    radius = 2,
    color = "blue",
    stroke = FALSE,
    fillOpacity = 0.6
  )

# Load sea surface temperature data
sst <- rast(
  "data/workshop4/data-for-course/spatial-data/MeanAVHRRSST/MeanAVHRRSST.grd"
)

# Plot sea surface temperature
plot(sst, main = "Mean Sea Surface Temperature")
# Overlay copepod sampling locations on SST
plot(sst, main = "Copepod Sampling Locations and SST")

plot(
  st_geometry(st_transform(copepods_sf, crs(sst))),
  add = TRUE,
  col = "black",
  pch = 16,
  cex = 0.3
)
# Match sampling locations to the SST coordinate system
copepods_sst <- st_transform(copepods_sf, crs(sst))

# Extract temperature at each sampling location
temperature <- terra::extract(sst, vect(copepods_sst))

# Add temperature to the copepod dataset
copepods_sst$SST <- temperature[[2]]

# Inspect the combined dataset
glimpse(copepods_sst)
# Compare temperature and species richness
ggplot(st_drop_geometry(copepods_sst),
       aes(x = SST, y = richness_raw)) +
  geom_point(alpha = 0.3, colour = "steelblue") +
  geom_smooth(method = "lm", colour = "red") +
  labs(
    title = "Copepod Richness and Ocean Temperature",
    x = "Sea Surface Temperature (°C)",
    y = "Copepod Species Richness"
  ) +
  theme_minimal()
# Calculate Pearson correlation
cor(
  copepods_sst$SST,
  copepods_sst$richness_raw,
  use = "complete.obs",
  method = "pearson"
)
# Linear regression analysis
model <- lm(
  richness_raw ~ SST,
  data = st_drop_geometry(copepods_sst)
)

summary(model)
# Save the scatter plot
ggsave(
  "outputs/workshop4_richness_temperature.png",
  width = 8,
  height = 6,
  dpi = 300
)
# Save the spatial map
png(
  "outputs/workshop4_sst_map.png",
  width = 2400,
  height = 1800,
  res = 300
)

plot(sst, main = "Copepod Sampling Locations and SST")

plot(
  st_geometry(copepods_sst),
  add = TRUE,
  col = "black",
  pch = 16,
  cex = 0.3
)

dev.off()
# Export the combined dataset
write_csv(
  st_drop_geometry(copepods_sst),
  "outputs/workshop4_copepods_sst.csv"
)# Create a thematic species richness map
tmap_mode("plot")

richness_map <- tm_shape(copepods_sf) +
  tm_dots(
    fill = "richness_raw",
    size = 0.05
  )

print(richness_map)
# Improve the species richness map
richness_map <- tm_shape(copepods_sf) +
  tm_dots(
    fill = "richness_raw",
    size = 0.12,
    fill.scale = tm_scale_intervals(
      values = "brewer.yl_or_rd"
    ),
    fill.legend = tm_legend(
      title = "Species Richness"
    )
  ) +
  tm_title("Copepod Species Richness")

print(richness_map)

# Save the thematic map
tmap_save(
  richness_map,
  "outputs/workshop4_richness_map.png",
  width = 8,
  height = 6,
  units = "in",
  dpi = 300
)

# Load geographical boundary layers
australia <- st_read(
  "data/workshop4/data-for-course/spatial-data/Aussie/Aussie.shp"
)

shelf <- st_read(
  "data/workshop4/data-for-course/spatial-data/aus_shelf/aus_shelf.shp"
)

# Match coordinate systems
australia <- st_transform(australia, 4326)
shelf <- st_transform(shelf, 4326)

# Display Australian boundaries
plot(st_geometry(australia))
# Create a combined thematic map
final_map <- tm_shape(shelf) +
  tm_polygons(fill = "lightblue") +
  tm_shape(australia) +
  tm_polygons(fill = "grey85") +
  tm_shape(copepods_sf, is.main = TRUE) +
  tm_dots(
    fill = "richness_raw",
    size = 0.15,
    fill.scale = tm_scale_intervals(
      values = "brewer.yl_or_rd"
    ),
    fill.legend = tm_legend(
      title = "Species Richness"
    )
  ) +
  tm_title("Spatial Distribution of Copepod Richness")

print(final_map)
# Adjust the map extent
final_map <- final_map +
  tm_shape(copepods_sf, bbox = st_bbox(
    c(xmin = 90, ymin = -70,
      xmax = 180, ymax = -5),
    crs = st_crs(4326)
  )) +
  tm_dots(fill_alpha = 0, col_alpha = 0)

# Save the final map
tmap_save(
  final_map,
  "outputs/workshop4_final_map.png",
  width = 10,
  height = 8,
  units = "in",
  dpi = 300
)
# Correct the geographical extent
final_map <- tm_shape(
  shelf,
  bbox = st_bbox(
    c(xmin = 85, ymin = -72,
      xmax = 180, ymax = -5),
    crs = st_crs(4326)
  ),
  is.main = TRUE
) +
  tm_polygons(fill = "lightblue") +
  tm_shape(australia) +
  tm_polygons(fill = "grey85") +
  tm_shape(copepods_sf) +
  tm_dots(
    fill = "richness_raw",
    size = 0.2,
    fill.scale = tm_scale_intervals(
      values = "brewer.yl_or_rd"
    ),
    fill.legend = tm_legend(
      title = "Species Richness"
    )
  ) +
  tm_title("Spatial Distribution of Copepod Richness")

print(final_map)

tmap_save(
  final_map,
  "outputs/workshop4_final_map.png",
  width = 10,
  height = 8,
  units = "in",
  dpi = 300
)
# Final geographical richness map
p <- ggplot() +
  geom_sf(data = shelf, fill = "lightblue") +
  geom_sf(data = australia, fill = "grey85") +
  geom_sf(
    data = copepods_sf,
    aes(colour = richness_raw),
    size = 0.5
  ) +
  scale_colour_viridis_c(name = "Species richness") +
  coord_sf(
    xlim = c(85, 180),
    ylim = c(-72, -5),
    expand = FALSE
  ) +
  labs(title = "Spatial Distribution of Copepod Richness") +
  theme_minimal()

print(p)

ggsave(
  "outputs/workshop4_final_map.png",
  plot = p,
  width = 10,
  height = 8,
  dpi = 300
)