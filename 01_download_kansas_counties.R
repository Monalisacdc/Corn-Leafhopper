library(tigris)
library(sf)
library(dplyr)

dir.create("data", showWarnings = FALSE)

# Optional: cache downloaded shapefiles locally
options(tigris_use_cache = TRUE)

# Download Kansas counties
counties_ks <- tigris::counties(
  state = "KS",
  cb = TRUE,
  year = 2024
) |>
  st_transform(4326) |>
  rename(county = NAME) |>
  select(county, GEOID, geometry)

# Save as GeoJSON
st_write(
  counties_ks,
  "data/kansas_counties.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)

cat("Saved file: data/kansas_counties.geojson\n")

