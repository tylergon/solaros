library(sf)
library(terra)

source("src/utils.r")


suitable_segments <- rast(path(config$output_dir, "suitable_insolation.tif")) |>
    as.polygons() |>
    st_as_sf() |>
    st_cast("POLYGON")


segment_polygons <- st_read(path(config$output_dir, "segments.gpkg"))


c("irr.tif", "terrain.tif")
