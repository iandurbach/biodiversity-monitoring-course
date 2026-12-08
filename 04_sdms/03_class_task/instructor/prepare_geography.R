# Instructor only: prepare the real boundary and terrain. Run from repo root.
# Students do not run this script. Required package: terra.
library(terra)

# OpenStreetMap boundary, simplified to 0.0001 degree by Nominatim.
# Source geometry: https://www.openstreetmap.org/relation/15580081
# Export: https://nominatim.openstreetmap.org/lookup?osm_ids=R15580081&format=json&polygon_geojson=1&polygon_threshold=0.0001
# The geometry is supplied as ala_archa.geojson (see ../DATA_SOURCES.md).
park <- project(vect("04_sdms/class_task/instructor/ala_archa.geojson"), "EPSG:32643")
writeVector(park, "04_sdms/class_task/ala_archa.shp", overwrite = TRUE)

# Terrain Tiles: global elevation data hosted on AWS, no account needed.
download.file("https://s3.amazonaws.com/elevation-tiles-prod/skadi/N42/N42E074.hgt.gz",
              file.path(tempdir(), "N42E074.hgt.gz"), mode = "wb")
# Uncompress the HGT tile using base R.
compressed <- gzfile(file.path(tempdir(), "N42E074.hgt.gz"), "rb")
writeBin(readBin(compressed, "raw", n = 30000000),
         file.path(tempdir(), "N42E074.hgt"))
close(compressed)
dem <- rast(file.path(tempdir(), "N42E074.hgt"))
dem <- crop(dem, buffer(project(park, "EPSG:4326"), 1000))
# Slope is calculated at 100 m, then averaged to the teaching grid.
dem <- project(dem, "EPSG:32643", res = 100, method = "bilinear")
slope <- terrain(dem, "slope", unit = "degrees")
env <- c(aggregate(dem, 5, mean), aggregate(slope, 5, mean))
env[[1]] <- env[[1]] / 1000
names(env) <- c("elev_km", "slope_deg")
env <- mask(crop(env, park), park, touches = FALSE)
writeRaster(env, "04_sdms/class_task/instructor/terrain.tif", overwrite = TRUE)

# One table row per retained 500 m cell, with UTM coordinates in metres.
grid <- as.data.frame(env, xy = TRUE, cells = TRUE, na.rm = TRUE)
names(grid)[1] <- "cell_id"
grid$elev_km <- round(grid$elev_km, 3)
grid$slope_deg <- round(grid$slope_deg, 1)
write.csv(grid, "04_sdms/class_task/environment_grid.csv", row.names = FALSE)
# GIS users can inspect the same two covariates as polygon attributes.
writeVector(as.polygons(env, aggregate = FALSE),
            "04_sdms/class_task/instructor/terrain_cells.shp", overwrite = TRUE)
