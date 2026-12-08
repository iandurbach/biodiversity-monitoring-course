# Run from 04_sdms: Rscript code/simulate_monitor_sdm_data.R
# Fictional desert-monitor presence-background example, independent of the
# distance-sampling example. No actual occurrence, climate or survey boundary.
# BIO6 and BIO12 follow WorldClim variable definitions, but every value is
# generated here. A deliberately strong climate association is a teaching
# assumption, not an estimated relationship for Varanus griseus.
library(terra)
set.seed(42026)
monitor_dir <- "data/monitor_sdm"
dir.create(monitor_dir, recursive=TRUE, showWarnings=FALSE)
r <- rast(ncols=100, nrows=80, xmin=500000, xmax=600000,
          ymin=4300000, ymax=4380000, crs="EPSG:32643")
xy <- xyFromCell(r, 1:ncell(r))
x <- (xy[,1]-500000)/1000
y <- (xy[,2]-4300000)/1000
# An irregular hypothetical survey region, with no ecological boundary claim.
boundary_xy <- cbind(c(5,30,78,97,90,58,20,2,5)*1000+500000,
                     c(10,2,5,30,73,78,68,40,10)*1000+4300000)
region <- vect(boundary_xy, type="polygons", crs=crs(r))
region$label <- "Simulated survey region"
region_mask <- rasterize(region, r, field=1, background=NA)
names(region_mask) <- "survey_region"
# Repeated climatic gradients let geographically separate blocks contain a
# range of climates. Spatial holdout remains fixed before fitting/evaluation.
bio6 <- -5 + 8*sin(2*pi*x/45) + 2*cos(2*pi*y/35)
bio12 <- 150 + 3*y + 70*cos(x/9)
climate <- c(r,r)
names(climate) <- c("bio6","bio12")
values(climate) <- cbind(bio6,bio12)
climate <- mask(climate,region_mask)
# Relative recording intensity: warm winters and low rainfall, with an
# intermediate optimum. Constant recording effort and detection are assumed.
# Presences are conditional on a fixed record budget, not a census of occupied
# cells. This surface must never be used as a fitted-model predictor.
intensity <- exp(-0.5*((bio6-1.5)/2.5)^2 -
                 0.5*((bio12-180)/65)^2)
pool <- which(!is.na(values(region_mask,mat=FALSE)))
cells <- sample(pool,300,replace=TRUE,prob=intensity[pool])
points_utm <- vect(xy[cells,],type="points",crs=crs(r))
ll <- crds(project(points_utm,"EPSG:4326"))
raw <- data.frame(record_id=sprintf("MON%03d",seq_along(cells)),
                  longitude=ll[,1],latitude=ll[,2],year=2025,
                  season="spring",verified=TRUE,uncertainty_m=50,
                  method="verified_sighting",synthetic=TRUE)
write.csv(raw,file.path(monitor_dir,"records.csv"),row.names=FALSE)
writeRaster(climate,file.path(monitor_dir,"bioclim.tif"),overwrite=TRUE)
writeRaster(region_mask,file.path(monitor_dir,"region_mask.tif"),overwrite=TRUE)
writeVector(region,file.path(monitor_dir,"survey_region.gpkg"),overwrite=TRUE)
truth <- r
values(truth) <- intensity
truth <- mask(truth,region_mask)
names(truth) <- "relative_recording_intensity"
writeRaster(truth,file.path(monitor_dir,"simulation_truth.tif"),overwrite=TRUE)
writeLines(c("SIMULATED desert-monitor SDM teaching inputs.",
 "Not observations, climate data or a boundary for a real locality.",
 "CRS: EPSG:32643; 100 x 80 cells; 1 km cell size.",
 "records.csv: 300 verified simulated spring sightings, with duplicates.",
 "bioclim.tif: BIO6 (minimum temperature of coldest month, degrees C)",
 "and BIO12 (annual precipitation, mm); synthetic climate summaries.",
 "survey_region.gpkg: an irregular fictional polygon.",
 "region_mask.tif: 1 inside the polygon; NA outside.",
 "Presences sampled with replacement under uniform recording effort.",
 "Generating association: Gaussian intensity centred on BIO6=1.5 C",
 "and BIO12=180 mm, with widths 2.5 C and 65 mm respectively.",
 "These optima are teaching assumptions, not species knowledge.",
 "simulation_truth.tif: relative RECORDING intensity for simulation audit",
 "only; never supply it to an SDM as a predictor or an occupancy estimate.",
 "Fixed holdout: training x < 550000; test x >= 552000; 2 km buffer.",
 "Regenerate: Rscript code/simulate_monitor_sdm_data.R; seed 42026."),
 file.path(monitor_dir,"README.txt"))
cat("Monitor records:",nrow(raw),"; distinct presence cells:",
    length(unique(cells)),"; polygon cells:",length(pool),"\n")
