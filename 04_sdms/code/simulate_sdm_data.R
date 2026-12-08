# Run from 04_sdms: Rscript code/simulate_sdm_data.R
# Original teaching simulation. No real records, rivers or habitat measurements.
# All spatial files share a synthetic 500 m grid in EPSG:32643 (UTM 43N).
# Coordinates place the schematic near southern Kyrgyzstan, but DO NOT depict it.
library(terra)
set.seed(41026)
dir.create('data', showWarnings=FALSE)
r <- rast(ncols=80, nrows=60, xmin=300000, xmax=340000,
          ymin=4370000, ymax=4400000, crs='EPSG:32643')
xy <- xyFromCell(r, 1:ncell(r))
x <- (xy[,1]-300000)/1000; y <- (xy[,2]-4370000)/1000
# Schematic main river and tributary corridors, not observed hydrography.
d <- pmin(abs(y-(14+3*sin(x/6))),
          abs(x-(9+0.30*y)), abs(x-(29-0.22*y)))
river <- d < 1.05
cover <- pmin(98,pmax(2, 50+29*sin(x/3.7)+18*cos(y/3.2)))
flow <- pmin(0.98,pmax(0.02,0.5+0.32*cos(x/4.6)+0.12*sin(y/2.3)))
elevation <- 1900+1400*flow+90*sin(y/4)
env <- c(r,r,r); names(env) <- c('cover','elev_km','temperature')
values(env) <- cbind(cover,elevation/1000,18-0.006*elevation+0.2*sin(y))
mask <- r; values(mask) <- ifelse(river,1,NA)
names(mask) <- 'river'
writeRaster(env,'data/environment.tif',overwrite=TRUE)
writeRaster(mask,'data/river_mask.tif',overwrite=TRUE)
# Uniform recording effort across the mask is an intentional idealisation.
# Sample confirmed records with a habitat-related intensity, then deduplicate.
# Occupancy-module parameters retained: cover beta0=-3, beta1=0.06;
# highFlow detection alpha0=1.5, alpha1=-0.86. Add a hypothetical elevation
# association for this SDM exercise; it is not a measured local relationship.
psi <- plogis(-3 + 0.06*cover - 1.8*(elevation/1000-2.5)^2)
p_detect <- plogis(1.5-0.86*1) # standardised one recent high-flow day
w <- psi*p_detect
pool <- which(river)
cells <- sample(pool, 175, replace=TRUE, prob=w[pool])
pts <- vect(xy[cells,],type='points',crs=crs(r))
ll <- crds(project(pts,'EPSG:4326'))
raw <- data.frame(record_id=sprintf('SIM%03d',seq_along(cells)),
                  longitude=ll[,1],latitude=ll[,2],
                  year=2025,season='autumn',verified=TRUE,
                  uncertainty_m=30,method='verified_sign',
                  shoreline_m=600,highFlow=1,
                  synthetic=TRUE)
# Explicit known problems for the cleaning exercise.
extra <- raw[1:5,]; extra$record_id <- paste0('CHECK',1:5)
extra$verified[1] <- FALSE
extra$year[2] <- 1995
extra$uncertainty_m[3] <- 1500
extra$longitude[4] <- NA
extra$longitude[5] <- 0
raw <- rbind(raw,extra)
write.csv(raw,'data/otter_records_raw.csv',row.names=FALSE)
write.csv(data.frame(cell=pool,x=xy[pool,1],y=xy[pool,2],
                     cover=cover[pool],elev_km=elevation[pool]/1000),
          'data/simulation_domain.csv',row.names=FALSE)
cat('Synthetic records:',nrow(raw),'\nRiver cells:',length(pool),'\n')
