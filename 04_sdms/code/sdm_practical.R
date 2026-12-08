# Run from 04_sdms (or the supplied student folder):
# Rscript code/sdm_practical.R
# Generated from 02_sdm_practical.qmd. All data are simulated.
# Run blocks in order. Instructor preparation is not part of this script.
# terra is required; maxnet is optional. No knitr dependency for analysis.
if (dir.exists('code/R-library'))
  .libPaths(c(normalizePath('code/R-library'), .libPaths()))
dir.create('output/practical', recursive=TRUE, showWarnings=FALSE)
pdf('output/practical/walkthrough_plots.pdf', width=7, height=4)

# ---- student-start ----
library(terra)
source("code/helpers.R")
out_dir <- "output/practical"
dir.create(out_dir, recursive=TRUE, showWarnings=FALSE)
file.exists("data/otter_sdm_presences.csv")

# ---- otter-region ----
preview_river <- rast("data/river_mask.tif")
map_plot(preview_river,"Prediction region: simulated river corridor")

# ---- read-records ----
records <- read.csv("data/otter_sdm_presences.csv")
head(records[, c("record_id", "x", "y")], 3)

# ---- rasters ----
env <- rast("data/environment.tif")
river <- rast("data/river_mask.tif")
names(env)
res(env)
stopifnot(compareGeom(env, river))
pres <- vect(records, geom=c("x", "y"), crs=crs(env))

# ---- clean-map ----
map_plot(river,"Verified presence cells (simulated)",pres)

# ---- background ----
set.seed(410)
bg <- spatSample(river, size=600, method="random",
  na.rm=TRUE, as.points=TRUE, values=FALSE)
nrow(bg)

# ---- extract ----
p <- extract(env, pres, ID=FALSE)
b <- extract(env, bg, ID=FALSE)
p$pb <- 1; b$pb <- 0
p$x <- crds(pres)[,1]; b$x <- crds(bg)[,1]
p$y <- crds(pres)[,2]; b$y <- crds(bg)[,2]
dat <- rbind(p,b)
stopifnot(all(complete.cases(dat)))

# ---- table-check ----
head(dat[, c("pb", "cover", "elev_km")], 3)
table(dat$pb)

# ---- holdout ----
train <- subset(dat, x < 329000)
test <- subset(dat, x >= 330000)
# 329000 <= x < 330000 is a 1 km buffer.
rbind(training=table(train$pb),test=table(test$pb))
stopifnot(all(c(0,1) %in% train$pb),
          all(c(0,1) %in% test$pb))

# ---- holdout-map ----
map_plot(river,"Western training region; eastern test region")
rect(329000,4370000,330000,4400000,col=adjustcolor('grey40',.4),border=NA)
points(train$x,train$y,pch=16,col=bl,cex=.4)
points(test$x,test$y,pch=16,col=rd,cex=.4)
abline(v=c(329000,330000),lty=2)

# ---- cor ----
round(cor(train[,c("cover","elev_km","temperature")]),2)

# ---- linear ----
m_linear <- glm(pb ~ cover + elev_km,
  family=binomial(), data=train)
stopifnot(m_linear$converged)

# ---- quadratic ----
m_curve <- glm(pb ~ cover + elev_km + I(elev_km^2),
  family=binomial(), data=train)
stopifnot(m_curve$converged)
AIC(m_linear, m_curve)

# ---- cover-curve-code ----
curve_data <- data.frame(
  cover=seq(min(train$cover),max(train$cover),length.out=100),
  elev_km=median(train$elev_km))
pr <- predict(m_curve, curve_data, type="link", se.fit=TRUE)
curve_data$score <- plogis(pr$fit)
curve_data$low <- plogis(pr$fit-1.96*pr$se.fit)
curve_data$high <- plogis(pr$fit+1.96*pr$se.fit)

# ---- cover-curve ----
style(c(1,2)); z<-curve_data
par(mar=c(4.5,4.6,2,.8), mgp=c(3.1,.7,0))
plot(z$cover,z$score,type='n',ylim=range(z$low,z$high),
 xlab='Riparian cover (%)',ylab='Presence-background score')
polygon(c(z$cover,rev(z$cover)),c(z$low,rev(z$high)),
 col=adjustcolor(bl,.2),border=NA)
lines(z$cover,z$score,col=bl,lwd=3)
rug(train$cover[train$pb==1],col=rd)
e <- data.frame(cover=median(train$cover),
 elev_km=seq(min(train$elev_km),max(train$elev_km),length.out=100))
e$score <- predict(m_curve,e,type="response")
plot(e$elev_km,e$score,type="l",lwd=3,col=bl,
 xlab="Elevation (km)",ylab="Presence-background score")
rug(train$elev_km[train$pb==1],col=rd)

# ---- test-predict ----
test$score <- predict(m_curve,test,type="response")
p_test <- test$score[test$pb==1]
b_test <- test$score[test$pb==0]
auc_test <- auc_pb(p_test,b_test)
round(auc_test,3)

# ---- scores ----
style(); boxplot(list(Background=b_test,Presence=p_test),
 col=c('grey80',bl),ylab='Presence-background score',
 main=paste('Withheld eastern block: AUC =',round(auc_test,2)))

# ---- map-predict ----
predictors <- mask(env[[c("cover","elev_km")]],river)
score_map <- predict(predictors,m_curve,
  type="response",na.rm=TRUE)
names(score_map) <- "presence_background_score"

# ---- novelty-code ----
outside <- predictors[[1]] < min(train$cover) |
           predictors[[1]] > max(train$cover) |
           predictors[[2]] < min(train$elev_km) |
           predictors[[2]] > max(train$elev_km)
flagged <- global(outside,"sum",na.rm=TRUE)[1,1]
flagged

# ---- score-map ----
par(mfrow=c(1,2))
map_plot(score_map,"Otter habitat score (simulated)",pres)
map_plot(outside,"Outside training ranges",zlim=c(0,1))
par(mfrow=c(1,1))

# ---- monitor-region ----
mon_region <- vect("data/monitor_sdm/survey_region.gpkg")
mon_mask <- rast("data/monitor_sdm/region_mask.tif")
par(mfrow=c(1,1))
plot(mon_region,col='grey92',border=bl,axes=FALSE,
 main='Hypothetical survey region',mar=c(.3,.3,1.5,.3))

# ---- monitor-load ----
mon_raw <- read.csv("data/monitor_sdm/records.csv")
mon_env <- rast("data/monitor_sdm/bioclim.tif")
mon_pres <- project(vect(mon_raw,
 geom=c("longitude","latitude"),crs="EPSG:4326"),crs(mon_env))
mon_cells <- cellFromXY(mon_env,crds(mon_pres))
mon_pres <- mon_pres[!duplicated(mon_cells), ]
stopifnot(compareGeom(mon_env,mon_mask),
 all(!is.na(extract(mon_mask,mon_pres)[,2])))

# ---- monitor-climate ----
par(mfrow=c(1,2))
map_plot(mon_env[["bio6"]],"BIO6 (degrees C)",mon_pres)
lines(mon_region,lwd=1)
map_plot(mon_env[["bio12"]],"BIO12 (mm)",mon_pres)
lines(mon_region,lwd=1)
par(mfrow=c(1,1))

# ---- monitor-background ----
set.seed(420)
mon_bg <- spatSample(mon_mask,1200,method="random",
 na.rm=TRUE,as.points=TRUE,values=FALSE)
mp <- extract(mon_env,mon_pres,ID=FALSE)
mb <- extract(mon_env,mon_bg,ID=FALSE)
mp$pb <- 1; mb$pb <- 0
mp$x <- crds(mon_pres)[,1]; mb$x <- crds(mon_bg)[,1]
mp$y <- crds(mon_pres)[,2]; mb$y <- crds(mon_bg)[,2]
mon_dat <- rbind(mp,mb)
stopifnot(all(complete.cases(mon_dat)))

# ---- monitor-split ----
mon_train <- subset(mon_dat,x < 550000)
mon_test <- subset(mon_dat,x >= 552000)
# 550000 <= x < 552000: a 2 km buffer.
rbind(training=table(mon_train$pb),test=table(mon_test$pb))
round(cor(mon_train[,c("bio6","bio12")]),2)
stopifnot(all(c(0,1) %in% mon_train$pb),
          all(c(0,1) %in% mon_test$pb))

# ---- monitor-fit ----
mon_model <- glm(pb ~ bio6 + I(bio6^2) +
                      bio12 + I(bio12^2),
                 family=binomial(),data=mon_train)
stopifnot(mon_model$converged)

# ---- monitor-curves ----
style(c(1,2))
par(mar=c(4.5,4.6,2,.8), mgp=c(3.1,.7,0))
for(v in c("bio6","bio12")) {
 curve_mon <- data.frame(bio6=median(mon_train$bio6),
                        bio12=median(mon_train$bio12))
 curve_mon <- curve_mon[rep(1,100), ]
 curve_mon[[v]] <- seq(min(mon_train[[v]]),max(mon_train[[v]]),length.out=100)
 plot(curve_mon[[v]],predict(mon_model,curve_mon,type="response"),
      type='l',lwd=3,col=bl,ylab='Presence-background score',
      xlab=if(v=="bio6") 'BIO6 (degrees C)' else 'BIO12 (mm)')
 rug(mon_train[[v]][mon_train$pb==1],col=rd)
}

# ---- monitor-evaluate ----
mon_test$score <- predict(mon_model,mon_test,type="response")
mon_p_test <- mon_test$score[mon_test$pb==1]
mon_b_test <- mon_test$score[mon_test$pb==0]
mon_auc <- auc_pb(mon_p_test,mon_b_test)
round(c(otter=auc_test,monitor=mon_auc),3)

# ---- monitor-map-code ----
mon_score <- mask(predict(mon_env,mon_model,
 type="response",na.rm=TRUE), mon_mask)
mon_outside <- mon_env[["bio6"]] < min(mon_train$bio6) |
 mon_env[["bio6"]] > max(mon_train$bio6) |
 mon_env[["bio12"]] < min(mon_train$bio12) |
 mon_env[["bio12"]] > max(mon_train$bio12)
names(mon_score) <- "presence_background_score"
mon_outside <- mask(mon_outside, mon_mask)

# ---- monitor-map ----
par(mfrow=c(1,2))
map_plot(mon_score,"Monitor habitat score (simulated)",mon_pres)
lines(mon_region,lwd=1)
map_plot(mon_outside,"Training-range extrapolation",zlim=c(0,1))
lines(mon_region,lwd=1)
par(mfrow=c(1,1))

# ---- export-maps ----
writeRaster(score_map,
 file.path(out_dir,"otter_score.tif"),overwrite=TRUE)
writeRaster(outside,
 file.path(out_dir,"otter_extrapolation.tif"),overwrite=TRUE)
writeRaster(mon_score,
 file.path(out_dir,"monitor_score.tif"),overwrite=TRUE)
writeRaster(mon_outside,
 file.path(out_dir,"monitor_extrapolation.tif"),overwrite=TRUE)

# ---- export-tables ----
saveRDS(list(otter=m_curve,monitor=mon_model),
        file.path(out_dir,"glm_models.rds"))
write.csv(test,
 file.path(out_dir,"otter_test.csv"),row.names=FALSE)
write.csv(mon_test,
 file.path(out_dir,"monitor_test.csv"),row.names=FALSE)
writeLines(capture.output(sessionInfo()),
 file.path(out_dir,"sessionInfo.txt"))

# ---- maxnet-fit ----
if (requireNamespace("maxnet", quietly=TRUE)) {
  library(maxnet)
  xvars <- c("cover","elev_km")
  mx <- maxnet(train$pb,train[,xvars],
    f=maxnet.formula(train$pb,train[,xvars],classes="lq"),
    regmult=1)
} else { message("Optional MaxEnt block skipped: maxnet is not installed.") }

# ---- maxnet-test ----
if (requireNamespace("maxnet", quietly=TRUE)) {
  mx_test <- as.numeric(predict(mx,test[,xvars],
                                type="link",clamp=FALSE))
  mx_auc <- auc_pb(mx_test[test$pb==1],mx_test[test$pb==0])
  round(c(GLM=auc_test,MaxEnt=mx_auc),3)
} else { message("Optional MaxEnt block skipped: maxnet is not installed.") }

# ---- metadata-v2 ----
writeLines(c("SIMULATED SDM PRACTICAL OUTPUTS; NOT LOCAL SPECIES ESTIMATES",
 "Both models predict presence-background scores, not occupancy probabilities.",
 "Otter inputs: data/; 500 m EPSG:32643 grid; cover (%) and elevation (km).",
 "Otter background: 600 uniform river cells; training x < 329000, test x >= 330000.",
 "Monitor inputs: data/monitor_sdm/; 1 km EPSG:32643 grid within fictional polygon.",
 "Monitor predictors: synthetic BIO6 (degrees C) and BIO12 (mm).",
 "Monitor background: 1200 uniform polygon cells; training x < 550000, test x >= 552000.",
 "Mapped GLMs are the evaluated training models; they are not refitted on test data.",
 paste("Otter held-out presence-background AUC:",round(auc_test,4)),
 paste("Monitor held-out presence-background AUC:",round(mon_auc,4)),
 paste("Optional otter MaxEnt held-out AUC:",
       if(exists("mx_auc")) round(mx_auc,4) else "not run"),
 "Extrapolation layers: 1 outside a predictor training range, 0 otherwise.",
 "Range screens do not identify all novel combinations of predictor values.",
 "Mask NA means outside the stated comparison/prediction region.",
 "Cover response interval is conditional on the GLM, not all sources of uncertainty.",
 "The stronger monitor signal is a simulation assumption, not species knowledge.",
 "Inputs and simulated recording intensity generated independently of fitted models.",
 "Single spatial splits demonstrate the procedure; use repeated and independent evaluation."),
 file.path(out_dir,"metadata.txt"))

dev.off()
