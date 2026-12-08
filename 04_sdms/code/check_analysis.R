# Run from 04_sdms: Rscript code/check_analysis.R
# Verify the actual two-case walkthrough, including spatial holdouts and maps.
source("code/sdm_practical.R")
stopifnot(nrow(records)==156,all(records$synthetic),all(mon_raw$synthetic),
          all(records$year==2025),all(records$season=="autumn"),
          all(!is.na(extract(river,pres)[,2])),
          !anyDuplicated(cellFromXY(env,crds(pres))),
          !anyDuplicated(cellFromXY(mon_env,crds(mon_pres))))
for(case in c("otter","monitor")) {
 if(case=="otter") {
  grid <- env; region <- river; fitted <- m_curve
  training <- train; testing <- test; mapped <- score_map
  raster_predictors <- predictors
  split <- c(329000,330000)
 } else {
  grid <- mon_env; region <- mon_mask; fitted <- mon_model
  training <- mon_train; testing <- mon_test; mapped <- mon_score
  raster_predictors <- mon_env
  split <- c(550000,552000)
 }
 stopifnot(all(training$x<split[1]),all(testing$x>=split[2]))
 train_cells <- cellFromXY(grid,cbind(training$x,training$y))
 test_cells <- cellFromXY(grid,cbind(testing$x,testing$y))
 stopifnot(length(intersect(train_cells,test_cells))==0,
           all(c(0,1) %in% training$pb),all(c(0,1) %in% testing$pb),
           fitted$converged,all(is.finite(coef(fitted))))
 v <- values(mapped,mat=FALSE)
 eligible <- !is.na(values(region,mat=FALSE))
 stopifnot(all(is.na(v[!eligible])),all(is.finite(v[eligible])),
           all(v[eligible]>=0 & v[eligible]<=1))
 # Compare raster predictions to direct model predictions at cell centres.
 cells <- unique(test_cells)[seq_len(min(20,length(unique(test_cells))))]
 env_table <- as.data.frame(values(raster_predictors)[cells,,drop=FALSE])
 stopifnot(max(abs(v[cells]-predict(fitted,env_table,type="response")))<1e-7)
 exported <- rast(file.path(out_dir,paste0(case,"_score.tif")))
 stopifnot(compareGeom(exported,mapped),
           max(abs(values(exported,mat=FALSE)[eligible]-v[eligible]))<1e-6)
}
stopifnot(auc_test>=0,auc_test<=1,mon_auc>=0,mon_auc<=1,
          !"relative_recording_intensity" %in% names(mon_dat))
if(exists("mx_test")) stopifnot(all(is.finite(mx_test)),mx_auc>=0,mx_auc<=1)
stopifnot(auc_pb(c(3,4),c(1,2))==1, auc_pb(c(1,1),c(1,1))==0.5)
cat("\nBoth case studies passed spatial-split, model and raster integrity checks.\n")
