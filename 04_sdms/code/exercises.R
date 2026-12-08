# Run from 04_sdms or the student folder after the practical.
# Suggested solutions for the exercises on the final slide.
source("code/sdm_practical.R")
# A: compare the fixed otter candidates on the same withheld block.
linear_test <- predict(m_linear, test, type="response")
print(c(linear=auc_pb(linear_test[test$pb==1], linear_test[test$pb==0]),
        curved=auc_test))
print(AIC(m_linear, m_curve))
# Inspect both shapes over the training range, holding cover fixed.
pdf(file.path(out_dir, "exercise_curves.pdf"), width=7, height=4)
style()
curve_a <- data.frame(cover=median(train$cover),
 elev_km=seq(min(train$elev_km), max(train$elev_km), length.out=100))
y_a <- cbind(predict(m_linear, curve_a, type="response"),
             predict(m_curve, curve_a, type="response"))
matplot(curve_a$elev_km, y_a, type="l", lty=c(1,2), col=c(bl,rd),
        xlab="Elevation (km)", ylab="Presence-background score")
legend("topright", c("Linear", "Curved"), lty=c(1,2), col=c(bl,rd), bty="n")
# B: remove the squared terms from the monitor formula.
mon_linear <- glm(pb ~ bio6 + bio12, family=binomial(), data=mon_train)
linear_mon_test <- predict(mon_linear, mon_test, type="response")
print(c(linear=auc_pb(linear_mon_test[mon_test$pb==1],
                     linear_mon_test[mon_test$pb==0]), curved=mon_auc))
style(c(1,2))
for(v in c("bio6","bio12")) {
 d <- data.frame(bio6=rep(median(mon_train$bio6),100),
                 bio12=rep(median(mon_train$bio12),100))
 d[[v]] <- seq(min(mon_train[[v]]),max(mon_train[[v]]),length.out=100)
 matplot(d[[v]],cbind(predict(mon_linear,d,type="response"),
                    predict(mon_model,d,type="response")),
         type="l",lty=c(1,2),col=c(bl,rd),xlab=v,
         ylab="Presence-background score")
 legend("topright",c("Linear","Curved"),lty=c(1,2),col=c(bl,rd),bty="n")
}
dev.off()
# C: seek effort information or design representative new surveys.
# Background should reflect recording effort when justified. Matching bias
# needs evidence; a spatial test with the same bias does not remove it.
# These comparisons illustrate predeclared choices, not independent
# validation of a new model selected after inspecting the withheld results.
