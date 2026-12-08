# Run from the repository root or 02_plot_sampling.
lecture_dir <- if (dir.exists("02_plot_sampling")) "02_plot_sampling" else "."
figure_dir <- file.path(lecture_dir, "figures")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

e2dist <- function(x, y){
  if (!is.matrix(x)) x <- as.matrix(x)
  if (!is.matrix(y)) y <- as.matrix(y)
  i <- sort(rep(1:nrow(y), nrow(x)))
  dvec <- sqrt((x[, 1] - y[i, 1])^2 + (x[, 2] - y[i, 2])^2)
  matrix(dvec, nrow = nrow(x), ncol = nrow(y), byrow = F)
}


pdf(file=file.path(figure_dir, "region.pdf"),width = 4, height = 4)
par(oma=c(0,0,0,0),mar=c(1,1,1,1))
plot(NULL, type="n",axes = FALSE, ann=FALSE, xlim=c(0,10),ylim=c(0,10))
box(bty="o")
dev.off()

pdf(file=file.path(figure_dir, "region-with-points.pdf"),width = 4, height = 4)
par(oma=c(0,0,0,0),mar=c(1,1,1,1))
plot(NULL, type="n",axes = FALSE, ann=FALSE, xlim=c(0,10),ylim=c(0,10))
set.seed(1234)
pts <- cbind(runif(125,0,10),runif(125,0,10))
plots <- expand.grid(seq(2,8,length=3),seq(2,8,length=3))
strips <- cbind(rep(seq(2,8,3),each=1000),rep(seq(0,10,length=1000),times=3))
points(pts, pch=16, cex=1.3, col=bl)
box(bty="o")
dev.off()

pdf(file=file.path(figure_dir, "region-with-plots.pdf"),width = 4, height = 4)
par(oma=c(0,0,0,0),mar=c(1,1,1,1))
plot(NULL, type="n",axes = FALSE, ann=FALSE, xlim=c(0,10),ylim=c(0,10))
clr <- ifelse(apply(e2dist(pts,plots),1,min)<0.75,bl,"grey")
points(pts,pch=16, cex=1.3, col=clr)
for(i in 1:nrow(plots)) draw.circle(x = plots[i,1],y = plots[i,2], radius = 0.75)
points(plots, pch=3)
box(bty="o")
dev.off()

pdf(file=file.path(figure_dir, "region-with-plots-with-samplesize.pdf"),width = 4, height = 4)
par(oma=c(0,0,0,0),mar=c(1,1,1,1))
plot(NULL, type="n",axes = FALSE, ann=FALSE, xlim=c(0,10),ylim=c(0,10))
clr <- ifelse(apply(e2dist(pts,plots),1,min)<0.75,bl,"grey")
samplesizeP <- apply(e2dist(pts,plots)<0.75,2,sum)
points(pts,pch=16, cex=1.3, col=clr)
for(i in 1:nrow(plots)) draw.circle(x = plots[i,1],y = plots[i,2], radius = 0.75)
points(plots, pch=paste(samplesizeP), cex=1.6)
box(bty="o")
dev.off()

pdf(file=file.path(figure_dir, "region-with-strips.pdf"),width = 4, height = 4)
par(oma=c(0,0,0,0),mar=c(1,1,1,1))
plot(NULL, type="n",axes = FALSE, ann=FALSE, xlim=c(0,10),ylim=c(0,10))
clr <- ifelse(apply(e2dist(pts,strips),1,min)<0.5,bl,"grey")
points(pts,pch=16, cex=1.3, col=clr)
abline(v=c(unique(strips[,1])-0.5,unique(strips[,1])+0.5),lty=2)
box(bty="o")
dev.off()

pdf(file=file.path(figure_dir, "region-with-strips-with-samplesize.pdf"),width = 4, height = 4)
par(oma=c(0,0,0,0),mar=c(1,1,1,1))
plot(NULL, type="n",axes = FALSE, ann=FALSE, xlim=c(0,10),ylim=c(0,10))
clr <- ifelse(apply(e2dist(pts,strips),1,min)<0.5,bl,"grey")
samplesizeS <- c(sum(apply(e2dist(pts,strips[1:1000,])<0.5,1,sum)>0),
                 sum(apply(e2dist(pts,strips[1001:2000,])<0.5,1,sum)>0),
                 sum(apply(e2dist(pts,strips[2001:3000,])<0.5,1,sum)>0))
points(pts,pch=16, cex=1.3, col=clr)
abline(v=c(unique(strips[,1])-0.5,unique(strips[,1])+0.5),lty=2)
text(x = c(unique(strips[,1])),y=rep(0.1,3),labels = paste(samplesizeS), cex=1.6)
box(bty="o")
dev.off()