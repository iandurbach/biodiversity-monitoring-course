# Hypothetical river network and assumed relationships for the lecture.
# Run from the repository root: Rscript 03_occupancy/code/otter/figures.R
out <- if (dir.exists('03_occupancy')) '03_occupancy/figures/otter' else 'figures/otter'
dir.create(out, recursive = TRUE, showWarnings = FALSE)
blue <- '#2952BF'
red <- '#D11A42'
river <- function(x, y) {
  t <- seq(0, 1, length.out = 300)
  cbind(spline(seq(0, 1, length.out = length(x)), x, xout = t, method = "natural")$y,
        spline(seq(0, 1, length.out = length(y)), y, xout = t, method = "natural")$y)
}
rivers <- list(
  river(c(5, 5.5, 4.8, 5.4, 4.6, 5.1, 4.5), c(9, 7.5, 6, 4.5, 3, 1.5, 0)),
  river(c(0.5, 1.5, 2.2, 3.4, 4.8), c(8.5, 7.8, 7.1, 6.5, 6)),
  river(c(9.5, 8.5, 7.3, 6.3, 5.4), c(8, 7, 6.2, 5.3, 4.5)),
  river(c(0.5, 1.8, 2.5, 3.8, 4.6), c(4.5, 4.3, 3.8, 3.3, 3)),
  river(c(9.5, 8, 7.2, 6, 5.1), c(3.5, 3, 2.5, 2, 1.5)),
  river(c(2, 2.6, 3.4), c(9.5, 8, 6.5)),
  river(c(8, 7.8, 7.3), c(9.5, 8, 6.2)))
# Short separated segments illustrate selected reaches, not a geographic scale.
selected <- list(c(1, 45), c(1, 185), c(2, 65), c(2, 200),
                 c(3, 90), c(3, 220), c(4, 85), c(4, 210),
                 c(5, 75), c(5, 210), c(6, 70), c(7, 80))
# Use a landscape orientation; all maps share this same network.
rivers <- lapply(rivers, function(r) cbind(1.65 * r[, 2], r[, 1]))
map_base <- function() {
  par(mar = c(0.3, 0.3, 1.5, 0.3), bg = 'white')
  plot(NA, xlim = c(-0.5, 16.8), ylim = c(-1.2, 10.2), asp = 1,
       axes = FALSE, xlab = '', ylab = '')
}
pdf(file.path(out, 'river-survey.pdf'), width = 10, height = 5.5)
map_base()
for (r in rivers) lines(r, col = '#90BED0', lwd = 3)
for (i in seq_along(selected)) {
  s <- selected[[i]]
  r <- rivers[[s[1]]]
  # Equal distance along the plotted river, rather than equal vertex counts.
  distance <- c(0, cumsum(sqrt(rowSums(diff(r)^2))))
  centre <- distance[s[2] + 12]
  reach_distance <- seq(centre - 0.3, centre + 0.3, length.out = 61)
  reach <- cbind(approx(distance, r[, 1], reach_distance)$y,
                 approx(distance, r[, 2], reach_distance)$y)
  lines(reach, col = red, lwd = 7, lend = 1)
  xy <- reach[31, ]
  text(xy[1], xy[2] + 0.5, paste0('S', i), cex = 0.85)
}
legend('bottom', c('All river sites', 'Selected shoreline transects'),
       col = c('#90BED0', red), lwd = c(3, 7), bty = 'n', horiz = TRUE)
dev.off()

# Habitat-based probabilities use the same assumed cover relationship as below.
# Each small segment represents a prediction unit; geometry is schematic.
cover <- lapply(rivers, function(r) pmin(1, pmax(0,
  0.12 + 0.065 * r[, 1] - 0.025 * r[, 2] + 0.12 * sin(r[, 1]))))
psi <- lapply(cover, function(x) plogis(-1.5 + 3 * x))
palette <- hcl.colors(100, 'Viridis')
pdf(file.path(out, 'range-map.pdf'), width = 10, height = 3.6)
par(mfrow = c(1, 2))
for (panel in 1:2) {
  map_base()
  title(if (panel == 1) 'Occupancy probability' else 'Mapped range: probability >= 0.5',
        cex.main = 1)
  for (i in seq_along(rivers)) {
    r <- rivers[[i]]
    prob <- (psi[[i]][-1] + psi[[i]][-nrow(r)]) / 2
    cols <- if (panel == 1) palette[pmax(1, ceiling(prob * 100))] else
      ifelse(prob >= 0.5, '#237B65', '#D7DDE1')
    segments(r[-nrow(r), 1], r[-nrow(r), 2], r[-1, 1], r[-1, 2],
             col = cols, lwd = 4)
  }
  if (panel == 1) {
    legend('bottom', legend = c('0', '0.25', '0.5', '0.75', '1'),
           col = palette[c(1, 25, 50, 75, 100)], lwd = 4, horiz = TRUE,
           bty = 'n', cex = 0.8)
  } else {
    legend('bottom', c('Included', 'Below threshold'),
           col = c('#237B65', '#D7DDE1'), lwd = 4, horiz = TRUE,
           bty = 'n', cex = 0.8)
  }
}
dev.off()

# Assumed logistic curves, not fitted local results.
pdf(file.path(out, 'relationships.pdf'), width = 8, height = 3)
par(mfrow = c(1, 2), mar = c(4.2, 4.4, 1.4, 1))
x <- seq(0, 1, length.out = 200)
plot(x * 100, plogis(-1.5 + 3 * x), type = 'l', lwd = 3, col = blue,
     ylim = c(0, 1), xlab = 'Riparian cover (%)',
     ylab = expression('Site-use probability (' * psi * ')'), las = 1)
x <- seq(0, 7, length.out = 200)
plot(x, plogis(1.2 - 0.45 * x), type = 'l', lwd = 3, col = red,
     ylim = c(0, 1), xlab = 'High-flow days in preceding week',
     ylab = expression('Detection probability (' * p * ')'), las = 1)
dev.off()

# Movement schematic: positions of one animal, not detection histories.
pdf(file.path(out, 'occupancy-site-use.pdf'), width = 8, height = 2.2)
par(mar = c(0.2, 0.2, 0.2, 0.2))
plot(NA, xlim = c(-1.3, 6.5), ylim = c(0.2, 4),
     axes = FALSE, xlab = '', ylab = '')
for (j in 1:3) {
  y <- 3.5 - (j - 1)
  text(-0.3, y, paste('Visit', j), pos = 2, cex = 1)
  segments(0, y, 6, y, col = '#90BED0', lwd = 3)
  for (i in 1:3) {
    rect((i - 1) * 2 + 0.1, y - 0.25, i * 2 - 0.1, y + 0.25,
         border = '#237B65', col = NA, lwd = 1.5)
  }
  points(c(1, 3, 5)[j], y, pch = 19, col = red, cex = 1.8)
}
for (i in 1:3) text(i * 2 - 1, 0.75, paste('Site', i), cex = 1)
text(3, 0.3, 'One otter moves among three sites during the survey period', cex = 0.95)
dev.off()
