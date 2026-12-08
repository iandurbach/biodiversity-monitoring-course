library(Distance)

if (!interactive()) options(device = grDevices::cairo_pdf)

# 1. Загрузите обнаружения
args <- commandArgs(trailingOnly = TRUE)
data_file <- "monitor_game_results.csv"
if (length(args) > 0) {
  data_file <- args[1]
} else if (!file.exists(data_file)) {
  data_file <- file.path("05_distance_sampling", "03_game", data_file)
}
if (!file.exists(data_file)) stop("Файл данных не найден: ", data_file)
monitors <- read.csv(data_file)
if (all(c("detected", "distance_mm") %in% names(monitors))) {
  monitors <- subset(monitors, detected == 1)
  monitors$distance <- monitors$distance_mm
}
head(monitors)

# 2. Изучите расстояния
hist(monitors$distance, breaks = seq(0, 100, 20),
     xlab = "Расстояние (мм)", main = "Обнаружения в игре")

# 3. Подгоните полунормальную модель и модель hazard-rate
monitor_hn <- ds(monitors, key = "hn", adjustment = NULL, truncation = 81)
monitor_hr <- ds(monitors, key = "hr", adjustment = NULL, truncation = 81)

# 4. Сравните AIC
aic <- AIC(monitor_hn, monitor_hr)
print(aic)

# 5. Постройте функции обнаружения
plot(monitor_hn, showpoints = FALSE, nc = 6, main = "Полунормальная")
plot(monitor_hr, showpoints = FALSE, nc = 6, main = "Интенсивность риска")

# 6. Оцените численность и 95%-й доверительный интервал по лучшей модели
models <- list(monitor_hn, monitor_hr)
best_model <- models[[which.min(aic$AIC)]]
monitor_N <- best_model$dht$individuals$N
if (!is.null(monitor_N)) {
  print(monitor_N[, c("Estimate", "lcl", "ucl", "cv")])
}

