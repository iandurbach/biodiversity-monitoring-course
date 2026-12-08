# Смоделированные учёты козерога фотоловушками в реальном ландшафте парка Ала-Арча.
# Запускайте из корня репозитория курса, по одному пронумерованному разделу.
# При необходимости установите один раз: install.packages(c("unmarked", "terra"))
library(unmarked)
library(terra)
dir.create("03_occupancy/class_task", recursive = TRUE, showWarnings = FALSE)

# 1. Загрузите данные фотоловушек и характеристики среды ------------------
surveys <- read.csv("03_occupancy/class_task/ibex_surveys.csv")
grid <- read.csv("03_occupancy/class_task/environment_grid.csv")
park <- vect("03_occupancy/class_task/ala_archa.shp")
surveys$camera_type <- factor(surveys$camera_type, levels = c("A", "B", "C"))
y <- as.matrix(surveys[, c("visit1", "visit2", "visit3", "visit4", "visit5")])
# Центрируем высоту относительно 3,2 км для упрощения подгонки квадратичной модели.
# Это меняет интерпретацию коэффициентов, но не форму зависимости.
surveys$elev_c <- surveys$elev_km - 3.2
grid$elev_c <- grid$elev_km - 3.2
head(surveys)
table(surveys$camera_type)
# Участок — ячейка 500 м с камерой; посещение — семь дней работы камеры.
# 1 = козерог сфотографирован; 0 = камера работала, но козерог не обнаружен.
# При отказе камеры было бы NA, а не 0. Здесь все камеры работали.

# 2. Изучите истории обнаружений и наивную оценку заселённости ------------
mean(y[, 1])
mean(rowSums(y[, 1:2]) > 0)
mean(rowSums(y[, 1:3]) > 0)
mean(rowSums(y[, 1:4]) > 0)
mean(rowSums(y) > 0)
# Дополнительные недели позволяют обнаружить животных на ранее пропущенных участках.
# Истории из одних нулей тоже могут соответствовать используемым участкам. Сохраните их.
plot(park, col = "grey95", main = "Смоделированные учёты: Ала-Арча")
points(surveys$x, surveys$y, pch = 16, cex = 0.6,
       col = ifelse(rowSums(y) > 0, "red", "grey50"))
legend("topright", c("Обнаружен хотя бы раз", "Нет обнаружений"),
       col = c("red", "grey50"), pch = 16, bty = "n", cex = 0.7)

# 3. Создайте объект unmarkedFrameOccu -----------------------------------
# Тип камеры постоянен на каждом участке, поэтому его можно поместить в siteCovs,
# хотя он используется для модели обнаружения. Высота и уклон описывают заселённость.
umf <- unmarkedFrameOccu(
  y = y,
  siteCovs = data.frame(camera_type = surveys$camera_type,
                       elev_c = surveys$elev_c,
                       slope_deg = surveys$slope_deg)
)
summary(umf)
round(cor(surveys[, c("elev_km", "slope_deg")]), 2)

# 4. Подгоните и сравните модели заселённости ----------------------------
# Первая формула — обнаружение; вторая — заселённость.
# I(elev_c^2) позволяет задать оптимум на промежуточной высоте.
m1 <- occu(~1           ~1, data = umf)
m2 <- occu(~camera_type ~1, data = umf)
m3 <- occu(~camera_type ~elev_c + I(elev_c^2), data = umf)
m4 <- occu(~camera_type ~elev_c + I(elev_c^2) + slope_deg, data = umf)
fl <- fitList(
  "p(.) psi(.)" = m1,
  "p(camera) psi(.)" = m2,
  "p(camera) psi(elevation)" = m3,
  "p(camera) psi(elevation+slope)" = m4
)
ms <- modSel(fl)
ms  # меньший AIC означает большую поддержку среди рассматриваемых моделей
# Для упражнения с картой используем полную модель среды обитания.
# Проверьте, поддерживает ли таблица AIC сохранение обеих переменных среды.
topmod <- m4
summary(topmod)

# 5. Какой тип камеры лучше обнаруживает козерога? -----------------------
cameras <- data.frame(camera_type = factor(c("A", "B", "C"),
                                           levels = c("A", "B", "C")))
detection <- predict(topmod, type = "det", newdata = cameras, appendData = TRUE)
detection
plot(1:3, detection$Predicted, ylim = c(0, 1), xaxt = "n", pch = 16,
     xlab = "Тип камеры", ylab = "Вероятность обнаружения за неделю при использовании участка")
axis(1, at = 1:3, labels = c("A", "B", "C"))
arrows(1:3, detection$lower, 1:3, detection$upper,
       angle = 90, code = 3, length = 0.05)
# Это оценки p, а не заселённости. Марки камер вымышлены.

# 6. Интерпретируйте связь заселённости с высотой -------------------------
curve <- data.frame(elev_km = seq(min(surveys$elev_km), max(surveys$elev_km),
                                 length.out = 100),
                    slope_deg = median(surveys$slope_deg))
curve$elev_c <- curve$elev_km - 3.2
occupancy <- predict(topmod, type = "state", newdata = curve)
plot(curve$elev_km, occupancy$Predicted, type = "l", lwd = 2, ylim = c(0, 1),
     xlab = "Высота (км)", ylab = "Вероятность сезонного использования участка")
lines(curve$elev_km, occupancy$lower, lty = 2)
lines(curve$elev_km, occupancy$upper, lty = 2)
rug(surveys$elev_km)
# Уклон фиксирован на медиане. Пунктир — границы 95%-го доверительного интервала.

# 7. Спрогнозируйте заселённость по всему парку ---------------------------
# Для psi используйте type="state". Для прогнозов по среде тип камеры не нужен.
# Эти прогнозы основаны на среде обитания и не обусловлены историей обнаружений
# на каждом участке. Для подвижного козерога интерпретируйте psi как использование участка.
predictions <- predict(topmod, type = "state", newdata = grid)
grid$psi <- predictions$Predicted
grid$lower <- predictions$lower
grid$upper <- predictions$upper
mean(rowSums(y) > 0)  # наивная оценка заселённости обследованных участков
mean(predict(topmod, type = "state")$Predicted)  # средняя модельная вероятность для этих участков
# Координаты растра: UTM, зона 43N, метры; размер ячеек — 500 м.
psi_map <- rast(grid[, c("x", "y", "psi")], type = "xyz", crs = "EPSG:32643")
psi_map <- mask(psi_map, park, touches = FALSE)
plot(psi_map, range = c(0, 1), main = "Ала-Арча: вероятность использования участка козерогом")
lines(park, lwd = 2)

# 8. Примените учебный порог --------------------------------------------
threshold <- 0.5
range_map <- psi_map >= threshold
plot(range_map, col = c("grey90", "darkgreen"),
     main = "Прогноз использования участка >= 0,5 (моделирование)")
lines(park, lwd = 2)
# Этот порог выбран для обучения и не является подтверждённой границей ареала.
# Ячейки ниже порога НЕ означают подтверждённого отсутствия. Сохраните карту вероятностей.

# 9. Постройте карту неопределённости и сохраните прогнозы ----------------
grid$CI_width <- grid$upper - grid$lower
uncertainty <- rast(grid[, c("x", "y", "CI_width")],
                    type = "xyz", crs = "EPSG:32643")
uncertainty <- mask(uncertainty, park, touches = FALSE)
plot(uncertainty, main = "Неопределённость: ширина 95%-го доверительного интервала")
lines(park, lwd = 2)
