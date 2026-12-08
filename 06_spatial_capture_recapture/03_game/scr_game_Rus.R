# Смоделированные встречи снежного барса. Запускайте из корня репозитория курса.
# При необходимости установите один раз: install.packages("secr")
library(secr)

# 1. Загрузите данные ---------------------------------------------------
sl_cap_data <- read.csv("06_spatial_capture_recapture/game/game_captures.csv")
sl_trap_data <- read.csv("06_spatial_capture_recapture/game/game_traps.csv")
head(sl_cap_data)
head(sl_trap_data)
length(unique(sl_cap_data$id))  # число обнаруженных особей

# 2. Создайте объекты ловушек и историй встреч ---------------------------
# Координаты — в метрах; усилие — число активных камера-дней.
sl_traps <- read.traps(
  data = sl_trap_data[, c("trap", "x", "y", "effort")],
  trapID = "trap", detector = "count", binary.usage = FALSE)
sl_ch <- make.capthist(captures = sl_cap_data, traps = sl_traps,
                       fmt = "trapID", noccasions = 1)
summary(sl_ch)
plot(sl_ch, tracks = TRUE)

# 3. Создайте маску для подгонки модели ----------------------------------
sl_mask <- make.mask(traps = sl_traps, buffer = ---,
                     spacing = ---, type = "trapbuffer")
plot(sl_mask)
plot(sl_traps, add = TRUE)

# 4. Подгоните модель с постоянными параметрами -------------------------
sl_mod <- secr.fit(capthist = sl_ch,
                   model = list(D~1, lambda0~1, sigma~1),
                   mask = sl_mask, detectfn = "HHN", trace = FALSE)
sl_mod

# 5. Посмотрите оценки --------------------------------------------------
predict(sl_mod)
# D: животных на гектар; lambda0: встреч за камера-день в центре активности;
# sigma: пространственный масштаб в метрах. lcl и ucl — границы 95%-го интервала.
region.N(sl_mod)  # численность в пределах маски подгонки
# E.N — ожидаемая численность; R.N — оценка реализованной численности.
plot(x = sl_mod, limits = TRUE, xval = seq(0, ---, length = 60))

# 6, Where do we think animal activity centers are?
fxsurface <- fxTotal(sl_mod)
plot(fxsurface, covariate = 'D.sum')
?fxTotal
