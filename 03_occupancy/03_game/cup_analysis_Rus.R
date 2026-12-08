# Условные обследования стаканчиков: 1 = фасолина обнаружена, 0 = не обнаружена.
library(unmarked)

# Загрузите файл данных
surveys <- read.csv("03_occupancy/game/cup_surveys.csv")
surveys$spoon_size <- factor(surveys$spoon_size, levels = c("s", "b"))
y <- as.matrix(surveys[, c("visit1", "visit2", "visit3", "visit4", "visit5")])

# Наивная оценка заселённости после 1 посещения
mean(y[,1])  
# Наивная оценка заселённости после 2 посещений
sum(rowSums(y[,1:2]) > 0)  
# Наивная оценка заселённости после 3 посещений
mean(rowSums(y[,1:3]) > 0)  
# Наивная оценка заселённости после 4 посещений
mean(rowSums(y[,1:4]) > 0)  
# Наивная оценка заселённости после 5 посещений
mean(rowSums(y[,1:5]) > 0)  

# Создайте объект unmarkedFrameOccu для модели заселённости
umf <- unmarkedFrameOccu(
  y = y,
  siteCovs = data.frame(spoon_size = surveys$spoon_size)
)

# Первая формула — обнаружение; вторая — заселённость.
m1 <- occu(formula = ~1          ~1, data = umf)
m2 <- occu(formula = ~spoon_size ~1, data = umf)
m3 <- occu(formula = ~spoon_size ~1, data = umf)

# Выберите модель по AIC. Предпочтителен меньший AIC.
fl <- fitList(
  "p(.) psi(.)" = m1,
  "p(spoon_size) psi(.)" = m2
)
ms <- modSel(fl)
ms  

# Посмотрите результаты
summary(m1)
summary(m2)
predict(m2, type = "state")
predict(m2, type = "det",
        newdata = data.frame(spoon_size = factor(c("s", "b"),
                             levels = levels(surveys$spoon_size))),
        append = TRUE)
