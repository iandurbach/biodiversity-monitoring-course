# Run from the course repository root. Replace each --- to complete the code.
# This script will not run until the placeholders are filled in.

# 1) Прочитайте CSV-файл "01_introduction/class_task/data/penguins.csv"
#    и сохраните данные в объекте с именем `penguins`.
penguins <- read.csv("01_introduction/class_task/data/penguins.csv")

# 2) Сколько строк и столбцов в наборе данных?
dim(penguins)

# 3) Как называются столбцы в наборе данных?
names(---)

# 4) Какой класс (тип данных) у переменной "species"?
class(penguins$---)

# 5) Есть ли пропущенные значения в вашем наборе данных?
any(is.na(---))

# 6) Напишите функцию с именем `g_to_kg()`, которая переводит граммы в килограммы.
g_to_kg <- function(x) {
  x / ---
}

# 7) Используйте свою функцию, чтобы добавить в набор данных `penguins` новую переменную `body_mass_kg`.
penguins$body_mass_kg <- g_to_kg(---)

# 8) Постройте диаграмму размаха (boxplot) для сравнения массы тела пингвинов разных видов. Добавьте понятный заголовок и подписи осей.
boxplot(body_mass_kg ~ species, data = penguins,
        main = "---", xlab = "---", ylab = "---")

# 9) Постройте регрессионную модель `body_mass_g ~ flipper_length_mm`, используя данные `penguins`.
model <- lm(body_mass_g ~ ---, data = penguins)

# 10) Интерпретируйте влияние длины ласта на массу тела.
summary(model)

# 11) Используйте построенную модель, чтобы предсказать массу тела пингвина с flipper_length_mm = 190.
new_penguin <- data.frame(flipper_length_mm = c(190))
predict(model, newdata = ---)
