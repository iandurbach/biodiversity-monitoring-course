# Run from the course repository root. Replace each --- to complete the code.
# This script will not run until the placeholders are filled in.

# 1) Read in the csv file called "01_introduction/class_task/data/penguins.csv" 
#.   and store it as an object called `penguins`.
penguins <- read.csv("01_introduction/class_task/data/penguins.csv")

# 2) How many rows and columns does the data have? 
dim(penguins)

# 3) What are the names of the columns in the data?
names(---)

# 4) What class (type of variable) is the variable "species"
class(penguins$---)

# 5) Is there any missing data in your dataset? 
any(is.na(---))

# 6) Write a function: Create a function named `g_to_kg()` that converts grams to kilograms. 
g_to_kg <- function(x) {
  x / ---
}

# 7) Use your function to add a new variable called `body_mass_kg` to the `penguins` dataset.
penguins$body_mass_kg <- g_to_kg(---)

# 8) Make a boxplot comparing body mass among species. Add a clear title and axis labels.
boxplot(body_mass_kg ~ species, data = penguins,
        main = "---", xlab = "---", ylab = "---")

# 9) Fit a regression: Fit `body_mass_g ~ flipper_length_mm` using `penguins`. 
model <- lm(body_mass_g ~ ---, data = penguins)

# 10) Interpret the effect of flipper length on body mass.
summary(model)

# 11) Use the fitted model to predict how much a penguin with flipper_length_mm = 190 will weigh.
new_penguin <- data.frame(flipper_length_mm = c(190))
predict(model, newdata = ---)
