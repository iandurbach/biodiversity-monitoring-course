# Hypothetical cup surveys: 1 = bean detected, 0 = none detected.
library(unmarked)

# Load data file
surveys <- read.csv("03_occupancy/game/cup_surveys.csv")
surveys$spoon_size <- factor(surveys$spoon_size, levels = c("s", "b"))
y <- as.matrix(surveys[, c("visit1", "visit2", "visit3", "visit4", "visit5")])

# Naive occupancy after 1 visit
mean(y[,1])  
# Naive occupancy after 2 visit
sum(rowSums(y[,1:2]) > 0)  
# Naive occupancy after 3 visits
mean(rowSums(y[,1:3]) > 0)  
# Naive occupancy after 4 visit
mean(rowSums(y[,1:4]) > 0)  
# Naive occupancy after 5 visits
mean(rowSums(y[,1:5]) > 0)  

# Create unmarkedFrameOccu object for occupancy model
umf <- unmarkedFrameOccu(
  y = y,
  siteCovs = data.frame(spoon_size = surveys$spoon_size)
)

# First formula: detection; second formula: occupancy.
m1 <- occu(formula = ~1          ~1, data = umf)
m2 <- occu(formula = ~spoon_size ~1, data = umf)
m3 <- occu(formula = ~spoon_size ~1, data = umf)

# Select preferred model using AIC. Smaller AIC is preferred.
fl <- fitList(
  "p(.) psi(.)" = m1,
  "p(spoon_size) psi(.)" = m2
)
ms <- modSel(fl)
ms  

# Look at results
summary(m1)
summary(m2)
predict(m2, type = "state")
predict(m2, type = "det",
        newdata = data.frame(spoon_size = factor(c("s", "b"),
                             levels = levels(surveys$spoon_size))),
        append = TRUE)
