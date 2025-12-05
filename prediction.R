# Predict the Level of lung cancer severity 
library(dplyr)
library(tidyverse)
lung_data<-read.csv("lung_cancer_examples.csv")
head(lung_data)

# Check structure
str(lung_data)

# Summary statistics
summary(lung_data)
# Check for missing values
colSums(is.na(lung_data))
# Define X (independent variable) and y (dependent variable)
Level<-lung_data$Result
data<-lung_data %>% select(-Result)

model1 <- lm(Level ~ Age, data = lung_data)
summary(model1)

predicted <- predict(model1)
plot(data$Age, predicted,xlab="Age",ylab="predicted", main="Predicted vs Age")  


model2 <- lm(Level ~ Age + Smokes + Alkhol + AreaQ, data = lung_data)
summary(model2)

# Predict values using the model
predicted <- predict(model2)

# Predict values using the model
predicted <- predict(model2)

# Plot actual vs predicted
plot(lung_data$Level, predicted,
     main = "Actual vs Predicted Level",
     xlab = "Actual Level", ylab = "Predicted Level",
     col = "blue", pch = 16)
abline(0, 1, col = "red")

model <- glm(Level ~ Age + Smokes + Alkhol + AreaQ, data = lung_data, family = binomial)
predicted <- predict(model)
plot(data$Age, predicted,xlab="Age",ylab="predicted", main="Predicted vs Age")  

coeffs <- coef(model1)
intercept <- round(coeffs[1], 2)
slope <- round(coeffs[2], 2)

equation <- paste("Level = ", intercept, "+", slope, "* Age")
print(equation)

plot(lung_data$Age, lung_data$Level, pch = 16, col = "blue",
     main = "Linear Fit: Level vs Age", xlab = "Age", ylab = "Level")
abline(model1, col = "red", lwd = 2)

# Add equation as text to the plot
text(x = 40, y = 10, labels = equation, col = "darkred", cex = 0.6)
