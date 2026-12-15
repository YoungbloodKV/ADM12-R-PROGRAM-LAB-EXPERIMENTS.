data(mtcars)
# Build a linear regression model
model <- lm(mpg ~ wt, data = mtcars)
# Display model summary
summary(model)
# Predict mpg for a new vehicle
new_car <- data.frame(wt = 3.0)
prediction <- predict(model, new_car)
print(prediction)
# Plot the relationship
plot(mtcars$wt, mtcars$mpg,
main = "Weight vs Fuel Efficiency",
xlab = "Weight",
ylab = "Miles per Gallon",                
pch = 19)
abline(model)