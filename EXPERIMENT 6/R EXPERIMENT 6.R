# DATE: 07/12/2026
# Experiment 6: Linear Regression - Building, Evaluating and Choosing Models

# Step 1: Create Dataset
Hours <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 4, 6, 8, 10)

Attendance <- c(60, 65, 70, 62, 75, 80, 78, 85, 88, 90, 95, 85, 68, 72, 92)

Marks <- c(35, 41, 48, 47, 56, 63, 66, 72, 78, 83, 90, 55, 54, 65, 82)

d <- data.frame(Hours, Attendance, Marks)

cat("Original Dataset:\n")
print(d)


# Step 2: Train and Test Split
test_rows <- c(3, 8, 13)

train <- d[-test_rows, ]
test <- d[test_rows, ]


# Step 3: Simple Linear Regression
m1 <- lm(Marks ~ Hours, data = train)


# Step 4: Multiple Linear Regression
m2 <- lm(Marks ~ Hours + Attendance, data = train)


# Step 5: Display Coefficients
cat("\nModel 1: Marks ~ Hours\n")
print(round(coef(m1), 4))

cat("\nModel 2: Marks ~ Hours + Attendance\n")
print(round(coef(m2), 4))


# Step 6: RMSE Function
rmse <- function(a, p) {
  sqrt(mean((a - p)^2))
}


# Step 7: Model Evaluation
cat("\nR-squared M1:",
    round(summary(m1)$r.squared, 4),
    " M2:", round(summary(m2)$r.squared, 4), "\n")

cat("Adjusted R-squared M1:",
    round(summary(m1)$adj.r.squared, 4),
    " M2:", round(summary(m2)$adj.r.squared, 4), "\n")

cat("Train RMSE M1:",
    round(rmse(train$Marks, fitted(m1)), 3),
    " M2:", round(rmse(train$Marks, fitted(m2)), 3), "\n")

cat("Test RMSE M1:",
    round(rmse(test$Marks, predict(m1, test)), 3),
    " M2:", round(rmse(test$Marks, predict(m2, test)), 3), "\n")

cat("AIC M1:", round(AIC(m1), 2),
    " M2:", round(AIC(m2), 2), "\n")


# Step 8: Prediction
cat("\nPrediction for 9 hours and 80% attendance:\n")

print(round(
  predict(m2, data.frame(Hours = 9, Attendance = 80)), 2
))


# Step 9: Actual vs Predicted
cat("\nActual vs Predicted (Model 1):\n")

print(data.frame(
  Actual = test$Marks,
  Predicted = round(predict(m1, test), 2)
))


# Step 10: Reset Graphics Device
graphics.off()


# Step 11: Regression Line Graph
par(mfrow = c(1, 2))

plot(train$Hours, train$Marks,
     pch = 19,
     col = "blue",
     xlab = "Hours Studied",
     ylab = "Marks",
     main = "Regression Line (Model 1)")

abline(m1, col = "red", lwd = 2)


# Step 12: Residual Plot
plot(fitted(m1), resid(m1),
     pch = 19,
     col = "darkgreen",
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residual Plot")

abline(h = 0, lty = 2)


# Step 13: Reset Plot Layout
par(mfrow = c(1, 1))
