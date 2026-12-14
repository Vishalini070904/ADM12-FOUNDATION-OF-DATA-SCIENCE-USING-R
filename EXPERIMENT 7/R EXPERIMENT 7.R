# DATE : 09/12/2026
# Experiment 7: Logistic Regression - Classification and Model Validation

# Step 1: Create Dataset
Hours <- c(1,2,3,4,5,6,7,8,9,10,2,4,5,6,3,7,8,9,1,5,6,4,7,10)

Attend <- c(50,55,60,72,58,65,80,75,85,90,78,62,70,82,55,68,88,92,65,60,74,80,60,95)

Pass <- c(0,0,0,0,0,1,1,1,1,1,0,0,1,0,0,0,1,1,0,0,1,1,0,1)

d <- data.frame(Hours, Attend, Pass)

cat("Original Dataset:\n")
print(d)


# Step 2: Train and Test Split
test_rows <- c(2, 5, 9, 12, 17, 22)

train <- d[-test_rows, ]
test <- d[test_rows, ]


# Step 3: Logistic Regression Model
model <- glm(Pass ~ Hours + Attend,
             data = train,
             family = binomial)

cat("\nCoefficients:\n")
print(round(coef(model), 4))


# Step 4: Odds Ratios
cat("\nOdds Ratios:\n")
print(round(exp(coef(model)), 4))


# Step 5: Predicted Probabilities and Classes
prob <- predict(model, test, type = "response")

pred <- ifelse(prob >= 0.5, 1, 0)

cat("\nTest Set Probabilities and Predictions:\n")

print(data.frame(
  Hours = test$Hours,
  Attend = test$Attend,
  Prob = round(prob, 3),
  Predicted = pred,
  Actual = test$Pass
))


# Step 6: Confusion Matrix
cm <- table(
  Actual = factor(test$Pass, levels = 0:1),
  Predicted = factor(pred, levels = 0:1)
)

cat("\nConfusion Matrix:\n")
print(cm)


# Step 7: Evaluation Metrics
TP <- cm[2,2]
TN <- cm[1,1]
FP <- cm[1,2]
FN <- cm[2,1]

cat("\nAccuracy:",
    round((TP + TN) / sum(cm), 3), "\n")

cat("Precision:",
    round(TP / (TP + FP), 3), "\n")

cat("Recall:",
    round(TP / (TP + FN), 3), "\n")


# Step 8: AUC Calculation
auc <- function(y, p) {
  pos <- p[y == 1]
  neg <- p[y == 0]
  
  mean(outer(pos, neg, ">") +
         0.5 * outer(pos, neg, "=="))
}

cat("AUC (Test):",
    round(auc(test$Pass, prob), 3), "\n")


# Step 9: Prediction for New Student
new <- data.frame(Hours = 6, Attend = 70)

cat("\nProbability of Passing:\n")

print(round(
  predict(model, new, type = "response"), 3
))


# Step 10: ROC Curve using Training Data

p_tr <- fitted(model)

th <- sort(unique(c(0, p_tr, 1)),
           decreasing = TRUE)

tpr <- sapply(th, function(t) {
  mean(p_tr[train$Pass == 1] >= t)
})

fpr <- sapply(th, function(t) {
  mean(p_tr[train$Pass == 0] >= t)
})


# Step 11: Display ROC Curve in Plots Tab

graphics.off()

plot(fpr, tpr,
     type = "l",
     lwd = 2,
     col = "blue",
     xlab = "False Positive Rate",
     ylab = "True Positive Rate",
     main = "ROC Curve (Training Data)",
     xlim = c(0, 1),
     ylim = c(0, 1))

abline(0, 1, lty = 2, col = "red")

# End of Experiment 7
