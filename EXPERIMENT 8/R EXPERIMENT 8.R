# DATE : 09/12/2026
# Experiment 8: K-Means Clustering and Evaluation of Clustering Models

# Step 1: Create Dataset
set.seed(123)

Income <- c(15,16,17,18,20,19,21,45,48,50,
            52,47,49,51,85,88,90,92,87,95)

Spending <- c(80,75,85,78,82,76,79,50,45,52,
              48,55,47,50,15,20,12,18,22,10)

cust <- data.frame(Customer = 1:20, Income, Spending)

cat("Customer Dataset:\n")
print(cust)


# Step 2: Scale the Variables
X <- scale(cust[, c("Income", "Spending")])


# Step 3: Elbow Method
wss <- sapply(1:6, function(k) {
  kmeans(X, centers = k, nstart = 25)$tot.withinss
})

cat("\nTotal within-cluster SS for k = 1 to 6:\n")
print(round(wss, 3))


# Step 4: Silhouette Evaluation
library(cluster)

cat("\nAverage Silhouette Width:\n")

for (k in 2:5) {
  km <- kmeans(X, centers = k, nstart = 25)
  
  s <- mean(silhouette(km$cluster, dist(X))[, 3])
  
  cat("k =", k, ":", round(s, 3), "\n")
}


# Step 5: Final K-Means Model (k = 3)
km <- kmeans(X, centers = 3, nstart = 25)

cust$Cluster <- km$cluster

cat("\nCluster Sizes:\n")
print(km$size)


# Step 6: Cluster Centres
cat("\nCluster Centres (Original Units):\n")

centers <- aggregate(
  cbind(Income, Spending) ~ Cluster,
  data = cust,
  FUN = mean
)

print(centers)


# Step 7: Between SS / Total SS
cat("\nBetween_SS / Total_SS:\n")

print(round(km$betweenss / km$totss * 100, 2))


# Step 8: Cluster Membership
cat("\nCluster Membership:\n")

print(cust[order(cust$Cluster),
           c("Customer", "Cluster")])


# Step 9: Reset Graphics Device
graphics.off()


# Step 10: Elbow Method Graph
par(mfrow = c(1, 2))

plot(1:6, wss,
     type = "b",
     pch = 19,
     col = "blue",
     xlab = "Number of clusters k",
     ylab = "Total within-cluster SS",
     main = "Elbow Method")


# Step 11: K-Means Clustering Graph
plot(cust$Income, cust$Spending,
     col = cust$Cluster,
     pch = 19,
     xlab = "Annual Income",
     ylab = "Spending Score",
     main = "K-Means Clusters (k = 3)")

points(centers$Income, centers$Spending,
       pch = 8,
       cex = 2,
       lwd = 2)


# Step 12: Reset Plot Layout
par(mfrow = c(1, 1))
