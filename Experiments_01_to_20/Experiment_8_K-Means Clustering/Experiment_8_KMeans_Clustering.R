# Run in RStudio: source(file.choose(), chdir = TRUE)
# Select this script; the live console output is also saved to Output.txt.
run_experiment <- function() {
  sink("Output.txt", split = TRUE)
  on.exit(sink(), add = TRUE)
  # Experiment 8: K-Means Clustering and Evaluation of Clustering Models
  set.seed(123)
  Income   <- c(15,16,17,18,20,19,21,45,48,50,52,47,49,51,85,88,90,92,87,95)
  Spending <- c(80,75,85,78,82,76,79,50,45,52,48,55,47,50,15,20,12,18,22,10)
  cust <- data.frame(Customer = 1:20, Income, Spending)
  # Scale the variables so both have equal weight
  X <- scale(cust[, c("Income", "Spending")])
  # Elbow method: total within-cluster sum of squares for k = 1..6
  wss <- sapply(1:6, function(k) kmeans(X, centers = k, nstart = 25)$tot.withinss)
  cat("Total within-cluster SS for k = 1 to 6:\n"); print(round(wss, 3))
  # Silhouette for k = 2..5
  library(cluster)
  cat("\nAverage silhouette width:\n")
  for (k in 2:5) {
    km <- kmeans(X, centers = k, nstart = 25)
    s  <- mean(silhouette(km$cluster, dist(X))[, 3])
    cat(" k =", k, ":", round(s, 3), "\n")
  }
  # Final model with k = 3
  km <- kmeans(X, centers = 3, nstart = 25)
  cust$Cluster <- km$cluster
  cat("\nCluster sizes:\n"); print(km$size)
  cat("\nCluster centres (original units):\n")
  print(aggregate(cbind(Income, Spending) ~ Cluster, data = cust, FUN = mean))
  cat("\nBetween_SS / Total_SS:", round(km$betweenss / km$totss * 100, 2), "%\n")
  cat("\nCluster membership:\n"); print(cust[order(cust$Cluster), c("Customer","Cluster")])
  png("exp8_kmeans.png", width = 1000, height = 450, res = 110)
  par(mfrow = c(1, 2))
  plot(1:6, wss, type = "b", pch = 19, col = "blue", xlab = "Number of clusters k",
       ylab = "Total within-cluster SS", main = "Elbow method")
  plot(cust$Income, cust$Spending, col = cust$Cluster, pch = 19, xlab = "Annual income",
       ylab = "Spending score", main = "K-Means clusters (k = 3)")
  centers <- aggregate(cbind(Income, Spending) ~ Cluster, data = cust, FUN = mean)
  points(centers$Income, centers$Spending, pch = 8, cex = 2, lwd = 2)
  dev.off()
  invisible(NULL)
}

run_experiment()
