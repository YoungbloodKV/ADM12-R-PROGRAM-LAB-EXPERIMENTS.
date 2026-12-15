# Install if required
install.packages("cluster")
library(cluster)
# Load dataset
data(iris)
# Select numerical columns
x <- iris[, 1:4]
# Standardize the data
x_scaled <- scale(x)
# Calculate WCSS for different K values
wcss <- numeric(10)
for (k in 1:10) {
model <- kmeans(x_scaled, centers = k,
nstart = 25)
wcss[k] <- model$tot.withinss
}
# Display WCSS values
print(wcss)
# Elbow graph
plot(1:10, wcss,
type = "b",
xlab = "Number of Clusters",
ylab = "WCSS",
main = "Elbow Method")
