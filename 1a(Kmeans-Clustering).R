dataset <- read.csv("C:/Atiya/MSC-IT/SY/Big Data/Practicals/Mall_Customers.csv")

dataset = dataset[4:5]

wcss = vector()
for (i in 1:10) {
  wcss[i] = sum(kmeans(dataset, i)$withinss)
}

plot(1:10,
     wcss,
     type = 'b',
     main = 'The Elbow Method',
     xlab = 'Number of clusters',
     ylab = 'WSS')

kmeans_result = kmeans(x = dataset, centers = 5)
y_kmeans = kmeans_result$cluster

library(cluster)

clusplot(dataset,
         y_kmeans,
         lines = 0,
         shade = TRUE,
         color = TRUE,
         labels = 2,
         main = 'Clusters of customers',
         xlab = 'Annual Income',
         ylab = 'Spending Score')