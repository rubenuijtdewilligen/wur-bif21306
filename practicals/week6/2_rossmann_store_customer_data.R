## Question 9
customers <- read.table("data/raw/rossmann.tsv", sep = "\t", head = TRUE)
head(customers[, 1:5])
dim(customers)
# 500 rows (stores) and 750 columns (measured dates)

## Question 10
str(customers)
# for some dates, most stores had 0 customers. these were probably Sundays.

## Question 11
distcustomers <- dist(customers[-1])
hc.complete = hclust(distcustomers, method = "complete")
hc.complete
plot(hc.complete, cex = 0.7)

## Question 12
hc.clusters <- cutree(hc.complete, k = 5)
table(hc.clusters)
customers5 <- customers[which(hc.clusters == 5), ]

## Question 13
customers1 <- customers[which(hc.clusters == 1), ]
hist(as.numeric(customers1[1, -1]), main = "Store from cluster 1")
# x-axis from 0 to 1200 customers per day
hist(as.numeric(customers5[1, -1]), main = "Store from cluster 5")
# x-axis from 2000 tot 5500 customers per day

# in cluster 5 are the 2 stores that have the highest amounts of customers
# in cluster 1 are the stores with the lowest amounts of customers

## Question 14
for (k in sort(unique(hc.clusters))) {
  cluster_matrix <- as.matrix(customers[hc.clusters == k, -1])
  cat("Cluster", k, "average:", mean(cluster_matrix), "\n")
}
# Cluster 1 average: 492.6627 
# Cluster 2 average: 860.2942 
# Cluster 3 average: 1613.52 
# Cluster 4 average: 2182.487 
# Cluster 5 average: 3260.107

# this confirms our explanation for question 13
