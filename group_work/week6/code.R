data <- read.table('data/raw/county_facts_and_primary_results.txt', sep=" ",
                   header=T, row.names = 1)

# Hierarchical clustering without scaling (only socio-economic variables)
distdata <- dist(data[, 1:51])
hc.complete <- hclust(distdata)
plot(hc.complete, cex = 0.1)

cut6 <- cutree(hc.complete, k = 6)
table(cut6)

cluster2 <- data[which(cut6 == 2),]
heatmap(as.matrix(cluster2[, 1:51]))

cluster6 <- data[which(cut6 == 6),]
heatmap(as.matrix(cluster6[, 1:51]))

# Hierarchical clustering for scaled data (only socio-economic variables)
data_scaled <- scale(data[, 1:51], center = TRUE, scale = TRUE)
distdata_scaled <- dist(data_scaled)
hc.complete_scaled <- hclust(distdata_scaled)
hc.complete_scaled
plot(hc.complete_scaled, cex = 0.1)

cut6_scaled <- cutree(hc.complete_scaled, k = 6)
table(cut6_scaled)

cluster2_scaled <- data_scaled[which(cut6_scaled == 2), ]
heatmap(cluster2_scaled, scale = "none")

cluster5_scaled <- data_scaled[which(cut6_scaled == 5), ]
heatmap(cluster5_scaled, scale = "none")

# Scale data for questions 3 and 4
data_withoutabsvotes <- data[, c(1:51, seq(53, 65, by = 2))]
data_withoutabsvotes[data_withoutabsvotes == -1] <- NA
# remove NA's, transpose and scale
data_withoutabsvotes_scaled <- na.omit(t(scale(data_withoutabsvotes)))

# K-means clustering
km <- kmeans(data_withoutabsvotes_scaled, centers = 5, nstart = 25)

# Hierarchical clustering
hc <- hclust(dist(data_withoutabsvotes_scaled), method = "complete")
plot(hc, cex = 0.6)
hc_cut <- cutree(hc, k = 5)

# Compare K-means vs. hierarchical (question 3)
table(Kmeans = km$cluster, Hierarchical = hc_cut)
# View clusters (question 4)
split(rownames(data_withoutabsvotes_scaled), km$cluster)

# Plot two largest PCA's
pc <- prcomp(data_withoutabsvotes_scaled)
summary(pc)
plot(pc$x[, 1], pc$x[, 2], col = km$cluster + 1, pch = 19,
     xlab = "PC1", ylab = "PC2", main = "K-means with 5 centers")
