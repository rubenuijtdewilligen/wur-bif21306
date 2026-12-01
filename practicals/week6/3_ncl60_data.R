library(ISLR)
nci.labs=NCI60$labs
nci.data=NCI60$data

### --- CLUSTERING CELL LINES ---

## Question 15
dim(nci.data)
# 64 rows (cancer cells) and 6830 columns (gene expression measurements)

## Question 16
table(nci.labs)
# Renal (kidney) cancer and NSCLC (Non-small cell lung cancer) have the highest
# number of samples
nrow(table(nci.labs))
# there are 14 types of cancer in the dataset

## Question 17
nci.datascaled <- scale(nci.data, center = TRUE, scale = TRUE)

## Question 18
datascaled.dist <- dist(nci.datascaled)
hc.complete <- hclust(datascaled.dist, method = "complete")
hc.complete
plot(hc.complete, cex = 0.7, labels = nci.labs)
# cell lines within a single cancer type tend to cluster together

## Question 19
hc.clusters <- cutree(hc.complete, 4)
table(hc.clusters, nci.labs)
# cluster 3 is only K562A-repro, K562B-repro and LEUKEMIA (all leukemia)
# cluster 4 is mainly COLON and BREAST
# cluster 1 contains all MELANOMA and OVARIAN lines, almost all RENAL and NSCLC lines
# cluster 2 is sort of a catch-the-rest

## --- CLUSTERING GENES ---

tdata=t(nci.data)
dim(tdata)
# 6830 x 64
# we transpose to make sure that the fuction dist will calculate distances
# between genes instead of samples

# then we select the top 100 genes with the highest difference between their
# lowest and highest expression value
mymin<-apply(tdata,1,min)
mymax<-apply(tdata,1,max)
minmax=mymax-mymin
top100=which(minmax>8.34)
tdata<-tdata[top100,]

## Question '20' (the 2nd question 18 according to practical pdf)
thc.out <- hclust(dist(scale(tdata)), method = "complete")
plot(thc.out, cex = 0.7)

tclusters <- cutree(thc.out, k = 4)
table(tclusters)
# cluster 1 is of size 6, cluster 2 is of size 43, 3 of 33 and 4 of 18

hc1d = as.dendrogram(thc.out)
cuthcd = cut(hc1d,h=16)
library(tidyverse)
library(ggplot2)
nci.hclust1 <- as.data.frame((scale(tdata)[unlist(cuthcd$lower[[1]]),]))
nci.hclust1 <- tibble::rownames_to_column(nci.hclust1, var = "gene_id")
nci.hclust1 <- pivot_longer(nci.hclust1, cols = -gene_id,
                            names_to = "cell_lines", values_to = "expression")

ggplot(data = nci.hclust1, aes(x=cell_lines, y=gene_id, fill=expression)) +
  geom_tile() +
  scale_fill_continuous() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1,size = 6, hjust = 1)) +
  theme(axis.text.y=element_text(size=10)) +
  labs(y = "Genes", x = "Cell Lines")

nci.hclust2 <- as.data.frame((scale(tdata)[unlist(cuthcd$lower[[2]]), ]))
nci.hclust2 <- tibble::rownames_to_column(nci.hclust2, var = "gene_id")
nci.hclust2 <- pivot_longer(nci.hclust2, cols = -gene_id,
                            names_to = "cell_lines", values_to = "expression")

ggplot(data = nci.hclust2, aes(x=cell_lines, y=gene_id, fill=expression)) +
  geom_tile() +
  scale_fill_continuous() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1,size = 6, hjust = 1)) +
  theme(axis.text.y=element_text(size=10)) +
  labs(y = "Genes", x = "Cell Lines")

## Question '21' (question 20 according to practical pdf)
cor_matrix <- cor(t(scale(tdata)))
cor_dist <- as.dist(1 - cor_matrix)
thc.cor <- hclust(cor_dist, method = "complete")

plot(thc.cor, cex = 0.7, main = "Gene clustering (1 - correlation)")
tclusters.cor <- cutree(thc.cor, k = 4)
table(tclusters.cor)

table(Euclidisch = cutree(thc.out, k = 4), Correlatie = tclusters.cor)
