simdata <- read.table('data/raw/makesimdat.txt')

## Question 1
plot(simdata, col = rep(c(2,3), each=25))
# there is a rectangle of points in the top left and one in the bottom right
boxplot(simdata, col=c(2,3))
# the data just not overlaps

## Question 2
km.out <- kmeans(simdata, 2, nstart=20)
km.out$cluster
#  [1] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1

## Question 3
plot(simdata, col=(km.out$cluster +1), main="K-Means Clustering
     Results with K=2", xlab="", ylab="", pch=19, cex=2)

## Question 4
km.out3 <- kmeans(simdata, 3, nstart=20)
km.out3$cluster
plot(simdata, col=(km.out3$cluster +1), main="K-Means Clustering
     Results with K=3", xlab="", ylab="", pch=19, cex=2)
# using K=3 instead of K=2 splits the bottom-right group into 2 groups,
# giving a total of 3

## Question 5
set.seed(3)

km.out1 <- kmeans(simdata, 3, nstart=1)
km.out1$tot.withinss

km.out20 <- kmeans(simdata, 3, nstart=20)
km.out20$tot.withinss
# a lower tot.withinss is better. we expect nstart=20 to give the best result.
# they both give 97.97927, so they are equally as good. nstart=1 immediately
# finds the best centers

## Question 6
dm <- dist(simdata)
# dm is a list with 1225 values. even though we might expect 50x50=25000,
# this happens because we do not save the distances twice: d(A,B)=d(B,A) and
# we do not save the diagonal (all values 0)
as.matrix(dm)[1:5, 1:5]
# visualising this as a matrix gives a symmetrical table with 0 on the diagonal

## Question 7
hc.complete = hclust(dm, method = "complete")
hc.complete
plot(hc.complete, cex = 0.7)

hc.average = hclust(dm, method = "average")
hc.average
plot(hc.average, cex = 0.7)
# for both methods, the 2 groups are visible, but complete finds them earlier
# for average, 16 joins the right group quite late
# complete linkage gets together at height 9.8 and average at 5.5
# the results are similar to k-means

## Question 8
ch2.complete <- cutree(hc.complete, k = 2)
ch2.complete
ch2.average <- cutree(hc.average, k = 2)
ch2.average
# average splits into groups of 28 vs 22 instead of the correct 25 vs 25
# this can also be seen in the dendogram, 33, 44 and 46 are at the wrong side
