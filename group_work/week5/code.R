library(ggplot2)
library(chemometrics)
library(class)
library(tree)
library(randomForest)

set.seed(123)

# Load data
rawdata <- read.table("data/raw/county_facts_and_primary_results.txt", sep=" ",
                      header=TRUE, row.names=1)

dem = rawdata[,1:51]
dem$label = as.factor(ifelse(rawdata$Democrat_Bernie_Sanders_fracvotes > 0.5,
                             "B", "H"))

rps = rawdata[,1:51]
maxrps <- apply(rawdata[,c(57,59,61,63,65)], 1, max)
rps$label = as.factor(ifelse(rawdata$Republican_Donald_Trump_fracvotes==maxrps,
                             "T", "O"))

# --- k-nearest neighbour classification ---

## -- Democrats --

# Not normalized
ntrain_dem <- round(nrow(dem)*0.75)
train_dem <- sample(1:nrow(dem), ntrain_dem)
res_dem <- knnEval(dem[,1:51],dem[,52],train_dem,kfold=10,
               knnvec=seq(1,25,1),legpos="bottomright")

training_dem <- dem[train_dem,]
testing_dem <- dem[-train_dem,]

pred_knn_dem <- knn(training_dem[,1:51], testing_dem[,1:51], training_dem[,52], k=22)
cm_dem <- table(testing_dem[, 52], pred_knn_dem)
cm_dem

length(which(pred_knn_dem == testing_dem[, 52])) / length(pred_knn_dem)
diag(cm_dem) / rowSums(cm_dem)

# Normalized
ndem <- dem
ndem[,1:51] <- scale(dem[,1:51])

ntrain_ndem <- round(nrow(ndem)*0.75)
train_ndem <- sample(1:nrow(ndem), ntrain_ndem)
res_ndem <- knnEval(ndem[,1:51],ndem[,52],train_ndem,kfold=10,
                   knnvec=seq(1,25,1),legpos="bottomright")

training_ndem <- ndem[train_ndem,]
testing_ndem <- ndem[-train_ndem,]

pred_knn_ndem <- knn(training_ndem[,1:51], testing_ndem[,1:51], training_ndem[,52], k=13)
cm_ndem <- table(testing_ndem[, 52], pred_knn_ndem)
cm_ndem

length(which(pred_knn_ndem == testing_ndem[, 52])) / length(pred_knn_ndem)
diag(cm_ndem) / rowSums(cm_ndem)

## -- Republicans --

# Not normalized
ntrain_rps <- round(nrow(rps)*0.75)
train_rps <- sample(1:nrow(rps), ntrain_rps)
res_rps <- knnEval(rps[,1:51],rps[,52],train_rps,kfold=10,
                   knnvec=seq(1,25,1),legpos="bottomright")

training_rps <- rps[train_rps,]
testing_rps <- rps[-train_rps,]

pred_knn_rps <- knn(training_rps[,1:51], testing_rps[,1:51], training_rps[,52], k=22)
cm_rps <- table(testing_rps[, 52], pred_knn_rps)
cm_rps

length(which(pred_knn_rps == testing_rps[, 52])) / length(pred_knn_rps)
diag(cm_rps) / rowSums(cm_rps)

# Normalized
nrps <- rps
nrps[,1:51] <- scale(rps[,1:51])

ntrain_nrps <- round(nrow(nrps)*0.75)
train_nrps <- sample(1:nrow(nrps), ntrain_nrps)
res_nrps <- knnEval(nrps[,1:51],nrps[,52],train_nrps,kfold=10,
                    knnvec=seq(1,25,1),legpos="bottomright")

training_nrps <- nrps[train_nrps,]
testing_nrps <- nrps[-train_nrps,]

pred_knn_nrps <- knn(training_nrps[,1:51], testing_nrps[,1:51], training_nrps[,52], k=13)
cm_nrps <- table(testing_nrps[, 52], pred_knn_nrps)
cm_nrps

length(which(pred_knn_nrps == testing_nrps[, 52])) / length(pred_knn_nrps)
diag(cm_nrps) / rowSums(cm_nrps)

# --- Random Forest ---

## -- Democrats --
testlab_dem <- dem[-train_dem, ]$label

# Single tree
tree_dem <- tree(label ~ ., data = dem[train_dem,])
summary(tree_dem)
preds_dem <- predict(tree_dem,newdata=dem[-train_dem,],type="class")
length(which(preds_dem==testlab_dem)) / length(preds_dem)

plot(tree_dem); text(tree_dem)
cv.results <- cv.tree(tree_dem, FUN = prune.misclass)
plot(cv.results$size, cv.results$dev, type="b")
pruned.tree_dem <- prune.misclass(tree_dem, best=3)

# Plot the pruned, single tree for democrats 
plot(pruned.tree_dem); text(pruned.tree_dem)
summary(pruned.tree_dem)

# Random forest for democrats
rf_dem <- randomForest(label ~ ., dem[train_dem,])
preds_rf_dem <- predict(rf_dem, newdata = testing_dem, type="response")
length(which(preds_rf_dem == testlab_dem)) / length(preds_rf_dem)
plot(rf_dem)
table(testing_dem[,52], preds_rf_dem)

## -- Republicans --
testlab_rps <- rps[-train_rps, ]$label

# Single tree
tree_rps <- tree(label ~ ., data = rps[train_rps,])
summary(tree_rps)
preds_rps <- predict(tree_rps,newdata=rps[-train_rps,],type="class")
length(which(preds_rps==testlab_rps)) / length(preds_rps)

plot(tree_rps); text(tree_rps)
cv.results <- cv.tree(tree_rps, FUN = prune.misclass)
plot(cv.results$size, cv.results$dev, type="b")
pruned.tree_rps <- prune.misclass(tree_rps, best=8)

# Plot the pruned, single tree for republicans 
plot(pruned.tree_rps); text(pruned.tree_rps)
summary(pruned.tree_rps)

# Random forest for republicans
rf_rps <- randomForest(label ~ ., rps[train_rps,])
preds_rf_rps <- predict(rf_rps, newdata = testing_rps, type="response")
length(which(preds_rf_rps == testlab_rps)) / length(preds_rf_rps)
plot(rf_rps)
table(testing_rps[,52], preds_rf_rps)
