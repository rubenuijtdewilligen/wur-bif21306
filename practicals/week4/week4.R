# Load the required libraries
library(keras3)
library(Rtsne)
library(uwot)
library(ggplot2)
library(ggsci)
library(magick)

# Load the Fashion MNIST data set
fashion_mnist <- dataset_fashion_mnist()

n_samples = 5000

X <- fashion_mnist$train$x[1:n_samples,,]
Y <- fashion_mnist$train$y[1:n_samples]

class_names <- c("T-shirt/top", "Trouser", "Pullover", "Dress", "Coat",
                 "Sandal", "Shirt", "Sneaker", "Bag", "Ankle boot")

X_reshaped <- array_reshape(X, c(nrow(X), 784))

df_fashion <- as.data.frame(X_reshaped)
df_fashion$label <- as.factor(Y)
df_fashion$label_name <- factor(class_names[Y + 1], levels = class_names)

par(mfrow = c(5, 5), mar = c(0, 0, 2, 0))

for (i in c(1:25)) {
  img <- matrix(as.numeric(df_fashion[i, 1:784]), nrow = 28, byrow = TRUE)
  label <- as.character(df_fashion$label_name[i])
  
  image(
    1:28,
    1:28,
    t(apply(img, 2, rev)),
    col = gray.colors(256),
    axes = FALSE,
    main = label,
    asp = 1
  )
}

####
mean_nonzero <- apply(df_fashion[, 1:784], 1, function(x) mean(x[x > 0]))
sd_nonzero <- apply(df_fashion[, 1:784], 1, function(x) sd(x[x > 0]))

df_fashion_summary_nonzero <- data.frame(
  mean_intensity = mean_nonzero,
  sd_intensity = sd_nonzero,
  label_name = df_fashion$label_name
)

ggplot(df_fashion_summary_nonzero, aes(x = label_name, y = mean_intensity,
                               fill = label_name)) +
  geom_boxplot() +
  scale_fill_observable() +
  labs(title = "Mean Image Intensity per Class",
       x = "Class",
       y = "Mean Image Intensity") +
  theme_bw() +
  theme(legend.position = "none")

ggplot(df_fashion_summary_nonzero, aes(x = label_name, y = sd_intensity,
                               fill = label_name)) +
  geom_boxplot() +
  scale_fill_observable() +
  labs(title = "SD of Image Intesity Intensity per Class",
       x = "Class",
       y = "SD of Image Intensity") +
  theme_bw() +
  theme(legend.position = "none")

#####
p <- prcomp(df_fashion_summary_nonzero[,-3])
plot(p)
summary(p)
biplot(p, scale=TRUE)

####
tsne_emb = Rtsne(
  df_fashion_summary_nonzero[,-3],
  dims = 2,
  perplexity = 50,
  pca = TRUE,
  max_iter = 500,
  n_neighbours = 30,
  min_dist=2,
  metric=
)

df_fashion_tsne <- data.frame(
  x = tsne_emb$Y[, 1],
  y = tsne_emb$Y[, 2],

  label_name = df_fashion$label_name
)

ggplot(df_fashion_tsne, aes(x = x, y = y, color = label_name)) +
  geom_point(alpha = 0.7, size = 1.5) +
  scale_color_observable() +
  labs(
    title = "t-SNE",
    x = "t-SNE 1",
    y = "t-SNE 2",
    color = "Class"
  ) +
  theme_bw()

####
umap_emb <- umap(
  df_fashion[, 1:784],
  n_neighbors = 5,
  metric = "euclidean",
  min_dist = 0.1
)

df_fashion_umap <- data.frame(
  x = umap_emb[, 1],
  y = umap_emb[, 2],
  label_name = df_fashion$label_name
)

ggplot(df_fashion_umap, aes(x = x, y = y, color = label_name)) +
  geom_point(alpha = 0.7, size = 1.5) +
  scale_color_observable() +
  labs(
    title = "UMAP",
    x = "UMAP 1",
    y = "UMAP 2",
    color = "Class"
  ) +
  theme_bw()

#######
img <- image_read("data/raw/custom.png")
img <- image_convert(img, colorspace = "gray")
img <- image_resize(img, "28x28!")

img_data <- image_data(img, channels = "gray")
img_matrix <- as.numeric(img_data[1,,])
img_vector <- as.numeric(as.vector(t(img_matrix)))

if (max(img_vector) <= 1) {
  img_vector <- img_vector * 255
}

df_fashion_custom <- as.data.frame(t(img_vector))
colnames(df_fashion_custom) <- colnames(df_fashion)[1:784]

combined_class_names <- c(class_names, "Brakka")
df_fashion_custom$label <- factor(10)
df_fashion_custom$label_name <- factor("Brakka", levels = combined_class_names)

df_fashion_temp <- df_fashion
df_fashion_temp$label_name <- factor(df_fashion_temp$label_name, levels = combined_class_names)

df_fashion_combined <- rbind(df_fashion_temp, df_fashion_custom)

par(mfrow = c(5, 5), mar = c(0, 0, 2, 0))
last_idx <- (nrow(df_fashion_combined) - 24):nrow(df_fashion_combined)

for (i in last_idx) {
  img <- matrix(as.numeric(df_fashion_combined[i, 1:784]), nrow = 28, byrow = TRUE)
  label <- as.character(df_fashion_combined$label_name[i])
  
  image(
    1:28,
    1:28,
    t(apply(img, 2, rev)),
    col = gray.colors(256),
    axes = FALSE,
    main = label,
    asp = 1)
}

####
tsne_emb <- Rtsne(
  df_fashion_combined[, 1:784],
  dims = 2,
  perplexity = 50,
  pca = TRUE,
  max_iter = 500,
  check_duplicates = FALSE
)

df_fashion_tsne <- data.frame(
  x = tsne_emb$Y[, 1],
  y = tsne_emb$Y[, 2],
  label_name = df_fashion_combined$label_name
)

custom_idx <- which(df_fashion_tsne$label_name == "Brakka")

ggplot(df_fashion_tsne[-custom_idx, ], aes(x = x, y = y, color = label_name)) +
  geom_point(alpha = 0.7, size = 1.5) +
  geom_point(
    data = df_fashion_tsne[custom_idx, ],
    aes(x = x, y = y),
    shape = 4,
    size = 5,
    stroke = 2,
    color = "black"
  ) +
  geom_point(
    data = df_fashion_tsne[1100, ],
    aes(x = x, y = y),
    shape = 4,
    size = 5,
    stroke = 2,
    color = "red"
  ) +
  scale_color_observable() +
  labs(
    title = "t-SNE met Custom afbeelding (X)",
    x = "t-SNE 1",
    y = "t-SNE 2",
    color = "Class"
  ) +
  theme_bw()

#####
umap_emb <- umap(
  df_fashion_combined[, 1:784],
  n_neighbors = 15,
  metric = "euclidean",
  min_dist = 0.01
)

df_fashion_umap <- data.frame(
  x = umap_emb[, 1],
  y = umap_emb[, 2],
  label_name = df_fashion_combined$label_name
)

custom_idx <- which(df_fashion_umap$label_name == "Custom")
if (length(custom_idx) == 0) {
  custom_idx <- nrow(df_fashion_umap)
}

ggplot(df_fashion_umap[-custom_idx, ], aes(x = x, y = y, color = label_name)) +
  geom_point(alpha = 0.7, size = 1.5) +
  geom_point(
    data = df_fashion_umap[custom_idx, ],
    aes(x = x, y = y),
    shape = 4,
    size = 6,
    stroke = 2,
    color = "black"
  ) +
  scale_color_observable() +
  labs(
    title = "UMAP met Custom afbeelding (X)",
    x = "UMAP 1",
    y = "UMAP 2",
    color = "Class"
  ) +
  theme_bw()

####
custom_vec <- as.numeric(df_fashion_combined[custom_idx, 1:784])

pixels_matrix <- as.matrix(df_fashion_combined[, 1:784])
distances <- sqrt(rowSums(sweep(pixels_matrix, 2, custom_vec, "-")^2))

distances[custom_idx] <- Inf

nn_idx <- which.min(distances)

print(paste("Dichtstbijzijnde buur heeft index:", nn_idx, 
            "- Klasse:", df_fashion_combined$label_name[nn_idx]))
