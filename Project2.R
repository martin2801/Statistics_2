rm(list = ls())
library(tidyverse)
library(cluster)
library(dplyr)
library(corrplot)
setwd("/Users/martinsenekowitsch/Documents/FH/2_Semester/Statistik/Hausübung")

red <- read.csv("winequality-red.csv", sep=";", dec=".")
white <- read.csv("winequality-white.csv", sep=";", dec=".")
red$color <- "red"
white$color <- "white"

str(red)
str(white)

wine <- rbind(red, white)
str(wine)

wine$color_binary <- ifelse(wine$color == "red", 0, 1)

numeric_wine <- select(wine, where(is.numeric))
str(numeric_wine)
cor(numeric_wine)

# Create correlation matrix
cor_matrix <- cor(numeric_wine)

# Plot
corrplot(cor_matrix, method = "circle", type = "upper", 
         tl.col = "black", tl.cex = 0.8, number.cex = 0.7)


#  ---------------------LM----------------------------
# quality wine total
model_qt <- lm(quality ~ fixed.acidity + volatile.acidity + citric.acid + residual.sugar + chlorides +
                 free.sulfur.dioxide + total.sulfur.dioxide + density + pH + sulphates + alcohol, data = wine)
summary(model_qt)

# alcohol total
model_at <- lm(alcohol ~ fixed.acidity + volatile.acidity + citric.acid + residual.sugar + chlorides +
                 free.sulfur.dioxide + total.sulfur.dioxide + density + pH + sulphates + quality, data = wine)
summary(model_at)


# # quality red
# model_qr <- lm(quality ~ fixed.acidity + volatile.acidity + citric.acid + residual.sugar + chlorides +
#                  free.sulfur.dioxide + total.sulfur.dioxide + density + pH + sulphates + alcohol, data = red)
# summary(model_qr)
# 
# # quality white
# model_qw <- lm(quality ~ fixed.acidity + volatile.acidity + citric.acid + residual.sugar + chlorides +
#                  free.sulfur.dioxide + total.sulfur.dioxide + density + pH + sulphates + alcohol, data = white)
# summary(model_qw)

#  ---------------------PCA----------------------------
data <- wine[ ,1:11]
data1 <- scale(data)

PCA_wine <- princomp(data1, scale. = TRUE)
summary(PCA_wine)
# sdev
PCA_wine$sdev
PCA_wine$sdev^2 #Eigenvalues
(PCA_wine$sdev^2)/sum(PCA_wine$sdev) #proportion of variance by PC
# loadings
PCA_wine$loadings
print(PCA_wine$loadings, cutoff=0)
# scores
head(PCA_wine$scores)

# corrolations, are scores correleated with the original values?
scores_wine <- as.data.frame(PCA_wine$scores)
numeric_wine_ws <- cbind(data1, scores_wine)
correlation_with_scores <- round(cor(numeric_wine_ws), 3)
print(correlation_with_scores)
corrplot(correlation_with_scores, method = "circle", type = "upper", 
         tl.col = "black", tl.cex = 0.8, number.cex = 0.7)

# PCA plots 
plot(PCA_wine)
biplot(PCA_wine)

# Get scores, add color
scores <- as.data.frame(PCA_wine$scores)
scores$color <- numeric_wine$color_binary  # 0 = red, 1 = white

# Get loadings for PC1 and PC2
loadings <- PCA_wine$loadings[, 1:2]
loadings_df <- as.data.frame(loadings)
loadings_df$varnames <- rownames(loadings_df)

# plot biplot
library(ggplot2)
ggplot(scores, aes(x = Comp.1, y = Comp.2, color = factor(color))) +
  geom_point(alpha = 0.6, size = 0.2) +
  geom_segment(data = loadings_df, aes(x = 0, y = 0, 
                                       xend = Comp.1 * 5, 
                                       yend = Comp.2 * 5), 
               arrow = arrow(length = unit(0.2, "cm")), color = "black") +
  geom_text(data = loadings_df, aes(x = Comp.1 * 5.5, y = Comp.2 * 5.5, label = varnames), 
            color = "black", size = 3) +
  scale_color_manual(values = c("red", "light green"), labels = c("Red", "White"), name = "Wine Type") +
  labs(title = "PCA Biplot of Wine Dataset", x = "PC1", y = "PC2") +
  theme_minimal()

ggplot(scores, aes(x = Comp.1, y = Comp.2, color = factor(wine$quality))) +
  geom_point(alpha = 0.6, size = 0.2) +
  geom_segment(data = loadings_df, aes(x = 0, y = 0, 
                                       xend = Comp.1 * 5, 
                                       yend = Comp.2 * 5), 
               arrow = arrow(length = unit(0.2, "cm")), color = "black") +
  geom_text(data = loadings_df, aes(x = Comp.1 * 5.5, y = Comp.2 * 5.5, label = varnames), 
            color = "black", size = 3) +
  scale_color_brewer(palette = "Spectral", name = "Quality") +
  labs(title = "PCA Biplot Colored by Wine Quality", x = "PC1", y = "PC2") +
  theme_minimal()


# ---------------------Cluster Analysis----------------------------
library(cluster)
X <- split(wine, wine$color)
X

set.seed(1234)
X1 <- slice_sample(X$red, n=30)
X2 <- slice_sample(X$white, n=30)
Y <- rbind(X1, X2)

Ynum <- scale(Y[ , 1:12 ])

cluster_results <- hclust(dist(Ynum))
plot(cluster_results)
rect.hclust(cluster_results, k=2)

# Add labels
wine_type <- factor(Y$color)  # Should be "red" or "white"

# Plot dendrogram with color labels
library(dendextend)
dend <- as.dendrogram(cluster_results)
labels_colors(dend) <- ifelse(wine_type == "red", "red", "green")
plot(dend, main = "Hierarchical Clustering with Wine Type Labels")
legend("topright", legend = c("Red", "White"), fill = c("red", "green"))
rect.hclust(cluster_results, k=2)

#K-means

winenum <- data.frame(scale(wine[ , 1:12]))
result2 <- clara(winenum, k=2, samples=1000)
names(result2)
head(winenum)

wine$cluster <- result2$clustering

table(wine$color, wine$cluster)


# ---------------------GLM----------------------------
# predict color of wine
model_ct <- glm(color_binary ~ fixed.acidity + volatile.acidity + citric.acid + residual.sugar + chlorides +
                  free.sulfur.dioxide + total.sulfur.dioxide + density + pH + sulphates + alcohol + quality,
                data = wine, family = binomial)
summary(model_ct)
confint(model_ct)

wine$pred1 = predict.glm(model_ct, wine, type="link") # default if you omit type
wine$pred2 = round(predict.glm(model_ct, wine, type="response"), 0)
head(wine)

table(wine$color, wine$pred2)


