#Chapter 7. Final Project
#Breast Cancer Project Part 1

options(digits = 3)
library(matrixStats)
library(tidyverse)
library(caret)
library(dslabs)
data(brca)

#Q1
str(brca)
dim(data.frame(brca$y))
dim(data.frame(brca$x))
#alternative:
dim(brca$x)

str(brca$y)
mean(brca$y=="M")
which(colMeans(brca$x) == max(colMeans(brca$x)))
which(colSds(brca$x) == min(colSds(brca$x)))
#alternative:
which.max(colMeans(brca$x))
which.min(colSds(brca$x))

#Q2 Scaling the matrix
x1 <- with(brca, sweep(x, 2, colMeans(x, na.rm = TRUE)))
x2 <- sweep(x1, 2, colSds(brca$x), FUN = "/")
sd(x2[, 1])
median(x2[, 1])

#########################################################
###Project Part 2
#PCA: proportion of variance
pca <- prcomp(x2)
pca
summary(pca)

dim(pca$rotation)
#rotation holds the loadings: how much each original column contributes to each component.
dim(pca$x)
#x holds the scores: where each row sits along each component.
graphics.off()   # closes all devices and resets par() and layout()

plot(pca$sdev) #plots standard deviation of each component
#This is essentially a scree plot. An "elbow", where the values drop and then level off, 
#suggests how many components are worth keeping.

var_explained <- cumsum(pca$sdev^2/sum(pca$sdev^2))
var_explained
plot(var_explained) #variance explained
pca$sdev[1]^2/sum(pca$sdev^2)
pca$sdev

scores <- data.frame(pca$x, diagnosis = brca$y)
scores %>% ggplot(aes(PC1, PC2, color = diagnosis)) +
  geom_point()
#alternative code:
data.frame(pca$x[, 1:2], type = brca$y) %>%
  ggplot(aes(PC1, PC2, color = type))+
  geom_point()

library(ggrepel)
scores2 <- data.frame(pca$x[, 1:10], diagnosis = brca$y)

scores2 %>% 
  pivot_longer(cols = PC1:PC10, names_to = "PC", values_to = "score")%>%
  mutate(PC = factor(PC, levels=paste0("PC", 1:10)))%>%
  ggplot(aes(PC, score, fill = diagnosis))+
  geom_boxplot()

#alternative code:
data.frame(type=brca$y, pca$x[, 1:10])%>%
  gather(key = "PC", value = "value", -type)%>%
  ggplot(aes(PC, value, fill = type))+
  geom_boxplot()






