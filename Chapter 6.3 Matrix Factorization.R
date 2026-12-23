#Chapter 6.3 Matrix Factorization

library(dslabs)
data(movielens)
library(tidyverse)
#The movie Scent of a Woman (movieId == 3252) is kept in the small subset because we use it for a specific example.
#create a small subset of movies
train_small <- movielens%>%
  group_by(movieId)%>%
  filter(n() >= 50 | movieId == 3252) %>%
  ungroup()%>%
  group_by(userId)%>%
  filter(n() >= 50) %>% 
  ungroup()
y <- train_small %>%
  select(userId, movieId, rating) %>%
  pivot_wider(names_from = "movieId", values_from ="rating" )%>%
  as.matrix()
y
str(y)
rownames(y) <- y[, 1]
y <- y[, -1]
y

movie_titles <- movielens %>%
  select(movieId, title)%>%
  distinct()

colnames(y)<- with(movie_titles, title[match(colnames(y), movieId)])
y
#Our data subset can be converted to residuals 
#by removing the column and row effects
y <- sweep(y, 1, rowMeans(y, na.rm = TRUE)) #Each row's mean is subtracted from every element of that row.
r <- sweep(y, 2, colMeans(y, na.rm = TRUE)) #Each column's mean is subtracted from every element of that column.
r
summary(colMeans(r, na.rm = TRUE))
summary(rowMeans(r, na.rm = TRUE))
#after the above step, row means are around 0, column means are not.
plot(r)
str(r)
movies <- c("Godfather, The", "Godfather: Part II, The", "Goodfellas",
            "You've Got Mail", "Sleepless in Seattle", "Scent of a Woman")

# Check the names before subsetting (should return character(0))
setdiff(movies, colnames(r))
dat <- r[, movies]
# Scatterplots of residuals for every pair of movies
pairs(dat, pch = 16, col = rgb(0, 0, 0, 0.3))
# Correlations, using the users who rated both movies in each pair
round(cor(dat, use = "pairwise.complete.obs"), 2)
crossprod(!is.na(dat))
round(cor(r, use = "pairwise.complete.obs"), 2)
crossprod(!is.na(r))

  
#SVD and PCA
r[is.na(r)] <- 0
r <- sweep(r, 1, rowMeans(r))
pca <- prcomp(r) #This runs PCA, 
#finding new axes (principal components) 
#ordered by how much variation they capture. 
#prcomp also centers each column by default, 
#so your data ends up centered both ways. 
#It doesn't standardize the variances unless you set scale. = TRUE.

dim(pca$rotation)
#rotation holds the loadings: how much each original column contributes to each component.
dim(pca$x)
#x holds the scores: where each row sits along each component.
graphics.off()   # closes all devices and resets par() and layout()

plot(pca$sdev) #plots standard deviation of each component
#This is essentially a scree plot. An "elbow", where the values drop and then level off, 
#suggests how many components are worth keeping.

var_explained <- cumsum(pca$sdev^2/sum(pca$sdev^2))
plot(var_explained) #variance explained

library(ggrepel)
pcs <- data.frame(pca$rotation, name=colnames(y))
pcs %>% ggplot(aes(PC1, PC2)) +
  geom_point()+
  geom_text_repel(aes(PC1, PC2, label=name),
                  data = filter(pcs,
                                PC1 < -0.1 | PC1 > 0.1 |
                                PC2 < -0.075 | PC2 >0.1))


pcs %>% select(name, PC1) %>% arrange(PC1) %>% slice(1:10)

pcs %>% select(name, PC1) %>% arrange(desc(PC1)) %>% slice(1:10)

pcs %>% select(name, PC2) %>% arrange(PC2) %>% slice(1:10)

pcs %>% select(name, PC2) %>% arrange(desc(PC2)) %>% slice(1:10)








