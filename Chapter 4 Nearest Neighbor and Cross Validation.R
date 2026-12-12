#Chapter 4.1 K Nearest Neighbor -similar to bin smoothing
#kNN is easier to adapt to multiple dimensions
library(caret)

#We can also call the function with the first argument 
#being the matrix predictors and the second a vector of 
#outcomes
x <- as.matrix(mnist_27$train)
y <- mnist_27$train$y
knn_fit <- knn3(x,y)

#Overtraining is when a machine learning model can make good
#predictions on the training set but cannot generalize well
#to new data. Overtraining is a reason why we have higher 
#accuracy in the training set compared to the test set.
library(tidyverse)
library(caret)
library(dslabs)
library(gridExtra)
library(tidyverse)

data("mnist_27")

mnist_27$test %>%
  ggplot(aes(x_1, x_2, color = y))+
  geom_point()

knn_fit <- knn3(y ~ . , data= mnist_27$train)

y_hat_knn <- predict(knn_fit, mnist_27$test, type = "class")
confusionMatrix(y_hat_knn, mnist_27$test$y)$overall["Accuracy"]

fit_lm <- mnist_27$train %>%
  mutate(y = ifelse(y == 7, 1, 0)) %>%
  lm(y ~ x_1 +x_2, data = .)
p_hat_lm <- predict(fit_lm, mnist_27$test)
y_hat_lm <- factor(ifelse(p_hat_lm >0.5, 7, 2))
confusionMatrix(y_hat_lm, mnist_27$test$y)$overall["Accuracy"]

plot_cond_prob <- function(p_hat=NULL){
  tmp <- mnist_27$true_p
  if(!is.null(p_hat)){
    tmp <- mutate(tmp, p=p_hat)
  }
  tmp %>% ggplot(aes(x_1, x_2, z=p, fill=p))+
    geom_raster(show.legend = FALSE) +
    scale_fill_gradientn(colors=c("#F8766D", "white", "#00BFC4"))+
    stat_contour(breaks = c(0.5), color="black")
}

p1 <- plot_cond_prob()+
  ggtitle("Ture conditional probability")
p2 <- plot_cond_prob(predict(knn_fit, mnist_27$true_p)[,2])+
  ggtitle("kNN-5 estimate")
grid.arrange(p2, p1, nrow = 1)

y_hat_knn <- predict(knn_fit, mnist_27$train, type="class")
confusionMatrix(y_hat_knn, mnist_27$train$y)$overall["Accuracy"]

y_hat_knn <- predict(knn_fit, mnist_27$test, type = "class")
confusionMatrix(y_hat_knn, mnist_27$test$y)$overall["Accuracy"]


################################
#Overtraining (k is too small) and Oversmoothing (k is too large)

knn_fit_1 <- knn3(y~., data = mnist_27$train, k = 1)
y_hat_knn_1 <- predict(knn_fit_1, mnist_27$train, type = "class")
confusionMatrix(y_hat_knn_1, mnist_27$train$y)$overall["Accuracy"]

y_hat_knn_1 <- predict(knn_fit_1, mnist_27$test, type="class")
confusionMatrix(y_hat_knn_1, mnist_27$test$y)$overall["Accuracy"]

mnist_27$true_p
p1 <- mnist_27$true_p %>% 
  mutate(knn = predict(knn_fit_1, newdata = .)[,2]) %>% #the p is for predicting 7 (Y/N), thus select the second column only
  ggplot() +
  geom_point(data = mnist_27$train, aes(x_1, x_2, color= y), pch=21) +
  scale_fill_gradientn(colors=c("#F8766D", "white", "#00BFC4")) +
  stat_contour(aes(x_1, x_2, z = knn), breaks=c(0.5), color="black") +
  ggtitle("Train set")

predict(knn_fit_1, newdata = mnist_27$true_p )

p2 <- mnist_27$true_p %>% 
  mutate(knn = predict(knn_fit_1, newdata = .)[,2]) %>%
  ggplot() +
  geom_point(data = mnist_27$test, aes(x_1, x_2, color= y), 
             pch=21, show.legend = FALSE) +
  scale_fill_gradientn(colors=c("#F8766D", "white", "#00BFC4")) +
  stat_contour(aes(x_1, x_2, z = knn), breaks=c(0.5), color="black") +
  ggtitle("Test set")
grid.arrange(p1, p2, nrow=1)

#example2
knn_fit_401 <- knn3(y ~ . , data= mnist_27$train, k = 401)
y_hat_knn_401 <- predict(knn_fit_401, mnist_27$test, type ="class")
confusionMatrix(y_hat_knn_401, mnist_27$test$y)$overall["Accuracy"]

fit_glm <- glm(y ~ x_1 + x_2, data = mnist_27$train, family="binomial")
p1 <- plot_cond_prob(predict(fit_glm, mnist_27$true_p))+
  ggtitle("Regression")
p2 <- plot_cond_prob(predict(knn_fit_401, mnist_27$true_p)[,2])+
  ggtitle("kNN-401")
grid.arrange(p1, p2, ncol=2)


##########################################################################
##Chapter4.1 comprehension check
library(dslabs)
library(caret)
library(tidyverse)

data(heights)

head(heights)
set.seed(1)
test_index <- createDataPartition(heights$sex, times = 1, p = 0.5, list=FALSE)
train_set <- heights[-test_index, ]
test_set <- heights[test_index, ]


2*0.71831*0.42857/(0.71831+0.42857)

fun <- function(k){
      knn_fit_h <- knn3(sex ~ ., data = train_set, k = k)
      y_hat <- predict(knn_fit_h, test_set, type="class") %>%
        factor(levels=levels(train_set$sex))
      F1 <- F_meas(test_set$sex, y_hat)
      tibble(k, F1)

}
k <- seq(1, 101, 3)
k
results <- lapply(k, fun) %>% bind_rows()
str(results)
results$k[which.max(results$F1)]

#solution2: purrr
library(purrr)
results <- map_dfr(k, fun)
results %>% filter(F1 == max(F1))

#solution3: sapply
res <- t(sapply(k, fun)) #rows = k
res <- as.data.frame(res)
res$k[which.max(res$F1)]


#####################
#4.1 Q2
library(dslabs)
library(caret)
data("tissue_gene_expression")

head(tissue_gene_expression)
str(tissue_gene_expression)

set.seed(1)
y <- tissue_gene_expression$y
x <- tissue_gene_expression$x
test_index <- createDataPartition(tissue_gene_expression$y,
                                  times=1, p=0.5, list=FALSE)

test_x <- x[test_index, ]
test_y <- y[test_index ]
train_x <- x[-test_index, ]
train_y <- y[-test_index]

nrow(train_x) 
length(train_y)   # should match
nrow(test_x)  
length(test_y)    # should match
table(train_y) 
table(test_y) # classes should be roughly balanced

cal <- function(k){
    knn_fit <- knn3(train_x, train_y, k = k)
    y_hat <- predict(knn_fit, test_x, type = "class")
    accuracy <- confusionMatrix(y_hat, test_y)$overall["Accuracy"]
    tibble(k, accuracy)
}

k <- seq(1, 11, 2)
results2 <- lapply(k, cal) %>% bind_rows()
results2$k[which.min(results2$accuracy)]

##########################################################
#Chapter 4.2 
#4.2.1. Choosing k
ks <- seq(3, 251, 2)
library(purrr)
accuracy <- map_df(ks, function(k){
  fit <- knn3( y ~. , data = mnist_27$train, k=k)
  
  y_hat <- predict(fit, mnist_27$train, type="class")
  cm_train <- confusionMatrix(y_hat, mnist_27$train$y)
  train_error <- cm_train$overall["Accuracy"]
  
  y_hat <- predict(fit, mnist_27$test, type="class")
  cm_test <- confusionMatrix(y_hat, mnist_27$test$y)
  test_error <- cm_test$overall["Accuracy"]
  
  tibble(train=train_error, test = test_error)
  
})

str(accuracy)
accuracy
?gather()

accuracy %>% mutate(k=ks) %>%
  gather(set, accuracy, -k)%>% #wide to long table; gather every column except k, so k stays as it is
  mutate(set = factor(set, levels=c("train", "test")))%>%
  ggplot(aes(k, accuracy, color = set))+
  geom_line()+
  geom_point()

ks[which.max(accuracy$test)]
max(accuracy$test)
##################################################
#4.2.2 Bootstrap
set.seed(1995)
n <- 10^6
income <- 10^(rnorm(n, log10(45000), log10(3)))
qplot(log10(income), bins = 30, color = I("black"))

m <- median(income)
m
#take a random sample and estimate the median
N <- 100
X <- sample(income, N)
median(X)


#Monte Carlo simulation to learn the distribution of M
library(gridExtra)
B <- 10^4
M <- replicate(B, {
  X <- sample(income, N) # these samples don't overlap!!
  median(X) #the size of the Median sample is the same as the original sample.
})
p1 <- qplot(M, bins = 30, color = I("black"))
p2 <- qplot(sample = scale(M), xlab="theoretical quantiles", 
            ylab="sample quantiles")+
  geom_abline() #check if normal distribution
grid.arrange(p1, p2, ncol=2)
#generate 95% CI based on Central Limit Theorem
median(X) + 1.96*sd(X)/sqrt(N)*c(-1,1)
#[1] 21017.93 55904.72

#the CI based on the actual distribution of M:
quantile(M, c(0.025, 0.975))
#34437.72 59049.59 

#Here you only have your one observed sample X. The bootstrap's idea is:
#Treat your sample as if it were the population, and resample from it.
#Construct bootstrap samples and an approximate distribution
B <- 10^4
M_star <- replicate(B, {
  X_star <- sample(X, N, replace = TRUE) #these samples can overlap!
  median(X_star)
})
#X_star is a bootstrap sample: a new dataset of the 
#same size as X (100 values), built by randomly 
#drawing from the 100 values in X with replacement.

quantile(M_star, c(0.025, 0.975))
#The confidence interval from the bootstrap is (30253, 56909).
#the CI constructed using bootstrap is much closer to the theoretical distribution
#compared to the random sample estimate.

#################################################
#Chapter 4.2 comprehension check
#use createResample() from caret package to create boostrap samples
library(dslabs)
library(caret)

data(mnist_27)
set.seed(1995)
indexes <- createResample(mnist_27$train$y, 10)

str(indexes)
unlist(indexes)
sum(indexes$Resample01 == 7)

#Option 1:
sum(sum(indexes$Resample01 == 3),
    sum(indexes$Resample02 == 3),
    sum(indexes$Resample03 == 3),
    sum(indexes$Resample04 == 3),
    sum(indexes$Resample05 == 3),
    sum(indexes$Resample06 == 3),
    sum(indexes$Resample07 == 3),
    sum(indexes$Resample08 == 3),
    sum(indexes$Resample09 == 3),
    sum(indexes$Resample10 == 3))

#Option2:
sum(unlist(indexes) == 3)

#Option 3:
cols <- sprintf("Resample%02d", 1:10)
sum(unlist(indexes[cols])== 3)
#Monte Carlo simulation
set.seed(1)
B <- 10^4
results <- replicate(B, {
  y <- rnorm(100, 0, 1)
  q_hat <- quantile(y, 0.75)
})
E <- mean(results)
sd <- sd(results)
sd

#Bootstrap
set.seed(1)
y <- rnorm(100,0,1)

set.seed(1)
B <- 10^4
result_boot <- replicate(B,{
  y_star <- sample(y, 100, replace = TRUE)
  q_star <- quantile(y_star, 0.75)
})
mean(result_boot)
sd(result_boot)














