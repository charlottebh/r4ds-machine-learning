library(tidyverse)
library(dslabs)
data("mnist_27")

library(caret)
train_glm <- train(y ~ ., method = "glm", data = mnist_27$train)
train_knn <- train(y ~ ., method = "knn", data = mnist_27$train)

y_hat_glm <- predict(train_glm, mnist_27$test, type = "raw")
y_hat_knn <- predict(train_knn, mnist_27$test, type = "raw")

confusionMatrix(y_hat_glm, mnist_27$test$y)$overall[["Accuracy"]]
confusionMatrix(y_hat_knn, mnist_27$test$y)$overall[["Accuracy"]]

getModelInfo("knn")
modelLookup("knn")

ggplot(train_knn, highlight = TRUE)
data.frame(k = seq(9, 67, 2))

set.seed(2008)
train_knn <- train(y ~ ., method = "knn",
                   data = mnist_27$train,
                   tuneGrid = data.frame(k = seq(9, 71, 2)))

ggplot(train_knn, highlight = TRUE)
train_knn$bestTune
train_knn$finalModel

train_knn

confusionMatrix(predict(train_knn, mnist_27$test, type = "raw"),
                mnist_27$test$y)$overall["Accuracy"]

control <- trainControl(method = "cv", # cv: cross-validation
                        number=10,
                        p = .9)
train_knn_cv <- train(y ~ ., method = "knn",
                      data = mnist_27$train,
                      tuneGrid=data.frame(k= seq(9,71,2)),
                      trControl = control)
ggplot(train_knn_cv, highlight = TRUE)

str(train_knn_cv)

names(train_knn_cv$results)

plot_cond_prob <- function(p_hat=NULL){
  tmp <- mnist_27$true_p
  if(!is.null(p_hat)) {
    tmp <- mutate(tmp, p=p_hat)
  }

  tmp %>% ggplot(aes(x_1, x_2, z=p, fill=p))+
    geom_raster(show.legend = FALSE)+
    scale_fill_gradientn(colors=c("#F8766D","white","#00BFC4"))+
    stat_contour(breaks=c(0.5), color="black")
}
    
plot_cond_prob(predict(
  train_knn, mnist_27$true_p, type="prob")[,2]
  )    
    

#Fitting with loess
install.packages("gam")
modelLookup("gamLoess") #two parameters to optimize: span and degree.

grid <- expand.grid(span=seq(0.15,0.65, len=10), degree=1)

train_loess <- train(y ~ . ,
                     method = "gamLoess",
                     tuneGrid=grid,
                     data=mnist_27$train)
ggplot(train_loess, highlight = TRUE)

confusionMatrix(data = predict(train_loess, mnist_27$test),
                reference = mnist_27$test$y)$overall["Accuracy"]
p1 <- plot_cond_prob(predict(train_loess,
                             mnist_27$true_p,
                             type="prob")[, 2])
p1

#Comprehension check Q1
library(tidyverse)
library(caret)

set.seed(1996)
n <- 1000
p <- 10000
x <- matrix(rnorm(n*p), n, p)
colnames(x) <- paste("x", 1:ncol(x), sep = "_")
y <- rbinom(n, 1, 0.5) %>% factor()

x_subset <- x[ , sample(p, 100)]

set.seed(1)
fit <- train(x_subset, y, method = "glm")
fit$results

#Q2. 
#Instead of using a random selection of predictors, we're 
#going to search for those that are most predictive of the
#outcome. We can do this by comparing the values for the 
# y=1 group to those in the y=0 group, for each predictor, 
# using a t-test. 
pvals <- rep(0, ncol(x))
for (i in 1:ncol(x)) {
  pvals[i] <- t.test(x[,i][y==0], x[,i][y==1], var.equal=TRUE)$p.value
}
#during this process, the entire dataset was used to select these columns.
length(pvals[which(pvals < 0.01)])

#re-run cross-validation
set.seed(1)
for (i in 1:ncol(x)) {
  pvals[i] <- t.test(x[,i][y==0], x[,i][y==1], var.equal=TRUE)$p.value
  out <- (1:ncol(x))[which(pvals < 0.01)]
}
out
x_subset <- x[, out]
x_subset
#re-run cross-validation
set.seed(1)
fit <- train(x_subset, y, method = "glm")
fit$results

#Q4 use kNN

set.seed(1)
fit <- train(x_subset, y, method = "knn", tuneGrid=data.frame(k=seq(101,301,25)))
fit$results
ggplot(fit, highlight = TRUE)


##We used the entire dataset to select the columns used in the model.
##Therefore we saw accuracy > 0.5.
##To correct this, the selection step needs to be included
# as part of the cross-validation algorithm, then cross-validation
# itself is performed after the column selection step

#The fix is to repeat the selection step inside each CV fold, using only that fold's training data:

#Split the data into K folds.
#For each fold:
#1.Run the t-tests on the training rows only.
#2.Keep the columns with p < 0.01.
#3.Fit the model on the training rows with those columns.
#4.Predict the held-out rows using the same columns, and record the accuracy.
#5.Average the accuracies.

# Cross-validation WITH selection inside each fold
set.seed(1)
folds <- createFolds(y, k = 10, returnTrain = TRUE)  # each element = training row indices
?createFolds
acc <- sapply(folds, function(train_idx) {
  # split
  x_tr <- x[train_idx, ];  y_tr <- y[train_idx]
  x_te <- x[-train_idx, ]; y_te <- y[-train_idx]
  # 1. selection step using ONLY the training data
  pvals <- apply(x_tr, 2, function(col) {
    t.test(col[y_tr == 0], col[y_tr == 1], var.equal = TRUE)$p.value
  })
  keep <- which(pvals < 0.01)
  # 2. fit logistic regression on the selected columns
  train_df <- data.frame(x_tr[, keep, drop = FALSE], y = y_tr)
  fit <- glm(y ~ ., data = train_df, family = "binomial")
  # 3. predict the held-out fold with the SAME columns
  test_df <- data.frame(x_te[, keep, drop = FALSE])
  p_hat <- predict(fit, newdata = test_df, type = "response")
  y_hat <- factor(ifelse(p_hat > 0.5, 1, 0), levels = levels(y))
  
  mean(y_hat == y_te)
})

############################################
##Trees and Random Forests##################
library(tidyverse)
library(rpart)
library(dslabs)
library(caret)

#fit a classification tree using the polls_2008 dataset
#which contains only one predictor (day)
# and the outcome (margin)
fit <- rpart(margin ~ . , data = polls_2008)
#display the decision tree
plot(fit, margin = 0.1)
text(fit, cex=0.75)

#examine the fit from the classification tree model
polls_2008 %>%
  mutate(y_hat = predict(fit))%>%
  ggplot()+
  geom_point(aes(day, margin))+
  geom_step(aes(day, y_hat), col="red")

#fit a classification tree on the mnist data using cross
#validation
train_rpart <- train(y ~ ., 
                     method = "rpart",
                     tuneGrid= data.frame(cp = seq(0.0, 0.1, len=25)),
                     data = mnist_27$train
                     )
#plot it
plot(train_rpart)
train_rpart$bestTune

#compute accuracy
confusionMatrix(predict(train_rpart, mnist_27$test), 
                mnist_27$test$y)$overall["Accuracy"]

#View final decision tree
plot(train_rpart$finalModel, margin=0.1)#plot tree structure
text(train_rpart$finalModel)#add text labels

#load library for random forest
install.packages("randomForest")
library(randomForest)
train_rf <- randomForest(y ~., data=mnist_27$train)
confusionMatrix(predict(train_rf, mnist_27$test), mnist_27$test$y)$overall["Accuracy"]

#use cross validation to choose parameter
library(Rborist)
train_rf_2 <- train(y ~., 
                    method = "Rborist",
                    tuneGrid = data.frame(predFixed = 2, minNode = c(3, 50)),
                    data = mnist_27$train)

confusionMatrix(predict(train_rf_2, mnist_27$test),
                mnist_27$test$y)$overall["Accuracy"]

train_rf_2$bestTune



    






































