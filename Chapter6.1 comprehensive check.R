#Chapter 6.1 comprehensive check
#Q1
models <- c("glm", "lda", "naive_bayes", "knn", "gamLoess", "qda", "rf")

library(caret)
library(dslabs)
library(tidyverse)
library(purrr)
set.seed(1)
data("mnist_27")

fits <- lapply(models, function(model){ 
  print(model)
  train(y ~ ., method = model, data = mnist_27$train)
}) 

names(fits) <- models
fits
mnist_27$test

fit_all <- predict(fits, mnist_27$test)
y_hats <- sapply(fit_all, identity)
y_hats
# Alternative approach: 
y_hats <- sapply(fits, predict, newdata = mnist_27$test)
dim(y_hats)
#Q2 alternative:
pred <- sapply(fits, function(object)
  predict(object, newdata=mnist_27$test)
  )
dim(pred)

mean(y_hats == mnist_27$test$y)
#Q3 alternative:
acc <- colMeans(pred == mnist_27$test$y)
acc
mean(acc)

colnames(y_hats) <- models
str(y_hats)
accuracies <- colMeans(y_hats == mnist_27$test$y)
accuracies

library(caret)

# Make predictions factors with the same levels as the truth
y_hats_df <- as.data.frame(y_hats)
y_hats_df[ ] <- lapply(y_hats_df, factor, levels = levels(mnist_27$test$y))

# One confusion matrix per model
cms <- lapply(y_hats_df, function(pred) {
  confusionMatrix(pred, mnist_27$test$y)
})

# Look at one
cms$glm

# Pull out accuracy for each model
sapply(cms, function(cm) cm$overall["Accuracy"])





#Q4 majority votes

get_majority <- function(x){
  counts <- table(x)
  majority <- names(counts)[counts/length(x) > 0.5]
  if (length(majority) == 0) return(NA) else return(majority)
}

results <- sapply(y_hats, get_majority)
data.frame(results)

mean(results == mnist_27$test$y)

#Q4 alternative
votes <- rowMeans(pred == "7")
votes
y_hat <- ifelse(votes > 0.5, "7", "2")
mean(y_hat == mnist_27$test$y)



#Q5 - build upon Q4
ind <- acc > mean(y_hat == mnist_27$test$y)
ind
sum(ind)
models[ind]

#Q6
set.seed(1)

fits <- lapply(models, function(model){ 
  print(model)
  train(y ~ ., method = model, data = mnist_27$train,
        )
}) 

for(fit in fits){print(min(fit$results$Accuracy))}
 
#correct code:
acc_hat <- sapply(fits, function(fit) min(fit$results$Accuracy))
mean(acc_hat)
 

#Q7
which(sapply(fits, function(fit) min(fit$results$Accuracy) >= 0.8))
class(models)
models3 <- models[c(3,5,6)]

fits3 <- lapply(models3, function(model){ 
  print(model)
  train(y ~ ., method = model, data = mnist_27$train)
}) 

preds <- lapply(fits3, function(fit){
  predict(fit, mnist_27$test, type="raw")
})
preds
pred1 <-preds[[1]] 
pred2 <- preds[[2]] 
pred3 <- preds[[3]]
str(pred3)


df <- cbind(pred1, pred2, pred3)
df

votes <- apply(df, 1, function(row){
  factor(as.numeric(names(which.max(table(row))))-1)
})
votes
y <- factor(ifelse(mnist_27$test$y=="7",1,0))
confusionMatrix(votes, y)

#recommended code for Q7
ind <- acc_hat >= 0.8
votes <- rowMeans(pred[,ind] == "7") #rowMeans returns probability
votes
y_hat <- ifelse(votes>=0.5, 7, 2)
mean(y_hat == mnist_27$test$y)



 

