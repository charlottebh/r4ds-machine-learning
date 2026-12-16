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

mean(y_hats == mnist_27$test$y)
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


