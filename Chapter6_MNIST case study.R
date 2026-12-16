library(dslabs)
mnist <- read_mnist()

names(mnist)
dim(mnist$train$images)
class(mnist$train$labels)
table(mnist$train$labels)

#sample 10k rows from training set, 1k rows from the test set.
set.seed(1990)
index <- sample(nrow(mnist$train$images),10000)
x <- mnist$train$images[index, ]
y <- factor(mnist$train$labels[index])

index <- sample(nrow(mnist$test$images), 1000)
x_test <- mnist$test$images[index,]
y_test <- factor(mnist$test$labels[index])

#install.packages("matrixStats")
?matrixStats
library(matrixStats)
sds <- colSds(x) #column standard deviation
dev.off()
qplot(sds, bins = 256, color = I("black"))
#draws black outlines around the bars. The I() ("as is") 
#wrapper tells ggplot to treat "black" as a literal color, 
#not as a variable to map to a legend.
#alternative code:
library(ggplot2)
ggplot(data.frame(sds), aes(sds)) +
  geom_histogram(bins = 256, color = "black")

library(caret)
nzv <- nearZeroVar(x)
image(matrix(1:784 %in% nzv, 28, 28))
#nearZeroVar(x) from the caret package finds columns 
#with near-zero variance. 
#It returns the column indices of those predictors. 
#It flags a column when both of these are true:
#1)freqRatio is high: the ratio of the most common value's frequency 
#to the second most common value's frequency is greater than 95/5 = 19. 
#his means one value (like 0) is overwhelmingly dominant.
#2)percentUnique is low: the number of distinct values divided by 
#the number of samples is under 10%.

col_index <- setdiff(1:ncol(x), nzv)
length(col_index)

#knn
colnames(x) <- 1:ncol(mnist$train$images)
colnames(x_test) <- colnames(x)

control <- trainControl(method = "cv", number = 10, p=.9)
train_knn <- train(x[, col_index], y,
                   method = "knn",
                   tuneGrid = data.frame(k=c(3,5,7)),
                   trControl=control
                   )
#use a subset to test out how long it takes to run
n <-1000
b <-2
index <-  sample(nrow(x), n)
control <- trainControl(method = "cv",
                        number = b, 
                        p=0.9)
train_knn <- train(x[index, col_index], y[index],
                   method = "knn",
                   tuneGrid=data.frame(k=c(3,5,7)),
                   trControl = control
                   )
train_knn$bestTune
fit_knn <- knn3(x[, col_index], y, k=3)

y_hat_knn <- predict(fit_knn, 
                     x_test[, col_index],
                     type="class")
cm <- confusionMatrix(y_hat_knn, factor(y_test))
cm$overall["Accuracy"]
cm
str(cm)
cm$byClass[,1:2]


######################
#Case study: Random forest
library(randomForest)
control <- trainControl(method="cv", number=5)
grid <- data.frame(mtry=c(1,5,10,25,50,100))
#mtry is the number of predictors randomly
#considered at each split. It can help produce
#different trees, reduce the chance of identical 
#trees, and averaging diverse trees reduces variance.
train_rf <- train(x[, col_index],y,
                  method="rf",
                  nTree=150,
                  trControl = control,
                  tuneGrid=grid,
                  nSamp = 5000
                  )
print("Done Training!")

train_rf$bestTune$mtry  
  
fit_rf <- randomForest(x[, col_index],y,
                         minNode=train_rf$bestTune$mtry)

y_hat_rf <- predict(fit_rf, x_test[, col_index])
cm <- confusionMatrix(y_hat_rf, y_test)
cm$overall["Accuracy"]

############################################
#Variable importance
imp <- importance(fit_rf)
imp
varImp(fit_rf)

#create a matrix:
mat <- rep(0, ncol(x)) #fill each col with 0 first
mat[col_index] <- imp #replace important predictor cols with values from the imp
image(matrix(mat, 28,28),
      col = rev(heat.colors(50))
      )

p_max <- predict(fit_rf, x_test[, col_index], 
                 type="prob")
p_max <- p_max/rowSums(p_max) #normalize the probability so each row sums to 1
p_max <- apply(p_max, 1, max) #apply max() to each row of p_max

ind <- which(y_hat_rf != y_test) #indicators of the wrong predictions
ind <- ind[order(p_max[ind], decreasing = TRUE)]
ind
#install.packages("rafalib")
rafalib::mypar(1,4)
for(i in ind[1:4]){
  image(matrix(x_test[i,], 28, 28)[, 28:1],
        main = paste0("Pr(",y_hat_rf[i],")=",
                      round(p_max[i],2),
                      " but is a ", y_test[i]),
        xaxt="n", yaxt="n"
        )
}

#####################################
#ensemble
library(caret)
p_rf <- predict(fit_rf, x_test[, col_index], type="prob")
p_rf <- p_rf/rowSums(p_rf)
p_knn <- predict(fit_knn, x_test[, col_index])
p <- (p_rf+p_knn)/2
apply(p, 1, which.max)
y_pred <- factor(apply(p, 1, which.max)-1)
y_pred
confusionMatrix(y_pred, y_test)$overall["Accuracy"]











































