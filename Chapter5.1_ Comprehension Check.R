
#Chapter 5.1 comprehension check Part 1
library(rpart)
n <- 1000
sigma <- 0.25
set.seed(1)
x <- rnorm(n, 0, 1)
y <- 0.75 * x + rnorm(n, 0, sigma)
dat <- data.frame(x = x, y = y)

#rpart
fit <- rpart(y ~., data = dat)
plot(fit)
text(fit)

dat %>% 
  mutate(y_hat = predict(fit)) %>% 
  ggplot() +
  geom_point(aes(x, y)) +
  geom_step(aes(x, y_hat), col=2)

#randomForest
library(randomForest)
fit_rf <- randomForest(y~x, data=dat) 
  dat %>% 
  mutate(y_hat = predict(fit_rf)) %>% 
  ggplot() +
  geom_point(aes(x, y)) +
  geom_step(aes(x, y_hat), col = "red")

plot(fit_rf)

fit_rf2 <- randomForest(y~x, data=dat,
                        nodesize=50,
                        maxnodes=25) 
dat %>% 
  mutate(y_hat = predict(fit_rf2)) %>% 
  ggplot() +
  geom_point(aes(x, y)) +
  geom_step(aes(x, y_hat), col = "red")
plot(fit_rf2)

# Chapter 5.1 comprehension check Part2
library(rpart)
library(dslabs)
data("tissue_gene_expression")

str(tissue_gene_expression)
set.seed(1991)
fit_rpart <- train(x=tissue_gene_expression$x,
                   y=tissue_gene_expression$y,
                   method = "rpart",
                   tuneGrid=data.frame(cp=seq(0, 0.1, 0.01))
                   )
plot(fit_rpart, highlight = TRUE)
confusionMatrix(predict(fit_rpart, tissue_gene_expression$x), 
                tissue_gene_expression$y)
fit_rpart$bestTune


#q2 change min nodes to 0
set.seed(1991)
fit_rpart2 <- train(x=tissue_gene_expression$x,
                   y=tissue_gene_expression$y,
                   method = "rpart",
                   tuneGrid=data.frame(cp=seq(0, 0.1, 0.01)),
                   control=rpart.control(minsplit=0)
)
plot(fit_rpart2, highlight = TRUE)
confusionMatrix(predict(fit_rpart2, tissue_gene_expression$x), 
                tissue_gene_expression$y)$overall["Accuracy"]
fit_rpart2$bestTune
fit_rpart2

#plotting - need to plot the object inside the fit_rpart2 that's a tree:
library(rpart)

plot(fit_rpart2$finalModel, margin = 0.1)
text(fit_rpart2$finalModel, cex = 0.75)
#alternative code for a nicer plot:
library(rpart.plot)
rpart.plot(fit_rpart2$finalModel)

# Predicted vs. true tissue
library(ggplot2)
df <- data.frame(
  true = tissue_gene_expression$y,
  pred = predict(fit_rpart2, tissue_gene_expression$x)
)
ggplot(df, aes(true, fill = pred)) + geom_bar(position = "fill")

# Or plot against the single most important gene
varImp(fit_rpart2)

#Q4
#see if we can predict with fewer than 7 genes with random forest
set.seed(1991)
fit_rf3 <- train(x=tissue_gene_expression$x,
                 y=tissue_gene_expression$y,
                 method="rf",
                 tuneGrid = data.frame(mtry=seq(50,200,25)),
                 nodesize=1,
                 ntree=100 #reduce the time needed to run, adjust ntree
                 )

confusionMatrix(predict(fit_rf3, tissue_gene_expression$x),
                tissue_gene_expression$y
                )$overall["Accuracy"]

fit_rf3$bestTune
plot(fit_rf3$finalModel) #mtry=50
fit_rf3$results %>% filter(Accuracy == max(Accuracy))
fit_rf3$results$Accuracy[fit_rf3$results$mtry==50] 

varImp(fit_rf3)
plot(varImp(fit_rf3))

plot(varImp(fit_rf3), top = 7)























