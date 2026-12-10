library(tidyverse)
library(dslabs)
data("mnist_27")

#explore the data by plotting the two predictiors
mnist_27$train %>%
  ggplot(aes(x_1, x_2, color = y)) + 
  geom_point()


#smallest and largest values of x1 and x2
if(!exists("mnist")) mnist<- read_mnist(path = "C:/Users/cbh02/OneDrive - New York State Office of Information Technology Services/Downloads")
head(mnist_27)
str(mnist)
is <- mnist_27$index_train[c(which.min(mnist_27$train$x_1),
                             which.max(mnist_27$train$x_1)
                             )
                           ]
titles <- c("smallest", "largest")
tmp <- lapply(1:2, function(i){
    expand.grid(Row=1:28, Column=1:28)%>%
    mutate(label = titles[i],
           value = mnist$train$images[is[i],])
})
tmp
?reduce()
tmp <- Reduce(rbind, tmp) #reduce a list to a single value
tmp
p1 <- tmp %>% ggplot(aes(Row, Column, fill = value))+
  geom_raster(show.legend=FALSE)+
  scale_y_reverse()+
  scale_fill_gradient(low="white", high="black")+
  facet_grid(.~label) +
  geom_vline(xintercept = 14.5)+
  geom_hline(yintercept = 14.5)+
  ggtitle("Larget and smallest x_1")

p1

is <- mnist_27$index_train[c(which.min(mnist_27$train$x_2), which.max(mnist_27$train$x_2))]
titles <- c("smallest","largest")
tmp <- lapply(1:2, function(i){
  expand.grid(Row=1:28, Column=1:28) %>%  
    mutate(label=titles[i],  
           value = mnist$train$images[is[i],])
})
tmp <- Reduce(rbind, tmp)
p2 <- tmp %>% ggplot(aes(Row, Column, fill=value)) + 
  geom_raster(show.legend = FALSE) + 
  scale_y_reverse() +
  scale_fill_gradient(low="white", high="black") +
  facet_grid(.~label) + 
  geom_vline(xintercept = 14.5) +
  geom_hline(yintercept = 14.5) +
  ggtitle("Largest and smallest x_2")
gridExtra::grid.arrange(p1, p2, ncol = 2) 

#fit the LR model
fit <- mnist_27$train %>%
  mutate(y = ifelse(y == 7, 1, 0)) %>%
  lm(y ~ x_1 + x_2, data = .)

#build a decision rule
library(caret)
p_hat <- predict(fit, newdata = mnist_27$test, type = "response")
y_hat <- factor(ifelse(p_hat > 0.5, 7, 2))

confusionMatrix(y_hat, mnist_27$test$y)$overall[["Accuracy"]]

#plot the true values
mnist_27$true_p %>% 
  ggplot(aes(x_1, x_2, z = p, fill=p)) +
  geom_raster() +
  scale_fill_gradientn(colors = c("#F8766D", "white", "#00BFC4"))+
  stat_contour(breaks=c(0.5), color="black")

#visual presentation of p_hat
p_hat <- predict(fit, newdata = mnist_27$true_p)
p_hat <- scales::squish(p_hat, c(0,1))
p1 <- mnist_27$true_p %>% mutate(p_hat = p_hat)%>%
  ggplot(aes(x_1, x_2, z=p_hat, fill=p_hat))+
  geom_raster()+
  scale_fill_gradientn(colors=c("#F8766D","white","#00BFC4"))+
  stat_contour(breaks=c(0.5), color="black")

p2 <- mnist_27$true_p %>%
  mutate(p_hat=p_hat)%>%
  ggplot()+
  stat_contour(aes(x_1, x_2, z=p_hat), breaks=c(0.5), color="black")+
  geom_point(mapping = aes(x_1, x_2, color = y), data=mnist_27$test)

gridExtra::grid.arrange(p1, p2, ncol=2)



























