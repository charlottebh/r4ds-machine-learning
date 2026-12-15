#Chapter 5.2 comprehension check
#Titanic excercise Part 1.

library(titanic) #loads the titanic_train data
library(caret)
library(tidyverse)
library(rpart)

options(digits = 3)

# clean the data - `titanic_train` is loaded with the titanic package
?titanic_train
titanic_clean <- titanic_train %>%
  mutate(Survived = factor(Survived),
         Embarked = factor(Embarked),
         Age = ifelse(is.na(Age), median(Age, na.rm=TRUE), Age),
         FamilySize = SibSp +Parch +1
         )%>%
  select(Survived, Sex, Pclass, Age, Fare, SibSp,
         Parch, FamilySize, Embarked)

str(titanic_clean)
set.seed(42)
test_index <- createDataPartition(titanic_clean$Survived,
                                  times=1, p=0.2, list=FALSE)
test_index
test_set <- titanic_clean[test_index, ]
train_set <- titanic_clean[-test_index, ]

str(train_set)
str(test_set)
nrow(train_set)
length(train_set$Survived[train_set$Survived=="1"])/length(train_set$Survived)

#Q2 : baseline prediction by guessing the outcome
set.seed(3)
dat1 <- test_set %>%
    mutate(y_hat = sample(c(0,1), nrow(test_set), replace=TRUE)
             )
mean(dat1$y_hat == dat1$Survived)
  
#Q3a 
f_sv <- length(train_set$Sex[train_set$Sex=="female" & train_set$Survived=="1"])
f_sv
ttl_f <-length(train_set$Sex[train_set$Sex=="female"])
ttl_f
f_sv/ttl_f

m_sv <- length(train_set$Sex[train_set$Sex=="male" & train_set$Survived=="1"])
m_sv
ttl_m <-length(train_set$Sex[train_set$Sex=="male"])
ttl_m
m_sv/ttl_m

#Q3b predict by sex
f_sv <- length(test_set$Sex[test_set$Sex=="female" & test_set$Survived=="1"])
f_sv
ttl_f <-length(test_set$Sex[test_set$Sex=="female"])
ttl_f
test_f_sv <- f_sv/ttl_f

m_sv <- length(test_set$Sex[test_set$Sex=="male" & test_set$Survived=="1"])
m_sv
ttl_m <-length(test_set$Sex[test_set$Sex=="male"])
ttl_m
test_m_sv <- m_sv/ttl_m

fit_sex <- train_set %>%
  group_by(Sex)%>%
  summarize(s_hat = factor(ifelse(mean(Survived == 1) >0.5, 1, 0),
                        levels=levels(train_set$Survived)
                        ))%>%
  select(Sex, s_hat)
fit_sex
p_fit_sex <- test_set %>% 
  left_join(fit_sex, by="Sex")
p_fit_sex%>%
  summarize(accuracy = mean(s_hat == Survived))
  

dat2 <-test_set %>% 
  mutate(s_hat = ifelse(
                    (Sex == "female" & test_f_sv >0.5)
                    | (Sex == "male" & test_m_sv >0.5),
                    1,0) )

mean(dat2$s_hat == dat2$Survived)

#Q4a
train_set %>%
  group_by(Pclass)%>%
  summarize(
    num_s = sum(Survived == "1"),#cannot use sum(as.numeric(Survived)) here, since the underlying values for the factor var are 1 and 2 but not 0 and 1.
    grp_ttl = n(),
    p=num_s/grp_ttl
      )

#alternative:
train_set %>%
  group_by(Pclass) %>%
  summarize(Survived = mean(Survived == 1))


#Q4b predicting survival by passenger class
# Learn the rule from training data
fit_class <- train_set %>%
  group_by(Pclass) %>%
  summarize(s_hat = factor(ifelse(mean(Survived == 1) > 0.5, 1, 0),
                           levels=levels(train_set$Survived)
                           ))
# Apply it to the test set
p_fit_class <- test_set %>%
  left_join(rule, by = "Pclass") 
p_fit_class%>%
  summarize(accuracy = mean(s_hat == Survived))


#alternative:
# Learn the rule from training data
fit_class <- train_set %>%
  group_by(Pclass) %>%
  summarize(s_hat = ifelse(mean(Survived == 1) > 0.5, 1, 0))

# Apply it to the test set
test_set %>%
  left_join(fit_class, by = "Pclass") %>%
  summarize(accuracy = mean(s_hat == as.numeric(as.character(Survived))))


#Q4c
train_set %>%
  group_by(Sex, Pclass)%>%
  summarize(Survived = mean(Survived == 1))

#Q4d
# Learn the rule from training data
fit_sex_class <- train_set %>%
  group_by(Sex,Pclass) %>%
  summarize(s_hat = factor(ifelse(mean(Survived == 1) > 0.5, 1, 0),
                           levels=levels(train_set$Survived)
  ))
# Apply it to the test set
p_fit_sex_class <- test_set %>%
  left_join(fit_sex_class, by = c("Sex","Pclass")) 
p_fit_sex_class%>%
  summarize(accuracy = mean(s_hat == Survived))

#Q5a: cm
cm1 <- confusionMatrix(p_fit_sex$s_hat,test_set$Survived)
confusionMatrix(p_fit_class$s_hat, test_set$Survived)
confusionMatrix(p_fit_sex_class$s_hat, test_set$Survived)

F_meas(p_fit_sex$s_hat,test_set$Survived)
F_meas(p_fit_class$s_hat, test_set$Survived)
F_meas(p_fit_sex_class$s_hat, test_set$Survived)

