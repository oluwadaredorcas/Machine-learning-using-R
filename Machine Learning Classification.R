library(tidyverse)
library(caret)
#1-4#

data <- read_csv("abalone.csv")
view(data)
summary(data)
unique(data$age)

a <- ggplot(data)+
  aes(x= age , y = whole.weight, fill= age)+
  geom_boxplot()+
  theme_classic()+
  labs(title = "Abalone(Whole.WeightvsAge)",
       x= "Age",
       y="Height")+
  guides(fill= FALSE)
a

b <- ggplot(data)+
  aes(x= age, fill= age)+
  geom_bar()+
  theme_classic()+
  labs(title = "Abalone (Age Barchart)",
       x= "Age") +guides(fill= FALSE)
b

c <- data %>% group_by(age) %>% 
  summarise(Mean= mean(length, na.rm = TRUE),
            Median= median(length, na.rm= TRUE),
            Variance= var(length, na.rm = TRUE),
            Min= min(length, na.rm = TRUE),
            Max= max(length, na.rm = TRUE)
            )
c

d <- data %>% group_by(age) %>% 
  summarise(Mean= mean(diameter, na.rm = TRUE),
            Median= median(diameter, na.rm= TRUE),
            Variance= var(diameter, na.rm = TRUE),
            Min= min(diameter, na.rm = TRUE),
            Max= max(diameter, na.rm = TRUE)
  )
d

e <- data %>% group_by(age) %>% 
  summarise(Mean= mean(shell.weight, na.rm = TRUE),
            Median= median(shell.weight, na.rm= TRUE),
            Variance= var(shell.weight, na.rm = TRUE),
            Min= min(shell.weight, na.rm = TRUE),
            Max= max(shell.weight, na.rm = TRUE)
  )
e

#5 ML Classification methods#
#Random Forest Method#
skimr::skim(data)
unique(data$age)
table(data$age)

psych::pairs.panels(data, pch = 21, gap= 0)
data$age <- as.factor(data$age)
data

set.seed(123)
index<- createDataPartition(data$age, p = .80, list = FALSE)
training <- data[index, ]
testing <- data[-index, ]

dim(training)
dim(testing)

set.seed(123)
modelCV <- train(
  age~., 
  training,
  method = "ranger",
  trControl = trainControl(
    method = "repeatedcv", 
    number = 10,
    repeats = 10, 
    summaryFunction = twoClassSummary,
    classProbs = TRUE,
    verboseIter = TRUE
  ),
  metric = "ROC"
)

modelCV

set.seed(123)
modelFinal <- train(
  age~.,
  training,
  method = "ranger",
  trControl = trainControl(
    method = "none",
    summaryFunction = twoClassSummary,
    classProbs = TRUE,
    verboseIter = TRUE
  ), 
  metric = "ROC"
)

predictions <- predict(modelFinal, testing)

library(pROC)
prediction_prob <- predict(modelFinal, testing, type = "prob")
roc_results <- roc(testing$age, prediction_prob[,"old"])

confusionMatrix(predictions, as.factor(testing$age))
auc(roc_results)


#Generalized linear Model method#
data2 <- read_csv("abalone.csv")
skimr::skim(data)
unique(data2$age)
table(data2$age)

psych::pairs.panels(data2, pch = 21, gap= 0)
data2$age <- as.factor(data$age)
data2

set.seed(123)
index1 <- createDataPartition(data2$age, p = .80, list = FALSE)
training1 <- data2[index1, ]
testing1 <- data2[-index1, ]

dim(training1)
dim(testing1)

set.seed(123)
modelCV1 <- train(
  age~., 
  training1,
  method = "glm",
  family= "binomial",
  trControl = trainControl(
    method = "repeatedcv", 
    number = 10,
    repeats = 10, 
    summaryFunction = twoClassSummary,
    classProbs = TRUE,
    verboseIter = TRUE
  ),
  metric = "ROC"
)

modelCV1

set.seed(123)
modelFinal1 <- train(
  age~.,
  training1,
  method = "glm",
  family= "binomial",
  trControl = trainControl(
    method = "none",
    summaryFunction = twoClassSummary,
    classProbs = TRUE,
    verboseIter = TRUE
  ), 
  metric = "ROC"
)

predictions1 <- predict(modelFinal1, testing1)

library(pROC)
prediction_prob1 <- predict(modelFinal1, testing1, type = "prob")
roc_results1 <- roc(testing1$age, prediction_prob1[,"old"])

confusionMatrix(predictions1, as.factor(testing1$age))
auc(roc_results1)

#Gradient Boosting Method#
data3 <- read_csv("abalone.csv")

skimr::skim(data3)
unique(data3$age)
table(data3$age)

psych::pairs.panels(data3, pch = 21, gap= 0)
data3$age <- as.factor(data3$age)
data3

set.seed(123)
index2 <- createDataPartition(data3$age, p = .80, list = FALSE)
training2 <- data3[index2, ]
testing2 <- data3[-index2, ]

dim(training2)
dim(testing2)

set.seed(123)
modelCV2 <- train(
  age~., 
  training2,
  method = "gbm",
  trControl = trainControl(
    method = "repeatedcv", 
    number = 10,
    repeats = 10, 
    summaryFunction = twoClassSummary,
    classProbs = TRUE,
    verboseIter = TRUE
  ),
  metric = "ROC"
)

modelCV2

set.seed(123)
modelFinal2 <- train(
  age~.,
  training2,
  method = "gbm",
  trControl = trainControl(
    method = "none",
    summaryFunction = twoClassSummary,
    classProbs = TRUE,
    verboseIter = TRUE
  ), 
  metric = "ROC"
)

predictions2 <- predict(modelFinal2, testing2)

library(pROC)
prediction_prob2 <- predict(modelFinal2, testing2, type = "prob")
roc_results2 <- roc(testing2$age, prediction_prob2[,"old"])

confusionMatrix(predictions2, as.factor(testing2$age))
auc(roc_results2)
