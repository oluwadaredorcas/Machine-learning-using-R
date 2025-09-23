
library(tidyverse)
library(caret)
#1-4#
data <- read_csv("Honey.Avocado.csv")
data


ggplot(data) +
  aes(x= Purity, y= Viscosity ) +
  geom_point() +
  theme_classic()+
  labs(title = "Relationship Between Purity and Viscosity",
       x= "Purity",
       y= "Viscosity"
       )
cor.test(data$Purity, data$Viscosity)

a <- data %>% summarise(Mean= mean(Density),
                        Sd= sd(Density, na.rm= TRUE),
                        Var= var(Density, na.rm = TRUE),
                        min= min(Density, na.rm = TRUE), 
                        max=max(Density, na.rm = TRUE)
                        )
a

b <- data %>% summarise(Mean= mean(WC, na.rm = TRUE), 
                        Sd= sd(WC, na.rm= TRUE), 
                        var= var(WC,na.rm = TRUE), 
                        min=min(WC,na.rm= TRUE), 
                        max= max(WC, na.rm = TRUE)
                        )
b

c <- data %>% summarise(Mean= mean(pH, na.rm = TRUE),
                        sd= sd(pH, na.rm= TRUE),
                        var=var(pH, na.rm = TRUE),
                        min= min(pH, na.rm= TRUE),
                        max= max(pH, na.rm = TRUE)
                        )
c

Honey.Avocado.updated <- data %>% select(-Price)
Honey.Avocado.updated

#5 Machine Learning Regression methods#
#Gradient Boosting Machine#

data <- Honey.Avocado.updated
data
skimr::skim(data)
view(data)

data <- data %>% 
  select(-Pollen_analysis)
data

psych::pairs.panels(data, pch = 21, gap= 0)


set.seed(123)
index <- createDataPartition(data$Purity, p=.08, list = FALSE)
training <- data[index,]
testing <- data[-index,]
dim(testing)
dim(training)


preProcvalues <- preProcess(training, method = c("center", "scale"))
trainingtransformed <- predict(preProcvalues, training)
summary(trainingtransformed)
testingtransformed <- predict(preProcvalues, testing)
summary(testingtransformed)


set.seed(123)
modelPurity <- train(
  Purity~.,
  trainingtransformed,
  method= "gbm",
  trControl= trainControl(
    method = "repeatedcv",
    number = 10,
    repeats = 10,
    verboseIter = TRUE
    
  )
)
modelPurity

sd(data$Purity)


set.seed(123)
modelFinal <- train(
  Purity ~., 
  trainingtransformed,
  method = "gbm",
  trControl = trainControl(
    method = "none", 
    verboseIter = TRUE
  )
)



summary(modelFinal)


predictions <- predict(modelFinal, testingtransformed)
performance <- postResample(predictions,testingtransformed$Purity)
print(performance)



# linear regression Method#

data2 <- read_csv("Honey.Avocado.csv")
data2
skimr::skim(data2)
view(data2)

data2 <- data2 %>% 
  select(-Pollen_analysis)
data2

psych::pairs.panels(data2, pch = 21, gap= 0)

data2 <- data2 %>% 
  select(-Price)
data2


set.seed(123)
index1 <- createDataPartition(data2$Purity, p=.08, list = FALSE)
training1 <- data2[index1,]
testing1 <- data2[-index1,]
dim(testing1)
dim(training1)


preProcvalues1 <- preProcess(training1, method = c("center", "scale"))
trainingtransformed1 <- predict(preProcvalues1, training1)
summary(trainingtransformed1)
testingtransformed1 <- predict(preProcvalues1, testing1)
summary(testingtransformed1)


set.seed(123)
modelPurity1 <- train(
  Purity~.,
  trainingtransformed1,
  method= "lm",
  trControl= trainControl(
    method = "repeatedcv",
    number = 10,
    repeats = 10,
    verboseIter = TRUE
    
  )
)
modelPurity1

sd(data2$Purity)


set.seed(123)
modelFinal1 <- train(
  Purity ~., 
  trainingtransformed1,
  method = "lm",
  trControl = trainControl(
    method = "none", 
    verboseIter = TRUE
  )
)



summary(modelFinal1)


predictions1 <- predict(modelFina1l, testingtransformed1)
performance1 <- postResample(predictions1,testingtransformed1$Purity)
print(performance1)


#Random Forest Method#

data3 <- read_csv("Honey.Avocado.csv")
data3
skimr::skim(data3)
view(data3)

data3 <- data3 %>% 
  select(-Pollen_analysis)
data3

psych::pairs.panels(data3, pch = 21, gap= 0)

data3 <- data3 %>% 
  select(-Price)
data3


set.seed(123)
index2 <- createDataPartition(data3$Purity, p=.08, list = FALSE)
training2 <- data3[index2,]
testing2 <- data3[-index2,]
dim(testing2)
dim(training2)


preProcvalues <- preProcess(training2, method = c("center", "scale"))
trainingtransformed2 <- predict(preProcvalues, training2)
summary(trainingtransformed2)
testingtransformed2 <- predict(preProcvalues, testing2)
summary(testingtransformed2)


set.seed(123)
modelPurity2 <- train(
  Purity~.,
  trainingtransformed2,
  method= "ranger",
  trControl= trainControl(
    method = "repeatedcv",
    number = 10,
    repeats = 10,
    verboseIter = TRUE
    
  )
)

modelPurity2

sd(data3$Purity)


set.seed(123)
modelFinal2 <- train(
  Purity ~., 
  trainingtransformed2,
  method= "ranger",
  trControl = trainControl(
    method = "none", 
    verboseIter = TRUE
  )
)



summary(modelFinal2)


predictions2 <- predict(modelFinal2, testingtransformed2)
performance2 <- postResample(predictions2,testingtransformed2$Purity)
print(performance2)
