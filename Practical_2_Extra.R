install.packages("readxl")
install.packages("tidyverse")
install.packages("randomForest")
install.packages("e1071")
install.packages("cluster")
install.packages("caret")
install.packages("nnet")
install.packages("rpart")
install.packages("rpart.plot")


library(caret)
library(randomForest)
library(rpart)
library(rpart.plot)

dataset <- read.csv("C:/Users/Admin/Documents/pima-indians-diabetes - pima-indians-diabetes.csv")
dataset
colnames(dataset) <- c("pregnent","glucose","pressure","triceps","insulin","mass","pedigree","age","diabetes")
dataset$diabetes<- factor(dataset$diabetes,levels = c(0,1),labels = c("neg","pos"))
set.seed(42)

split_index <- createDataPartition(dataset$diabetes,p = 0.7,list = FALSE)

train_data <-dataset[split_index,]
test_data <- dataset[-split_index,]
train_data
log_model <- glm(diabetes ~ .,
                data = train_data,
                family = binomial)

log_prob <- predict(log_model,test_data,type = "response")
log_pred <- ifelse(log_prob > 0.5, "pos","neg")
log_pred <- as.factor(log_pred)

confusionMatrix(log_pred, test_data$diabetes)

dt_model <-rpart(diabetes ~ .,
                 data = train_data,
                 method = "class")

rpart.plot(dt_model)
dt_pred <-predict(dt_model, test_data, type = "class")
confusionMatrix(dt_pred, test_data$diabetes)

set.seed(42)

rf_model <- randomForest(diabetes ~ .,
                         data = train_data,
                         ntree = 300)
rf_pred <-predict(rf_model, test_data)

confusionMatrix(rf_pred,test_data$diabetes)

confusionMatrix(log_pred,test_data $diabetes)$overall["Accuracy"]
confusionMatrix(dt_pred,test_data$diabetes)$overall["Accuracy"]
confusionMatrix(rf_pred, test_data$diabetes)$overall["Accuracy"]
