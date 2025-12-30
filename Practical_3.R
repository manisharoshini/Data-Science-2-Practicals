wifi <- read.table("C:/Users/Admin/Documents/Data Science 2 Practicals/wifi_localization.txt",header = FALSE)
wifi
str(wifi)
head(wifi)

colnames(wifi) <- c("wifi1","wifi2","wifi3","wifi4","wifi5","wifi6","wifi7","location")
wifi$location <- as.factor(wifi$location)
set.seed(42)
split_index <- createDataPartition(wifi$location,,p = 0.7,list = FALSE)
train_data <- wifi[split_index,]
test_data <- wifi[-split_index,]
library(nnet)
log_model <- multinom(location ~ ., data = train_data)
log_pred <- predict(log_model, test_data)
confusionMatrix(log_pred,test_data$location)

dt_model <- rpart(location ~.,
                  data = train_data,
                  method = "class")
rpart.plot(dt_model)
dt_pred <- predict(dt_model, test_data, type = "class")
confusionMatrix(dt_pred,test_data$location)

set.seed(42)
rf_model <- randomForest(location ~.,
                         data = train_data,
                         ntree =300,
                         importance = TRUE)

rf_pred <- predict(rf_model,test_data)
confusionMatrix(rf_pred, test_data$location)


acc_log <- confusionMatrix(log_pred,test_data$location)$overal["Accuracy"]
acc_dt <- confusionMatrix(dt_pred,test_data$location)$overall["Accuracy"]
acc_rf <- confusionMatrix(rf_pred, test_data$location)$overall["Accuracy"]

acc_log
acc_dt
acc_rf
