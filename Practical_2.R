# practical 2: title from college syllabus 

install.packages("readxl")
install.packages("tidyverse")
install.packages("randomForest")
install.packages("e1071")
install.packages("cluster")
install.packages("caret")
install.packages("nnet")

library(readxl)
library(caret)
library(tidyverse)
library(randomForest)
library(e1071)
library(cluster)
library(nnet)

#for training data
trained_df <- read_excel("Data_User_Modeling_Dataset_Hamdi Tolga KAHRAMAN.xls",sheet = "Training_Data")
str(trained_df)
head(trained_df)

trained_df <- trained_df %>% select(STG,SCG,STR,LPR,PEG,UNS)
trained_df

# for testing data

test_df <- read_excel("Data_User_Modeling_Dataset_Hamdi Tolga KAHRAMAN.xls",sheet = "Test_Data")
str(test_df)
head(test_df)

test_df <- test_df %>% select(STG,SCG,STR,LPR,PEG,UNS)
test_df

trained_df$UNS =  as.factor(trained_df$UNS) # converted into factor since it was a string values (explicit coertion)
test_df$UNS = as.factor(test_df$UNS)  # converted into factors since it was a string values

logistic_model <- multinom(UNS~.,data = trained_df)# logistic regression
actual = test_df$UNS
test_nolabel =  test_df %>% select(-UNS) # in this we removed the UNS ie output column

pred <- predict(logistic_model,test_nolabel,type = "class") 
pred

table(Predicted = pred,Actual = actual) # the output for this is known as Confusion matrix
