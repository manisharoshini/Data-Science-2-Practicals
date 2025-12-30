# Formulate the question: Can we predict the age of an abalone from its physical charecterstics like length diameter and shell width
url <- "https://archive.ics.uci.edu/ml/machine-learning-databases/abalone/abalone.data"

# Data Cleaning Proess Since we are using supervised learning coloumn names are not mesntioned in data so we are giving the coloumn name 
cols <- c("Sex", "Length","Diameter","Height","WholeWeight","ShuckedWeight",
         "ViscerWeight","ShellWeight","Rings")

# col.name = cols --> w are giving header externally
abalone <- read.csv(url, header = FALSE, col.names = cols)

# Check the package
dim(abalone)

# understand the Structure
str(abalone)

# Look at the top and bottom of the dataset and na's
head(abalone)
tail(abalone)
nrow(abalone)
ncol(abalone)
colSums(is.na(abalone))

table(abalone$Sex)
summary(abalone)

# validate with atleast one external datasource (Check from the link)

#Try easy solution First
range(abalone$Rings)
unique(abalone$Sex)
nrow(abalone)

abalone$Age <- abalone$Rings + 1.5

model_easy <- lm(Age ~. -Rings -Sex, data = abalone)
summary(model_easy)

model_challenge <- lm(Age ~ Sex + Length + Diameter + Height + WholeWeight + ShuckedWeight + ViscerWeight + ShellWeight, data = abalone)
summary(model_challenge)

# comparing both Models
summary(residuals(model_easy))
summary(residuals(model_challenge))

# Visulaizing The model
hist(residuals(model_easy), main = "Easy Model Residuals", xlab = "Residuals")
hist(residuals(model_challenge),main = "Challenge MOdel Residuals", xlab = "Residuals")

qqnorm(residuals(model_easy))
qqline(residuals(model_easy),col = "red")

plot(fitted(model_easy),residuals())

r2_easy = summary(model_easy)$r.squared
r2_challenge = summary(model_challenge)$r.squared
r2_easy
r2_challenge

pred_easy = fitted(model_easy)
rmse_easy <- sqrt(mean((abalone$Age - pred_easy)^2))
rmse_easy

pred_challenge <- fitted(model_challenge)
rmse_challenge <- sqrt(mean((abalone$Age - pred_challenge)^2))
rmse_challenge

mae_easy <- mean(abs(abalone$Age - pred_easy))
mae_easy

mae_challenge <- mean(abs(abalone$Age - pred_challenge))
mae_challenge

#Follow-Up Questions:
# 1. Does Sex significantly change Age prediction Accuracy?
# 2. Should we try non linear models (Random Forest,polynomial regression, etc) ?
# 3. Are any variable are co-related ?

cor(abalone[,c("Length","Diameter","Height","WholeWeight","ShuckedWeight","ViscerWeight","ShellWeight","Rings")])


