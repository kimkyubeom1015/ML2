library(ggplot2)
library(psych)
install.packages("rstatix")
install.packages("skimr")
library(rstatix)
library(skimr)
library(lmtest)
library(car)
library("MASS")
library(GGally)
library(tidyverse)
library(tidymodels)
library(caret)
library(broom)
library(dplyr)
library(pROC)
library(e1071)
library(rpart) 
library(rpart.plot)







train_data <- read.csv("C:/Users/user/Downloads/단순회귀분석_데이터셋/01.simple_train_data.csv")

ggplot(train_data, aes(x= thigh, y= upper_arm))+
  geom_point(alpha =0.7)+
  labs(title = "대퇴부 vs 상박부 삼전도",
       x= "대퇴부 둘레(thigh,cm)",
       y= "상박부 둘레 (upper)arm, cm)")+
  theme_minimal()

model <- lm(upper_arm ~ thigh, data = train_data)
summary(model)

residuals(model)

train_data <- read.csv("C:/Users/USER/Downloads/단순회귀분석_데이터셋/01.simple_train_2.csv")

ggplot(train_data, aes(x= thigh, y= upper_arm))+
  geom_point(alpha =0.7)+
  labs(title = "대퇴부 vs 상박부 삼전도",
       x= "대퇴부 둘레(thigh,cm)",
       y= "상박부 둘레 (upper)arm, cm)")+
  theme_minimal()


model <- lm(upper_arm ~ thigh, data = train_data)
summary(model)

residuals(model)





data <- read.csv("C:/Users/USER/Downloads/Automobile (1).csv")

ggplot(data, aes(x= mpg, y= weight))+
  geom_point(alpha =0.7)+
  labs(title = "연비 vs 무게",
       x= "연비",
       y= "무게")+
  theme_minimal()

model <- lm(weight ~ mpg, data = data)
summary(model)





heights <- c(160, 162, 155, 180, 170, 175, 165, 171, 177, 172)
weights <- c(55, 60, 53, 72, 70, 73, 62, 64, 69, 65)

result_pearson=corr.test(heights, weights, method="pearson")
result_pearson$p 
result_pearson$r 




train_data <- read.csv("C:/Users/USER/Downloads/단순회귀분석_데이터셋/01.simple_train_data.csv")
test_data <- read.csv("C:/Users/USER/Downloads/단순회귀분석_데이터셋/01.simple_test_data.csv")

model <- lm(upper_arm ~ thigh, data = train_data)
summary(model)

saveRDS(model, "regression_model.rds")

loaded_model <- readRDS("regression_model.rds")

predicted <- predict(loaded_model, newdata = test_data)
head(predicted)

results <- data.frame(Actual = test_data$upper_arm, Predicted = predicted)

rmse <- sqrt(mean((results$Actual - results$Predicted)^2))
print(paste("RMSE:",round(rmse,3)))




df <- read.csv("C:/Users/USER/Downloads/02.다중회귀분석_실습/02.diabetes.csv"
               ,header = TRUE, stringsAsFactors = TRUE)
skim(df)


df <- na.omit(df)


df <- select(df, -c(Outcome))
skim(df)


result <- lm(df$Diabetes ~ . , data = df) 
result1 <- lm(df$Diabetes ~ 1, data = df)


anova_result <- anova(result1,result)
print(anova_result)


summary(result)

df<-select(df,-c(Pregnancies,BloodPressure,BMI,Age))


result <- lm(df$Diabetes ~ . , data = df) 
summary(result)








Fitted <- fitted(result) 
Residuals <- resid(result)

ggplot(df, aes(x = Fitted, y = Residuals)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Residuals vs Fitted ",
       x = "적합값 (Fitted Values)",
       y = "잔차 (Residuals)") +
  theme_minimal()





StdResid <- sqrt(abs(df$Residuals)) 
ggplot(df, aes(x = Fitted, y = StdResid)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "blue") +
  labs(title = "Scale-Location Plot ",
       x = "적합값 (Fitted Values)",
       y = "Standardized Residuals") +
  theme_minimal()

bptest(result)





durbinWatsonTest(result)




shapiro_test(result$residuals)



opar <- par(no.readonly = TRUE) 
par(mfrow = c(2, 2)) 
plot(result) 
par(opar) 





vif_values <- vif(result)
print(vif_values)



selected_predictors <- names(vif_values[vif_values > 7])
print(selected_predictors)




result_bk = lm(df$Diabetes~.,data= df)
DF_fit_bk =stepAIC(result_bk, direction = "backward", trace =T) 


result_fw = lm(df$Diabetes ~ 1, data= df)
DF_fit_fk = stepAIC(result_fw,direction ="forward",scope = (
  df$Diabetes ~ Pregnancies + Glucose + SkinThickness + Insulin + 
    BMI + Age),trace=T)




cand <- influencePlot(result, id = list(n = 3))

mf <- model.frame(result) 
z <- round(scale(mf[sapply(mf, is.numeric)]), 1)

rownames(z) <- rownames(mf) 
cbind(round(cand, 2), z[rownames(cand), ])


out_rows <- c("229","446")
df2 <- df[!rownames(df) %in% out_rows, ]






result2 <- lm(Diabetes ~ . , data= df2)
cand <- influencePlot(result2, id = list(n=3))


max(cooks.distance(result2))



influencePlot(result, id.method = "identify")




result2 <- lm(df$Diabetes ~ . , data = df) 
summary(result)

saveRDS(result2, "regression_model.rds")

loaded_model <- readRDS("regression_model.rds")

   new_data <- read.csv("C:/Users/USER/Downloads/02.다중회귀분석_실습/02.diabetes_test.csv")

   predicted <- predict(loaded_model , newdata = new_data)
   head(predicted)

   results <- data.frame(new_data, Predicted = predicted)

rmse <- sqrt(mean((results$Diabetes - results$Predicted)^2))
print(paste("RMSE:", round(rmse,3)))


































install.packages("rstatix")
install.packages("skimr")
library(rstatix)
library(skimr)

df <- read.csv("C:/Users/user/Downloads/02.다중회귀분석_실습/02.diabetes.csv"
               ,header = TRUE, stringsAsFactors = TRUE)
skim(df)


df <- na.omit(df)


df <- select(df, -c(Outcome))
skim(df)

result <- lm(df$Diabetes ~ . , data = df)
result1 <- lm(df$Diabetes ~ 1, data = df)


anova_result <- anova(result1,result)
print(anova_result)

summary(result)

df<-select(df,-c(Pregnancies,BloodPressure,BMI,Age))


result <- lm(df$Diabetes ~ . , data = df) 
result1 <- lm(df$Diabetes ~ 1, data = df)

summary(result)

saveRDS(result, "regression_model.rds")

loaded_model <- readRDS("regression_model.rds")

new_data <- read.csv("C:/Users/USER/Desktop/02.다중회귀분석_실습/02.diabetes_test.csv")

predicted <- predict(loaded_model , newdata = new_data)
head(predicted)

results <- data.frame(new_data, Predicted = predicted)

rmse <- sqrt(mean((results$Diabetes - results$Predicted)^2))
print(paste("RMSE:", round(rmse,3)))
























library(GGally)
library(skimr)
library(tidyverse)
library(tidymodels)
library(caret)

df <- read.csv("C:/Users/user/OneDrive/바탕 화면/UniversalBank.csv", header = TRUE , na =".")
skim(df)


df <- select(df, -c(Securities.Account,CD.Account,Online,CreditCard))
skim(df)



df$Personal.Loan <- ifelse(df$Personal.Loan == 1, "yes", "no")
df$Personal.Loan <- as.factor(df$Personal.Loan)
skim(df)


trainIndex <- createDataPartition(df$Personal.Loan, p =0.8 , list = FALSE)
train_data <- df[trainIndex,]
test_data <- df[-trainIndex,]


result1=glm(train_data$Personal.Loan ~ 1, data = train_data, family ="binomial")
result2=glm(train_data$Personal.Loan ~ ., data = train_data, family ="binomial")

anova(result1,result2,test="Chisq")

summary(result2)

tidy_result <- tidy(result2)
tidy_result <- mutate_if(tidy_result, is.numeric, round, 3)
print(tidy_result)



train_data <- select(train_data, -c(ID, Age, Experience, ZIP.Code, Mortgage))
test_data <- select(train_data, -c(ID, Age, Experience, ZIP.Code, Mortgage))
result1=glm(train_data$Personal.Loan ~ 1, data = train_data, family ="binomial")
result2=glm(train_data$Personal.Loan ~ ., data = train_data, family ="binomial")
anova(result1,result2,test="Chisq")
summary(result2)

tidy_result <- tidy(result2)
tidy_result <- mutate_if(tidy_result, is.numeric, round, 3)
print(tidy_result)

library(car)
library(broom)
library(dplyr)



durbinWatsonTest(result2)


vif(result2)

train_data <- select(train_data, -c(Income))

result =glm(train_data$Personal.Loan ~ ., data = train_data , family = "binomial")



influencePlot(result, id.method="identify")



saveRDS(result, file = "logistic_model.rds")

Load <-readRDS("logistic_model.rds")
tidy_result <- tidy(Load)
tidy_result
tidy_result <- mutate_if(tidy_result, is.numeric, round, 3)
tidy_result







library(pROC)
library(caret)
library(e1071)

test_predictions <- predict(result, newdata = test_data , type = "response")
print(test_predictions)

predicted_class <- ifelse(test_predictions > 0.5, "yes", "no")
predicted_class <- as.factor(predicted_class)
print(predicted_class)



confusion_matrix <- confusionMatrix(predicted_class , test_data$Personal.Loan)
confusion_matrix





roc_curve <- roc(test_data$Personal.Loan, test_predictions)
plot(roc_curve)
auc(roc_curve)













df_test <- read.csv("C:/Users/user/OneDrive/바탕 화면/UniversalBank_test.csv", header=TRUE)
skim(df_test)
test_predictions <- predict(result, newdata = df_test , type = "response")
print(test_predictions)

predicted_class <- ifelse(test_predictions > 0.5, "yes", "no")
predicted_class <- as.factor(predicted_class)
print(predicted_class)


confusion_matrix <- confusionMatrix(predicted_class , df_test$Personal.Loan)
confusion_matrix
















library(e1071)
library(caret)
library(GGally)
library(skimr)
library(tidyverse)
library(tidymodels)
library(caret)

df<- read.csv("C:/Users/USER/Downloads/telecom_churn.csv")

skim(df)

df$Churn <- as.factor(df$Churn)  


trainIndex <- createDataPartition(df$Churn, p = 0.8, list = FALSE)
train_data <- df[trainIndex,]
test_data <- df[-trainIndex,]


cost_value <- 1 
gamma_value <- 0.1 


svm_model <- svm(train_data$Churn ~ ., data = train_data,
                 type = 'C-classification', 
                 kernel = 'polynomial',     
                 cost = cost_value,
                 gamma = gamma_value,    
                 probability = TRUE)

summary(svm_model)


library(pROC)
predicted_probs <- predict(svm_model, test_data, probability = TRUE)
predicted_probs  

predicted_probs <- attr(predicted_probs, "probabilities")[, "Yes"] 
predicted_probs

predicted_classes <- ifelse(predicted_probs > 0.5, "Yes", "No")
predicted_classes <- as.factor(predicted_classes)
predicted_classes

conf_matrix <- confusionMatrix(predicted_classes, test_data$Churn)
print(conf_matrix) 









df <- read.csv("C:/Users/user/OneDrive/바탕 화면/UniversalBank.csv")
skim(df)

df$Personal.Loan <- as.factor(df$Personal.Loan)

trainIndex <- createDataPartition(df$Personal.Loan, p = 0.8, list = FALSE)
train_data <- df[trainIndex,]
test_data <- df[-trainIndex,]



cost_value <- 1 
gamma_value <- 0.1 


svm_model <- svm(train_data$Personal.Loan ~ ., data = train_data,
                 type = 'C-classification', 
                 kernel = 'polynomial',     
                 cost = cost_value,
                 gamma = gamma_value,    
                 probability = TRUE)

summary(svm_model)


predicted_probs <- predict(svm_model, test_data, probability = TRUE)
predicted_probs   

predicted_probs <- attr(predicted_probs, "probabilities")[, "Yes"] 
predicted_probs

predicted_classes <- ifelse(predicted_probs > 0.5, "Yes", "No")
predicted_classes <- as.factor(predicted_classes)
predicted_classes














library(caret)
library(rpart) 
library(rpart.plot)
library(skimr)

df = read.csv("C:/Users/user/Downloads/의사결정나무/2class.csv")
skim(df)

df$class <- as.factor(df$class)
train_indices <- createDataPartition(df$class, p = 0.8, list = FALSE)
train_data <- df[train_indices, ]
test_data <- df[-train_indices, ]


control_params <- rpart.control(cp = 0.01, maxdepth = 5, minsplit = 10)

tree_model <- rpart(class ~ ., data = train_data, method = "class", control = control_params)


summary(tree_model)

rpart.plot(tree_model)


predicted_probs <- predict(tree_model, test_data, type = "prob")[,1]
predicted_probs
predicted_classes <- ifelse(predicted_probs > 0.5, "A", "B")
predicted_classes <- as.factor(predicted_classes)
predicted_classes


library(pROC)
confusion_matrix <- confusionMatrix(predicted_classes, test_data$class)
print(confusion_matrix)

roc_curve <- roc(test_data$class, predicted_probs)
plot(roc_curve)
auc(roc_curve)






