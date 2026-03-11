df <- survey.lung.cancer  #dataset

df$LUNG_CANCER <- as.factor(df$LUNG_CANCER)
df$GENDER <- as.factor(df$GENDER)
str(df)

library(caTools)

set.seed(123)

split <- sample.split(df$LUNG_CANCER, SplitRatio = 0.7)

train <- subset(df, split == TRUE)
test  <- subset(df, split == FALSE)
dim(train)
dim(test)



# decision tree (build)


library(rpart)
library(rpart.plot)

dt_model <- rpart(LUNG_CANCER ~ ., data = train, method = "class")

rpart.plot(dt_model)

#decision tree prediction , accuracy

dt_pred <- predict(dt_model, test, type = "class")

table(Predicted = dt_pred, Actual = test$LUNG_CANCER)

dt_accuracy <- mean(dt_pred == test$LUNG_CANCER)
print(paste("Decision Tree Accuracy:", dt_accuracy))



#random forest

library(randomForest)

rf_model <- randomForest(LUNG_CANCER ~ ., 
                         data = train, 
                         ntree = 100)

rf_pred <- predict(rf_model, test)

table(Predicted = rf_pred, Actual = test$LUNG_CANCER)

rf_accuracy <- mean(rf_pred == test$LUNG_CANCER)
print(paste("Random Forest Accuracy:", rf_accuracy))



# -----------------------------------------
# Feature Importance (Random Forest)
# -----------------------------------------

importance(rf_model)
varImpPlot(rf_model)


confusionMatrix(dt_pred, test$LUNG_CANCER)
confusionMatrix(rf_pred, test$LUNG_CANCER)
