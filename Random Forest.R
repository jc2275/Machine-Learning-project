# MAST6100 Project, Customer Churn dataset
# This script covers the Random Forest

# I chose mtry=3 as m=sqrt(p) = sqrt(12) which is 3.46
library(randomForest)
set.seed(1)
rf.churn <- randomForest(Churn ~ ., data=churn.train, mtry=3, importance=TRUE)
rf.churn

#in report, comment on sensitivity and specificity compared to glm.
#sens = 311/311+87 = 78%
#spec = 2097/2097+25 = 99%
#OOB error 4.44%

#Try different mtry

rf.churn2 <- randomForest(Churn ~ ., data=churn.train, mtry=2, importance=TRUE)
rf.churn2

rf.churn4 <- randomForest(Churn ~ ., data=churn.train, mtry=4, importance=TRUE)
rf.churn4

#mtry 4 is better.
#sens = 320/320+78 = 80%
#spec = 2096/2096+26 = 99%
#OOB error 4.13%

# Variable importance for the selected random forest
importance(rf.churn4)
varImpPlot

#for report (REMOVE WHEN SUBMIT) # Complains is the most important predictor according
# to both importance measures, followed by different
# predictors depending on the measure used.

# Tariff.Plan is the least important predictor.
# Some variables removed during GLM selection remain
# important in the random forest.


# Predict classifications on test data and confusion matrix
rf.pred <- predict(rf.churn4, newdata=churn.test)
table(rf.pred, churn.test$Churn)
mean(rf.pred == churn.test$Churn)

# Accuracy = 94.44%
# Sensitivity = 68/(68+29) = 70.10%
# Specificity = 527/(527+6) = 98.87%
# Random forest performs better than GLM across all
# three measures, particularly sensitivity.
# RF identifies more churned customers while
# maintaining high specificity.

# Obtain predicted probabilities for churn
rf.prob <- predict(rf.churn4, newdata=churn.test, type="prob")[,2]

# Plot ROC curve
rocplot(rf.prob, churn.test$Churn, main="ROC curve for Random Forest")

# Calculate AUC
performance(prediction(rf.prob, churn.test$Churn), "auc")@y.values[[1]]