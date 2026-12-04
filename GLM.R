# MAST6100 Project, Customer Churn dataset
# This script covers the Logistic Regression.

####note limitation. some categories of charge amount and age group dont have any customers who churn which is resulting in high standard errors. 
model_churn <- glm(Churn ~ ., data=churn.train, family=binomial)
summary(model_churn)


# First, we use residual plots to see whether logistic regression provides an adequate fit to the data.
library(hnp)
hnp(model_churn)

#Most residuals lie within the boundaries apart from the upper tail so a reasonably good fit.

#variable selection using stepAIC

library(MASS)
best_model <- stepAIC(model_churn, direction="both")
summary(best_model)

#removed Distinct called numbers and seconds of use (consistent with EDA as both of these were correlated with frequency of use.)
#reducing AIC from 1132.01 to 1128.26

hnp(best_model)

#The residual plot of the reduced model is similar to the full model but we have a more parsimonious model with a lower AIC.

#Odds ratios
exp(coef(best_model))

#to discuss in report: 2*10^7 odds ratio for age group 2, some charge amount odds ratios are near 0. This is consistent with what we saw earlier with the high standard errors so these estimates should not be relied on.

# Cross Validation (5-fold) - discuss the output in report

library(boot)
set.seed(17)
cv.error<-cv.glm(churn.train,best_model,K=5)$delta[1]
cv.error

# Predict probabilities on the TEST data. Mean prob of 14% - actual is 15%, slightly underestimates

glm.prob <-predict(best_model,newdata=churn.test,type="response")
summary(glm.prob)

# Convert predicted probabilities into class labels - 3150-2520=630 in test data
glm.pred <- rep(0, 630)
glm.pred[glm.prob > .5] <- 1

# Confusion matrix - REPORT: Sensitivity = 37/37+60 = 38%         specificity = 526/526+7 = 99% not good at identifying customers who churned. Could be due to class imbalance
table(glm.pred, churn.test$Churn)

# Classification accuracy
mean(glm.pred == churn.test$Churn)


#ROC curve 
library(ROCR)

# Create a function to plot the ROC curve and plot it
rocplot=function(pred, truth, ...){predob = prediction(pred, truth)
perf = performance(predob, "tpr", "fpr")
plot(perf, ...)}
rocplot(glm.prob, churn.test$Churn, main="ROC curve for reduced logistic regression model")

#Calculate AUC
performance(prediction(glm.prob, churn.test$Churn), "auc")@y.values[[1]]
