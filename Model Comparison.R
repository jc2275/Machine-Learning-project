# MAST6100 Project, Customer Churn dataset
# This script compares the three classification models.
# Compare ROC curves on test data
# Please see report for full comparison of the models.

rocplot(glm.prob, churn.test$Churn,
        main="ROC Curve comparison", col="black")

rocplot(rf.prob, churn.test$Churn,
        add=T, col="red")

rocplot(as.numeric(dnn.prob), y_test,
        add=T, col="blue")

legend("bottomright",
       legend=c("GLM", "Random Forest", "Deep Learning"),
       col=c("black", "red", "blue"), lty=1)


###For completeness and ease of review, below I'm going to compare the confusion matrices, accuracy, sensitivity, specificity and AUC of the 3 models.


## Confusion Matrices
glm.cm <- table(glm.pred, churn.test$Churn)
rf.cm <- table(rf.pred, churn.test$Churn)
dnn.cm <- table(dnn.pred, y_test)

glm.cm
rf.cm
dnn.cm

##Classification accuracy
glm.acc <- mean(glm.pred == churn.test$Churn)
rf.acc <- mean(rf.pred == churn.test$Churn)
dnn.acc <- mean(dnn.pred == y_test)

# Sensitivity
glm.sens <- glm.cm[2,2]/sum(glm.cm[,2])
rf.sens <- rf.cm[2,2]/sum(rf.cm[,2])
dnn.sens <- dnn.cm[2,2]/sum(dnn.cm[,2])

# Specificity
glm.spec <- glm.cm[1,1]/sum(glm.cm[,1])
rf.spec <- rf.cm[1,1]/sum(rf.cm[,1])
dnn.spec <- dnn.cm[1,1]/sum(dnn.cm[,1])

# AUC
glm.auc <- performance(prediction(glm.prob, churn.test$Churn), "auc")@y.values[[1]]
rf.auc <- performance(prediction(rf.prob, churn.test$Churn), "auc")@y.values[[1]]
dnn.auc <- performance(prediction(as.numeric(dnn.prob), y_test), "auc")@y.values[[1]]


####COMPARISON TABLE -review in report


results <- data.frame(Model=c("GLM", "Random Forest", "Deep Learning"), Accuracy=c(glm.acc, rf.acc, dnn.acc),Sensitivity=c(glm.sens, rf.sens, dnn.sens),Specificity=c(glm.spec, rf.spec, dnn.spec),AUC=c(glm.auc, rf.auc, dnn.auc))

results