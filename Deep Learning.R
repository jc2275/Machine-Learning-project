# MAST6100 Project, Customer Churn dataset
# This script covers Deep Learning.


x <- model.matrix(Churn ~ . - 1, data=churn.train)
x_test <- model.matrix(Churn ~ . - 1, data=churn.test)

y <- as.numeric(churn.train$Churn) - 1
y_test <- as.numeric(churn.test$Churn) - 1

# Create validation set from training data (20% of our training data for validation)

set.seed(3)
ival <- sample(2520, 504) 

# Calculate training means and sds
x.mean <- apply(x[-ival, ], 2, mean)
x.sd <- sqrt(apply(x[-ival, ], 2, var))

# Standardise the predictors
x_train <- scale(x[-ival, ])
x_val <- scale(x[ival, ], center=x.mean, scale=x.sd)
x_test <- scale(x_test, center=x.mean, scale=x.sd)

# Separate training and validation responses
y_train <- y[-ival]
y_val <- y[ival]

# Check dimensions
dim(x_train)
dim(x_val)
dim(x_test)

# Check distributons
table(y_train)
table(y_val)
table(y_test)

# Check missing values
sum(is.na(x_train))
sum(is.na(x_val))
sum(is.na(x_test))



# construct the neural network - had to install keras3 package instead for it to work

################
# Configure compatible Python dependencies
Sys.setenv(RETICULATE_PYTHON="managed")
library(keras3)

reticulate::py_require(
  c("tensorflow==2.18.0", "numpy==1.26.4"),
  python_version="3.11"
)

set_random_seed(3)
model.dnn <- keras_model_sequential() %>%
  layer_dense(units=16, activation="relu",
              input_shape=c(25)) %>%
  layer_dense(units=16, activation="relu") %>%
  layer_dense(units=1, activation="sigmoid")

summary(model.dnn)

# Compile the neural network
model.dnn %>% compile(optimizer="rmsprop",loss="binary_crossentropy",metrics=c("accuracy"))

# Fit the neural network
history <- model.dnn %>% fit(x_train, y_train,epochs=20, batch_size=32,validation_data=list(x_val, y_val))

plot(history)

# Training and validation accuracy increase and stabilise.
# Both training and validation loss decrease.
# No clear evidence of substantial overfitting.

# Obtain predicted probabilities
dnn.prob <- predict(model.dnn, x_test)

# Predict classifications
dnn.pred <- as.numeric(dnn.prob > 0.5)

# Confusion matrix AND CLASSIFICATION ACCURACY ON TEST DATA.
table(dnn.pred, y_test)
mean(dnn.pred == y_test)


# Accuracy = 91.59%
# Sensitivity = 57/(57+40) = 58.76%
# Specificity = 520/(520+13) = 97.56%

# DNN achieves higher accuracy and sensitivity than GLM,
# but lower specificity.
# RF performs best across all four performance measures.

# Plot ROC curve
rocplot(as.numeric(dnn.prob), y_test,main="ROC curve for Deep Learning")

# Calculate AUC

performance(prediction(as.numeric(dnn.prob), y_test), "auc")@y.values[[1]]
