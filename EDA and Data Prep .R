# MAST6100 Project, Customer Churn dataset
# This script covers the Exploratory Data Analysis.

# Load dataset
churn <- read.csv("Customer Churn.csv", header = T)

#View dimension and variables
dim(churn)
names(churn)

#Split the data into training and testing. Here, we are using an 80/20 split.
set.seed(1)
train <- sample(3150,2520)
churn.train <- churn[train,]
churn.test <- churn[-train,]

#view dimension of the train and test data
dim(churn.train)
dim(churn.test)


#Check for missing values (none)
sum(is.na(churn))

# Distribution of response variable churn - We can see that the proportions are very similar so splitting our data does not alter the distribution.
prop.table(table(churn$Churn))
prop.table(table(churn.train$Churn))
prop.table(table(churn.test$Churn))




#Now, we will look at the categorical variables.

#Complains (Binary)
table(churn.train$Complains, churn.train$Churn)
prop.table(table(churn.train$Complains, churn.train$Churn),1)


#Tarrif PLan
table(churn.train$Tariff.Plan, churn.train$Churn)
prop.table(table(churn.train$Tariff.Plan, churn.train$Churn),1)

#Customer Status
table(churn.train$Status, churn.train$Churn)
prop.table(table(churn.train$Status, churn.train$Churn),1)

#Age Group
table(churn.train$Age.Group, churn.train$Churn)
prop.table(table(churn.train$Age.Group, churn.train$Churn),1)

#Charge amount (this is categorical as on the dataset information it's listed as Ordinal)
table(churn.train$Charge..Amount, churn.train$Churn)
prop.table(table(churn.train$Charge..Amount, churn.train$Churn),1)





#Next, we look at the numerical predictors

library(ggplot2)

#Call failures
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Call..Failure,x=factor(Churn)))

#Subscription length
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Subscription..Length,x=factor(Churn)))

#Seconds of use
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Seconds.of.Use,x=factor(Churn)))

#Frequency of use
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Frequency.of.use,x=factor(Churn)))

#Frequency of SMS
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Frequency.of.SMS,x=factor(Churn)))

#Distinct called numbers
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Distinct.Called.Numbers,x=factor(Churn)))

#Customer value
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Customer.Value,x=factor(Churn)))

#Age
ggplot(churn.train) + theme_minimal() + geom_boxplot(aes(y=Age,x=factor(Churn)))

summary(churn.train)

#We can remove age variable because these directly represent the five age categories as seen in this table.
table(churn.train$Age, churn.train$Age.Group) 

#We also need to check if there;s any correlation between the numerical variables
names(churn)
numerical <- churn.train[,c(1,3,5,6,7,8,13)]
cor(numerical)

#Review during GLM: Seconds of use and Frequency of use
#Review during GLM: Frequency of SMS and Customer value



#DATA PREP

#We found above that the age variable is redundant so we remove that
churn.train <- churn.train[,-12]
churn.test <- churn.test[,-12]

#We need to make sure the categorical variables are interpreted as the same factors for both the train + test data

churn.train$Complains <- factor(churn.train$Complains)
churn.train$Tariff.Plan <- factor(churn.train$Tariff.Plan)
churn.train$Status <- factor(churn.train$Status)
churn.train$Age.Group <- factor(churn.train$Age.Group)
churn.train$Charge..Amount <- factor(churn.train$Charge..Amount)
churn.train$Churn <- factor(churn.train$Churn)

#The levels() makes sure the same factors are used.
churn.test$Complains <- factor(churn.test$Complains,levels = levels(churn.train$Complains))
churn.test$Tariff.Plan <- factor(churn.test$Tariff.Plan,levels = levels(churn.train$Tariff.Plan))
churn.test$Status <- factor(churn.test$Status,levels = levels(churn.train$Status))
churn.test$Age.Group <- factor(churn.test$Age.Group,levels = levels(churn.train$Age.Group))
churn.test$Charge..Amount <- factor(churn.test$Charge..Amount,levels = levels(churn.train$Charge..Amount))
churn.test$Churn <- factor(churn.test$Churn,levels = levels(churn.train$Churn))


