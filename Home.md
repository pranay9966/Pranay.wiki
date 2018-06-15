setwd('C:\\Users\\9109405\\Downloads')
#rm(list=ls())
# Importing the dataset
dataset = read.csv('loan.csv')
#test = read.csv('test.csv')
#test$Loan_Status<- NA
str(dataset)
dataset$Gender<- ifelse(dataset$Gender=='Male',1,0)
dataset$Married<- ifelse(dataset$Married=='Yes',1,0)
#dataset$Dependents<- ifelse((dataset$Dependents==2) && (dataset$Dependents==3+),1,0))
dataset$Self_Employed<- ifelse(dataset$Self_Employed=='Yes',1,0)
dataset$Self_Employed<- as.factor(dataset$Self_Employed)
dataset$Education<- ifelse(dataset$Education=='Graduate',1,0)
dataset$Education<- as.factor(dataset$Education)
dataset$Gender<- as.factor(dataset$Gender)
dataset$Married<- as.factor(dataset$Married)

# Encoding the target feature as factor where we converted "Y" as 1 and "N" as O
#dataset$Loan_Status <- ifelse(dataset$Loan_Status=="Y",1,0)

dataset$Credit_History<- as.factor(dataset$Credit_History)

summary(dataset)
########################################################################
boxplot(dataset$LoanAmount)
##### Boxplot suggests we have outliners in the data..!!!!
hist(dataset$LoanAmount)
max(dataset$LoanAmount,na.rm = TRUE)##### 700
####
boxplot(dataset$ApplicantIncome)
summary(dataset$ApplicantIncome)
max(dataset$ApplicantIncome, na.rm = TRUE)##### 81000 is very far
# from the 3rd Quartile value of 5795, We need to cap this..!!
hist(dataset$ApplicantIncome)
dataset$ApplicantIncome<- ifelse(dataset$ApplicantIncome>8000, 8001,dataset$ApplicantIncome)
##################################################################
summary(dataset$CoapplicantIncome)
plot(dataset$CoapplicantIncome)
hist(dataset$CoapplicantIncome)
boxplot(dataset$CoapplicantIncome)

dataset$CoapplicantIncome<- ifelse(dataset$CoapplicantIncome>3500,3501,dataset$CoapplicantIncome)
 
############################################################################
hist(dataset$LoanAmount)
plot(dataset$LoanAmount)
summary(dataset$LoanAmount)
dataset$LoanAmount<- ifelse(dataset$LoanAmount>220,221,dataset$LoanAmount)

LoanAmount<- subset(dataset, select = (LoanAmount))
?subset
##########################################################################
install.packages('DMwr')
library(DMwR)
knnOutput <- knnImputation(LoanAmount[, !names(LoanAmount) %in% "medv"])  # perform knn imputation




#rm(list=ls())
#2. Pre-processing using Caret
sapply(dataset, function(x) sum(is.na(x)))
#sapply(test, function(x) sum(is.na(x)))
###########################################################################
# Taking care of missing data
dataset$Credit_History = ifelse(is.na(dataset$Credit_History),
                                ave(dataset$Credit_History, FUN = function(x) mean(x, na.rm = TRUE)),
                                dataset$Credit_History)

dataset$LoanAmount = ifelse(is.na(dataset$LoanAmount),
                            ave(dataset$LoanAmount, FUN = function(x) mean(x, na.rm = TRUE)),
                            dataset$LoanAmount)

dataset$Loan_Amount_Term= ifelse(is.na(dataset$Loan_Amount_Term),
                                 ave(dataset$Loan_Amount_Term, FUN= function(x) mean(x,na.rm=TRUE)),
                                 dataset$Loan_Amount_Term)

#############################################################################
####### From the above steps we have imputed Missing values using Average
#############################################################################

#dataset$Credit_History<- ifelse(dataset$Credit_History>0.5,1,0)
#dataset$Loan_Status<- as.factor(dataset$Loan_Status)
set.seed(123)
split= sample.split(dataset, SplitRatio = 0.75)
train_set= subset(dataset, split== TRUE)
test_set= subset(dataset, split== FALSE)

##################################################################################
library(tree)
dt<- ctree(Loan_Status~., data = train_set)
plot(dt)

pred1<- predict(dt, test_set)
cm<- table(test_set$Loan_Status, pred1)
cm
levels(test$Loan_Status) <- levels(train_set$Loan_Status)
predt<- predict(dt, test)
#################################################################################
library(rpart)
tree<- rpart(Loan_Status~., data = train_set[-1])
plot(tree)

predtree<- predict(tree, test_set, type='class')
predtree
cm1<- table(test_set$Loan_Status, predtree)
cm1

#################################################################################
predtest<- predict(tree, test[-1], type = 'class')

final.sub <- data.frame(Loan_ID = test$Loan_ID, Loan_Status= test$Loan_Status)

write.csv(final.sub, file = "Sample_Submission_ZAuTl8O_FK3zQHh.csv", row.names = TRUE)



