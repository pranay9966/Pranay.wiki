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

LoanAmount<- subset(dataset, select = c(LoanAmount,Loan_Amount_Term,Credit_History))
?subset
##########################################################################
#install.packages('DMwR')
#library(DMwR)
#knnOutput <- knnImputation(LoanAmount[, !names(LoanAmount) %in% "medv"])  # perform knn imputation
install.packages('mice')
library(mice)
md.pattern(LoanAmount)
LoanAmount<- mice(LoanAmount, m= 5, method = 'pmm', maxit = 50)
complete<- complete(LoanAmount)
sapply(complete, function(x) sum(is.na(x)))
file<- subset(dataset, select= -c(LoanAmount,Loan_Amount_Term,Credit_History))
imputeddata<- cbind(file,complete)
sapply(imputeddata, function(x) sum(is.na(x)))
#?rbind
#summary(LoanAmount)
#x<- knnImputation(LoanAmount)

#??knnimputation

#rm(list=ls())
#2. Pre-processing using Caret
sapply(dataset, function(x) sum(is.na(x)))
#sapply(test, function(x) sum(is.na(x)))
###########################################################################
# Taking care of missing data
#dataset$Credit_History = ifelse(is.na(dataset$Credit_History),
 #                               ave(dataset$Credit_History, FUN = function(x) mean(x, na.rm = TRUE)),
  #                              dataset$Credit_History)

#dataset$LoanAmount = ifelse(is.na(dataset$LoanAmount),
 #                           ave(dataset$LoanAmount, FUN = function(x) mean(x, na.rm = TRUE)),
  #                          dataset$LoanAmount)

#dataset$Loan_Amount_Term= ifelse(is.na(dataset$Loan_Amount_Term),
 #                                ave(dataset$Loan_Amount_Term, FUN= function(x) mean(x,na.rm=TRUE)),
  #                               dataset$Loan_Amount_Term)

#############################################################################
####### From the above steps we have imputed Missing values using Average
#############################################################################
summary(imputeddata)
#dataset$Credit_History<- ifelse(dataset$Credit_History>0.5,1,0)
#dataset$Loan_Status<- as.factor(dataset$Loan_Status)
install.packages('caTools')
library(caTools)
set.seed(123)
split= sample.split(imputeddata, SplitRatio = 0.75)
train_set= subset(dataset, split== TRUE)
test_set= subset(dataset, split== FALSE)

##################################################################################
install.packages('tree')
library(tree)
dt<- tree(Loan_Status~., data = train_set)
plot(dt)
??tree
pred1<- predict(dt, test_set)
cm<- table(test_set$Loan_Status, pred1)
cm
levels(test$Loan_Status) <- levels(train_set$Loan_Status)
predt<- predict(dt, test)
#################################################################################
library(rpart)
tree<- rpart(Loan_Status~., data = train_set[-1])
plot(tree)
labels(tree)
rpart.plot(tree)
predtree<- predict(tree, test_set, type='class')
predtree
cm1<- table(test_set$Loan_Status, predtree)
cm1
accuracy<- sum(32+123)/sum(cm1)------#### 82.44%
#################################################################################
predtest<- predict(tree, test[-1], type = 'class')

final.sub <- data.frame(Loan_ID = test$Loan_ID, Loan_Status= test$Loan_Status)

write.csv(final.sub, file = "Sample_Submission_ZAuTl8O_FK3zQHh.csv", row.names = TRUE)

########################################################################
########## Copy from Listen data
train_set1<- subset(train_set, select = -(Loan_ID))
mtree <- rpart(Loan_Status~., data = train_set1, method="class", control = rpart.control(minsplit = 20, minbucket = 7, maxdepth = 10, usesurrogate = 2, xval =10 ))
rpart.plot(mtree)

########################################################
###### Beautify tree
prp(mtree, faclen = 0, cex = 0.8, extra = 1)
fancyRpartPlot(mtree)

####################################################################
###################### Pruning

bestcp<- mtree$cptable[which.min(mtree$cptable[,'xerror']),'CP']
pruned<- prune(mtree, cp=bestcp)
#####################################################################
###################### Plot Pruned tree
prp(pruned, faclen = 0, cex = 0.8, extra = 1)

############################################################
###### 
#### Logistic regression

logistic<- glm(Loan_Status~ Credit_History+Property_Area+LoanAmount ,data = train_set1, family = binomial)
summary(logistic)  #$coefficient







