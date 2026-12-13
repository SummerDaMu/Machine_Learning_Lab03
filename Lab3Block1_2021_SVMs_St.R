# Lab 3 block 1 of 732A99/TDDE01/732A68 Machine Learning
# Author: jose.m.pena@liu.se
# Made for teaching purposes

library(kernlab)
set.seed(1234567890)

data(spam)
foo <- sample(nrow(spam))
spam <- spam[foo,]
tr <- spam[1:3000, ]
va <- spam[3001:3800, ]
trva <- spam[1:3800, ]
te <- spam[3801:4601, ] 

by <- 0.3
err_va <- NULL
for(i in seq(by,5,by)){
  filter <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=i,scaled=FALSE)
#train an support vector machine model to classify emails using the training data (tr) and hyperparameter C, and saves it as filter.
  mailtype <- predict(filter,va[,-58]) # remove the real label.
  t <- table(mailtype,va[,58])
  err_va <-c(err_va,(t[1,2]+t[2,1])/sum(t)) #calculate miss classification rate.
}

filter0 <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter0,va[,-58]) # use tr to train, use va to predict
t <- table(mailtype,va[,58])
err0 <- (t[1,2]+t[2,1])/sum(t)
err0

filter1 <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter1,te[,-58]) # use tr to train, use te to predict
t <- table(mailtype,te[,58])
err1 <- (t[1,2]+t[2,1])/sum(t)
err1

filter2 <- ksvm(type~.,data=trva,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter2,te[,-58]) # use trva to train, use te to predict
t <- table(mailtype,te[,58])
err2 <- (t[1,2]+t[2,1])/sum(t)
err2

filter3 <- ksvm(type~.,data=spam,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter3,te[,-58]) # use spam to train, use te to predict
t <- table(mailtype,te[,58])
err3 <- (t[1,2]+t[2,1])/sum(t)
err3

# Questions

# 1. Which filter do we return to the user ? filter0, filter1, filter2 or filter3? Why?
#We should return the last one, “Filter 3”, to the user.
#Filter 3 uses the entire dataset (spam, all 4601 samples) as training data.
#After selecting the optimal hyperparameter C using the validation set, we want the final deployed model to learn underlying patterns from as much data as possible. We no longer need a separate test set to evaluate this final model because the generalization error for the chosen hyperparameter C has already been estimated. Therefore, Filter 3 uses all available data and will typically perform best in production.

# 2. What is the estimate of the generalization error of the filter returned to the user? err0, err1, err2 or err3? Why?

#The estimate of the generalization error is err2.
#Because to get an unbiased estimate of the generalization error, the evaluation data must be completely unseen during the training and hyperparameter tuning process.
#Evaluating filter3 on te (which is err3) causes data leakage (the model has already seen the test data). err2 comes from filter2 (trained on trva, tested on te), which strictly separates training and testing data, providing an unbiased and honest estimate of the generalization error.

# 3. Implementation of SVM predictions.

sv<-alphaindex(filter3)[[1]]
co<-coef(filter3)[[1]]
inte<- - b(filter3)
k<-NULL
for(i in 1:10) { # We produce predictions for just the first 10 points in the dataset.
  k2<-NULL
  for(j in 1:length(sv)) {
    x_new <- as.numeric(spam[i, -58])
    x_sv <- as.numeric(spam[sv[j], -58])
    k2 <- c(k2, exp(-0.05 * sum((x_new - x_sv) ^ 2)))
  }
  k<-c(k, sum(co * k2) + inte) # Your code here)
}
k
Pre_Result = predict(filter3,spam[1:10,-58], type = "decision")

output_table <- data.frame(Data_Point = 1:10, Manual_k = k, Pre_Result)
#The comparison between manual and predict function.
