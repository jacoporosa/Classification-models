#_MODELS_EVALUATION:_BAYES_CLASSIFIER___________________________________________

# Library for the Latex file
# install.packages('xtable')
library(xtable)

# Package and library for performance metrics
#install.packages('caret')
library(caret)

# Upload a dataset
car_eval <- read.csv(file="c:\\RData\\Car Evaluation\\car_eval.txt",head=FALSE,sep=",")
colnames(car_eval) <-  c("buying","maint","doors","persons","lug_boot","safety","class")
head(car_eval)

# Values of class to classify: unacc, acc, good, vgood

# Shuffle the data to get a more generic training set 
set.seed(17263)
car_eval_shuffle <- car_eval[sample(1:nrow(car_eval)),] 
head(car_eval_shuffle)


#_BAYES_NAIVE_CLASSIFIER________________________________________________________

# Prior Distribution
prior = function(ytrain,y)
{
  if(y=="unacc"){
    return(length(ytrain[ytrain=="unacc"])/length(ytrain))}
  
  else if(y=="acc"){
    return(length(ytrain[ytrain=="acc"])/length(ytrain))}
  
  else if(y=="good"){
    return(length(ytrain[ytrain=="good"])/length(ytrain))}
  
  else if(y=="vgood"){
    return(length(ytrain[ytrain=="vgood"])/length(ytrain))}
  
  else{
    print("Error: y must be equal to unacc, acc, good or vgood.")}
}

# Likelihood for Naive Bayes classifier
likelihood_naive <- function(xtrain,x,ytrain,y)
{
  p <- 1 
  x_conditioned <- xtrain[ytrain == y,]
  for(j in 1:length(x_conditioned[1,])){
    pj <- length(x_conditioned[x_conditioned[,j] == x[[j]],j])/length(x_conditioned[,j])
    p <- p * pj 
  }
  return(p)
}

# Posterior for Naive Bayes classifier
posterior_naive <- function(xtrain,x,ytrain,y)
{
  return(likelihood_naive(xtrain,x,ytrain,y)*prior(ytrain,y))
}


# K-FOLD CROSS VALIDATION
K <- 12 
n = length(car_eval[,1])

# Cohen's Kappa coefficients vector
names <- as.character(c(1:K))
na <- array(NA,dim = K)
kappa <- data.frame(kappa = na, row.names = names) 

# Precision vector
precision <- data.frame(acc=na, good=na, unacc=na, vgood=na, row.names = names)

# Recall vector
recall <- data.frame(acc=na, good=na, unacc=na, vgood=na, row.names = names)


for(j in 1:K){
  
  # Training set and test set
  train_set <- car_eval_shuffle[-((((j-1)/K)*n+1):(((j)/K)*n)),1:7]
  test_set <- car_eval_shuffle[(((j-1)/K)*n+1):(((j)/K)*n),1:7]
  
  # Feature variables
  x_train <- train_set[,1:6]
  x_test <- test_set[,1:6]
  
  # Class variable
  y_train <- train_set[,7]
  y_test <- test_set[,7]
  
  # Prediction 
  pred <- array(NA, dim = length(y_test))
  
  for(i in 1:length(y_test)) {
    
    class_post_naive <- data.frame(post_naive = c(NA,NA,NA,NA), row.names= c("unacc","acc","good","vgood"))
    
    class_post_naive["unacc","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"unacc") 
    class_post_naive["acc","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"acc") 
    class_post_naive["good","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"good") 
    class_post_naive["vgood","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"vgood") 
    
    # Classification with Naive posterior distribution: we suppose that each instance can be classified
    max_post_naive <- which.max(class_post_naive$post_naive) # index of the max value of class_post_naive
    pred[i] <- rownames(class_post_naive)[max_post_naive]
   
  }
  
  #_CONFUSION_MATRIX____________________________________________________________
  
  # Creates vectors of predicted and actual values
  expected_value <- factor(y_test)
  predicted_value <- factor(pred)
  
  # Creating confusion matrix
  cond_matrix <- confusionMatrix(data=predicted_value, reference = expected_value)
  
  # Display results 
  cond_matrix$table
  
  # Precision
  cond_matrix$byClass[,"Pos Pred Value"]
  for (l in 1:length(precision[1,])){
    precision[j,l] <- cond_matrix$byClass[l,"Pos Pred Value"]}
  
  # Recall
  cond_matrix$byClass[,"Sensitivity"]
  for (l in 1:length(recall[1,])){
    recall[j,l] <- cond_matrix$byClass[l,"Sensitivity"]}
  
  # Cohen's Kappa
  kappa[j,] <- cond_matrix$overall[["Kappa"]]

}


View(precision)
xtable(precision)

View(recall)
xtable(recall)

View(kappa)
xtable(kappa)

