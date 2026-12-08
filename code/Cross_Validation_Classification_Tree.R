#_MODELS_EVALUATION:_CLASSIFICATION_TREE________________________________________

# Libraries for classification trees
library(rpart) #for fitting decision trees
# install.packages("rpart.plot") 
library(rpart.plot) #for plotting decision trees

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

# K-FOLD CROSS VALIDATION
K <- 12 
n = length(car_eval[,1])

# Cohen's Kappa coefficients vector
names <- c(1:K)
names <- as.character(names)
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
  
  
  #_CLASSIFICATION_TREE_________________________________________________________
  
  # Build the tree with complex parameter (cp) = -1
  # Build the tree with complex parameter = -1
  tree <- rpart(class ~ buying + maint + doors + persons + lug_boot + safety, 
                data = train_set,
                method = 'class',
                control = rpart.control(cp=-1))
  
  # Identify best cp value to use
  m <- tree$cptable[which.min(tree$cptable[,"xerror"]),"xerror"] + 
    tree$cptable[which.min(tree$cptable[,"xerror"]),"xstd"]
  best <- tree$cptable[tree$cptable[,"xerror"] < m ,"CP"]
  best <- best[1]
  
  # Produce a pruned tree based on the best cp value
  pruned_tree <- prune(tree, cp= best)
  
  # Prediction after prune
  pred <- array(NA, dim = length(y_test))
  for(i in 1:length(y_test)) {
    prediction_pruned_tree <- predict(pruned_tree, newdata=x_test[i,])
    pred[i] <- colnames(prediction_pruned_tree)[which.max(prediction_pruned_tree)]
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

