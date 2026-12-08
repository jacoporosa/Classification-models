#_CLASSIFICATION_TREE___________________________________________________________

# Libraries
library(rpart) #for fitting decision trees
# install.packages("rpart.plot") 
library(rpart.plot) #for plotting decision trees 

# Upload a dataset
car_eval <- read.csv(file="c:\\RData\\Car Evaluation\\car_eval.txt",head=FALSE,sep=",")
colnames(car_eval) <-  c("buying","maint","doors","persons","lug_boot","safety","class")
head(car_eval)

# Values of class to classify: unacc, acc, good, vgood

# Shuffle the data to get a more generic training set 
set.seed(17263)
car_eval_shuffle <- car_eval[sample(1:nrow(car_eval)),] 
head(car_eval_shuffle)

# Training set and test set
k <- 1584
n = length(car_eval[,1])

train_set <- car_eval_shuffle[1:k,1:7]
test_set <- car_eval_shuffle[(k+1):n,1:7]

# Feature variables
# x_train <- train_set[,1:6]
x_test <- test_set[,1:6]

# Class variable
# y_train <- train_set[,7]
y_test <- test_set[,7]


#_CLASSIFICATION_TREE_WITH_CP_=_-1______________________________________________

# Build the tree with complex parameter = -1
tree <- rpart(class ~ buying + maint + doors + persons + lug_boot + safety, 
              data = train_set,
              method = 'class',
              control = rpart.control(cp=-1))

# Plot the tree
prp(tree,
    faclen=0, #use full names for factor labels
    extra=1, #display number of obs. for each terminal node
    roundint=F, #don't round to integers in output
    digits=5) #display 5 decimal places in output

# View results
printcp(tree)
tree$cptable

# Prediction before prune
correct_class_bef <- 0
wrong_class_bef <- 0

for(j in 1:length(y_test)){
  prediction_tree <- predict(tree, newdata=x_test[j,])
  class_tree <- colnames(prediction_tree)[which.max(prediction_tree)]
  
  if(class_tree == y_test[j]){
    correct_class_bef <- correct_class_bef + 1
  }else{
    wrong_class_bef <- wrong_class_bef + 1
  }
}

correct_class_bef #Number of instances correctly classified
wrong_class_bef #Number of instances wrongly classified


#_BEST_CLASSIFICATION_TREE______________________________________________________

# Identify best cp value to use
m <- tree$cptable[which.min(tree$cptable[,"xerror"]),"xerror"] + 
  tree$cptable[which.min(tree$cptable[,"xerror"]),"xstd"]
best <- tree$cptable[tree$cptable[,"xerror"] < m ,"CP"]
best <- best[1]

# Produce a pruned tree based on the best cp value
pruned_tree <- prune(tree, cp= best)

# Plot the pruned tree
prp(pruned_tree,
    faclen=0, #use full names for factor labels
    extra=1, #display number of obs. for each terminal node
    roundint=F, #don't round to integers in output
    digits=5) #display 5 decimal places in output

# View results
printcp(pruned_tree)

# Prediction after prune
correct_class_aft <- 0
wrong_class_aft <- 0

for(j in 1:length(y_test)){
  prediction_pruned_tree <- predict(pruned_tree, newdata=x_test[j,])
  class_pruned_tree <- colnames(prediction_pruned_tree)[which.max(prediction_pruned_tree)]
  
  if(class_pruned_tree == y_test[j]){
    correct_class_aft <- correct_class_aft + 1
  }else{
    wrong_class_aft <- wrong_class_aft + 1
  }
}

correct_class_aft #Number of instances correctly classified
wrong_class_aft #Number of instances wrongly classified
 
