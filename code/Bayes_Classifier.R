#_BAYES_CLASSIFIER______________________________________________________________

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
x_train <- train_set[,1:6]
x_test <- test_set[,1:6]

# Class variable
y_train <- train_set[,7]
y_test <- test_set[,7]


#_PRIOR_CLASSIFICATION__________________________________________________________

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

# Classification with prior distribution
correct_class_prior <- 0
wrong_class_prior <- 0
lack_class_prior <- 0

for(i in 1:length(y_test)){
  
  class_prior <- data.frame(prior = c(NA,NA,NA,NA), row.names= c("unacc","acc","good","vgood"))
  
  class_prior["unacc","prior"] <- prior(y_train,"unacc") 
  class_prior["acc","prior"] <- prior(y_train,"acc") 
  class_prior["good","prior"] <- prior(y_train,"good") 
  class_prior["vgood","prior"] <- prior(y_train,"vgood") 
  class_prior
  
  max_prior <- which.max(class_prior$prior) # index of the max value of class_prior
  no_class <- class_prior[-max_prior,] # array of the prior probabilities of the non-maximum values
  class <- TRUE
  
  for(j in 1:length(no_class))
  {
    if(class_prior[max_prior,] <= no_class[j]){
      class <- FALSE}
  }
  
  if(class){
    
    if(rownames(class_prior)[max_prior] == y_test[i]){
      correct_class_prior <- correct_class_prior + 1
      
    }else{
      wrong_class_prior <- wrong_class_prior + 1
    }
    
  }else{
    lack_class_prior <- lack_class_prior + 1
  }
}

correct_class_prior #Number of correct classifications: 96
wrong_class_prior #Number of wrong classifications: 48 
lack_class_prior #Number of classifications missing: 0

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# A more compact function to compute the prior:

# prior2 = function(ytrain,y)
# {
#   if(y!="unacc" && y!="acc" && y!="good" && y!="vgood"){
#     print("Error: y must be equal to unacc, acc, good or vgood.")}
#   else{
#     return(length(ytrain[ytrain==y])/length(ytrain))}
# }

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


#_NAIVE_BAYES_CLASSIFIER________________________________________________________
# The independent features are considered independent.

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
  

# Classification with Naive posterior distribution 
correct_class_naive <- 0
wrong_class_naive <- 0
lack_class_naive <- 0

for(i in 1:length(y_test)){
  
  class_post_naive <- data.frame(post_naive = c(NA,NA,NA,NA), row.names= c("unacc","acc","good","vgood"))
  
  class_post_naive["unacc","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"unacc") 
  class_post_naive["acc","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"acc") 
  class_post_naive["good","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"good") 
  class_post_naive["vgood","post_naive"] <- posterior_naive(x_train,x_test[i,],y_train,"vgood") 
  class_post_naive
  
  max_post_naive <- which.max(class_post_naive$post_naive) # index of the max value of class_post_naive
  no_class <- class_post_naive[-max_post_naive,] # array of the naive posterior probabilities of the non-maximum values
  class <- TRUE
  
  for(j in 1:length(no_class))
  {
    if(class_post_naive[max_post_naive,] <= no_class[j]){
      class <- FALSE}
  }
  
  if(class){

    if(rownames(class_post_naive)[max_post_naive] == y_test[i]){
      correct_class_naive <- correct_class_naive + 1
      
    }else{
      wrong_class_naive <- wrong_class_naive + 1
    }
  
  }else{
    lack_class_naive <- lack_class_naive + 1
  }
}

correct_class_naive #Number of correct classification: 120
wrong_class_naive #Number of wrong classifications: 24
lack_class_naive #Number of classifications missing: 0


#_NON_NAIVE_BAYES_CLASSIFIER____________________________________________________

# Likelihood for non naive bayes classifier
likelihood <- function(xtrain,x,ytrain,y)
{
  p <- 1 
  x_conditioned <- xtrain[ytrain==y,]
  for(j in 1:length(x_conditioned[1,])){
    pj <- length(x_conditioned[x_conditioned[,j] == x[[j]],j])/length(x_conditioned[,j])
    x_conditioned <- x_conditioned[x_conditioned[,j] == x[[j]],]
    p <- p * pj 
    if(p==0){
      break
    }
  }
  return(p)
}

# Posterior for non naive bayes classifier
posterior <- function(xtrain,x,ytrain,y)
{
  return(likelihood(xtrain,x,ytrain,y)*prior(ytrain,y))
}


# Classification with non naive posterior distribution
correct_class_post <- 0
wrong_class_post <- 0
lack_class_post <- 0

for(i in 1:length(y_test)){
  
  class_post <- data.frame(posterior = c(NA,NA,NA,NA), row.names= c("unacc","acc","good","vgood"))
  
  class_post["unacc","posterior"] <- posterior(x_train,x_test[i,],y_train,"unacc") 
  class_post["acc","posterior"] <- posterior(x_train,x_test[i,],y_train,"acc") 
  class_post["good","posterior"] <- posterior(x_train,x_test[i,],y_train,"good") 
  class_post["vgood","posterior"] <- posterior(x_train,x_test[i,],y_train,"vgood") 
  class_post
  
  max_post <- which.max(class_post$posterior) # index of the max value of class_post
  no_class <- class_post[-max_post,] # array of the posterior probabilities of the non-maximum values
  class <- TRUE
  
  for(j in 1:length(no_class))
  {
    if(class_post[max_post,] <= no_class[j]){
      class <- FALSE}
  }
  
  if(class){
    
    if(rownames(class_post)[max_post] == y_test[i]){
      correct_class_post <- correct_class_post + 1
      
    }else{
      wrong_class_post <- wrong_class_post + 1
    }
    
  }else{
    lack_class_post <- lack_class_post + 1
  }
}

correct_class_post #Number of correct classifications: 0
wrong_class_post #Number of wrong classifications: 0
lack_class_post #Number of missing classifications: 144
