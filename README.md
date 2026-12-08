# Bayes classifier and decision tree
This project is part of the final exam of the course of Intelligent Systems that I attended during my MSc in Mathematics at the University of Insubria, Italy.

The objective of the project was to train, test and compare two classification models.

- I considered a dataset containing descriptive characteristic, such as "buying price", "number of doors" and "safety", of 1728 cars and an evaluation of them. 
- After dividing the dataset in a train-set and a test-set, I built a Naive Bayes classifier from scratch and a decision tree using the ID3 algorithm that predict the evaluations of the cars according to their characteristics. For the tree I selected a complexity parameter and a threshold so to overcome both underfitting and overfitting.
- Then, to evaluate the models I applied a 12-fold cross validation measuring their performance with respect to Precision, Recall and Cohen's kappa coefficient. 

According to the selected performance metrics the decision tree performs much better than the Naive Bayes classifier

<p align="center">
  <img src="https://github.com/user-attachments/assets/dccddef9-d334-4f11-98e4-69b900ec3fb2" alt="Decision tree classification diagram" width="520" height="453" />
  <br />
  <em>Decision tree model visualization</em>
</p>
