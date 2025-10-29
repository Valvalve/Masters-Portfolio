######### SECTION 3.1 #########
### Install and load the tidymodels package
if(!require("tidymodels")) install.packages("tidymodels")
library(tidymodels)  # for the parsnip package, along with the rest of tidymodels

#
#
#
######### SECTION 3.2#########
### Load the data
if(!require("mlbench")) install.packages("mlbench")
library(mlbench)

data("PimaIndiansDiabetes2", package = "mlbench")

# Remove NAs
PimaIndiansDiabetes2 <- na.omit(PimaIndiansDiabetes2)

# Inspect the data
summary(PimaIndiansDiabetes2)

### Data splitting - 80% training, 20% testing
library(rsample)

set.seed(123) # for reproducibility
pima_split <- PimaIndiansDiabetes2 |> 
  initial_split(prop = 0.8)
pima_train <- training(pima_split)
pima_test <- testing(pima_split)
dim(pima_train)
dim(pima_test)

#
#
#
######### SECTION 3.3#########
# specify tree
tree_spec <- decision_tree() |>
  set_engine("rpart")

# classification
class_tree_spec <- tree_spec |>
  set_mode("classification")

# fit decision tree
class_tree_fit <- fit(class_tree_spec, diabetes ~ ., data = pima_train)

# visualise full tree
if(!require("rpart.plot")) install.packages("rpart.plot")
library("rpart.plot")

class_tree_fit |>
  extract_fit_engine() |>
  rpart.plot()

# confusion matrix on training data to show training accuracy
augment(class_tree_fit, new_data = pima_train) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# confusion matrix on testing data to show testing accuracy
augment(class_tree_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)
#
#
#
if(!require("rpart.plot")) install.packages("rpart.plot")

library("rpart.plot")

# next tune cost complexity of the decision tree to find a more optimal complexity
class_tree_wf <- workflow() |>
  add_model(class_tree_spec |> set_args(cost_complexity = tune())) |>
  add_formula(diabetes ~ .)

set.seed(1234)
#use k-fold cross-validation (training data set will be split into k-folds)
pima_fold <- vfold_cv(pima_train)

# grid of values for cost complexity hyperparameter to optimise
param_grid <- grid_regular(cost_complexity(range = c(-3, -1)), levels = 10)

# tune cost complexity
tune_res <- tune_grid(
  class_tree_wf, 
  resamples = pima_fold, 
  grid = param_grid, 
  metrics = metric_set(accuracy)
)

# show which values of cost complexity give highest accuracy
autoplot(tune_res)

# select best value
best_complexity <- select_best(tune_res)

# next refit the decision tree with best complexity value
class_tree_final <- finalize_workflow(class_tree_wf, best_complexity) # update workflow

class_tree_final_fit <- fit(class_tree_final, data = pima_train) # refit tree
class_tree_final_fit

# visualise optimised tree
class_tree_final_fit |>
  extract_fit_engine() |>
  rpart.plot()

# confusion matrix showing testing accuracy
augment(class_tree_final_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# correct classification rate on testing data
augment(class_tree_final_fit, new_data = pima_test) |>
  accuracy(truth = diabetes, estimate = .pred_class) 
#
#
#
######### SECTION 3.4#########
# bagging tree
if(!require("randomForest")) install.packages("randomForest")
# a bagging model is the same as a random forest where mtry is equal to the number of predictors, .cols()
bagging_spec <- rand_forest(mtry = .cols()) |>
  set_engine("randomForest") |>
  set_mode("classification")

# fit bagging tree
bagging_fit <- fit(bagging_spec, diabetes ~ ., data = pima_train)

# confusion matrix to show predictive accuracy on testing data
augment(bagging_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# correct classification rate on testing data
augment(bagging_fit, new_data = pima_test) |>
  accuracy(truth = diabetes, estimate = .pred_class) 
#
#
#
######### SECTION 3.5#########
# random forest  
# mtry: when forming each split in a tree, the algorithm randomly selects mtry variables 
# from the set of predictors available. 
# Hence when forming each split a different random set of variables is selected 
# within which the best split point is chosen.
# experiment with different values of mtry, or optimise
rf_spec <- rand_forest(mtry = 4) |>
  set_engine("randomForest") |>
  set_mode("classification")

# fit random forest
rf_fit <- fit(rf_spec, diabetes ~ ., data = pima_train)

# confusion matrix (testing data)
augment(rf_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# correct classification rate (testing data)
augment(rf_fit, new_data = pima_test) |>
  accuracy(truth = diabetes, estimate = .pred_class) 
#

#
#
#
######### SECTION 3.6#########
# boosting
if(!require("xgboost")) install.packages("xgboost")

# set tree = 5000 to grow 5000 trees with a maximal depth of 4 by setting tree_depth = 4. 
# these values should be tuned for maximising predicting accuracy
boost_spec <- boost_tree(trees = 5000, tree_depth = 4) |>
  set_engine("xgboost") |>
  set_mode("classification")

# fit boosting tree
boost_fit <- fit(boost_spec, diabetes ~ ., data = pima_train)

# confusion matrix (testing data)
augment(rf_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# correct classification rate (testing data)
augment(rf_fit, new_data = pima_test) |>
  accuracy(truth = diabetes, estimate = .pred_class) 
#
#
#
#
######### SECTION 3.7#########
# BART
tidymodels_prefer() # uses the conflicted package to handle common conflicts with tidymodels and other packages; without this command dbarts classification returns an error

if(!require("dbarts")) install.packages("dbarts")

# specify bart classification tree
# no of trees set needs tuning for maximised predictive accuracy
bart_spec <- bart(trees=15) |> 
  set_engine("dbarts") |> 
  set_mode("classification")

# fit bart
bart_fit <- fit(bart_spec, diabetes ~ ., data = pima_train)

# confusion matrix (testing data)
augment(bart_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# correct classification rate (testing data)
augment(bart_fit, new_data = pima_test) |>
  accuracy(truth = diabetes, estimate = .pred_class) 
