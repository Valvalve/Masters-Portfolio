## Exercise sheet 5
## pimaindiansdiabetes2
## 

library(tidyverse)
library(tidymodels)
library(rpart)
library(rpart.plot)

data(PimaIndiansDiabetes2, package = "mlbench")

PimaIndiansDiabetes2 |> 
 glimpse()

pima <- PimaIndiansDiabetes2 |>
 drop_na() |>
 as_tibble()

pima |> 
 glimpse()

# train-test split

pima_split <- pima |>
 initial_split(prop = 0.8, strata = diabetes)
pima_train <- training(pima_split)
pima_test <- testing(pima_split)

dim(pima_train)
dim(pima_test)

summary(pima_train$diabetes)
summary(pima_test$diabetes)

# classification tree

class_tree <- decision_tree() |>
 set_engine("rpart") |>
 set_mode("classification")

pima_wflow <- workflow() |>
 add_model(class_tree) |>
 add_formula(diabetes ~ .)

pima_fit <- pima_wflow |>
 fit(pima_train)

pima_fit |>
 extract_fit_engine() |>
 rpart.plot()

# test predictions

pima_test_pred <- pima_fit |>
 augment(pima_test)

pima_cm <- pima_test_pred |>
 conf_mat(diabetes, .pred_class)

pima_cm |>
 summary()

pima_test_pred |>
 recall(diabetes, .pred_class, event_level = "second")


pima_tune_wflow <- pima_wflow |>
 update_model(
  class_tree |> set_args(cost_complexity = tune())
 )

pima_folds <- vfold_cv(pima_train, v = 10, repeats = 5)

pima_cv_fit <- tune_grid(
 pima_tune_wflow,
 resamples = pima_folds
)

pima_cv_fit |> 
 show_best()

pima_cv_fit |> 
 autoplot()
