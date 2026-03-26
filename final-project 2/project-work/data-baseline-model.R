# Final Project Week 6
# Baseline Classification Model

library(dplyr)
library(tidyverse)
library(tidymodels)

# set seed for reproducibility
set.seed(123)

# factor df_features$win and df_features$role
df_model <- df_features %>% 
  mutate(
    win = factor(win, levels = c(0, 1), labels = c("Loss", "Win")),
    role = factor(role)
  )

# 80/20 split, stratified on win
df_split <- initial_split(df_model, prop = 0.80, strata = win)
df_train <- training(df_split)
df_test <- testing(df_split)

# verify train and test
nrow(df_train)
nrow(df_test)
nrow(df_features)

# recipe
# from EDA: probably remove levelDiff10
log_recipe <- recipe(win ~ goldDiff10 + csDiff10 + xpDiff10 + teamGoldAt10 +
                       teamCsAt10 + teamXpAt10 + role + firstBlood + visionScore, 
                     data = df_train) %>% 
  step_dummy(role) %>% 
  step_normalize(all_numeric_predictors())

# model specification
log_spec <- logistic_reg() %>% 
  set_engine("glm") %>% 
  set_mode("classification")

# workflow
log_workflow <- workflow() %>% 
  add_recipe(log_recipe) %>% 
  add_model(log_spec)

# fit model
log_fit <- log_workflow %>% 
  fit(data = df_train)

# TO-DO: fit resample folds
# don't predict testing set until you choose best overall models

# 5-fold cross-validation stratified on win
cv_folds <- vfold_cv(df_train, v = 5, strata = win)

# fit resamples on cross-validation folds
log_rs <- log_workflow %>% 
  fit_resamples(
    resamples = cv_folds,
    metrics = metric_set(accuracy, roc_auc, sensitivity, specificity),
    control = control_resamples(save_pred = TRUE)
  )

# view metrics (roc auc 0.719 accuracy 0.66)
collect_metrics(log_rs)

# DON'T DO THIS PART ----------------------------------------------------------

# evaluate on test set
log_preds <- log_fit %>% 
  predict(df_test) %>% 
  bind_cols(df_test %>% select(win))

# confusion matrix on log_preds
conf_mat(log_preds, truth = win, estimate = .pred_class)

# accuracy on log_preds
accuracy(log_preds, truth = win, estimate = .pred_class)

# Looks like the model was able to predict 350 losses and 327 wins accurately,
# but had 187 false negatives and 163 false positives. With the accuracy(),
# it shows that the model only achieved 65.9% accuracy. 