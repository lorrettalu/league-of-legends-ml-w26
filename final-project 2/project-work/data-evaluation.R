# Final Project Week 9
# Evaluate and Interpret Models
# Visualize Results

library(tidyverse)
library(vip)

# set seed for reproducibility
set.seed(123)

# get full boosted trees metrics
bt_metrics_full <- bind_rows(
  accuracy(bt_preds_full, truth = win, estimate = .pred_class),
  roc_auc(bt_preds_full, truth = win, .pred_Loss),
  sensitivity(bt_preds_full, truth = win, estimate = .pred_class),
  specificity(bt_preds_full, truth = win, estimate = .pred_class),
  precision(bt_preds_full, truth = win, estimate = .pred_class),
  f_meas(bt_preds_full, truth = win, estimate = .pred_class)
) %>% 
  select(.metric, .estimate)
bt_metrics_full

# accuracy .96
# roc auc .989
# sensitivity .959
# specificity .961
# precision .961
# f_meas .96

# variable importance plot for boosted trees
bt_fit %>% 
  extract_fit_engine() %>% 
  vip(num_features = 10) +
  labs(title = "Variable Importance for Boosted Trees",
       x = "Importance",
       y = "Variable")
# teamGoldAt10, teamXpAt10, teamCsAt10, visionScore, goldDiff10

# visual confusion matrix for boosted trees
conf_mat(bt_preds_full, truth = win, estimate = .pred_class) %>% 
  autoplot(type = "heatmap") +
  labs(title = "Confusion Matrix for Boosted Trees")

# TO-DO: Explain what each metric means.
# Use everything here all a-okay

# Model Evaluation
# The best fitting model was Boosted Trees, which was tuned using 5-fold
# cross-validation. The final hyperparameters selected were 600 trees, a tree
# depth of 10, a minimum node size of 2, and a learning rate of 0.1.
# Accuracy: 96%
# ROC AUC: 0.989
# Sensitivity 95.9%
# Specificity 96.1%
# Precision 96.1%
# F1 Score 0.960
# The confusion matrix shows 492 correct Loss predictions and 494 correct Win
# predictions, with only 20 false negatives and 21 false positives. The
# near-perfect symmetry between false positives and false negatives indicates
# the model has no bias towards predicting one outcome over the other.

# Model Interpretation
# The variable importance plot reveals that the three team-level statistics
# (teamGoldAt10, teamXpAt10, and teamCsAt10), are the most important
# predictors. 
# Among individual-level predictors, visionScore, goldDiff10, xpDiff10, and
# csDiff10 contributed meaningfully. Once team-level and difference statistics
# are accounted for, it seems that role has no additional power in changing
# the course of the game. 

# Quality of its Predictions
# The Boosted Trees model achieved exceptional predictive performance with 96%
# accuracy and a ROC AUC of 0.989 on the test set. However, it is important
# to note that this performance may be partially inflated by the team-level
# predictors. Since all 5 players on the same team share identical values for
# teamGoldAt10, teamXpAt10, and teamCsAt10, these variables encode team
# identity within each match. This means the model may be partially exploiting
# the structure of the data rather than learning purely from individual
# early-game performance. 

# Limitations
# The primary limitation of this analysis is the potential for data leakage
# through the team-level aggregates. Because all 5 players on a team share the 
# same teamGoldAt10, teamXpAt10, and teamCsAt10 values, the model may be learning
# from teams instead of individual early-game signals. A more rigorous
# analysis would either remove team-level aggregates or aggregate data to the 
# match level rather than the player level. 
# A second limitation is that the data was collected exclusively from
# Challenger-ranked games, meaning the findings may not apply to lower-ranked
# games where gameplay patterns are less consistent and typical early-game
# advantages are less reliably converted into wins.
# Finally, kills, deaths, and assists were not collected in the beginning
# due to the complexity of event parsing. These are widely considered
# important early-game statistics and their inclusion may have improved
# model performance and interpretability.

# Metrics Table for Boosted Trees
bt_metrics_full %>% 
  mutate(
    .metric = case_when(
      .metric == "accuracy" ~ "Accuracy",
      .metric == "roc_auc" ~ "ROC AUC",
      .metric == "sensitivity" ~ "Sensitivity",
      .metric == "specificity" ~ "Specificity",
      .metric == "precision" ~ "Precision",
      .metric == "f_meas" ~ "F1 Score"
    ),
    .estimate = round(.estimate, 3)
  ) %>% 
  rename(Metric = .metric, Value = .estimate)

# Visualize Results
# Confusion Matrix Heatmap
# ROC Curve
# Variable Importance Plot
# Tuning Autoplot
# Model Comparison Line Plot

# LLM CITATION: Used CLAUDE for Predicted Probability Distribution Plot
# and Calibration Plot
# Predicted Probability Distribution
bt_preds_full %>% 
  ggplot(aes(x = .pred_Win, fill = win)) +
  geom_histogram(bins = 50, alpha = 0.7, position = "identity") +
  labs(title = "Predicted Probability Distribution for Boosted Trees",
       x = "Predicted Probability of Win",
       y = "Count",
       fill = "Actual Outcome")

# This shows where the model's predicted probabilities are concentrated
# for actual wins and losses. The pink (Loss) bars are heavily clustered
# near 0.0. This means when a player actually lost, the model assigned a very
# low probability of winning. 
# The teal (Win) bars are heavily clustered near 1.0. This means when a player
# actually won, the model assigned a very high probability of winning.
# The model is rarely indecisive, as you can see there is barely any overlap
# between the two colored bars in the middle. This means the model is very
# confident in its predictions, which aligns with its 100% accuracy. 
# However, this may be due to the data leakage with the team-level aggregates.

# Calibration Plot
bt_preds_full %>% 
  mutate(prob_bin = cut(.pred_Win, breaks = seq(0, 1, 0.1))) %>% 
  group_by(prob_bin) %>% 
  summarise(
    actual_win_rate = mean(win == "Win"),
    mean_predicted = mean(.pred_Win),
    n = n()
  ) %>% 
  ggplot(aes(x = mean_predicted, y = actual_win_rate)) +
  geom_point(aes(size = n)) +
  geom_abline(lty = 2) + 
  labs(title = "Calibration Plot for Boosted Trees",
       x = "Mean Predicted Probability",
       y = "Actual Win Rate",
       size = "Count")

# This checks whether the model's predicted probabilities are trustworthy. 
# A perfectly calibrated model would have all points sitting exactly on the
# dashed diagonal line, meaning "If I predict 70% chance of winning, then
# the team actually wins 70% of the time."
# The large dot at 0.0 shows that when the model predicts near 0% win probability,
# the actual win rate is also near 0%
# The large dot at 1.0 shows that when the model predicts near 100% win
# probability, the actual win rate is also near 100%
# The middle points somewhat scatter about the diagonal, but follow it reasonably
# well. A few points sit below the diagonal below at 50% predicted probability,
# which means the model is slightly overconfident in that range.
# This may mean that the data leakage concern is not a concern and that the model
# is learning genuine patterns. 

# Both plots together tell a consistent story. The Boosted Trees model is highly
# confident and well-calibrated, meaning its predictors are not only accurate
# but also trustworthy in terms of probability estimates. The clustering at 0
# and 1 in the probability distribution confirms the model is decisive, while
# the calibration plot shows those extreme predictions are largely justified 
# by the actual outcomes.

# Conclusion
