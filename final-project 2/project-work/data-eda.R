# Final Project Week 5
# Exploratory Data Analysis

library(dplyr)
library(tidyverse)
library(readr)
library(patchwork)
library(corrplot)

# exploratory data analysis ---------------------------------------------------

# 1 ---------------------------------------------------------------------------
# distribution of wins and losses
df_features %>%
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  count(win) %>% 
  mutate(pct = n / sum(n) * 100)

# distribution of wins and losses bar chart
winsAndLoss_bar <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = win, fill = win)) +
  geom_bar() +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5) +
  labs(title = "Distribution of Wins and Losses",
       x = "Outcome",
       y = "Count")
winsAndLoss_bar

# The distribution of wins and losses is fairly 50/50. This means that there is
# no class imbalance or bias towards one class. This means that there is no
# need to undersample or oversample.

# 2 ---------------------------------------------------------------------------
# distribution of early game gold density chart
goldAt10_density <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = goldAt10, fill = win)) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribution of Gold at 10 Minutes by Outcome",
       x = "Gold at 10 Minutes",
       y = "Density",
       fill = "Outcome")
goldAt10_density

# The peak of each curve shows that winners and losers tend to have around
# 3,500 to 4,000 gold. With winners being slightly ahead in gold, it shows that
# winners tend to have more gold while losers tend to have less gold.
# There is a lot of overlap, which may suggest that gold alone is not the
# perfect predictor.

# 3 ---------------------------------------------------------------------------
# distribution of gold difference between players density chart
goldDiff10_density <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = goldDiff10, fill = win)) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribution of Gold Difference at 10 Minutes by Outcome",
       x = "Gold Difference at 10 Minutes",
       y = "Density",
       fill = "Outcome")
goldDiff10_density

# This chart confirms that relative gold advantage is a stronger predictor of
# winning. A player that is ahead of their opponent in gold has a much stronger
# advantage. However, there is still a lot of overlap which says gold 
# difference alone is not a perfect predictor for wins.

# 4 ---------------------------------------------------------------------------
# distribution of early game cs density chart
csAt10_density <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = csAt10, fill = win)) +
  geom_density(alpha = 0.5) +
  labs(title = "CS at 10", x = "CS", y = "Density", fill = "Outcome")
csAt10_density 

# A bimodal distribution is shown. It is also interesting to see how the first
# hump shows the winners being behind the losers in the amount of CS by a little
# bit. The second hump seems more expected, with the winners having a lot more
# CS than the losers.
# This may come from Junglers and Supports being behind in CS compared to the
# other roles. 

# 5 ---------------------------------------------------------------------------
# bivariate
# boxplot of role, csAt10, and outcome
roleCsAt10_boxplot <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = role, y = csAt10, fill = win)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "CS at 10 Minutes by Role and Outcome",
       x = "Role",
       y = "CS at 10 Minutes",
       fill = "Outcome")
roleCsAt10_boxplot

# This confirms the 4th paragraph. Role is an important predictor in the
# analysis because CS depends on the role, which affects the amount of gold
# gained, ultimately affecting the outcome. 
# We can see that the Junglers have lower CS compared to Bottom, Top, and Middle.
# As for Support (also known as Utility), their CS is drastically lower compared
# to the other roles. Shockingly, the winning teams have Supports with lower CS
# compared to the losers. This shows that their CS has little to no impact on
# the game.
# As for Bottom, Middle, and Top, the winners significantly have more CS. 

# 6 ---------------------------------------------------------------------------
# density chart of csDiff10
csDiff10_density <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = csDiff10, fill = win)) +
  geom_density(alpha = 0.5) +
  labs(title = "CS Difference at 10 Minutes",
       x = "CS Difference",
       y = "Density",
       fill = "Outcome")
csDiff10_density

# This shows that winners tend to have a CS advantage over their role
# opponent. This separation looks similar to the gold advantage density
# chart, showing that CS is a meaningful predictor.
# By looking at CS difference, we remove the effect of the role predictor.

# 7 ---------------------------------------------------------------------------
# density chart of xpAt10
xpAt10_density <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = xpAt10, fill = win)) +
  geom_density(alpha = 0.5) +
  labs(title = "XP at 10 Minutes",
       x = "XP",
       y = "Density",
       fill = "Outcome")
xpAt10_density

# This is an interesting distribution. Again, this most likely comes from the
# role predictor. Different roles gain different amounts of XP at different times
# within the game. 
# The curves overlap less than the other predictors, which might show that XP
# is a stronger predictor of winning. 
# This is important because level advantage is a very important factor when
# playing the game. Levels also come from having more CS, XP, and gold. 

# 8 ---------------------------------------------------------------------------
# density chart of xpDiff10
xpDiff10_density <- df_features %>% 
  mutate(win = factor(win, labels = c("Loss", "Win"))) %>% 
  ggplot(aes(x = xpDiff10, fill = win)) +
  geom_density(alpha = 0.5) +
  labs(title = "XP Difference at 10 Minutes",
       x = "XP Difference",
       y = "Density",
       fill = "Outcome")
xpDiff10_density

# The plot is much more clear this time. Winners tend to have a positive XP
# difference than their role opponent. It seems that XP advantage is a strong
# predictor.

# 9 ---------------------------------------------------------------------------
# correlation matrix of numeric variables
# select variables
# win, goldAt10, csAt10, xpAt10, levelAt10, goldDiff10, csDiff10, xpDiff10,
# levelDiff10, teamGoldAt10, teamCsAt10, teamXpAt10
correlation_matrix <- df_features %>% 
  select(win, goldAt10, csAt10, xpAt10, levelAt10, goldDiff10, csDiff10, xpDiff10,
         levelDiff10, teamGoldAt10, teamCsAt10, teamXpAt10) %>% 
  cor() 

# table for clearer correlation analysis
correlation_matrix_table <- correlation_matrix %>% 
  as.data.frame() %>% 
  select(win) %>% 
  arrange(desc(abs(win)))
correlation_matrix_table

# make correlation plot
corrplot(correlation_matrix,
         method = "color",
         type = "upper",
         tl.col = "black",
         tl.srt = 45,
         title = "Correlation Matrix",
         mar = c(0, 0, 1, 0),
         diag = FALSE,
         addCoef.col = "white",
         number.cex = 0.5)

# The strongest predictors from this correlation analysis is teamGoldAt10,
# goldDiff10, xpDiff10, teamXpAt10, and teamCsAt10.
# All of the team-level variables are in the top half, which shows that the
# team's early-game performance as a whole may be more predictive of
# winning than individual statistics.
# As for teamGoldAt10, the strongest predictor, it shows that the team's total
# gold at 10 minutes is more predictive of winning.
# For goldDiff10, this is the strongest individual statistic. It shows that
# being ahead of your role opponent is strongly associated with winning.
# The same can be applied for xpDiff10, where being ahead of your role
# opponent in XP is very important for winning the game.
# xpAt10 and levelAt10 very highly correlated -> probably get rid of one of them
# (probably levelAt10)
# xpAt10 is more numerical, so probably keep
# says the same thing -> might throw off prediction
# level depends on XP
# probably remove levelDiff10

# TO-DO: Always include numeric outputs (write the numbers of what they are)
# and say what they mean
# Talk about it in the context of winning or losing

# patchwork of all charts -----------------------------------------------------
all_charts <- (winsAndLoss_bar | goldAt10_density | goldDiff10_density) /
  (csAt10_density | roleCsAt10_boxplot | csDiff10_density) /
  (xpAt10_density | xpDiff10_density)
all_charts

# TO-DO from TA: F-test
# Give it your predictive parameters and see which ones are significant predictors
# Function in R to do that
# CLAUDE says to do anova with test = "Chisq" for logistic regression??