library(dplyr) #for data cleaning,transformation and manipulation
library(ggplot2) #for creating the calibration plots
library(readr) #for reading the csv file
library(Metrics) #to calculate the log loss()
##doing first for 4 Hours before
df4 <- read_csv("/Users/tan/Downloads/dune_downloads/expected vs actual 4 hrs before.csv") #loading the dataset
# The CSV contains two columns of importance:
#   - expected_percentage: market-predicted probability (0–100)
#   - percentage_resolved_yes: actual outcome percentage (0–100)

df4 <- df4 %>%
  mutate(prob = expected_percentage / 100,      # predicted probability
    outcome = percentage_resolved_yes / 100 # actual realized frequency
  ) # Converting percentages to probabilities (0–1) and adding respective columns
df4 <- df4 %>%
  mutate(
    bucket = cut(
      prob,
      breaks = seq(0, 1, 0.1),            # bucket boundaries
      include.lowest = TRUE               # include 0 in the first bucket
    )
  ) #Creating  buckets from 0 to 1 in 0.1 increments which help us to compare the actual vs predicted
#Building the calibration table
# For each bucket, we compute:
#   - mean predicted probability
#   - actual frequency (mean outcome)
#   - count of observations

calibration_table <- df4 %>%
  group_by(bucket) %>%
  summarise(
    mean_predicted = mean(prob),
    actual_frequency = mean(outcome),
    count = n())
print(calibration_table)

# Plotting the calibration curve
# Points show how actual outcomes compare to predictions.
# The dashed line represents perfect calibration (y = x).
ggplot(calibration_table,
       aes(x = mean_predicted, y = actual_frequency, size = count)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(title = "Calibration Plot",
       x = "Predicted Probability",
       y = "Actual Frequency") +
  theme_minimal()
#now if:
#point above the dashed line->market is underconfident
#point below the dashed line->market is overconfident
#point on the dashed line->Perfect prediction

# Computing KL Divergence
# KL measures information loss between predicted and actual distributions.
# Lower KL → better alignment and vice versa
kl_div <- sum(
  calibration_table$actual_frequency *
    log(calibration_table$actual_frequency / calibration_table$mean_predicted),
  na.rm = TRUE
)
cat("KL Divergence:", kl_div, "\n") #printing the kl divergence value

# Computing the Log Loss
# Log loss measures prediction accuracy for probabilistic forecasts.
# Lower log loss → model predicts probabilities closer to reality.
logloss_value <- logLoss(df4$outcome, df4$prob)
cat("Log Loss:", logloss_value, "\n") #printing the log loss value


##DOING THE SAME WITH 12 Hours before

library(dplyr) #for data cleaning,transformation and manipulation
library(ggplot2) #for creating the calibration plots
library(readr) #for reading the csv file
library(Metrics) #to calculate the log loss()
df12 <- read_csv("/Users/tan/Downloads/dune_downloads/expected vs actual 12 hrs before.csv") #loading the dataset
# The CSV contains two columns of importance:
#   - expected_percentage: market-predicted probability (0–100)
#   - percentage_resolved_yes: actual outcome percentage (0–100)
df12 <- df12 %>%
  mutate(prob = expected_percentage / 100,      # predicted probability
         outcome = percentage_resolved_yes / 100 # actual realized frequency
  ) # Converting percentages to probabilities (0–1) and adding respective columns
df12 <- df12 %>%
  mutate(
    bucket = cut(
      prob,
      breaks = seq(0, 1, 0.1),            # bucket boundaries
      include.lowest = TRUE               # include 0 in the first bucket
    )
  ) #Creating  buckets from 0 to 1 in 0.1 increments which help us to compare the actual vs predicted
#Building the calibration table
# For each bucket, we compute:
#   - mean predicted probability
#   - actual frequency (mean outcome)
#   - count of observations

calibration_table <- df12 %>%
  group_by(bucket) %>%
  summarise(
    mean_predicted = mean(prob),
    actual_frequency = mean(outcome),
    count = n())
print(calibration_table)

# Plotting the calibration curve
# Points show how actual outcomes compare to predictions.
# The dashed line represents perfect calibration (y = x).
ggplot(calibration_table,
       aes(x = mean_predicted, y = actual_frequency, size = count)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(title = "Calibration Plot",
       x = "Predicted Probability",
       y = "Actual Frequency") +
  theme_minimal()
#now if:
#point above the dashed line->market is underconfident
#point below the dashed line->market is overconfident
#point on the dashed line->Perfect prediction

# Computing KL Divergence
# KL measures information loss between predicted and actual distributions.
# Lower KL → better alignment and vice versa
kl_div <- sum(
  calibration_table$actual_frequency *
    log(calibration_table$actual_frequency / calibration_table$mean_predicted),
  na.rm = TRUE
)
cat("KL Divergence:", kl_div, "\n") #printing the kl divergence value

# Computing the Log Loss
# Log loss measures prediction accuracy for probabilistic forecasts.
# Lower log loss → model predicts probabilities closer to reality.
logloss_value <- logLoss(df12$outcome, df12$prob)
cat("Log Loss:", logloss_value, "\n") #printing the log loss value

