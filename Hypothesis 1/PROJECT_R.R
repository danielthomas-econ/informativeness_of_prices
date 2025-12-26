library(readr)
library(dplyr)
library(ggplot2)

# four trend files
trend_1 <- read_csv("brier scores last 2 weeks 1 day.csv")
trend_2 <- read_csv("brier scores last 2 weeks 12hr.csv")
trend_3 <- read_csv("brier score trend half month buckets 1 day.csv")
trend_4 <- read_csv("brier score trend half month buckets 12hr.csv")

# Combine into one big dataset
trend_all <- bind_rows(trend_1, trend_2, trend_3, trend_4)

# Create a simple time index for regression
trend_all$time_index <- seq_len(nrow(trend_all))

# Extract the Brier column
trend_all <- trend_all %>%
  mutate(
    brier = ifelse(!is.na(half_month_brier),
                   half_month_brier,
                   cumulative_brier)
  )

model <- lm(brier ~ time_index, data = trend_all)
summary(model)

# plotting the regression
ggplot(trend_all, aes(x = time_index, y = brier)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 1.2) +
  labs(
    title = "Brier Score Over Time",
    x = "Time Index",
    y = "Brier Score")

# we see that the estimated regression coefficient on the time index is –0.000482,
# indicating that Brier scores consistently decline as time progresses.
# this negative slope provides direct evidence that the market becomes more accurate
# as the resolution date approaches.
# the effect is strongly significant (t = –9.18, p < 0.000000000000001)
# which tells us that our result isn't random
