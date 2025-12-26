library(tidyverse)

# H() denotes entropy
# we need to first calculate H(outcome) and H(outcome|price)
# H(X) = - sigma[p(x)log_2(p(x))]
# we need to create PMFs for both distributions first to get p(outcome)
# we start of by finding p(outcome) for each of the 20 price buckets
# and then we sum over the price buckets to find p(outcome)
# we repeat the same to find p(outcome|price)
# then we can find H(outcome) and H(outcome|price)

calculate_I <- function(data){
  # normalizing the probabilities to [0,1] first
  data$percentage_resolved_yes <- c(data$percentage_resolved_yes/100)
  data$expected_percentage <- c(data$expected_percentage/100)
  
  # finding the percent of total markets under each price bucket
  num_total_market <- sum(data$total_markets)
  data$bucket_frequency <- c(data$total_markets/num_total_market)
  
  # now we have p(yes) for each bucket and the frequency of each bucket
  # so we can take a weighted average to get the marginal distribution p(yes)
  p_yes <- sum(data$percentage_resolved_yes * data$bucket_frequency)
  p_no <- 1-p_yes
  
  # now we have enough data to calculate entropy
  # H(outcome) = -[p(yes)log_2(p(yes)) + p(no)log_2(p(no))]
  H_outcome <- round(-(p_yes * log2(p_yes) + p_no * log2(p_no)),3)
  
  # H(outcome|price) = same above but conditional on price everywhere
  # percentage_resolved_yes gives us p(yes|price) since it is segmented by price bucket
  percentage_resolved_no <- 1-data$percentage_resolved_yes
  H_outcome_for_a_price <- -(data$percentage_resolved_yes * log2(data$percentage_resolved_yes) + percentage_resolved_no*log2(percentage_resolved_no))
  # sum over each price, weighted by bucket frequency
  H_outcome_price <- round(sum(data$bucket_frequency * H_outcome_for_a_price), 3)
  
  
  #cat("H(outcome):", H_outcome, "\n")
  #cat("H(outcome|price):", H_outcome_price, "\n")
  # H(outcome) = 0.895 bits, H(outcome|price) = 0.432 bits
  # we know the information contributed by price is how much uncertainty the price has reduced
  # i.e. I(price; outcome) = H(outcome) - H(outcome|price)
  
  I_price_outcome <- H_outcome - H_outcome_price
  #cat("I(price; outcome):", I_price_outcome, "\n")
  # we see I(price; outcome) = 0.463 bits. let's calculate how much uncertainty fell due to price in % terms
  
  pct_entropy_reduced <- round(100 * I_price_outcome/H_outcome, 3)
  #cat("% entropy reduction due to prices:", pct_entropy_reduced)
  # we see that information on price has reduced uncertainty about outcomes by 51.732%
  # therefore, knowing the price tells us a lot of information about the outcome
  
  return(list(H_o = H_outcome, H_o_p = H_outcome_price, I_p_o = I_price_outcome))
} 

# i dont have standard deviation values to come up with the traditional CI
# so we will resample from our dataset 1000 times and come up with a bootstrap CI for both timeframes
set.seed(394058)
bootstrap_CI <- function(data, n_iter=10000, alpha = 0.95){
  n_buckets <- nrow(data) # since we'll be resampling from the set of buckets
  I_bootstrap <- numeric(n_iter) # array to store I for each iter
  
  for (i in 1:n_iter) {
    resampled_buckets <- sample(
      1:n_buckets, # what are we sampling over
      size = n_buckets, # size of each sample
      replace = TRUE,
      prob = data$total_markets/sum(data$total_markets) # prob distr for all buckets
    )
    
    resampled_data <- data[resampled_buckets, ] # use the new buckets as rows, keep columns same
    I_bootstrap[i] <- calculate_I(resampled_data)$I_p_o # update the array for this iter
  }
  
  # sort I in ascending order so we can directly index it
  I_bootstrap <- sort(I_bootstrap)
  
  # find upper and lower bound using alpha
  lower = round(I_bootstrap[(1-alpha)/2 * n_iter],3)
  upper = round(I_bootstrap[(1+alpha)/2 * n_iter],3)
  mean = round(mean(I_bootstrap), 3)
  std_dev = round(sd(I_bootstrap), 3)
  p_val = round(mean(I_bootstrap <= 0), 3) # fraction of values less than zero, safer to use this than to try and index the last <= 0 value 
  cat("Mean I:", mean, "\n")
  cat("Lower bound:", lower, "\n")
  cat("Upper bound::", upper, "\n")
  cat("Width:", upper-lower, "\n")
  cat("Standard deviation (bootstrapped):", std_dev, "\n")
  cat("p-value (I(Price; Outcome) > 0):", p_val, "\n")
  
  # visualize the data
  data <- data.frame(I_bootstrap = I_bootstrap) # creates a df with a column, its values are the I_bootstrap array
  plot <- ggplot(data, aes(x=I_bootstrap)) + # put I values on the x axis
    geom_histogram(binwidth = 0.001, fill = "purple") +
    geom_vline(xintercept = lower, color = "black", linetype = "dashed") + # marker for lower bound of the CI
    geom_vline(xintercept = upper, color = "black", linetype = "dashed") + # upper bound marker
    geom_vline(xintercept = mean, color = "red", linetype = "dashed") + # mark the mean
    ggtitle("Bootstrap distribution of I(Price; Outcome)") 

  print(plot) # view it 
  return(I_bootstrap) # if we ever need this as an input into something else
}


# find the CI for the difference between I(4 hours) and I(12 hours)
bootstrap_CI_diff <- function(data4hr, data12hr, n_iter=10000, alpha = 0.95){
  n_buckets <- nrow(data4hr) # nbuckets is the same for both datasets
  I_diff <- numeric(n_iter) # array to store I for each iter
  
  for (i in 1:n_iter) {
    resampled_4hr <- sample(
      1:n_buckets, # what are we sampling over
      size = n_buckets, # size of each sample
      replace = TRUE,
      prob = data4hr$total_markets/sum(data4hr$total_markets) # prob distr for all buckets
    )
    
    resampled_12hr <- sample(
      1:n_buckets, # what are we sampling over
      size = n_buckets, # size of each sample
      replace = TRUE,
      prob = data12hr$total_markets/sum(data12hr$total_markets) # prob distr for all buckets
    )
    
    resampled_data_4hr <- data4hr[resampled_4hr, ] # use the new buckets as rows, keep columns same
    resampled_data_12hr <- data12hr[resampled_12hr, ]
    I_diff[i] <- calculate_I(resampled_data_4hr)$I_p_o - calculate_I(resampled_data_12hr)$I_p_o # update the array for this iter
  }
  
  # sort I in ascending order so we can directly index it
  I_diff <- sort(I_diff)
  
  # find upper and lower bound using alpha
  lower = round(I_diff[(1-alpha)/2 * n_iter],3)
  upper = round(I_diff[(1+alpha)/2 * n_iter],3)
  std_dev = round(sd(I_diff), 3)
  mean_diff = round(mean(I_diff), 3)
  p_val = round(mean(I_diff <= 0), 3)
  
  cat("Mean difference:", mean_diff, "\n")
  cat("Lower bound:", lower, "\n")
  cat("Upper bound:", upper, "\n")
  cat("Width:", upper-lower, "\n")
  cat("Standard deviation (bootstrapped):", std_dev, "\n")
  cat("p-value (I_diff > 0):", p_val, "\n")
  
  # visualize the data
  data <- data.frame(I_diff = I_diff)
  plot <- ggplot(data, aes(x=I_diff)) +
    geom_histogram(binwidth = 0.001, fill = "purple") +
    geom_vline(xintercept = lower, color = "black", linetype = "dashed") + # marker for lower bound of the CI
    geom_vline(xintercept = upper, color = "black", linetype = "dashed") + # upper bound marker
    geom_vline(xintercept = mean_diff, color = "red", linetype = "dashed") + # mark the mean
    geom_vline(xintercept = 0, color = "brown", linetype = "dashed") + # so we can see that the lower bound is beyond 0, not statistically significant
    ggtitle("Bootstrap distribution of difference between I(4hr) and I(12hr)")
  
  print(plot)
  return(I_diff)
}

ex_vs_actual <- read.csv("expected vs actual 4 hrs before.csv")
ex_vs_actual_12hr <- read.csv("expected vs actual 12 hrs before.csv")

I_4hr <- calculate_I(ex_vs_actual)
I_12hr <- calculate_I(ex_vs_actual_12hr)
bootstrap_CI(ex_vs_actual)
bootstrap_CI(ex_vs_actual_12hr)
I_diff <- bootstrap_CI_diff(ex_vs_actual, ex_vs_actual_12hr)

# create a df with all 3 datapoints for both timeframes
data <- data.frame(
  time = c("4 hours", "12 hours"), # split the timeframes
  H_o = c(I_4hr$H_o, I_12hr$H_o), # H(outcome)
  H_o_p = c(I_4hr$H_o_p, I_12hr$H_o_p), # H(outcome|price)
  I_p_o = c(I_4hr$I_p_o, I_12hr$I_p_o) # I(price; outcome)
) 

# visualize all three datapoints and group by timeframe using facet wrap
ggplot() +
  geom_bar(data = data, aes(x = "H(outcome)", y = H_o, fill = "H(outcome)"),
           stat = "identity") +
  geom_bar(data = data, aes(x = "H(outcome|price)", y = H_o_p, fill = "H(outcome|price)"),
           stat = "identity") +
  geom_bar(data = data, aes(x = "I(price; outcome)", y = I_p_o, fill = "I(price; outcome)"),
           stat = "identity") +
  facet_wrap(~ time) + # group into 12hr and 4hr
  ggtitle("Entropy and information by timeframe") +
  ylab("Bits")

# the theoretical maximum informativeness price could give us is H(outcome), which is 0.895,
# which happens when H(outcome|price) = 0, so knowing prices eliminate all uncertainty about outcome
# so prices are 52% as informative as its theoretical max
# due to high volatility in prediction markets, prices are far from perfect predictors of outcome
# yet, prices are clearly adding a good amount of information to the market, though there are
# other parameters in the function of output

# we see that I(price; outcome) = 0.463 4 hours before resolution and I(price; outcome) = 0.307 12 hours before
# and % fall is 51.74 4 hrs before and only 34.73% 12 hours before resolution
# therefore the informativeness of price rises as time to resolution falls
# most importantly, H(outcome) is almost identical for 4hr and 12hr
# but H(outcome|price) falls drastically from 12hr to 4hr
# this tells us price clearly reduces uncertainty (adds information), and the impact gets stronger
# when time to resolution falls, i.e. when information gets added

# i hypothesize this is due to the market gaining information over time, making prices more effective
# however, prediction markets are only profitable due to the extreme volatility/uncertain nature of their events
# which inherently have very low information available, making prices less effective than a stock market
# wherein most information is freely available through news/company reports
# therefore, prices do not add as much information in prediction markets as they do in stock markets
# simply because less information is available to begin with