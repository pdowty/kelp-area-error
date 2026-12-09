###############################################################################
# Demo 9 - visualize the effect of shared error term dependence on kelp area
#          on the error distributions.
#
# this is an effort to pinpoint the origin of misconception that this
# dependence would lead to correlation between error terms in the sense of
# the correlation term in the variance of a sum of random variables.
#
# December 2026
#
###############################################################################

library(truncnorm)
library(ggplot2)
library(dplyr)
library(tidyr)


# set domain of kelp area (A) values to analyze
Avals <- c(10,9,8,7,6,5,4,3,2,1)

k <- 0.1  # error distr. s.d. as proportion of true kelp area
N <- 10000  #  number of simulations to run

# initialize results data frames
scenario_summ_results <- data.frame(
  A = numeric(),
  rho_e1_e2 = numeric(),
  rho_e1_e3 = numeric(),
  rho_e1_e4 = numeric(),
  rho_e2_e3 = numeric(),
  rho_e2_e4 = numeric(),
  rho_e3_e4 = numeric(),
  mean_e1 = numeric(),
  mean_e2 = numeric(),
  mean_e3 = numeric(),
  mean_e4 = numeric(),
  corr_A1_A2 = numeric(),
  var_deltaA = numeric(),
  var_A1hat = numeric(),
  var_A2hat = numeric()
)
sim_data <- data.frame(
  e1 = numeric(),
  e2 = numeric(),
  e3 = numeric(),
  e4 = numeric(),
  A = numeric()
)

# create correlation matrix for the 4 error sources
rho <- 0.5    # uniform target correlation across the six error pairs
cor_matrix <- matrix(rho, nrow=4, ncol=4)
diag(cor_matrix) <- 1

for (iA in Avals) {
  
  # use cor_matrix to generate standard normal random variates for the four
  # error sources 
  z1_sim_data <- MASS::mvrnorm(n=N, mu=rep(0,4), Sigma=cor_matrix)
 
  # convert normal distributed data to uniform using CDF transform 
  u1_sim_data <- pnorm(z1_sim_data)
  
  # now convert uniform data to final distributions: centered Gaussian for
  # classification error; truncated Gaussian for phenological, tidal, optical.
  err_matrix <- cbind(
    qnorm(u1_sim_data[,1], mean=0, sd=1),
    qtruncnorm(u1_sim_data[,2], a = -Inf, b = 0, mean=0, sd = 1),
    qtruncnorm(u1_sim_data[,3], a = -Inf, b = 0, mean=0, sd = 1),
    qtruncnorm(u1_sim_data[,4], a = -Inf, b = 0, mean=0, sd = 1)
  )
  err_df <- as.data.frame(err_matrix)
  names(err_df) <- c("zX1","trunczX2","trunczX3","trunczX4")
  
  # all 4 error terms share same stdev
  error_stdev <- k*iA
  
  # scale error z values to actual error values
  err_df <- err_df %>%
    mutate(e1 = zX1 * error_stdev,
           e2 = trunczX2 * error_stdev,
           e3 = trunczX3 * error_stdev,
           e4 = trunczX4 * error_stdev)
  
   
  # make error matrix long for graphing errors for this Area value
  err_df_long <- err_df %>%
    select(e1,e2,e3,e4) %>%
    pivot_longer(cols=starts_with("e"), names_to="error_term", values_to="ha_value")
  
  phist <- ggplot(data = err_df_long,
                  mapping = aes(y=ha_value)) +
     geom_histogram(bins=60, fill="coral", color="white") +
     facet_grid(cols = vars(error_term)) +
     theme_bw()
 
  # add simulations for this pass through A loop to collected simulations
  sim_recs <- err_df %>% mutate(A = rep(iA, times=N))
  sim_data <- sim_data %>% sim_recs
    
  # make summary record for scenario summary df
  scenario_summ_rec <- data.frame(
    A = iA,
    rho_e1_e2 = cor(sim_recs$e1, sim_recs$e2) 
    rho_e1_e3 = cor(sim_recs$e1, sim_recs$e3) 
    rho_e1_e4 = cor() 
  rho_e2_e3 = numeric(),
  rho_e2_e4 = numeric(),
  rho_e3_e4 = numeric(),
  mean_e1 = numeric(),
  mean_e2 = numeric(),
  mean_e3 = numeric(),
  mean_e4 = numeric(),
  corr_A1_A2 = numeric(),
  var_deltaA = numeric(),
  var_A1hat = numeric(),
  var_A2hat = numeric()
    
  )
  
}   # close for loop through A values









