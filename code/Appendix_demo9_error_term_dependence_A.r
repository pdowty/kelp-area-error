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
library(rstatix)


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
  mean_e4 = numeric()
)
sim_data <- data.frame(
  e1 = numeric(),
  e2 = numeric(),
  e3 = numeric(),
  e4 = numeric(),
  A = numeric()
)


for (iA in Avals) {
  
  # use cor_matrix to generate standard normal random variates for the four
  # error sources (no correlations between error pairs)
  z1_sim_data <- matrix(rnorm(N*4), nrow=N, ncol=4) 
 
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
 
  # if fist pass through loop (A=10ha), make a histogram
  if (iA==10) {
  phist <- ggplot(data = err_df_long,
                  mapping = aes(y=ha_value)) +
     geom_histogram(aes(x=after_stat(density)), bins=60, fill="coral", color="white") +
     facet_grid(cols = vars(error_term)) +
     theme_bw() +
     theme(
      axis.title.x = element_text(margin=margin(t=10)),
      axis.title.y = element_text(margin=margin(r=10))
     ) +
     scale_y_continuous(name="Error Value (ha)")
  }
 
  # add simulations for this pass through A loop to collected simulations
  sim_recs <- err_df %>% mutate(A = rep(iA, times=N))
  sim_data <- rbind(sim_data, sim_recs)
    
  # make summary record for scenario summary df
  scenario_summ_rec <- data.frame(
    A = iA,
    rho_e1_e2 = cor(sim_recs$e1, sim_recs$e2), 
    rho_e1_e3 = cor(sim_recs$e1, sim_recs$e3), 
    rho_e1_e4 = cor(sim_recs$e1, sim_recs$e4), 
    rho_e2_e3 = cor(sim_recs$e2, sim_recs$e3), 
    rho_e2_e4 = cor(sim_recs$e2, sim_recs$e4), 
    rho_e3_e4 = cor(sim_recs$e3, sim_recs$e4), 
    mean_e1 = mean(sim_recs$e1),
    mean_e2 = mean(sim_recs$e2), 
    mean_e3 = mean(sim_recs$e3), 
    mean_e4 = mean(sim_recs$e4) 
  )
  scenario_summ_results <- rbind(scenario_summ_results, scenario_summ_rec)  
  
}   # close for loop through A values

# pivot means to long form for graphing
scenario_means_long <- scenario_summ_results %>%
  select(A, mean_e1, mean_e2, mean_e3, mean_e4) %>%
  pivot_longer(cols=starts_with("mean"), names_to="error_term",
               values_to="error_value")

pmeans <- ggplot(data = scenario_means_long,
                 mapping = aes(x=A, y=error_value, color=error_term)) +
  geom_line() +
  geom_point(size=3) +
  theme_bw() +
  theme(
    axis.title.x = element_text(margin=margin(t=10)),
    axis.title.y = element_text(margin=margin(r=10))
  ) +
  scale_x_continuous(name="A2") +
  scale_y_continuous(name="Error Expected Value (ha)") +
  scale_color_discrete(labels=c("mean_e1"="e1 - Classification",
                                "mean_e2"="e2 - Optical",
                                "mean_e3"="e3 - Tidal",
                                "mean_e4"="e4 - Phenological")) 

# get error correlation matrix
corr.out <- scenario_summ_results %>% 
  cor_test(mean_e1, mean_e2, mean_e3, mean_e4)


