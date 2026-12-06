###############################################################################
#
# run_iterations()
#
# Runs iterations for kelp error study for generation of Appendix figure
# for kelp area with panels of change in stdev of area estimate.
#
# Calculations are repeated Niter times with each calculation producing
# estimates of source errors and Ahat.
#
# Three of the four error terms are represented by random variates drawn from
# truncated normal distributions using a Gaussian copula to generate the
# variates.
#
# From the completed iterations is determined: 
#  - 6 pairwise correlations among the error terms
#  - variance of Ahat
#
# Function mvrnorm from the MASS package is used to generate correlated 
# error terms.
#
# October 2026
#
###############################################################################

library(tibble)
library(dplyr)
library(MASS)
library(truncnorm)



run_chg_iterations <- function(k,rho,A1,A2,Niter) {
  
  # create correlation matrix for the 4 error sources
  cor_matrix <- matrix(rho, nrow=4, ncol=4)
  diag(cor_matrix) <- 1
  
  # test eigen values of correlation matrix to ensure will work with mvrnorm
  eigen_vals <- eigen(cor_matrix)$values
  if (any(eigen_vals < 0)) {
    print("ERROR:  negative eigen value within iteration function.")
  }
   
  # use cor_matrix to generate standard normal random variates for the four
  # error sources for time 1 and time 2
  z1_sim_data <- mvrnorm(n=Niter, mu=rep(0,4), Sigma=cor_matrix)
  z2_sim_data <- mvrnorm(n=Niter, mu=rep(0,4), Sigma=cor_matrix)
 
  # convert normal distributed data to uniform using CDF transform 
  u1_sim_data <- pnorm(z1_sim_data)
  u2_sim_data <- pnorm(z2_sim_data)
  
  # now convert uniform data to final distributions: centered Gaussian for
  # classification error; truncated Gaussian for phenological, tidal, optical.
  y1_matrix <- cbind(
    qnorm(u1_sim_data[,1], mean=0, sd=1),
    qtruncnorm(u1_sim_data[,2], a = -Inf, b = 0, mean=0, sd = 1),
    qtruncnorm(u1_sim_data[,3], a = -Inf, b = 0, mean=0, sd = 1),
    qtruncnorm(u1_sim_data[,4], a = -Inf, b = 0, mean=0, sd = 1)
  )
  y2_matrix <- cbind(
    qnorm(u2_sim_data[,1], mean=0, sd=1),
    qtruncnorm(u2_sim_data[,2], a = -Inf, b = 0, mean=0, sd = 1),
    qtruncnorm(u2_sim_data[,3], a = -Inf, b = 0, mean=0, sd = 1),
    qtruncnorm(u2_sim_data[,4], a = -Inf, b = 0, mean=0, sd = 1)
  )
  
  iter_df_1 <- as.data.frame(y1_matrix)
  iter_df_2 <- as.data.frame(y2_matrix)
  names(iter_df_1) <- c("zX1","trunczX2","trunczX3","trunczX4")
  names(iter_df_2) <- c("zX1","trunczX2","trunczX3","trunczX4")
  
  ########################
  
  # all 4 error terms at survey time 1 & 2 share same stdev
  error_stdev_1 <- k*A1
  error_stdev_2 <- k*A2
  
  # scale error z values to actual error values
  iter_df_1 <- iter_df_1 %>%
    mutate(e1 = zX1 * error_stdev_1,
           e2 = trunczX2 * error_stdev_1,
           e3 = trunczX3 * error_stdev_1,
           e4 = trunczX4 * error_stdev_1)
  iter_df_2 <- iter_df_2 %>%
    mutate(e1 = zX1 * error_stdev_2,
           e2 = trunczX2 * error_stdev_2,
           e3 = trunczX3 * error_stdev_2,
           e4 = trunczX4 * error_stdev_2)
  
  # calc Ahat - estimate of kelp area A1 and A2 and variance of difference
  iter_df_1 <- iter_df_1 %>% mutate(A1hat = A1 + e1 + e2 + e3 + e4)
  iter_df_2 <- iter_df_2 %>% mutate(A2hat = A2 + e1 + e2 + e3 + e4)
  deltaA <- iter_df_2$A2hat - iter_df_1$A1hat
  
  # summarize results from iter_df
  resultsObj <- list(
    rho_A1_e1_e2 = cor(iter_df_1$e1, iter_df_1$e2),
    rho_A1_e1_e3 = cor(iter_df_1$e1, iter_df_1$e3),
    rho_A1_e1_e4 = cor(iter_df_1$e1, iter_df_1$e4),
    rho_A1_e2_e3 = cor(iter_df_1$e2, iter_df_1$e3),
    rho_A1_e2_e4 = cor(iter_df_1$e2, iter_df_1$e4),
    rho_A1_e3_e4 = cor(iter_df_1$e3, iter_df_1$e4),
    rho_A2_e1_e2 = cor(iter_df_2$e1, iter_df_2$e2),
    rho_A2_e1_e3 = cor(iter_df_2$e1, iter_df_2$e3),
    rho_A2_e1_e4 = cor(iter_df_2$e1, iter_df_2$e4),
    rho_A2_e2_e3 = cor(iter_df_2$e2, iter_df_2$e3),
    rho_A2_e2_e4 = cor(iter_df_2$e2, iter_df_2$e4),
    rho_A2_e3_e4 = cor(iter_df_2$e3, iter_df_2$e4),
    corr_A1_A2 = cor(iter_df_1$A1hat, iter_df_2$A2hat),
    var_deltaA = var(deltaA),
    var_A1hat = var(iter_df_1$A1hat),
    var_A2hat = var(iter_df_2$A2hat)
  )
  
  return(resultsObj) 
  
}   # end function definition



