###############################################################################
#  Appendix demo 8 
#
#  Effect of differences among pairwise correlations on error of kelp area est.
#  when used mixed error models (Gaussian & truncated Gaussian).
#  Goal is to produce to graphical outputs:
#   1) a bar graph: y:delta-stdev  x:discrete pairwise scenarios
#   2) facets of point or bar graphs:  y:pairwise correlation, x=6 pairs,
#      facets are the six discrete pairwise scenarios
#
#  December 2026
#
###############################################################################


library(tibble)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(truncnorm)


############################################################################
#  set fixed parameters and initialize results df
############################################################################
A1 <- 10   # kelp area, hectares
A2vals <- c(2, 5, 8, 10)
k <- 0.1
N <- 10000

results_df <- data.frame(
  scenario = numeric(),
  rho_A1_e1_e2 = numeric(),
  rho_A1_e1_e3 = numeric(),
  rho_A1_e1_e4 = numeric(),
  rho_A1_e2_e3 = numeric(),
  rho_A1_e2_e4 = numeric(),
  rho_A1_e3_e4 = numeric(),
  rho_A2_e1_e2 = numeric(),
  rho_A2_e1_e3 = numeric(),
  rho_A2_e1_e4 = numeric(),
  rho_A2_e2_e3 = numeric(),
  rho_A2_e2_e4 = numeric(),
  rho_A2_e3_e4 = numeric(),
  corr_A1_A2 = numeric(),
  var_deltaA = numeric(),
  var_A1hat = numeric(),
  var_A2hat = numeric()
)
 

############################################################################
# create correlation matrices for the six scenarios of pairwise correlation
# and store in list corr_scenarios
############################################################################

corr_scenarios <- list()
init_matrix <- matrix(0.0, nrow=4, ncol=4)
diag(init_matrix) <- 1


### no pairwise correlation - baseline scenario
corr_scenarios[[1]] <- init_matrix


### one pair correlated
hi_corr_value <- 0.5
corr_matrix <- init_matrix
corr_matrix[1,2] <- hi_corr_value
corr_matrix[2,1] <- hi_corr_value
corr_scenarios[[2]] <- corr_matrix

# test eigen values of correlation matrix to ensure will work with mvrnorm
eigen_vals <- eigen(corr_matrix)$values
if (any(eigen_vals < 0)) {
  print("negative eigen value")
}

### two pair correlated
hi_corr_value <- 0.5
corr_matrix <- init_matrix
corr_matrix[1,2] <- hi_corr_value
corr_matrix[2,1] <- hi_corr_value
corr_matrix[1,3] <- hi_corr_value
corr_matrix[3,1] <- hi_corr_value
corr_scenarios[[3]] <- corr_matrix

### three pair correlated
hi_corr_value <- 0.5
corr_matrix <- init_matrix
corr_matrix[1,2] <- hi_corr_value
corr_matrix[2,1] <- hi_corr_value
corr_matrix[1,3] <- hi_corr_value
corr_matrix[3,1] <- hi_corr_value
corr_matrix[1,4] <- hi_corr_value
corr_matrix[4,1] <- hi_corr_value
corr_scenarios[[4]] <- corr_matrix

### four pair correlated
hi_corr_value <- 0.5
corr_matrix <- init_matrix
corr_matrix[1,2] <- hi_corr_value
corr_matrix[2,1] <- hi_corr_value
corr_matrix[1,3] <- hi_corr_value
corr_matrix[3,1] <- hi_corr_value
corr_matrix[1,4] <- hi_corr_value
corr_matrix[4,1] <- hi_corr_value
corr_matrix[2,3] <- hi_corr_value
corr_matrix[3,2] <- hi_corr_value
corr_scenarios[[5]] <- corr_matrix

### five pair correlated
hi_corr_value <- 0.5
corr_matrix <- init_matrix
corr_matrix[1,2] <- hi_corr_value
corr_matrix[2,1] <- hi_corr_value
corr_matrix[1,3] <- hi_corr_value
corr_matrix[3,1] <- hi_corr_value
corr_matrix[1,4] <- hi_corr_value
corr_matrix[4,1] <- hi_corr_value
corr_matrix[2,3] <- hi_corr_value
corr_matrix[3,2] <- hi_corr_value
corr_matrix[2,4] <- hi_corr_value
corr_matrix[4,2] <- hi_corr_value
corr_scenarios[[6]] <- corr_matrix

### six pair correlated
hi_corr_value <- 0.5
corr_matrix <- init_matrix
corr_matrix[1,2] <- hi_corr_value
corr_matrix[2,1] <- hi_corr_value
corr_matrix[1,3] <- hi_corr_value
corr_matrix[3,1] <- hi_corr_value
corr_matrix[1,4] <- hi_corr_value
corr_matrix[4,1] <- hi_corr_value
corr_matrix[2,3] <- hi_corr_value
corr_matrix[3,2] <- hi_corr_value
corr_matrix[2,4] <- hi_corr_value
corr_matrix[4,2] <- hi_corr_value
corr_matrix[3,4] <- hi_corr_value
corr_matrix[4,3] <- hi_corr_value
corr_scenarios[[7]] <- corr_matrix


  
############################################################################
# loop through pairwise uniform correlation scenarios with nested loop 
# through A2 values with kelp area decline scenarios. Create within-loop
# df with simulations for each scenario, save only scenario results 
############################################################################
for (i in seq_along(corr_scenarios)) {
  for (iA2 in A2vals) {
 
  # use cor_matrix to generate standard normal random variates for the four
  # error sources for time 1 and time 2
  z1_sim_data <- MASS::mvrnorm(n=N, mu=rep(0,4), Sigma=corr_scenarios[[i]])
  z2_sim_data <- MASS::mvrnorm(n=N, mu=rep(0,4), Sigma=corr_scenarios[[i]])
 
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
  
  # all 4 error terms at survey time 1 & 2 share same stdev
  error_stdev_1 <- k*A1
  error_stdev_2 <- k*iA2
 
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
  iter_df_2 <- iter_df_2 %>% mutate(A2hat = iA2 + e1 + e2 + e3 + e4)
  deltaA <- iter_df_2$A2hat - iter_df_1$A1hat
   
 ########## ------------------------ 
  
  # create result record for this iteration and append to results df 
  results_rec <- data.frame(
    corr_scenario = factor(i - 1),
    A2 = factor(iA2),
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
  results_df <- rbind(results_df, results_rec) 
  
  }  # close for loop through A2 decline scenarios
}  # close for loop through corr scenarios


############################################################################
# create final data frame for graphing - add stdev relative to rho=0 
############################################################################

# calc new variable delta-stdev for each scenario. This is the difference
# between the given scenario and the all rho=0 scenario.
baseline_stdev <- sqrt(results_df$var_deltaA[1])
results_df2 <- results_df %>%
  mutate(delta_stdev_deltaA = (sqrt(var_deltaA) - baseline_stdev)/
                              baseline_stdev) %>%
  filter(corr_scenario != 0) 


############################################################################
# create graphs 
############################################################################
  
# make delta-stdev bar graphs - 1 bar for each scenario
p1 <- ggplot(data = results_df2,
             mapping = aes(x=corr_scenario, y=delta_stdev_deltaA, group=A2, 
                           color=A2)) +
      geom_line() +
      geom_point(size=3) +
      theme_bw() +
      theme(
        axis.title.x = element_text(margin = margin(t=10), size=14),
        axis.title.y = element_text(margin = margin(r=15)),
        axis.text = element_text(size=11)
      ) +
      scale_x_discrete(name="Scenario") +
      scale_y_continuous(name="delta-stdev-deltaA",
                         breaks=c(0.2, 0.4, 0.6, 0.8, 1,0))


# make scenario facet graphs showing corr for each error pair
# first pivot longer to make tidy for use of faceting
pair_data <- results_df2 %>% 
  dplyr::select(-corr_A1_A2, -var_deltaA, -var_A1hat, -var_A2hat,
                -delta_stdev_deltaA) %>%
  pivot_longer(cols=c("rho_A1_e1_e2","rho_A1_e1_e3","rho_A1_e1_e4",
                      "rho_A1_e2_e3","rho_A1_e2_e4","rho_A1_e3_e4", 
                      "rho_A2_e1_e2","rho_A2_e1_e3","rho_A2_e1_e4",
                      "rho_A2_e2_e3","rho_A2_e2_e4","rho_A2_e3_e4"), 
                      names_to="error_pair",
                      values_to="correlation") %>%
  mutate(area_est = str_sub(error_pair,5,6),
         error_pair_alt = str_sub(error_pair,8,12))

scenario_labels <- c("1"="Scenario 1", "2"="Scenario 2", "3"="Scenario 3",
                     "4"="Scenario 4", "5"="Scenario 5", "6"="Scenario 6")
p2 <- ggplot(data = pair_data,
             mapping = aes(x=error_pair_alt, y=correlation)) +
      geom_point() +
      facet_grid(col=vars(corr_scenario), row=vars(area_est),
                 labeller=labeller(corr_scenario = scenario_labels)) +
      theme_bw() +
      theme(
        axis.title.x = element_text(margin=margin(t=10)),
        axis.title.y = element_text(margin=margin(r=15))
      ) +
      scale_x_discrete(labels=c(1,2,3,4,5,6), name="Error term pair") +
      scale_y_continuous(name="Correlation")









