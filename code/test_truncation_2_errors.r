# test code to generate a normal random variate and a truncated normal
# random variate with a specified correlation between the two random variates.

library(MASS)
library(truncnorm)

# mean and s.d. of underlying distributions (in the truncation case, this refers
# to the distribution prior to truncation).:w
mu <- c(0, -2)
sd <- c(1,1)

# desired correlation
target_cor <- 0.5

# try different underlying correlations here when iterating to get desired result
rho <- 0.6

# Underlying correlation matrix
R <- matrix(c(1,rho,
              rho,1), nrow = 2)

# generate correlated std normal variates
Z <- mvrnorm(
  n = 10000,
  mu = c(0,0),
  Sigma = R
)

# Convert to uniform random variables
U <- pnorm(Z)