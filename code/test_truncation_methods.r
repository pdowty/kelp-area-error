# Test the effects of two different method of truncating the distribution of a
# random variable on the correlation with a second random variable.

library(dplyr)


rho <- 0.3i
Nobs <- 5000

# generate two sets of random variates with correlation rho
df <- data.frame(
  z1 <- rnorm(2.1*Nobs),
  z2_0 <- rnorm(2.1*Nobs)
)

df <- df %>%
   mutate(
     z2 = z1 * rho + sqrt(1 - rho^2)*z2_0,
     reflect_z2 = -1.0 * abs(z2),
   )

df_trunc <- df[df$z2 <= 0][1:Nobs]


