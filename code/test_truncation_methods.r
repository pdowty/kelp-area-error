# Test the effects of two different method of truncating the distribution of a
# random variable on the correlation with a second random variable.

library(dplyr)


rho <- 0.3
Nobs <- 5000

# generate two sets of random variates with correlation rho
df <- data.frame(
  z1 = rnorm(2.1*Nobs),
  z2_0 = rnorm(2.1*Nobs)
)

# add reflected z2 variable 
df <- df %>%
   mutate(
     z2 = z1 * rho + sqrt(1 - rho^2)*z2_0,
     reflect_z2 = -1.0 * abs(z2),
   )


# make truncated distribution through reflection
df_reflect <- df[1:5000,] 

# make truncated distribution by filtering
df_filter <- df %>% filter(z2 <= 0) %>% slice_head(n=5000)


cat(sprintf("\n%f  z1-z2 corr\n", cor(df_reflect$z1, df_reflect$z2)))
cat(sprintf("%f  z1-reflected.z2 corr\n", cor(df_reflect$z1, df_reflect$reflect_z2)))
cat(sprintf("%f  z1-filtered.z2 corr\n", cor(df_reflect$z1, df_filter$z2)))