# Test Gaussian copula and create diagram to illustrate the cdf transformation.

library(dplyr)
library(ggplot2)
library(truncnorm)


N <- 10000

# target correlation - not used
target_rho <- 0.3

# trial correlation - to be adjusted iteratively
trial_rho <- 0.4

# create correlation matrix
R <- matrix(c(1, trial_rho,
              trial_rho, 1), nrow=2)

# generate correlated standard normal variables
Z <- MASS::mvrnorm(
  n = N,
  mu = c(0,0),
  Sigma = R
)
dfZ <- data.frame(Z)
names(dfZ) <- c("z1","z2")

# transform to uniform random variables using CDF
U <- pnorm(Z)

# transform to final distributions:  normal and truncated normal
final <- cbind(
  qnorm(U[,1], mean=0, sd=1),
  qtruncnorm(U[,2],
             a = -Inf,
             b = 0,
             mean=0,
             sd = 1)
)
dfFinal <- data.frame(final)
names(dfFinal) <- c("f1", "f2")

# create initial normal scatter plot
dfZ <- dfZ %>% mutate(y=runif(N))
p1 <- ggplot(data = dfZ, 
             mapping = aes(x=z1, y=y)) +
      geom_point(shape=16, alpha=0.2) +
      theme_bw() +
      theme(
        axis.title.y = element_blank(),
        axis.title.x = element_text(size=14, margin=margin(t=10)),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size=14)
      ) +
      scale_x_continuous(limits=c(-4,4), name="z values")


p2 <- ggplot(data = dfZ, 
             mapping = aes(x=z1)) +
      geom_histogram(bins=60, fill="gray60", color="white") +
      theme_bw() +
      theme(
        axis.title.y = element_text(size=16),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size=14)
      ) +
      scale_x_continuous(limits=c(-4,4), name="z values") +
      scale_y_continuous(name="Frequency")

pCDF <- ggplot(data = data.frame(x=c(-4,4)), aes(x=x)) +
        stat_function(fun=pnorm, args=list(mean=0,sd=1), color="steelblue",
                      linewidth=1.5) +
        theme_bw() +
        theme(
          axis.title.x = element_blank(),
          axis.text.x = element_text(size=14),
          axis.title.y = element_text(size=16, margin=margin(r=10)),
          axis.text.y = element_text(size=14)
        ) +
        scale_y_continuous(name="Cumulative Probability")

dfU <- data.frame(U)
names(dfU) <- c("U1","U2")
dfU <- dfU %>% mutate(x=runif(N))
p_vert_hist <- ggplot(data = dfU,
                      mapping = aes(y=U1)) +
  geom_histogram(bins=60, fill="gray60", color="white") +
  theme_bw() +
  theme(
    axis.title.y = element_text(size=16, margin=margin(r=10)),
    axis.title.x = element_text(size=16),
    axis.text.y = element_text(size=14),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  ) +
  scale_x_continuous(name="Frequency") +
  scale_y_continuous(name="Percentile Rank")
          


