# Test Gaussian copula and create diagram to illustrate the cdf transformation.

library(dplyr)
library(ggplot2)
library(truncnorm)


N <- 10000

# target correlation - not used
target_rho <- 0.3

# trial correlation - to be adjusted iteratively
trial_rho <- 0.3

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

# create horizontal normal scatter plot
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

# create horizontal normal frequency histogram
p2 <- ggplot(data = dfZ, 
             mapping = aes(x=z2)) +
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

# create main CDF graph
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

# create vertical uniform frequency histogram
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
          
# create vertical uniform scatter plot
p_vert_scat <- ggplot(data = dfU, 
                      mapping = aes(x=x, y=U1)) +
      geom_point(shape=16, alpha=0.2) +
      theme_bw() +
      theme(
        axis.title.x = element_blank(),
        axis.title.y = element_text(size=16, margin=margin(r=10)),
        axis.text.y = element_text(size=14),
        axis.ticks.x = element_blank(),
        axis.text.x = element_blank()
      ) +
      scale_y_continuous(name="Percentile Rank")


# create CDF for the truncated Gaussian
pCDF2 <- ggplot(data = data.frame(x=c(-4,4)), aes(x=x)) +
        stat_function(fun=ptruncnorm, args=list(a=-Inf, b=0, mean=0,sd=1), 
                      color="steelblue", linewidth=1.5) +
        theme_bw() +
        theme(
          axis.title.x = element_blank(),
          axis.text.x = element_text(size=14),
          axis.title.y = element_text(size=16, margin=margin(r=10)),
          axis.text.y = element_text(size=14)
        ) +
        scale_y_continuous(name="Cumulative Probability")


# create horizontal truncated Gaussian freq. distribution
dfTrunc <- data.frame(
  trunc1 = qtruncnorm(dfU$U1, a=-Inf, b=0, mean=0, sd=1),
  trunc2 = qtruncnorm(dfU$U2, a=-Inf, b=0, mean=0, sd=1)
)

# create horizontal truncated Gaussian frequency histogram
ptrunc_hist <- ggplot(data = dfTrunc, 
                      mapping = aes(x=trunc2)) +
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

# create square trunc-normal scatter plot
dfTrunc <- dfTrunc %>% mutate(y=runif(N))
ptrunc_scat <- ggplot(data = dfTrunc, 
                      mapping = aes(x=trunc1, y=trunc2)) +
      geom_point(size=0.7, alpha=0.2, stroke=0, fill="gray30") +
      theme_bw() +
      theme(
        axis.text = element_text(size=10),
        axis.title = element_text(size=12),
        strip.text = element_blank(),
        plot.background = element_rect(fill="transparent", color=NA)
      ) +
      scale_x_continuous(name="Truncated Var 1", breaks=c(-4,-2,0)) +
      scale_y_continuous(name="Truncated Var 2", breaks=c(-4,-2,0),
                         limits=c(-4,0))
ggsave("output_graphs/copula_demo.png", width=2, height=2, units="in",
       bg="transparent")


# create square normal scatter plot
p_scat <- ggplot(data = dfZ, 
                      mapping = aes(x=z1, y=z2)) +
      geom_point(size=0.7, alpha=0.2, stroke=0, fill="gray30") +
      theme_bw() +
      theme(
        axis.text = element_text(size=10),
        axis.title = element_text(size=12),
        strip.text = element_blank(),
        plot.background = element_rect(fill="transparent", color=NA)
      ) +
      scale_x_continuous(name="Normal Var 1", breaks=c(-4,0,4)) +
      scale_y_continuous(name="Normal Var 2", breaks=c(-4,0,4),
                         limits=c(-4,4))
ggsave("output_graphs/copula_demo_z.png", width=2, height=2, units="in",
       bg="transparent")



