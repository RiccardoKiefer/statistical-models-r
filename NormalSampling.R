#EXCERCISES

library(mvtnorm)
vcov <- matrix(c(1, 1, 1, 3), nrow = 2)
pmvnorm(c(0, 0), sigma = vcov)

m <- c(0, 0)
sim <- rmvnorm(10000, mean = m, sigma = vcov)
mean(sim[, 1] < 0 & sim[, 2] < 0)

pmvnorm(upper = c(Inf, 0), lower = c(1, -Inf), mean = m, sigma = vcov)