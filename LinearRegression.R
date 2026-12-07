library(readr)
advertising <- read_csv("datasets/advertising.csv")
advertising

# EDA

summary(advertising)
plot(advertising)
library(GGally)
ggpairs(advertising)

plot(advertising$TV, advertising$Sales)

with(advertising, {
  plot(TV, Sales)
})

# Simple Regression 
# Y = X*βῆτα + Epsilon
#Beta = ((X'*X)^-1)X'* stimatore beta

simple_reg <- lm(Sales ~ TV, data = advertising)
summary(simple_reg)

x <- cbind(1, advertising$TV)
y <- advertising$Sales

beta_hat <- solve(t(x) %*% x) %*% t(x) %*% y 
t(beta_hat)
simple_reg$coefficients

#Standard Error_i = S*sqrt(((X'*X)^-1)_i+1,i+1)


e <- y - x %*% beta_hat
n <- nrow(x)
p <- ncol(x)
RMS <- t(e) %*% e / (n - p)
S <- sqrt(RMS)

tv_se <- S * sqrt(solve(t(x) %*% x)[2, 2])

#t_value = (beta_hat_i - beta_i)/Standard Error_i ~ T(n-2) nell'ipotesi beta_i = 0

t_val <- beta_hat[2] / tv_se

# p = P(T > |t|)

p_val <- 2 *pt(t_val, n - 2, lower.tail = FALSE)

radio_lm <- lm(Sales ~ Radio, data = advertising)
radio_se <- 0.0237

radio_t_val <- radio_lm$coefficients[2] / radio_se

radio_p_val <- 2 * pt(radio_t_val, n-2, lower.tail = FALSE)

