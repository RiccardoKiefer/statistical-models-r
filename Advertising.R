library(readr)
library(tibble)
# here the wd contains a folder 'dataset' which
# in turn contains the file to be read
advertising <- read_csv("./datasets/advertising.csv")

summary(advertising)

radio_simple_reg <- lm(Sales ~ Radio, data = advertising)
summary(radio_simple_reg)


y <- advertising$Sales
x <- cbind(1, advertising$Radio)
e <- y - x %*% radio_simple_reg$coefficients
head(tibble(
  lm_res = radio_simple_reg$residuals,
  manual_res = as.vector(e)
))

beta_hat <- solve(t(x) %*% x) %*% t(x) %*% y
head(tibble(
  lm_coeff = radio_simple_reg$coefficients,
  manual_coeff = as.vector(beta_hat)
))

n <- nrow(x)
p <- ncol(x)
rms <- t(e) %*% e / (n - p)
# SE for Radio
radio_se <- sqrt(rms * solve(t(x) %*% x)[2, 2])
radio_se

# for Radio
t_val <- radio_simple_reg$coefficients[2] / radio_se
t_val

# multiply by two because the alternative hyp is two-sided
p_val <- 2 * pt(t_val, n - 2, lower.tail = FALSE)
p_val


library(dplyr)
library(ggplot2)
advertising %>%
  select(Sales, TV) %>%
  mutate(sqrtTV = sqrt(TV)) %>%
  ggplot(aes(sqrtTV, Sales)) +
    geom_point() +
    geom_smooth(method = "lm", color = "red")

trans_lm <- lm(Sales ~ sqrt(TV), data = advertising)
simple_reg <- lm(Sales ~ TV, data = advertising)


with(data = advertising, {
  sqrtTV = sqrt(TV)
  plot(x = TV, y = Sales)
  # abline draws a line from intercept and slope 
  abline(
    trans_lm,
    col = "red" )
  
})

summary(simple_reg)$r.squared
summary(trans_lm)$r.squared

double_lm <- lm(Sales ~ sqrt(TV) + Radio, data = advertising)
anova(trans_lm, double_lm)

# The optional golf exercise requires a separate golfer.csv.