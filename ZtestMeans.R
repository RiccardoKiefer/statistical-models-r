# set the parameters
m <- 100
mu_x <- 10
sigma_x <- 6
n <- 120
mu_y <- 10
sigma_y <- 7
# use rnorm to draw independent and identically distributed samples
x <- rnorm(m, mu_x, sigma_x)
y <- rnorm(n, mu_y, sigma_y)
alpha <- 0.05 # typical value for alpha
# define a custom function based on the formula above
confidence_interval <- function(x, y, alpha) {
  # note that mean() is the sample mean
  dev <- mean(x) - mean(y)
  # var() is the sample variance, not the actual variance 
  delta <- qnorm(1 - alpha/2) * sqrt(var(x) / m + var(y) / n) 
  return(c(dev - delta, dev + delta))
}
confidence_interval(x, y, alpha)

#CASE 3
x_dt <- seq(- 5, 5, by = 0.01)
matplot(x_dt, cbind(dt(x_dt, df = 3), dnorm(x_dt)),
        type = "l", lty = 1, col = c("steelblue", "firebrick"),
        main = "Student's t (df = 3) and standard normal", xlab = "x", ylab = "Density")
legend("topright", c("Student's t", "Standard normal"),
       lty = 1, col = c("steelblue", "firebrick"), bty = "n")

test_obj <- t.test(x, y, conf.level = 1 - alpha) 
test_obj # outputs some information
test_obj$conf.int # but we're interested in the confidence interval

#CASE 4
t.test(x, y, var.equal = TRUE) # conf.level = 0.95 by default