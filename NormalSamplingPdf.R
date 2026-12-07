set.seed(42) # for reproducibility 
library(ggplot2) # plotting 
library(dplyr) # dataframe manipulation
library(tibble) # tibble

#Normal Sampling
n <- 50
rnorm_sample <- rnorm(n) # mu = 0, sigma = 1, for instance
iidplt <- rnorm_sample %>%
  enframe() %>% # creates tibble with name,value columns
  ggplot() +
  geom_point(aes(x = name, y = value)) +
  labs(title = "Random sample") + # add title and labels to the plot
  xlab("i") +
  ylab("x_i")
iidplt

#Mean Shift
# (optional) creates a function to simplify other plots
plot_sample <- function(x, title = NULL, xlab = NULL, ylab = NULL) { plt <- x %>%
  enframe() %>%
  ggplot(aes(x = name, y = value)) +
  geom_point() +
  labs(title = title) +
  xlab(xlab) +
  ylab(ylab)
  return(plt)
}

# first half with mean = 0, second half with mean = 3
# simulate by concatenating two rnorm samples
ms_sample <- c(rnorm(floor(n / 2)), rnorm(n - floor(n / 2), 3))
# or equivalently, by concatenating two mean vectors in one rnorm call 
ms_sample <- rnorm(n, mean = c(rep(0, floor(n / 2)),rep(3, n - floor(n / 2))
))

# save the plot in a variable for later use
msplt <- plot_sample(ms_sample, "Mean-shift", "i", "x_i")
msplt

#Mean Drift
# mean is a range vector
md_sample <- rnorm(n, 0:(n - 1))
mdplt <- plot_sample(md_sample, "Mean drift", "i", "x_i")
mdplt

#Variance Shift
vs_sample <- c(
  rnorm(floor(n / 2)), # first half 
  rnorm(n - floor(n / 2), sd = 4)
) # second half
vsplt <- plot_sample(vs_sample, "Variance shift", "i", "x_i")
vsplt

#Variance Drift
vd_sample <- rnorm(n, sd = 1:n)
vdplt <- plot_sample(vd_sample, "Variance drift", "i", "x_i")
vdplt

#Autocorrelated Samples
y <- rnorm(n)
# index by removing first and last elements 
auto_sample <- y[-1] - y[-n]
# equivalent to
auto_sample <- y[2:n] - y[1:(n - 1)]
#or simpler
auto_sample <- y %>%
  diff()
auto_sample

plot_sample(auto_sample)

autoplt <- auto_sample %>%
  { # group in curly brackets so that tibble is called
    # without passing auto_sample as first implicit argument
    tibble(x = .[-length(.)], y = .[-1]) # dot as placeholder
    # equivalent (but more efficient) to:
    # tibble(x = auto_sample[-length(auto_sample)], y = auto_sample[-1])
  } %>%
  ggplot() + 
  geom_point(aes(x, y)) +
  labs(title = "autocorrelation") +
  xlab("x_i") +
  ylab("x_{i+1}")
autoplt

# install.packages("ggpubr")
library(ggpubr)
ggarrange(iidplt, msplt, mdplt, vsplt, vdplt, autoplt,
          nrow = 3, ncol = 2
)

#Exchangeable normal random variables
mu <- rnorm(1)
x <- rnorm(n, mu)

#Multivariate Normal Random Sample
# install.packages("mvtnorm")
library(mvtnorm)
# simulate n bivariate normal r.v.
m <- rep(0, 2) # mean vector
vcov_mat <- matrix(c(1, 1, 1, 3), nrow = 2) # Sigma
# specify mean vector and var-cov matrix
bvt_samples <- mvtnorm::rmvnorm(n, m, vcov_mat) 
head(bvt_samples, 10) # print only the first 10 elements

bvt_samples_df <- tibble(x = bvt_samples[, 1], s = bvt_samples[, 2])
bvt_scatter <- bvt_samples_df %>%
  ggplot() +
  geom_point(aes(x, s)) +
  coord_fixed(xlim = c(-3, 3), ylim = c(-5, 5), ratio = -.7)
bvt_scatter

# plot the true distribution
# generate a grid (many points with fixed space between them) 
bvt_grid <- expand.grid(
  x = seq(-3, 3, length.out = 200), # seq builds a sequence vector starting from  
  # 3 until 3 with step such that the number of elements in the vector is 200
  s = seq(-4, 4, length.out = 200)
)

# compute the density at each coordinate of the grid
probs <- dmvnorm(bvt_grid, m, vcov_mat)
bvt_grid %>%
  mutate(prob = probs) %>% # add a column (?dplyr::mutate) 
  ggplot() +
  geom_contour(aes(x, s, z = prob)) + # or geom_contour_filled 
  coord_fixed(xlim = c(-3, 3), ylim = c(-5, 5), ratio = -.7)
