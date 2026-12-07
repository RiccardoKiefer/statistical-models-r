rm(list = ls())
library(tidyverse)
iris_df <- read_csv("datasets/iris.csv", col_names = c(
                      "sepal_length", "sepal_width", "petal_length", "petal_width", "class"))

#How many observations does the dataset consist of?
iris_df %>%
  nrow()
#Which are the different classes?
iris_df %>%
  pull(class) %>%
  unique()

#Exploratory Data Analysis (EDA)
iris_df %>%
  group_by(class) %>%
  summarize(
    msl = mean(sepal_length), msw = mean(sepal_width),
    mpl = mean(petal_length), mpw = mean(petal_width),
    ssl = sd(sepal_length), ssw = sd(sepal_width),
    spl = sd(petal_length), spw = sd(petal_width)
  )

#Plot the distributions of the four measures in a 2x2 grid
library(reshape2)
iris_df %>%
  melt(value.name = "measure") %>% # collapse all measures in one col # then add a column with the measure name
  ggplot() +
  geom_density(aes(measure, color = class)) + facet_wrap(vars(variable), nrow = 2, scales = "free")

#Draw a pair plot
library(GGally)
iris_df %>%
  ggpairs(mapping = aes(color = class), columns = 1:4)

#Confidence interval
setosa_petal_length <- iris_df %>%
  filter(class == "Iris-setosa") %>%
  pull(petal_length)
alpha <- .05
nspl <- length(setosa_petal_length)
crit_t <- qt(1 - alpha / 2, nspl - 1) # critical value
# retransform the critical value multiplying the se # and subtracting it to the sample mean
xbar <- mean(setosa_petal_length)
se <- sd(setosa_petal_length) / sqrt(nspl)
delta <- crit_t * se
ci <- c(xbar - delta, xbar + delta)
ci

#With t-test
t.test(setosa_petal_length, conf.level = 0.95)

#P value
x_sample <- tibble(
  sepal_length = c(4.738759, 5.545983, 5.389729, 4.549803, 5.896723),
  sepal_width = c(3.132478, 3.537232, 3.217107, 3.190097, 3.636949),
  petal_length = c(1.220472, 1.321923, 1.573662, 1.289875, 1.705737),
  petal_width = c(0.23, 0.09, 0.33, 0.22, 0.18)
)

# manually
mu0 <- xbar
nx <- nrow(x_sample)
t_stat <- (mean(x_sample$petal_length) - mu0) * sqrt(nx) /
  sd(x_sample$petal_length)
pt(t_stat, df = nx - 1, lower.tail = FALSE)

# with t-test
t.test(x_sample$petal_length, mu = mu0)

#P value
y_sample <- tibble(
  sepal_length = c(6.303990, 6.705969, 7.795044, 7.015665, 7.056670),
  sepal_width = c(3.152411, 2.499612, 3.293934, 3.275724, 2.843923),
  petal_length = c(6.356729, 5.975576, 4.998114, 5.423811, 5.382871),
  petal_width = c(1.589342, 2.305014, 2.260900, 2.185519, 1.589370)
)