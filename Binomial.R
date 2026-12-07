p0 = 18/37
n = 30
# P(X > 19) \equiv P(X >= 20)
pbinom(19, n, p0, lower.tail = FALSE) # notice the lower.tail flag


bin_test <- binom.test(20, n, p0, alternative = "greater")
bin_test

bin_test$p.value

# sketch of "greater" type p-value
sketch_df <- tibble(x = 0:n, px = dbinom(x, n, p0))
sketch_df %>%
  ggplot() +
  geom_point(aes(x, px)) +
  geom_segment(data = . %>% dplyr::filter(x >= 20),
               aes(x = x, xend = x, y = 0, yend = px), color = 2)

pbinom(19, n, p0, lower.tail = FALSE) + pbinom(9, n, p0)

bin_test_2 <- binom.test(20, n, p0, alternative = "two.sided")
bin_test_2

# sketch of bilateral type p-value
sketch_df <- tibble(x = 0:n, px = dbinom(x, n, p0))
sketch_df %>%
  ggplot() +
  geom_point(aes(x, px)) +
  geom_segment(data = . %>% dplyr::filter(x >= 20),
               aes(x = x, xend = x, y = 0, yend = px), color = 2) +
  geom_segment(data = . %>% dplyr::filter(x < 10),
               aes(x = x, xend = x, y = 0, yend = px), color = 3)