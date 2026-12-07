library(tidyverse)

N <- 5000
n <- 250
p0 <- .015
pa <- .04
K0 <- floor(N * p0)
Ka <- floor(N * pa)

#x = colonna delle soglie 
#hyp colonna prob ipergeometrica > x0
#bin colonna prob binomiale > x0
fp_df <- tibble(x0 = 1:10, hyp =1 - phyper(x0, K0, N - K0, n), bin = 1 - pbinom(x0, n, p0))
fn_df <- tibble(x0 = 1:10, hyp = phyper(x0, Ka, N - Ka, n), bin = pbinom(x0, n, pa))

tot_df <- left_join(fp_df, fn_df, by="x0", suffix = c("null", "alt"))

tot_df %>% 
  ggplot() + 
   geom_bar(aes(x = x0, y = hypnull, fill = "null"), stat = "identity", alpha=0.3) + 
   geom_bar(aes(x = x0, y = hypalt, fill = "alt"), stat = "identity", alpha = 0.3) #passando etichetta sceglie lui colore


