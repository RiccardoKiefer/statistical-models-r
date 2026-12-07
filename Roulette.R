n <- 1000
x <- 519 
p0 = 18/37

mean = n*p0;
dx = x - mean
x_l = floor(mean - dx)


#PART 1 - Binomial tests

##Test unilaterale binomiale
# H0 = p0
# Ha > p0

pvalue1 <- pbinom(x-1,n,p0,lower.tail = F) #Calcolato manualmente

bin_test1 <- binom.test(x,n,p0, alternative = 'g',conf.level = 0.95)
bin_test1$p.value

##Test bilaterale binomiale
# H0 = p0
# Ha ~= p0

pvalue2 <- pbinom(x-1,n,p0,lower.tail = F) + pbinom(x_l,n,p0) #Calcolato manualmente

bin_test2 <- binom.test(x,n,p0,alternative = 't',conf.level = 0.95)
bin_test2$p.value


#PART 2 - Normal tests

#When the value of n is large enough we can use the normal approximation thanks to CLT
# X -> N( n*p0, sqrt(n*p0*(1-p0)) )

z_corr <- (x - 0.5 - n*p0 ) / sqrt(n*p0*(1-p0))

##Test unilaterale normale
# H0 = p0
# Ha > p0

pvalue3 <- pnorm(z,lower.tail = F)
z_test1 = prop.test(x, n, p = p0, alternative = 'g',conf.level = 0.95) # uses continuity correction


##Test unilaterale normale
# H0 = p0
# Ha ~= p0

pvalue4 <- pnorm(z_corr,lower.tail = F) + pnorm(-z_corr)
z_test2 <- prop.test(x, n, p = p0, alternative = 't',conf.level = 0.95) # uses continuity correction

#PART 3
# Using relative frequenceses of success i.e. x/n
# When n is large enough p_hat = X/n -> N( p0, p0(1-p0)/n )

p_hat <- x/n
z_r_corr = (p_hat - 0.5/n - p0) / sqrt((p0*(1-p0))/n)
z_a = qnorm(0.95)
z_ad = qnorm(0.975)
q_a = qchisq(0.95,1)

##Test unilaterale normale con frequenze relative
# H0 = p0
# Ha > p0

pvalue5 <- pnorm(z_r_corr,lower.tail=F)
z_test_r1 <- prop.test(x, n, p = p0, alternative = 'g',conf.level = 0.95) # uses continuity correction


##Test bilaterake normale con frequenze relative
# H0 = p0
# Ha > p0

pvalue6 <- pnorm(z_r_corr,lower.tail=F) + pnorm(-z_r_corr)
z_test_r2 <- prop.test(x, n, p = p0, alternative = 't',conf.level = 0.95) # uses continuity correction

#Alternativa usando la distribuzione chi quadro
z_r_corr^2

plot(density(rchisq(10000,1)))

