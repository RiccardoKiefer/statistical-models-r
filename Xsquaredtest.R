n <- 1000
x <- rnorm(n,10,2)

mu <- sum(x)/n
s <- 1/n*sum((x-mu)^2)

z <- rnorm(n,10,5)
#z <- rnorm(n,mu,sqrt(s))
q1 <- qnorm(0.20,mu,sqrt(s))
q2 <- qnorm(0.40,mu,sqrt(s))
q3 <- qnorm(0.60,mu,sqrt(s))
q4 <- qnorm(0.80,mu,sqrt(s))

z1 <- z[z <= q1]
z2 <- z[(q1 < z) & (z <= q2)]
z3 <- z[(z > q2) & (z <= q3)]
z4 <- z[(z > q3) & (z <= q4)]
z5 <- z[z > q4]

p1 <- pnorm(q1,mu,sqrt(s))
p2 <- pnorm(q2,mu,sqrt(s)) - p1
p3 <- pnorm(q3,mu,sqrt(s)) - pnorm(q2,mu,sqrt(s))
p4 <- pnorm(q4,mu,sqrt(s)) - pnorm(q3,mu,sqrt(s))
p5 <- pnorm(q4,mu,sqrt(s),lower.tail = F) 

x <- qchisq(0.95,2)
y <- ((length(z1) - n*p1)^2)/(p1*n) + ((length(z2) - n*p2)^2)/(p2*n) + ((length(z3) - n*p3)^2)/(p3*n) + ((length(z4) - n*p4)^2)/(p4*n) + ((length(z5) - n*p5)^2)/(p5*n)

y
x