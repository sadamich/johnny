https://search.r-project.org/R/refmans/stats/html/Poisson.html
Usage
dpois(x, lambda, log = FALSE)
ppois(q, lambda, lower.tail = TRUE, log.p = FALSE)
qpois(p, lambda, lower.tail = TRUE, log.p = FALSE)
rpois(n, lambda)

plot(dpois(0:7, lambda = 1))
### CLT Pois(   -> N(lambda, lambda)     

### Examples
require(graphics)
-log(dpois(0:7, lambda = 1) * gamma(1+ 0:7)) # == 1
Ni <- rpois(50, lambda = 4); table(factor(Ni, 0:max(Ni)))

1 - ppois(10*(15:25), lambda = 100)  # becomes 0 (cancellation)
    ppois(10*(15:25), lambda = 100, lower.tail = FALSE)  # no cancellation

par(mfrow = c(2, 1))
x <- seq(-0.01, 5, 0.01)
plot(x, ppois(x, 1), type = "s", ylab = "F(x)", main = "Poisson(1) CDF")
plot(x, pbinom(x, 100, 0.01), type = "s", ylab = "F(x)",
     main = "Binomial(100, 0.01) CDF")

## The (limit) case  lambda = 0 :
stopifnot(identical(dpois(0,0), 1),
	  identical(ppois(0,0), 1),
	  identical(qpois(1,0), 0))

### Kumatani / Komaki : random variable (p.49) 
lambda<- 2
rpoisf<- function(n, lambda){
c<- exp(-lambda)
res<- numeric(n)
for (i in 1:n){
x<- 0
q<- c
F<- c
u<- runif(1)
while(u> F){
x<- x +1
F<- F +q*lambda/x
}
res[i]<- x
}
return(res)
}
n<- 100
microbenchmark(A <- rpoisf(n,lambda), times =100)

microbenchmark(B <- rpois(n,lambda), times=100)