https://search.r-project.org/R/refmans/stats/html/GammaDist.html

https://de.wikipedia.org/wiki/Gammaverteilung

dgamma(x, shape, rate = 1, scale = 1/rate, log = FALSE)
pgamma(q, shape, rate = 1, scale = 1/rate, lower.tail = TRUE,
       log.p = FALSE)
qgamma(p, shape, rate = 1, scale = 1/rate, lower.tail = TRUE,
       log.p = FALSE)
rgamma(n, shape, rate = 1, scale = 1/rate)
Examples
-log(dgamma(1:4, shape = 1))
p <- (1:9)/10
plot(p)
hist(p)
pgamma(qgamma(p, shape = 2), shape = 2)
plot(pgamma(qgamma(p, shape = 2), shape = 2))
1 - 1/exp(qgamma(p, shape = 1))
# even for shape = 0.001 about half the mass is on numbers
# that cannot be represented accurately (and most of those as zero)
pgamma(.Machine$double.xmin, 0.001)
pgamma(5e-324, 0.001)  # on most machines 5e-324 is the smallest
                       # representable non-zero number
table(rgamma(1e4, 0.001) == 0)/1e4

help("gamma")
g<- function(x){
result<- gamma(x)
return(result)
}
curve(g, -3, 5)

### Kamatani / Kumaki (p.15) ###
library(ggplot2)
data<- c(3,2,2,4,4,6,4,5)
### Posterior density function 
ggplot(data.frame(x = c(2,5)), aes(x))+
  stat_function(fun=dgamma,args=list(shape = 1+sum(data),rate=1+length(data)))
  + theme_bw()    

### Rejection sampling : Kamatani / Kumaki (p.63) ###
dgammar<- function(n,nu){
if(nu==1){
return(-log(runif(n)))
}else if(nu == as.integer(nu)){
return(apply(matrix(-log(runif(n*nu)),ncol=nu),1,sum))
}else{
inu<- as.integer(nu)
R<- 2^(inu)*(2*(nu-inu))^(nu-inu)*exp(-(nu-inu))
z<- numeric(n)
for(i in 1:n){
u<- runif(1);y<- 2*sum(-log(runif(inu)));
while(R*u > 2^(inu)*y^(nu-inu)*exp(-y/2)){
u<- runif(1);y<- 2*sum(-log(runif(inu)));
}
z[i]<- y
}
return(z)
}
}
nu <- 5.2
dgammar(3,nu)
