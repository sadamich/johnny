### Gauss Gibbs sampling Monte Carlo Method: Kamatani / Kumaki (p.136) ###

gauss_gibbs<- function(M, sigma, rho){
x<- numeric(M)
x[1] <- 2
for(m in 1:(M-1)){
y<- rho * sigma * x[m] +sigma *sqrt(1 - rho^2) * rnorm(1)
x[m+1] <- rho * (1/sigma) * y + sqrt(1 - rho^2) * rnorm(1)
}
return(x)
}


set.seed(1234)
data.fr <- data.frame(M = 1:1e2, x = gauss_gibbs(1e2, 1, 0.8))
library(ggplot2)

p1<- ggplot(data.fr, aes(x = M, y = x))+geom_line(color="blue") +
     theme_bw()+ ylim(-3,4)
p1

data.fr <- data.frame(M = 1:1e2, x = gauss_gibbs(1e2, 1, 0.99))
p2<- ggplot(data.fr, aes(x= M, y=x))+geom_line(color="blue")+theme_bw()+ylim(-3,4)
p2