### Beta Binomial Gibbs sampling Monte Carlo Method: Kamatani / Kumaki (p.137) ###

betabinomial_gibbs<- function(output, M, alpha, beta, N){
x<- numeric(M)
y<- numeric(M)
x[1] <- 2
y[1]<- 0
for(m in 1:(M-1)){
y[m+1]<- rbeta(1, shape1= x[m]+alpha, shape2=N-x[m]+beta)
x[m+1] <- rbinom(1,N, y[m+1])
}
if(output==1){
return(x)
}else{
return(y)
}
}



set.seed(1234)
data.fr <- data.frame(M = 1:1e2, x = betabinomial_gibbs(1, 1e2, 2,3,25))
library(ggplot2)

p1<- ggplot(data.fr, aes(x = M, y = x))+geom_line(color="blue") +
     theme_bw()+ ylim(-3,4)
p1

data.fr <- data.frame(M = 1:1e2, x = betabinomial_gibbs(2, 1e2, 2,3, 100))
p2<- ggplot(data.fr, aes(x= M, y=x))+geom_line(color="blue")+theme_bw()+ylim(-3,4)
p2