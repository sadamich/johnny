### Gibbs sampling Monte Carlo Method: Kamatani / Kumaki (p.126) ###

n<- 1e2
m<- 1e5
theta<- 0.3
index<- (runif(n)<= theta)
mu<- 1
x<- rnorm(n)+ index * mu

theta<- runif(1)
theta_vec<- numeric(m)
theta_vec[1]<- theta
index<- rbinom(n, 1,0.5)
for(i in 2:m){
for(j in 1:n){
u<- runif(1)
index[i] <- ((theta * dnorm(x[j] - mu))/(theta * dnorm(x[j] -mu)+
             (1 - theta)* dnorm(x[j])) > u)
}
theta<- rbeta(1,shape1 = 1 + sum(index), shape2 = 1+ sum(1 - index))
theta_vec[i] <- theta
}

data.fr<- data.frame(x = 1:m, theta = theta_vec)
library(ggplot2)
ggplot(data.fr, aes(x=theta))+geom_histogram(aes(y= ..density..), fill = "blue",
alpha = 0.75) + theme_bw() + xlim(0, 0.8)


ggplot(subset(data.fr, x< 1e3), aes(x=x, y=theta))+geom_path(color = "blue")+
           theme_bw() + ylim(0.1, 0.6)

quantile(theta_vec, prob = c(0.05, 0.95))

bacf<- acf(data.fr$theta, plot= FALSE, lag=75)
bacfdf<- with(bacf, data.frame(lag, acf))

ggplot(data = bacfdf, mapping = aes(x = lag, y= acf))+
       geom_hline(aes(yintercept = 0))+
       geom_segment(mapping = aes(xend = lag, yend= 0), color = "blue")+
       theme_bw() 

quantile(theta_vec, prob = c(0.05, 0.95)


