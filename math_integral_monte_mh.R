### Metropolis Hastings : Monte Carlo Method : Kamatani / Kumaki (p.152-154) ###
set.seed(1234)
theta0<- 2.0

x<- rnorm(1) + theta0
M<- 1e3

### Q= N(x,1): MH (Normal)
prop <- rnorm(M)+x
u<- runif(M)
theta_vec<- numeric(M)
theta<- rnorm(1)
theta_vec[1] <- theta 
for(i in 2:M){
if(u[i] <= (1+theta^2)/(1+prop[i]^2)){
theta <- prop[i]
}
theta_vec[i] <- theta
}

data.fr <- data.frame(x = 1: M, theta = theta_vec)
index <- (1:M)[diff(theta_vec)==0]
datar.fr <- data.frame(x = index, theta = theta_vec[index])
library(ggplot2)
ggplot(data.fr, aes(x = x, y= theta))+geom_line(col='blue')+
      geom_point(aes(x=x, y=theta), data=datar.fr, col='black', size=2, 
      alpha=0.5)+theme_bw()

ggplot(data.fr, aes(x=theta))+geom_histogram(aes(y= ..density..),
      fill = 'blue', alpha=0.75)+theme_bw()

### Q=Cauchy(0,1) : MH
prop<- rcauchy(M)
u<- runif(M)
theta_vec <- numeric(M)
theta <- rnorm(1)
theta_vec[1] <- theta
for(i in 2:M){
if(u[i] <= exp((theta - x)^2/2-(prop[i] -x)^2)){
theta<- prop[i]
}
theta_vec[i] <- theta
}

data.fr<- data.frame(x=1:M, theta= theta_vec)

index<- (1:M)[diff(theta_vec)==0]
datar.fr<- data.frame(x= index, theta = theta_vec[index])

ggplot(data.fr,aes(x=x, y=theta))+geom_line(col='blue')+geom_point(aes(x=index,
      y = theta), data = datar.fr, col= 'black', size=2, alpha=0.5)+theme_bw()

ggplot(data.fr, aes(x=theta))+geom_histogram(aes(y= ..density..), fill=
      'blue', alpha=0.75)+theme_bw()