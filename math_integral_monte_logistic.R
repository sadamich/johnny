### Logistic regression : Newton Rahphon: Kamatani / Kumaki (p.164-165)###


set.seed(1234)
N<- 100
theta<- c(0.3,0.4)

x<- matrix(c(rep(1,N), rnorm(N)), nrow=2,byrow= TRUE)
p<- exp(as.vector(theta%*%x))/(1+exp(as.vector(theta%*%x)))

u<- runif(N)
y<- as.numeric(u<= p)

f<- function(theta){
sum(as.vector(theta%*%x)*y) - sum(log(1+exp(as.vector(theta%*%x)))
}

df<- function(theta){
rowSums(t(t(x)*y)) - rowSums(t(t(c)*exp(as.vector(theta%*%x))/(1+exp(as.vector(theta%*%x)))))
}

ddf<- function(theta){
y<- -x*exp(as.vector(theta%*%x))/(1+exp(as.vector(theta%*%x)))^2
  x%*%t(y)
}

pv<- numeric(0)
for(i in 1:(dim(data.grid)[1])){
pv <- append(pv, f(as.numeric(data.grid[i,])))
}

M <- 20
theta0 <- c(-2, 10)

theta<- theta0
theta_mat<- matrix(0, nrow=M, ncol=2)
theta_mat[1,]<- theta0
for(m in 2:M){
theta<- theta - as.vector(solve(ddf(as.vector(theta))) %*% df(theta))
theta_mat[m,] <- theta
}

data.fr<- data.frame(x= theta_mat[,1], y= theta_mat[,2], z=1:M)

q.samp <- data.frame(cbind(data.grid, z = pv))

library(ggplot2)
ggplot(q.samp, aes(x = s.1, y=s.2,z=z))+geom_contour(col='blue', alpha=0.5)+
      geom_path(data=data.fr, aes(x=x, y=y,z=z), lty=2, col='blue',alpha=0.5)+
      geom_point(data=data.fr,aes(x=x, y=y,z=z), col='blue',alpha=0.5,
      size=4)+xlim(-5,8)+ylim(-5,11)+xlab("theta1")+ylab("theta2")+theme_bw()