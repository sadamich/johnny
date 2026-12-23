### Probit Gibbs sampling: Monte Carlo Method: Kamatani / Kumaki (p.132) ###


n<- 1e3
m<- 1e4
x<- rnorm(n, 0.5, 1)
x<- x - mean(x)
w<- rnorm(n, 0,1)
alpha0 <- -0.2; beta0<- 1
y<- (alpha0 + beta0 * x + w > 0)
z<- numeric(n)

alpha<- rnorm(1); beta<- rnorm(1);
alpha_vec<- numeric(m); beta_vec<- numeric(m)
alpha_vec[1] < alpha; beta_vec[1] <- beta
for(i in 2:m){
for(j in 1:n){
u<- runif(1)
if(y[j]>0){
z[j] <- qnorm(1 - pnorm(alpha + beta * x[j])*u)*alpha + beta * x[j]
}else{
z[j] <- qnorm(pnorm(-(alpha + beta*x[j]))*u)*alpha + beta*x[j]
}
}
alpha <- rnorm(1,mean= sum(z)/(1+n), sd = sqrt(1/(1+n)))
beta<- rnorm(1, mean = sum(x*z)/(1+sum(x^2)), sd = sqrt(1/(1+sum(x^2))))
alpha_vec[i]<- alpha; beta_vec[i]<- beta
}
data.fr<- data.frame(x = 1:m, alpha = alpha_vec, beta= beta_vec)
ggplot(data.fr, aes(x= alpha))+geom_histogram(aes(y = ..density..))+
      theme_bw()+xlim(-0.35, -0.05)

ggplot(data.fr, aes(x= beta))+geom_histogram(aes(y = ..density..))+
      theme_bw()+xlim(0.75, 1.25)