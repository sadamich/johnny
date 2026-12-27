set.seed(1234)
theta0<- 2.0

x<- rnorm(1) + theta0
M<- 1e3

### Q= N(x,1): MH 
prop <- rnorm(M)+x
u<- runif(M)
theta_vec<- numeric(M)
theta<- rnorm(1)
theta_vec[1] <- theta 
for(i in 2:M){
if(u[i] <= (1+theta^2)/(1+prop[i]^2)){
theta <- prop[i]
}
theta[i] <- theta
}

