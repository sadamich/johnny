### Kamatani / Kumaki (p.21) ###
### Credible interval ###
c(qbeta(0.025, shape1=110313, shape2=105288), qbeta(0.975, shape1 = 110313,
   shape2=105288))
pbeta(0.5, 110313,105288)
### Kamatani / Kumaki (p.54) ###
shape1 <- 2
shape2 <- 3
rbeta<- function(n, shape1, shape2){
x<- apply(-log(matrix(runif(n*shape1),ncol=n)),2,sum)
y<- apply(-log(matrix(runif(n*shape2),ncol=n)),2,sum)
x/(x+y)
}
rbeta(3,shape1,shape2)
### Rejection sampling : Kamatani / Kumaki (p.60) ###
alpha<- 2.5
beta<- 3
R<- ( (alpha -1 )/(alpha+beta -2))- (alpha-1)*((beta-1)/(alpha+beta-2))-
     (beta-1)/beta(alpha,beta)

rbeta<- function(n){
z<- numeric(n)
for (i in 1:n){
u<- runif(1);y<- runif(1);
while(R*u > dbeta(y, shape1 = alpha, shape2=beta)){
u<- runif(1);y<- runif(1);
}
z[i]<- y
}
return(z)
}
rbeta(3)
