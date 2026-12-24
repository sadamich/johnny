### Wright Fisher Monte Carlo Method : Kamatani / Kumaki (p.96) ###
N<- 100
M<- 5
x0 <- 45
x<- x0
v<- numeric(M+1)
v[1]<- x0
for(i in 2:(M+1)){
x<- rbinom(1,100, prob=x/N)
v[i]<- x
}
v