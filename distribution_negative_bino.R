### Rejection sampling : Kamatani / Kumaki (p.66) ###
r<- 10
y<- rgamma(1,shape =r, rate = theta/(1-theta))
x<- rpois(1,y)