### Trapezoidal rule : Kamatani / Kumaki (p.72) ###

f<- function(x){
return(1/cos(x)+1/(1+x^2))
}
N<- 100
t<- seq(-1, 1, length=N)
sum(as.numeric(lapply(t[-1],f))+as.numeric(lapply(t[-N],f)))*2/(2*(N-1))

### Trapezoidal rule (Cauchy) : Kamatani / Kumaki (p.73) ###
set.seed(1234)
N<- 1e1
M<- 1e6
x<- rcauchy(N)+10
f<- function(theta){
return(prod(dcauchy(x-theta))*dcauchy(theta))
}
M<- 10000
L<- -100
U<- 100
t<- seq(U, L, length=M)
sum(as.numeric(lapply(t[-1],f))+as.numeric(lapply(t[-M], f)))*(U-L)/(2*M)