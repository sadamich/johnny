### Monte Carlo Method : Kamatani / Kumaki (p.75) ###
f<- function(x) return( (cos( 50 * x) + sin( 20 * x) ) ^2)
mean(f(runif(1e5)))

### Monte Carlo Method : Kamatani / Kumaki (p.76) ###

set.seed(1234)
N<- 1e1
M<- 1e6
x<- rcauchy(N)+10
f<- function(theta){
return(prod(dcauchy(x-theta)))
}
theta<- rcauchy(M)
mean(as.numeric(lapply(theta,f)))

### Monte Carlo Method and errors : Kamatani / Kumaki (p.82) ###

f<- function(x){
if(x>2){1}
else{0}
}
x<- 1:1000
y<- numeric(0)
z<- numeric(0)
u<- rcauchy(max(x))

for(N in x){
t<- u[1:N]
y<- append(y, sum(as.numeric(lapply(t,f)))/N)
z<- append(z, sum((as.numeric(lapply(t,f))-sum(as.numeric(lapply(t,f)))/N)^2)/(N-1)/N)
}
data.fr<- data.frame(x=x, y=y, z=z)
library(ggplot2)
ggplot(data.fr, aes(x=x,y=y,z=z))+geom_line(size=2)+geom_ribbon(aes(ymin=y-1.96*sqrt(z),
      ymax=y+1.96*sqrt(z)),
      alpha=0.3)+ geom_hline(yintercept = 0.1476, lty=2)+theme_bw()+ylim(-0.1,0.5)