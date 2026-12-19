### Self-normalized Monte Carlo Method and errors: Kamatani / Kumaki (p.85) ###

set.seed(1234)
theta0<- 1.5
x<- rnorm(theta0,1)
f<- function(theta){
theta/(1+theta^2)
}
g<- function(theta){
1/(1+theta^2)
}
M<- 1000
y<- numeric(0)
z<- numeric(0)
u<- rnorm(M)+x

for(N in 1:M){
t<- u[1:N]
fseq<- as.numeric(lapply(t,f))
gseq<- as.numeric(lapply(t,g))
fmean<- mean(fseq)
gmean<- mean(gseq)
fvar<- sd(fseq)^2
gvar<- sd(gseq)^2
fgcov<- cov(fseq, gseq)
y<- append(y,fmean/gmean)
z<- append(z,tail(y,n=1)^2*(fvar/fmean^2 - 2 * fgcov/(fmean*gmean)+gvar/gmean^2)/N)
}
data.fr<- data.frame(x=1:M, y=y, z=z)
library(ggplot2)
ggplot(data.fr,aes(x=x,y=y))+geom_line(color = "blue", size=2)+geom_ribbon(aes(ymin=y-1.96*sqrt(z),
      ymax=y+1.96*sqrt(z)),
      alpha = 0.3, fill = "blue")+ theme_bw()+ylim(0.75,1.75)