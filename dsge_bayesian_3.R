### Bayes : Introduction : Kamatani / Kumaki (p.9) ###

color<- matrix(c(rep(0:1, each=3),rep(0:1,3)),ncol=2)
color
card<- rmultinom(1,10000, prob=rep(1/6,6))
card
r<- sum(card*color[,1])
r
rr<- sum(card*color[,1]*color[,2])
rr
rr/r


prior distribution
posterior distribution
posterior density function
Marginal posterior density 
prior probability
posterior probability
conjugate prior distribution