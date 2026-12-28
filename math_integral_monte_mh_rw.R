### Metropolis Hastings : Random Walk : Kamatani / Kumaki (p.152-154)###

set.seed(1234)
d<- 2
sd<- 0.5

x<- rnorm(d)
M<- 1e3

x_mat<- matrix(0, nrow=M, ncol=d)
x_mat[1,]<- x
for(i in 2:M){
y<- x +sd*rnorm(d)
if(runif(1) <= prod(dnorm(y)/dnorm(x))){
x <- y
}
x_mat[i,]<- x
}

data.fr<- data.frame(x=x_mat[,1], y=x_mat[,2])
index <- (1:M)[diff(x_mat[,1])==0]
datar.fr<- data.frame(x=x_mat[index, 1], y=x_mat[index,2])
ggplot(data.fr, aes(x=x, y=y))+geom_path(col='blue', alpha=0.75)+
       geom_point(aes(x=x,,y=y), seize=2, col='blue', alpha=0.25)+
       geom_point(aes(x=x,
        y=y), data=datar.fr,seize=2, col='blue')+theme_bw()