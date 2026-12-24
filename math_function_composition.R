par(mfrow=c(3,3))


f_x<- function(x){
result<- 2*x^2+x+1
return(result)
}
curve(f_x, -5, 5)

g_y<- function(y){
result<- sin(y)
return(result)
}
curve(g_y, -5,5)

g_f_x<- function(x){
result<- sin(2*x^2+x+1)
return(result)
}
curve(g_f_x, -5,5)

f_g_y<- function(y){
result<- 2*sin(y)+sin(y)+1
return(result)
}
curve(f_g_y, -5,5)

a<- function(x){
result<- exp(x)
return(result)
}
curve(a, -5, 5)

b<- function(x){
result<- exp(2*x+1)
return(result)
}
curve(b, -5, 5)

c<- function(x){
result<- 2*exp(x)+1
return(result)
}
curve(c, -5,5)