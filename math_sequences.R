### Arthmetrische Folge : arithmetic sequence

a_dif<- function(x,a,d){
result<- a+d*(x-1)
return(result)
}

a_dif(8,3,4)

a_dif(8,36,-4)

a_dif(11,50,-3)


s_dif<- function(x, a1, az){
result<- 1/2*x*(a1+az)
return(result)
}

s_dif(10,2,10)

s2_dif<- function(x,a1,d){
result<- 0.5*x*((2*a1)+((x-1)*d))
return(result)
}
s2_dif(17,50,-3)

s2_dif(15,10,-4)


b_geo<- function(x,a,r){
result<- a*r^(x-1)
return(result)
}

b_geo(7,6,2)


s_geo<- function(x, a1, r){
result<- (a1*(1 - r^x))/(1 - r)
return(result)
}
s_geo(3,1,2)
s_geo(3,4,2)

s_geo(3,7/3,-2)
s_geo(3,28/3,-2)