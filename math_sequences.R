### Arthmetrische Folge : arithmetic sequence

a_dif<- function(x,a,d){
result<- a+d*(x-1)
return(result)
}

a_dif(8,3,4)



b_geo<- function(x,a,r){
result<- a*r^(x-1)
return(result)
}

b_geo(7,6,2)