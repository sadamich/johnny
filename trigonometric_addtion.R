sin(pi/4)
[1] 0.7071068
sin(pi/3)
[1] 0.8660254
cos(pi/4)
[1] 0.7071068
cos(pi/3)
[1] 0.5

sin(pi/4+pi/3)
[1] 0.9659258
sin(pi/4)*cos(pi/3)+cos(pi/4)*sin(pi/3)
[1] 0.9659258

cos(pi/4+pi/3)
[1] -0.258819

cos(pi/4)*cos(pi/3)-sin(pi/4)*sin(pi/3)
[1] -0.258819

f<- function(a,b){
result<- sin(a)*cos(b)+cos(a)*sin(b)
return(result)
}
f(pi/3,pi/4)
[1] 0.9659258

### sin(2x) ###
f<- function(x){
result<- sin(x)*cos(x)+cos(x)*sin(x)
return(result)
}
f(pi/4)

sin(2*pi/4)

### tan(2x) ###
f<- function(x){
result<- (tan(x)+tan(x))/(1-tan(x)*tan(x))
return(result)
}
f(pi/3)

tan(2*pi/3)

### cos(2x) ###
f<- function(x){
result<- 2*cos(x)^2- 1
return(result)
}
f(pi/3)

f2<- function(x){
result<- cos(x)^2-sin(x)^2
return(result)
}
f2(pi/3)

cos(2*pi/3)

asin(1/2)
sin(0)

### Composition of asin and acos  : pi/2  (Saito p.47)   
t<- function(x){
result<- atan(x)+atan(1/x)
return(result)
}
curve(t, -5,5)
t(2)
[1] 1.570796

f<- function(x){
result<- asin(x)+acos(x)
return(result)
}
curve(f, -5,5)
f(0)
[1] 1.570796
pi/2
[1] 1.570796

atan(1/2)+atan(1/3)
[1] 0.7853982
pi/4
[1] 0.7853982

sin(1/2*acos(1/2))
[1] 0.5