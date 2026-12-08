### Exercise 1 1 the correlation ###
a) -1<= samplt correlation <= 1

S(beta)= (y-xb)^2
S >=0

cor <= | 1 |

inner product
Cauchy Schwarz

b) the invariance, the transformation

x<- c(1,2,3,4,5)
y<- c(1,2,3,4,5)
cor(x,y)
[1] 1
X<- x +2
Y<- 2*y +1 
cor(X,Y)
[1] 1

c)  the not invariance <- Non linear transformation

X2<- x*2
Y2<- sqrt(y)
cor(X2,Y2)
[1] 0.9935334


d) the linear transformation

v<- c(1,2,3,4,5)
w<- 2*v +1
w2<- -2*v + 1
cor(v,w)
[1] 1
cor(v,w2)
[1] -1




