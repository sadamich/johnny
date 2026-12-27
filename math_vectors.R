https://de.wikipedia.org/wiki/Normalenvektor
x<- c(1,0)
y<- c(0,1)
x*y
[1] 0 0
x<- c(1,0,0)
y<- c(0,1,0)
z<- c(0,0,1)
x*y*z
[1] 0 0 0
x*y
[1] 0 0 0
z*y
[1] 0 0 0


x<- c(sqrt(3)/2, 0)
y<- c(sqrt(3)/2, 0.5)
x*y
[1] 0.75 0.00
0.75/(sqrt(3/4)*sqrt(3/4+1/4))
[1] 0.8660254
cos(pi/6)
[1] 0.8660254
### Cauchy Schwarz 
 x*y < sqrt(3/4)*sqrt(3/4+1/4)
[1] TRUE TRUE

x<- c(1, 0)
y<- c(1, 1)
x*y
[1] 1 0
1/(sqrt(1)*sqrt(1+1))
[1] 0.7071068
cos(pi/4)
[1] 0.7071068
### Cauchy Schwarz
1< (sqrt(1)*sqrt(1+1))
[1] TRUE

x<- c(1/2, 0)
y<- c(1/2, sqrt(3)/2)
x*y
[1] 0.25 0.00
0.25/(sqrt(1/4)*sqrt(1/4+3/4))
[1] 0.5
cos(pi/3)
[1] 0.5
### Cauchy Schwarz 
0.25<(sqrt(1/4)*sqrt(1/4+3/4))
[1] TRUE

### 1 ###
AB+BD+CA=CD
(CA+AB)+BD
 CB+    BD  = CD

### 5 ###
a<- c(3, -1)
b<- c(-4, 2)
z<- 3*a+2*b
z
[1] 1 1
|z| = sqrt(2)

a<- c(3, -1)
b<- c(-4, 2)
z<- 4*a -3*b
z
|z| = 26
sqrt(24^2+10^2)

a<- c(3, -1)
b<- c(-4, 2)
z<- -2*(a -b)
z
|z| = 15.23155
sqrt(14^2+6^2)
2*sqrt(58)
[1] 15.23155

### Linear algebra
d<- c(8,-3)
v<- c(2,1,-1,3)
X<- matrix(v, nrow=2,ncol=2)
beta<- solve(t(X)%*%X)%*%t(X)%*%d
beta<- solve(X)%*%d
beta
 [,1]
[1,]    3
[2,]   -2
d= 3a-2b  

### Linear dependence
b= ka
a<- c(-2,1)
b<- c(6,-3)
k<- t(a)*b
k
### Linear equation
A<- matrix(c(5,3,2,1), nrow=2, ncol=2)
y<- c(8,6)
x<- solve(A)%*%y
x
    [,1]
[1,]    4
[2,]   -6

A<- matrix(c(2,4,3,6), nrow=2, ncol=2)
y<- c(1,2)
x<- solve(A)%*%y
Error in solve.default(A) : 
Lapack routine dgesv: system is exactly singular: U[2,2] = 0
Linear dependent

### A^2 + (a+d)A+(ad-bc)E =0
A<- matrix(c(4,0,-3,1), nrow=2, ncol=2)
A%*%A -(4+1)*A+(4-0)*diag(2)
     [,1] [,2]
[1,]    0    0
[2,]    0    0


