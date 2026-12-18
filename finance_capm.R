### Source:Christiaan Heij, Paul de Boer, Philip Hans Franses, Teun Kloek, ###
### Herman K. van Dijk (2004).Econometric Methods with Applications in     ###
### Business and Economics. Oxford University Press                        ###
### https://global.oup.com/booksites/content/0199268010/                   ###
https://www.bundesbank.de/resource/blob/693452/be1c527c9b862139c54f849c16819b51/472B63F073F071307366337C94F8C870/2017-10-natuerlicher-zins-data.pdf
https://www.ecb.europa.eu/press/research-publications/working-papers/html/index.en.html
https://data.ecb.europa.eu/
https://www.federalreserve.gov/default.htm
https://genesis.destatis.de/datenbank/online/


xm404<- read.csv("xm404.csv", header = TRUE)
attach(xm404)
str(xm404)
detach(xm404)


### The JB test (p.387)                     ###
eq<- lm(RENDCYCO~RENDMARK)
res<- resid(eq)
plot(res, RENDMARK)
plot(res,type="l")
m2<- function(res){
n<- 240
sum(res^2)/n
}
m2(res)
[1] 30.46616
m3<- function(res){
n<- 240
sum(res^3)/n
}
m3(res)
[1] -47.13548
m4<- function(res){
n<- 240
sum(res^4)/n
}
m4(res)
[1] 3754.283
s<- m3(res)/(m2(res))^(3/2)
s
[1] -0.2802989
k<- m4(res)/m2(res)^2
k
[1] 4.044751
JB<- (sqrt(240/6)*s)^2+(sqrt(240/24)*(k-3))^2
JB
[1] 14.05774
1 - pchisq(14.05774,2)
[1] 0.0008859323  : H0 (the normality is rejected)

### Exhibit 5 40 (p.388)
x<- ts(res, freq=12, start=1980)
plot(x, main = "Time series", ylab = "x")
hist(x)
summary(x)
 Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
-20.4122  -3.5274   0.2316   0.0000   3.4774  15.1150 
### Seite 337 
Fn<- ecdf(res)
plot(Fn, main="Residuals")
ks.test(res,"pnorm",mean=0, sd=5.53)
shapiro.test(res)

### The removing of outliers
u<- c(9,33)
res2<- res[-u]
summary(res2)
   Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
-13.5881  -3.3595   0.2544   0.1679   3.4824  15.1150 
m2r<- sum(res2^2)/238
m2r

m3r<- sum(res2^3)/238
m3r

m4r<- sum(res2^4)/238
m4r

sr<- m3r/(m2r)^(3/2)
sr

kr<- m4r/m2r^2
kr

JB2<- (sqrt(238/6)*sr)^2+(sqrt(238/24)*(kr-3))^2
JB2 
1 - pchisq(1.420541 ,2)
[1]0.4915112:compare with the Exhibit 5 40(c):H0(the normality)is not rejected

ks.test(res2,"pnorm",mean=0.167, sd=5.23)
shapiro.test(res2)

### Panel 1 (p.264)                                                        ###
eq<- lm(RENDCYCO~RENDMARK)
summary(eq)
sandwich(eq)
            (Intercept)    RENDMARK
(Intercept) 0.117062058 0.004241291
RENDMARK    0.004241291 0.004613880
sqrt(0.004613880)
[1] 0.06792555  (the same with sd of the panel 2 (p.264) 
### Package gmm ###
install.packages("gmm")
library("gmm")
eq_gmm<- gmm(RENDCYCO~RENDMARK, x=RENDMARK)
summary(eq_gmm)
### Compare with the panel 2 (p.264)                                       ###
sandwich(eq_gmm)
            [,1]        [,2]
[1,] 0.117062058 0.004241291
[2,] 0.004241291 0.004613880
sqrt(0.117062058)
[1] 0.3421433
sqrt(0.004613880)
[1] 0.06792555
### 4 4 6 Illustration Stock market returns (p.262)                        ###
### Panel 2 (p.264) Call:gmm(g = RENDCYCO ~ RENDMARK, x = RENDMARK)        ###
Method:  twoStep 
Kernel:  Quadratic Spectral
Coefficients:
             Estimate     Std. Error   t value      Pr(>|t|)   
(Intercept)  -4.4748e-01   3.3932e-01  -1.3188e+00   1.8724e-01
RENDMARK      1.1711e+00   6.9309e-02   1.6897e+01   4.7226e-64
J-Test: degrees of freedom is 0 
                J-test                P-value             
Test E(g)=0:    8.07282570225798e-26  *******

### ML estimation                                                           ###
f<- function(theta){
beta1<- theta[1]
beta2<- theta[2]
sigma<- theta[3]
N<- 240
mu<- beta1+beta2*RENDMARK
-N*0.5*log(2*pi)-N*0.5*log(sigma^2)- 0.5*((RENDCYCO - mu)^2/sigma^2)
}
library(maxLik)
m<- maxLik(f,start=c(0,0,1))
summary(m)            
 --------------------------------------------
library(sandwich)
sandwich(m)
            [,1]         [,2]         [,3]
[1,] 0.116919021 0.0042480265 0.0010152213
[2,] 0.004248026 0.0046139174 0.0001640118
[3,] 0.001015221 0.0001640118 0.0004025973

sqrt(0.116919021) 
[1] 0.3419342
sqrt(0.0046139174) 
[1] 0.06792582

Maximum Likelihood estimation
Newton-Raphson maximisation, 6 iterations
Return code 8: successive function values within relative tolerance limit (reltol)
Log-Likelihood: -22287.01 
3  free parameters
Estimates:
      Estimate Std. error t value Pr(> t)    
[1,] -0.447481   0.023322  -19.19  <2e-16 ***
[2,]  1.171128   0.004846  241.69  <2e-16 ***
[3,] -0.356290   0.001050 -339.41  <2e-16 ***
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
### Compare with the panel 1 (p.264) the coeficients are the same (ML=OLS) ###
vcov(m)
 [,1]          [,2]         [,3]
[1,]  5.439291e-04 -1.896482e-05 0.000000e+00
[2,] -1.896482e-05  2.348025e-05 0.000000e+00
[3,]  0.000000e+00  0.000000e+00 1.101909e-06
sqrt(2.348025e-05)
[1] 0.004845642

### ML Matrix versiton                                                     ###
f_m<- function(beta){
beta1<- beta[1]
beta2<- beta[2]
N<- 240
const<- rep(1,240)
X<- cbind(const, RENDMARK)
X<- as.matrix(X)
y<- RENDCYCO
b<- cbind(beta1, beta2)
b<- as.vector(b)
e<- y - X%*%b
-crossprod(e)
}
m_m<- maxLik(f_m,start=c(0,1))
summary(m_m)
Maximum Likelihood estimation
Newton-Raphson maximisation, 3 iterations
Return code 8: successive function values within relative tolerance limit (reltol)
Log-Likelihood: -7311.877 
2  free parameters
Estimates:
      Estimate Std. error t value Pr(> t)    
[1,] -0.447484   0.046151  -9.696  <2e-16 ***
[2,]  1.171128   0.009621 121.728  <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
--------------------------------------------

library(maxLik)
### 4 3 9 Example (p.245) 
f_t2<- function(theta){
beta1<- theta[1]
beta2<- theta[2]
sigma<- theta[3]
N<- 240
mu<- beta1+beta2*RENDMARK
x<- RENDMARK
e<- RENDCYCO - mu
 N*log(5) -N*0.5*log(sigma^2)- 3*sum(log(1+ e^2/(5*sigma^2)))
}
m2<- maxLik(f_t2,start=c(0,1,1))
summary(m2)
g1<- gradient(m2)
h1<- hessian(m2)
str(g1)
 num [1:3] -4.26e-07 4.55e-07 8.81e-07
str(h1)
 num [1:3, 1:3] -8.782 -2.643 -0.171 -2.643 -210.179 

### Exhibit 4 18 (p.245) and panel 3 (p.264)
Maximum Likelihood estimation
Newton-Raphson maximisation, 8 iterations
Return code 2: successive function values within tolerance limit (tol)
Log-Likelihood: -128.9477 
3  free parameters
Estimates:
     Estimate Std. error t value Pr(> t)    
[1,] -0.34497    0.33811   -1.02   0.308    
[2,]  1.19641    0.06912   17.31  <2e-16 ***
[3,]  4.49424    0.25581   17.57  <2e-16 ***
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

m2_g<- maxLik(f_t2,start=c(0,1,1),grad = grad_b)
summary(m2_g)

Maximum Likelihood estimation
Newton-Raphson maximisation, 10 iterations
Return code 1: gradient close to zero (gradtol)
Log-Likelihood: -128.9477 
3  free parameters
Estimates:
      Estimate Std. error t value Pr(> t)    
[1,] -0.344971   0.021767  -15.85  <2e-16 ***
[2,]  1.196406   0.004462  268.14  <2e-16 ***
[3,]  4.494241   0.049552   90.70  <2e-16 ***
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
--------------------------------------------
sandwich(m2_g)
              [,1]          [,2]          [,3]
[1,]  1.906557e-30  3.488348e-31 -9.534681e-28
[2,]  3.488348e-31  6.382487e-32 -1.744521e-28
[3,] -9.534681e-28 -1.744521e-28  4.768289e-25

sqrt(1.906557e-30)
sqrt(6.382487e-32)???

### BHHH
### 4 3 9 Example (p.245) 
f_b<- function(theta){
beta1<- theta[1]
beta2<- theta[2]
sigma<- theta[3]
N<- 240
e<- RENDCYCO - (beta1+beta2*RENDMARK)
 N*log(5)-N*0.5*log(sigma^2)- 3*sum(log(1+e^2/5*sigma^2))
}

mc<-function(beta){
beta1<- beta[1]
beta2<- beta[2]
sigma<- beta[3]
N<- 240
y<- RENDCYCO
x<- RENDMARK
e<- y - (beta1+ beta2*x)
m1<- sum(6*e/(5*sigma^2 +e^2))
m2<- sum(6*e*x/(5*sigma^2 +e^2))
m3<- -N/(2*sigma^2) +3/(sigma^2)*(sum(e^2/(5*sigma^2+e^2)))
f<- cbind(m1,m2,m3)
return(f)
}

Dg <- function(beta,x)
{
beta1<- beta[1]
beta2<- beta[2]
sigma<- beta[3]
N<- 240
y<- RENDCYCO
x<- RENDMARK
e<- y - (beta1+ beta2*x)
m1<- sum(6*e/(5*sigma^2 +e^2))
m2<- sum(6*e*x/(5*sigma^2 +e^2))
m3<- -N/(2*sigma^2) +3/(sigma^2)*(sum(e^2/(5*sigma^2+e^2)))
f<- cbind(m1,m2,m3)
return(f)

G <- matrix(c( -m1*m1, -m1*m2, -m1*m3,
               -m2*m1, -m2*m2, -m2*m3,
               -m3*m1, -m3*m2, -m3*m3),   
nrow=3,ncol=3)
return(G)
}
const<- rep(1,240)
h<- as.matrix(cbind(const,RENDMARK))
eq<- gmm(mc, x=h, t0=c(0,0,1))
summary(eq)
sandwich(eq)
[,1]        [,2]
[1,] 0.117062058 0.004241291
[2,] 0.004241291 0.004613880
sqrt(0.117062058)
sqrt(0.004613880)


### Exhibit 4 18 f (p.245)                                                ###
res_ml<- RENDCYCO -(-0.34497 +1.19641*RENDMARK)
plot(res_ml, type="l")
hist(res_ml)
summary(res_ml)
 Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
-20.60286  -3.62816   0.06664  -0.12296   3.30268  14.84975 


### LR test (p. 246)                                                       ###

2*(-747.16+750.54) 
[1] 6.76
1- pchisq(6.76,1)
[1] 0.009322376
### H0 (e is normal distributed) is rejected.                              ###

### 4 4 6 (p.262) the GMM standard errors    
(1.171128 -1)/ 0.075386
[1] 2.270024
2*(1-pt(2.270024,238))
[1] 0.02410117       (P value:OLS)

(1.171128 -1)/0.067926
[1] 2.51933
2*(1 -pt(2.51933,238))
[1] 0.01241407       (P value:GMM OLS)

(1.196406 - 1)/0.073841
[1] 2.65985
2*(1- pt(2.65985,238))
[1] 0.008348761      (P value:ML)

(1.196406 - 1)/0.066475
[1] 2.954584   
2*(1 -pt(2.954584,238))  
[1] 0.003445095      (P value:GMM ML)

(-0.344971)/0.334173  
[1] -1.032313  
2*pt(-1.032313,238)  
[1] 0.3029734     


g1<- function(beta,x){
beta1<- beta[1]
beta2<- beta[2]
sigma<-beta[3]
N<- 240
m1<- sum(6*(RENDCYCO - beta[1]-beta[2]*RENDMARK)/
        (5*sigma^2+(RENDCYCO - beta[1]-beta[2]*RENDMARK)^2))
m2<- sum(RENDMARK*(RENDCYCO - beta[1]-beta[2]*RENDMARK)/
        (5*sigma^2+(RENDCYCO - beta[1]-beta[2]*RENDMARK)^2))
m3<- -N/2*sigma^2+ 3/sigma^2*sum((RENDCYCO - beta[1]-beta[2]*RENDMARK)^2/
        (5*sigma^2+(RENDCYCO - beta[1]-beta[2]*RENDMARK)^2))
f<- cbind(m1,m2,m3)
return(f)
}
????
Dg <- function(beta,x)
{
beta1<- beta[1]
beta2<- beta[2]
sigma<-beta[3]
N<- 240
G<- matrix(c(

6*(RENDCYCO - beta[1]-beta[2]*RENDMARK)/
        (5*sigma^2+(RENDCYCO - beta[1]-beta[2]*RENDMARK)^2),
(RENDMARK*(RENDCYCO - beta[1]-beta[2]*RENDMARK)/
        (5*sigma^2+(RENDCYCO - beta[1]-beta[2]*RENDMARK)^2).
-N/2*sigma^2+ 3/sigma^2*sum((RENDCYCO - beta[1]-beta[2]*RENDMARK)^2/
        (5*sigma^2+(RENDCYCO - beta[1]-beta[2]*RENDMARK)^2)),
nrow=3, ncol=1
))
return(G)
H<- -(G%*%G)
}


eq_gmm<- gmm(g1,x=RENDMARK,c(beta1=0,beta2=1,sigma=1))
summary(eq_gmm)
vcov(eq_gmm)
       