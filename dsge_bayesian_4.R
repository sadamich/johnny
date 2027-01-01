### Bayes : Introduction : Kamatani / Kumaki (p.31) ###
data("ToothGrowth")
x<- ToothGrowth$len
y<- ToothGrowth$supp
sd<- sd(x)
n1<- sum(y=="0J")
x1<- x[y=="0J"]
mu1<- sum(x1)/(1+n1)
sd1<- sd * sqrt(1+sum(y=="0J"))
n2<- sum(y=="VC")
x2<- x[y=="VC"]
mu2<- sum(x2)/(1+n2)
sd2<- sd * sqrt(1+sum(y=="VC"))


### Model Posterior probability of model mu1 = mu0 
q<- 1/(1+ sqrt(1 + n1 + n2)/ ((1+ n1) * (1+n2)) * exp(-(sum(x^2)/(1+n1+n2)
    - sum(x1^2)/(1+n1)-sum(x2^2)/(1+n2))/(2*sd^2)))
log10(q/(1-q))   # Bayes Factor 


### Bayes : Introduction : Kamatani / Kumaki (p.35) ###
data(airquality)
airquality
x<- airquality$Solar.R[is.na(airquality$Solar.R)+is.na(airquality$Ozone)==0]
y<- airquality$Ozone[is.na(airquality$Solar.R)+is.na(airquality$Ozone)==0]
sd<- 31.33

ggplot(airquality, aes(x = Ozone))+ stat_function(fun = dnorm, args = 
       list(mean = sum(y)/(1+length(y)), sd = sd/sqrt(1+length(y))),
       color = "blue")+ theme_bw()+xlim(35, 50)

ggplot(airquality, aes(x = Ozone))+ stat_function(fun = dnorm, args = 
       list(mean = sum(x*y)/(1+sum(x^2)), sd = sd/sqrt(1+sum(x^2))),
       color = "blue")+ theme_bw()+xlim(0.16, 0.28)
log10(exp(1/(2*sd^2)*sum(x*y)^2/(1+sum(x^2)))*1/sqrt(1+sum(x^2)))