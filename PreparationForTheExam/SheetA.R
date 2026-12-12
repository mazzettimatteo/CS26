#---------------------------SheetA---------------------------

##PIT exercises 1.x

#ex1.1
set.seed(11)
Nsim<-10^4
U<-runif(Nsim)
X<- 4-2*log(1/U -1)
hist(X,freq=F)

#ex1.2
set.seed(12)
Nsim<-10^4
U<-runif(Nsim)
X<- 2-3*log(-log(U)) 
hist(X)

#ex1.3
set.seed(13)
Nsim<-10^4
U<-runif(Nsim)
X<-4*(-log(1-U))^(1/3)
hist(X,freq=F)

#ex1.4
set.seed(14)
Nsim<-10^4
U<-runif(Nsim)
X<- log(1-0.5*log(1-U))/3
hist(X,freq=F)

#ex1.5
set.seed(15)
Nsim<-10^4
U<-runif(Nsim)
X<-2/((1-U)^(1/5))-2
hist(X,freq=F)


##General Transformation Methods exercises 2.x

#ex2.1
set.seed(21)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<- 5-2*sign(U-0.5)*log(1-2*abs(U-0.5))
hist(Xpit,freq=F)
#b)
E1<-rexp(Nsim)
E2<-rexp(Nsim)
Xexp<-E1-E2
hist(Xexp,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xexp,freq=F)
hist(0.5*Xpit-(5/2), freq=F)

#ex2.2
set.seed(22)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-4+2*tan(pi*(U-0.5))
hist(Xpit,freq=F)
#b)
Z1<-rnorm(Nsim)
Z2<-rnorm(Nsim)
Xcau<-Z1/Z2
hist(Xcau,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xpit,freq=F)
hist(2*Xcau+4,freq=F)

#ex2.3
set.seed(23)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-3+4*log(U/(1-U))
hist(Xpit,freq=F)
#b)
E1=rexp(Nsim)
E2=rexp(Nsim)
Xexp<-log(E1/E2)
hist(Xexp,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xpit,freq=F)
hist(4*Xexp+3,freq=F)

#ex2.4
set.seed(24)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-5+3*qnorm(U)
hist(Xpit,freq=F)
#b)
U1<-runif(Nsim)
U2<-runif(Nsim)
Z1<-sqrt(-2*log(U1))*cos(2*pi*U2)
Z2<-sqrt(-2*log(U1))*sin(2*pi*U2)
par(mfrow=c(1,2))
hist(Z1,freq=F)
hist(Z2,freq=F)
#c)
par(mfrow=c(1,4))
hist(Z1,freq=F)
hist(Z2,freq=F)
hist((1/3)*Xpit-(5/3),freq=F)
hist((-1/3)*Xpit+(5/3),freq=F)

#ex2.5
set.seed(25)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-(-1/3)*log(1-U)
hist(Xpit,freq=F)
#b)
Z1<-rnorm(Nsim)
Z2<-rnorm(Nsim)
Xnorm<-(Z1^2 + Z2^2)/2
hist(Xnorm,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xnorm,freq=F)
hist(3*Xpit,freq=F)



##AR exercises 3.x

#ex3.1
par(mfrow=c(1,1))

fTilde<-function(x){
  exp(-(x^2)/2)/(1+(x^2))
}
fTildeOverG<-function(x){
  fTilde(x)/dt(x, df=5)
}

#we plot them to see wheter m exists
curve(fTilde,-100,100,col="blue") #it should be bounded by m*g
curve(fTildeOverG,-100,100,add=T,col="red") #it should be bounded by y=m

mTilde<-optimize(fTildeOverG,interval =c(-10,10),maximum=T)$objective

rg<-function(x){
  rt(x,df=5)
}

AR<-function(nsim,fOverG,rg,m){
  x<-rep(0,nsim)
  tries<-0
  for(i in 1:nsim){
    done<-FALSE
    while(!done){
      tries<-tries+1
      y<-rg(1)
      u<-m*runif(1)
      if(u<=fOverG(y)){
        done<-TRUE}
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

Nsim=10^4
x=AR(Nsim,fTildeOverG,rg,mTilde) 
tries=x$tries
hist(x$samples,freq=F,breaks=30)

empAccRate=Nsim/tries
K_ar=empAccRate*mTilde #normailizing constant for fTilde
integralRes=integrate(fTilde,lower=-Inf,upper=Inf)
K_int=integralRes$value

curve(fTilde(x)/K,add=T,col="blue")
acf(x$samples)

#ex3.2
library(extraDistr)#install.packages("extraDistr")

Nsim<-10^4

fTilde<-function(x){
  exp(-abs(x))/sqrt(1+(x^2))
}
fTildeOverG<-function(x){
  fTilde(x)/dlaplace(x,mu=0,sigma=2)
}
rg<-function(x){
  rlaplace(x,mu=0,sigma=2)
}

curve(fTilde, col="blue",from=-100,to=100)
curve(fTildeOverG,col="red",from=-100,to=100,add=T)

mTilde=optimize(fTildeOverG,maximum = T,interval=c(-20,20))$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(0,n)
  tries<-0
  for(i in 1:n){
    done<-FALSE
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-TRUE
    }
    x[i]<-y
  }
  return (list(samples=x,tries=tries))
}

x<-AR(Nsim,fTildeOverG,rg,mTilde)
empAccRate<-Nsim/x$tries
K<-empAccRate*mTilde

hist(x$samples,freq=F,breaks=30)
curve(fTilde(x)/K,col="blue",add=T)
acf(x$samples)

#ex3.2'

AR<-function(n,fOverG,rg,m){
  x<-rep(1:n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

g<-function(x){
  exp(-abs(x)/2)/4
}
gOverUnif<-function(x){
  g(x)/dunif(x,min=-50,max=50)
}

curve(gOverUnif,from=-50,to=50)  #the supports are not compatible withe the g one, but let's try this anyway

m<-optimize(gOverUnif,interval=c(0,3),maximum=T)$objective

rUnif<-function(n){
  runif(n,min=-50,max=50)
}

gSample<-function(n){
  AR(n,gOverUnif,rUnif,m)$samples
}

fTilde<-function(x){
  exp(-abs(x))/sqrt(1+(x^2))
}
fTildeOverG<-function(x){
  fTilde(x)/g(x)
}
curve(fTildeOverG,from=-100,to=100)

mTilde<-optimize(fTildeOverG,interval=c(-10,10),maximum=T)$objective

x<-AR(Nsim,fTildeOverG,gSample,mTilde)
empAccRate<-Nsim/x$tries
K=mTilde*empAccRate

hist(x$samples,freq=F)
curve(fTilde(x)/K,col="blue",add=T,from=-10, to=10)
acf(x$samples)


#ex3.3
fTilde <- function(x){
  (x^(2.5)) * ((1-x)^(3.5))
}

fTildeOverG <- function(x){
  fTilde(x) / dunif(x, min = 0, max = 1)
}

curve(fTildeOverG, from = 0, to = 1)

mTilde <- optimize(fTildeOverG, interval = c(0, 1), maximum = TRUE)$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(1,n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

x<-AR(Nsim,fTildeOverG,runif,mTilde)
empAccRate<-Nsim/x$tries
K<-mTilde*empAccRate

hist(x$samples,freq=F,breaks=30)
curve(fTilde(x)/K,add=T,col="blue")

acf(x$samples)


#ex3.4
fTilde<-function(x){
  exp(-2*x)/(1+x^2)
}
fTildeOverG<-function(x){
  fTilde(x)/dexp(x)
}
curve(fTildeOverG,from=0, to=100)
mTilde<-optimize(fTildeOverG,interval=c(0,5),maximum = T)$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(0:n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

x<-AR(Nsim,fTildeOverG,rexp,mTilde)
empAccRate<-Nsim/x$tries
K<-empAccRate*mTilde

hist(x$samples,freq=F)
curve(fTilde(x)/K,from=0,to=5,add=T,col="blue")
acf(x$samples)


#ex3.5
fTilde<-function(x){
  (1+x^2)*exp(-(x^2)/2)
}
fTildeOverG<-function(x){
  fTilde(x)/dnorm(x,mean=0,sd=sqrt(2))
}
curve(fTildeOverG,from=-100,to=100)
mTilde<-optimize(fTildeOverG,interval=c(0,10),maximum=T)$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(1:n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

rg<-function(x){
  rnorm(x,mean=0,sd=sqrt(2))
}

x<-AR(Nsim,fTildeOverG,rg,mTilde)
empAccRate<-Nsim/x$tries
K<-mTilde*empAccRate

hist(x$samples,freq=F)
curve(fTilde(x)/K,col="blue",add=T)



#Importance Sampling exercises 4.x

#ex4.1
h<-function(x) exp(-2*(x^2)+3)
h.f<-function(x) h(x)*dcauchy(x)
curve(h,from=-10,to=10)
curve(h.f,from=-10,to=10)
numEstimate<-integrate(h.f,lower=-Inf,upper=Inf)

IS<-function(n){
  x_i<-rnorm(n,sd=sqrt(4))
  weight<-dcauchy(x_i)/dnorm(x_i,sd=sqrt(4))
  h.weight<-weight*h(x_i)
  return(h.weight)
}

Nsim<-10^4
values<-IS(Nsim)
ISestimate<-cumsum(values)/(1:Nsim)
result=ISestimate[Nsim]

error<-sqrt(cumsum((values-ISestimate)^2))/(1:Nsim)
plot(ISestimate,type='l')
lines(ISestimate+2*error, col="blue")
lines(ISestimate-2*error, col="blue")


#ex4.2
h<-function(x) 1+x^2
h.f<-function(x) h(x)*dnorm(x)
curve(h,from=-5,to=5)
curve(h.f,from=-5,to=5)
estimateNum<-integrate(h.f,lower=-Inf,upper=Inf)

IS<-function(n){
  x_i<-rt(n,df=5)
  weight<-dnorm(x_i)/dt(x_i,df=5)
  return(weight*h(x_i))
}

Nsim<-10^4
vals<-IS(Nsim)
estimates<-cumsum(vals)/(1:Nsim)
estimateIS<-estimates[Nsim]

error<-sqrt(cumsum((vals-estimates)^2))/(1:Nsim)
plot(estimates,type="l")
lines(estimates+2*error,col="blue")
lines(estimates-2*error,col="blue")


#ex4.3
h<-function(x) log(1+(x^2))
h.f<-function(x) h(x)*dexp(x,rate=2)
curve(h,from=0,to=100)
curve(h.f,from=0,to=100,add=T,col=4)
estimateNum<-integrate(h.f,lower=0,upper=Inf)

IS<-function(n){
  x_i<-rexp(n,rate=0.5)
  weight<-dexp(x_i,2)/dexp(x_i,0.5)
  return(weight*h(x_i))
}

Nsim<-10^4
vals<-IS(Nsim)
estimates<-cumsum(vals)/(1:Nsim)
estimateIS<-estimates[Nsim]
error<-sqrt(cumsum((estimates-vals)^2))/(1:Nsim)
plot(estimates,type="l")
lines(estimates+2*error,col="blue")
lines(estimates-2*error,col="blue")


#ex4.4
h<-function(x) exp(x^2)
h.f<-function(x) h(x)*dbeta(x,3,4)
curve(h,form=0,to=1)
curve(h.f,form=0,to=1)
integrate(h.f,lower=0,upper=1)

IS<-function(n){
  x_i<-runif(n)
  weight<-dbeta(x_i,3,4)/dunif(x_i)
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
estimates<-cumsum(vals)/(1:Nsim)
estimates[Nsim]
error<-sqrt(cumsum((vals-estimates)^2))/(1:Nsim)
plot(estimates,type="l")
lines(estimates+2*error,col=4)
lines(estimates-2*error,col=4)

#let's solve it also with regular Monte Carlo Integration
MC<-function(n){
  x_i<-rbeta(n,3,4)
  return(h(x_i))
}
values<-MC(Nsim)
estimatesMC<-cumsum(values)/(1:Nsim)
estimatesMC[Nsim]
errorMC<-sqrt(cumsum((values-estimatesMC)^2))/(1:Nsim)
plot(estimatesMC,type='l')
lines(estimatesMC+2*errorMC,col=4)
lines(estimatesMC-2*errorMC,col=4)


#ex4.5
h<-function(x) cos(3*x)^2
h.f<-function(x) h(x)*dcauchy(x)
curve(h,from=-50,to=50)
curve(h.f,from=-50,to=50)
integrate(h.f,lower=-Inf,upper=Inf,subdivisions=10000) #we set a finite num. of subdiv. because h.f oscillates too much
2*integrate(h.f,lower=0,upper=Inf,subdivisions=10000)$value #symmetry, should be almost equal to the previous line

IS<-function(n){
  x_i<-rt(n,df=2)
  weight<-dcauchy(x_i)/dt(x_i,df=2)
  return(h(x_i)*weight)
}
Nsim<-10^4
vals<-IS(Nsim)
estimates<-cumsum(vals)/(1:Nsim)
estimates[Nsim]

error<-sqrt(cumsum((estimates-vals)^2))/(1:Nsim)
plot(estimates,type="l")
lines(estimates+2*error,col=4)
lines(estimates-2*error,col=4)


#Inverse Transform for Discrete Distributions exercises 5.x

#ex5.1
Sx<-seq(0,100)
r<-7
p<-0.35

PxEqualX<-function(x,r,p){ #mass function P(X=x)
  (gamma(x+r)/(gamma(r)*factorial(x)))*(p^r)*((1-p)^x)
}
probs<-PxEqualX(Sx,r,p)

rnegbin<-function(n,probs,supp){
  samples<-rep(NA,n)
  cumulative<-cumsum(probs)
  for(i in 1:n){
    u<-runif(1)
    j<-1
    while(u>cumulative[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples) 
}

Nsim<-10^4
samples<-rnegbin(Nsim,probs,Sx)
par(mfrow=c(1,2))
hist(samples,freq=F)
hist(rnbinom(Nsim,r,p),freq=F)

#ex5.2

massFunc<-function(x,lambda){
  (lambda^x)*exp(-lambda)/factorial(x)
}
SuppX=seq(0,100)
l=12

probs<-massFunc(SuppX,l)

sampler<-function(n,probs,supp){
  samples<-rep(NA,n)
  cumulative<-cumsum(probs)
  for(i in 1:n){
    u<-runif(1)
    j<-1
    while(u>cumulative[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples)
}

Nsim<-10^4
X<-sampler(Nsim,probs,SuppX)
par(mfrow=c(1,2))
hist(X,freq=F)
hist(rpois(Nsim,l))

#ex5.3
massFunc<-function(x,m,p){
  choose(m,x)*(p^x)*((1-p)^(m-x))
}
m=20
p=0.4
SuppX<-seq(0,m)

sampler<-function(n,probs,supp){
  cumulative<-cumsum(probs)
  samples<-rep(NA,n)
  for(i in 1:n){
    j<-1
    u<-runif(1)
    while(u>cumulative[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples)
}
Nsim<-10^4
probs<-massFunc(SuppX,m,p)
X<-sampler(Nsim,probs,SuppX)
par(mfrow=c(1,2))
hist(X,freq=F)
hist(rbinom(Nsim,m,p),freq=F)

#ex5.4
massFunc<-function(x,p){
  p*((1-p)^x)
}
SuppX=seq(0,100)
p=0.15
probs<-massFunc(SuppX,p)

sampler<-function(n,probs,supp){
  cumulative<-cumsum(probs)
  samples<-rep(NA,n)
  for(i in 1:n){
    j<-1
    u<-runif(1)
    while(u>cumulative[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples)
}
Nsim<-10^4
X<-sampler(Nsim,probs,SuppX)
par(mfrow=c(1,2))
hist(X,freq=F)
hist(rgeom(Nsim,p),freq=F)

#ex5.5
massFunction<-function(x,m,n,k){
  (choose(m,x)*choose(n,k-x))/choose(m+n,k)
}
m=15
n=25
k=10
SuppX=seq(max(0,k-n),min(k,m))
sampler<-function(n,probs,supp){
  cumulative<-cumsum(probs)
  samples<-rep(NA,n)
  for(i in 1:n){
    u<-runif(1)
    j<-1
    while(u>cumulative[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples)
}
Nsim<-10^4
probs<-massFunction(SuppX,m,n,k)
X<-sampler(Nsim,probs,SuppX)
par(mfrow=c(1,2))
hist(X,freq=F)
hist(rhyper(Nsim,m,n,k),freq=F)