#3.2 #1.6 #4.4 #5.2

#3.2
library(extraDistr)#install.packages("extraDistr")

fTilde<-function(x) exp(-2*abs(x))/(2+(x^2))
fTildeOverG<-function(x) fTilde(x)/dlaplace(x)
curve(fTilde,-15,15)
curve(fTildeOverG,-15,15)
M<-optimize(fTildeOverG,maximum=T,interval=c(-5,5))$objective #1

AR<-function(n,fOverG,rg,m){
  samples<-rep(NA,n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)){
        done<-T
        samples[i]<-y
      }
    }
  }
  return(list(samples=samples,tries=tries))
}

Nsim<-10^4
samples<-AR(Nsim,fTildeOverG,rlaplace,M)
empAccRate<-Nsim/samples$tries #0.4237827
K<-M*empAccRate # 0.4237827

hist(samples$samples,freq=F)
curve(fTilde(x)/K,add=T,col=4)
acf(samples$samples)

#1.6
Nsim<-10^4
U<-runif(Nsim)
X<-3*U^(1/4)
hist(X,freq=F)

#4.4
h<-function(x) cos(x)
h.f<-function(x) h(x)*dbeta(x,2,5)
curve(h.f,0,1)
integrate(h.f,0,1) #0.9474102 with absolute error < 1.1e-14

IS<-function(n){
  x_i<-runif(n)
  weight<-dbeta(x_i,2,5)/dunif(x_i)
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
estimates<-cumsum(vals)/(1:Nsim)
estimates[Nsim] #0.9484418
error<-sqrt(cumsum((vals-estimates)^2))/(1:Nsim)
error[Nsim] #0.008885197
plot(estimates,type='l')
lines(estimates+2*error,col=4)
lines(estimates-2*error,col=4)

#5.2
lambda<-4.2
SuppX<-seq(0,50)
massFunc<-function(x,l) (l^x)*exp(-l)/factorial(x) 
probs<-massFunc(SuppX,lambda)

rpoisson<-function(n,probs,supp){
  samples<-rep(NA,n)
  cumprobs<-cumsum(probs)
  for(i in 1:n){
    j<-1
    u<-runif(1)
    while(u>cumprobs[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples)
}
Nsim<-10^4
X<-rpoisson(Nsim,probs,SuppX)
hist(X,freq=F)
hist(rpois(Nsim,lambda),freq=F,add=T,col=4)
