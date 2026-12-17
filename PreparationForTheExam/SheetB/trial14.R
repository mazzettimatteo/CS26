#3.4 1.8 4.6 5.4

#4.6
h<-function(x) exp(x/2)
h.f<-function(x) h(x)*dnorm(x,0,1)
curve(h,-10,10)
curve(h.f,-10,10)
integrate(h.f,-Inf,Inf) #Error in integrate(h.f, -Inf, Inf) : non-finite function value (???)
integrate(h.f,-1000,1000) #1.133148 with absolute error < 1.2e-07, tails after +-1000 are neglegible

IS<-function(n){
  x_i<-rnorm(n,1,sqrt(2))
  weight<-dnorm(x_i,0,1)/dnorm(x_i,1,sqrt(2))
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
est<-cumsum(vals)/(1:Nsim)
est[Nsim] #1.130615
err<-sqrt(cumsum((vals-est)^2))/1:Nsim
err[Nsim] #0.005710314

plot(est,type='l')
lines(est+2*err,col=4)
lines(est-2*err,col=4)


#1.8
Nsim<-10^4
U<-runif(Nsim)
X<- 2+log(1-U)/-4
hist(X,freq=F)


#5.4
p<-0.28
SuppX<-seq(0,50)
massFunc<-function(x,p) p*((1-p)^x)
probs<-massFunc(SuppX,p)

rgeo<-function(n,probs,supp){
  cumprobs<-cumsum(probs)
  samples<-rep(NA,n)
  for(i in 1:n){
    j<-1
    u<-runif(1)
    while(u>cumprobs[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples)
}

Nsim<-10^4
hist(rgeo(Nsim,probs,SuppX),freq=F)
hist(rgeom(Nsim,p),add=T,col=4,freq=F)


#3.4
fTilde<-function(x) (x^2)*exp(-3*x)
fTildeOverG<-function(x) fTilde(x)/dexp(x)
curve(fTilde,0,15)
curve(fTildeOverG,0,15)
M<-optimize(fTildeOverG,maximum=T,interval=c(0,5))$objective #0.1353353

AR<-function(n,fOverG,rg,m){
  samples<-rep(NA,n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      y<-rg(1)
      u<-m*runif(1)
      if(u<=fOverG(y)) done<-T
      samples[i]<-y
    }
  }
  return(list(samples=samples,tries=tries))
}

Nsim<-10^4
x<-AR(Nsim,fTildeOverG,rexp,M)
empAccRate<-Nsim/x$tries #0.5505395
K<-M*empAccRate #0.07450742

hist(x$samples,freq=F)
curve(fTilde(x)/K,add=T,col=4)
acf(x$samples)

kFromNum<-integrate(fTilde,0,Inf) #.07407407 with absolute error < 4.9e-07
