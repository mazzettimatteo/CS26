#3.3 1.7 4.5 5.3

#1.7
Nsim<-10^4
U<-runif(Nsim)
X<-3/((1-U)^(2/5))
hist(X,freq=F)
Fx<-quote(1-(3/x)^(5/2))
fx<-D(Fx,"x")
f<-function(x) eval(fx)
curve(f,add=T,col=4)

#5.3
m<-30
p<-0.25
SuppX<-seq(0,30)

massFunc<-function(x,m,p)
  choose(m,x)*(p^x)*((1-p)^(m-x))

probs<-massFunc(SuppX,m,p)

rbin<-function(n,probs,supp){
  samples<-rep(NA,n)
  cumprobs<-cumsum(probs)
  for(i in 1:n){
    u<-runif(1)
    j<-1
    while(u>cumprobs[j]) j<-j+1
    samples[i]<-supp[j]
  };  return(samples) }
Nsim<-10^4
hist(rbin(Nsim,probs,SuppX),freq=F)
hist(rbinom(Nsim,m,p),freq=F,add=T,col=3)

#4.5
h<-function(x) sqrt(pi)/(1+x^2)
h.f<-function(x) dt(x,df=1)
curve(h,-10,10)
curve(h.f,-10,10)
integrate(h.f,-Inf,Inf) #1 with absolute error < 1.6e-10

IS<-function(n){
  x_i<-rt(n,df=2)
  weight<-(dt(x_i,df=1)/dt(x_i,df=2))
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
est<-cumsum(vals)/(1:Nsim)
est[Nsim] #0.8903781
err<-sqrt(cumsum((vals-est)^2))/(1:Nsim)
err[Nsim] #0.004973146
plot(est,type='l')
lines(est+2*err,col=4)
lines(est-2*err,col=4)


#3.3
fTilde<-function(x) (x^(3/2))*((1-x)^(5/2))
fTildeOverG<-function(x) fTilde(x)/dunif(x)
curve(fTilde,0,1)
curve(fTildeOverG,0,1)
M<-optimize(fTildeOverG,maximum=T, interval=c(0,1))$objective #0.07091644

AR<-function(n,fOverG,rg,m){
  samples<-rep(NA,n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    samples[i]<-y
  }
  return(list(samples=samples,tries=tries))
}

Nsim<-10^4
samples<-AR(Nsim,fTildeOverG,runif,M)
empAccRate<-Nsim/samples$tries #0.5143768
c<-M*empAccRate #0.03647778, so K=1/c=27.41395
hist(samples$samples,freq=F)
curve(fTilde(x)/c,add=T,col=4)
acf(samples$samples)

cNum<-integrate(fTilde,0,1) #0.03681554 with absolute error < 1e-05
