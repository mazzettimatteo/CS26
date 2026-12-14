#3.1 #1.5 #4.3 #5.1

#3.1
fTilde<-function(x) exp(-(x^2))/((1+x^2)^2)
fTildeOverG<-function(x) fTilde(x)/dt(x,df=3)
curve(fTildeOverG,from=-20,to=20)
M<-optimize(fTildeOverG,interval=c(-10,10),maximum=T)$objective
M #2.720699



AR<-function(n,fOverG,rg,m){
  samples<-rep(NA,n)
  trials<-0
  for(i in 1:n){
    done<-F
    while(!done){
      trials<-trials+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)){
        samples[i]<-y
        done<-T
      }
    }
  }
  return(list(samples=samples,trials=trials))
}

rg<-function(n) rt(n,df=3)

Nsim<-10^4
x<-AR(Nsim,fTildeOverG,rg,M)
empAccRate<-Nsim/x$trials #0.4065206
K<-empAccRate*M # 1.10602
hist(x$samples,freq=F)

integralRes<-integrate(fTilde,lower=-Inf,upper=+Inf) 
kFromIntegrate<-integralRes$value #1.100807
curve(fTilde(x)/kFromIntegrate,col="blue",from=-10,to=10)
curve(fTilde(x)/K,col="red",add=T,from=-10,to=10)

acf(x$samples)



#1.5
Nsim<-10^4
U<-runif(Nsim)
X<-(1+log(-(10/7)*log(1-U)))/2 ##errore nel calcolo dell'inversa
hist(X,freq=F)
###da aggiungere per chiarezza
f<-function(x) 1-exp(-0.7*(exp(2*x -1))) #errata sempre per il calcolo dell'inversa
curve(f,add=T,col=4)


#4.3
h<-function(x) sqrt(1+x)
h.f<-function(x) h(x)*dexp(x,3)
curve(h,0,30)
curve(h.f,0,30)
integrate(h.f,lower=0,upper=Inf) #1.147022 with absolute error < 4.4e-05

IS<-function(n){
  x_i<-rexp(n)
  weight<-dexp(x_i,3)/dexp(x_i)
  return(h(x_i)*weight)
}
Nsim<-10^4
vals<-IS(Nsim)
estimates<-cumsum(vals)/(1:Nsim)
estimates[Nsim] # 1.148871
error<-sqrt(cumsum((estimates-vals)^2))/(1:Nsim)
error[Nsim] #[1] 0.009231539

plot(estimates,type='l')
lines(estimates+2*error,col=4)
lines(estimates-2*error,col=4)

#5.1
SuppX<-seq(0,50)
r<-4.5
p<-0.4

massFunc<-function(x,r,p){
  (gamma(x+r)/(gamma(r)*factorial(x)))*(p^r)*((1-p)^x)
}
probs<-massFunc(SuppX,r,p)

rnegbin<-function(n,probs,supp){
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
samples<-rnegbin(Nsim,probs,SuppX)
par(mfrow=c(1,2))
hist(samples,freq=F)
hist(rnbinom(Nsim,r,p),freq=F)
