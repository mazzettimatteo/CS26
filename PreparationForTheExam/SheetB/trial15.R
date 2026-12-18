#1.9, 3.5, 5.5

#1.9
Nsim<-10^4
U<-runif(Nsim)
X<-sqrt(-18*log(1-U))
hist(X,freq=F)
Fx<-quote(1-exp((x^2)/-18))
fx<-D(Fx,"x")
f<-function(x) eval(fx)
curve(f,add=T,col=4)

#3.5
fTilde<-function(x) (1+x^2)*exp(-x^2)
fTildeOverG<-function(x) fTilde(x)/dnorm(x)
curve(fTilde,-10,10)
curve(fTildeOverG,-10,10)
M<-optimize(fTildeOverG,maximum=T,interval=c(-5,5))$objective #3.040694

AR<-function(n,fOverG,rg,m){
  samples<-rep(NA,n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-runif(1)
      y<-rg(1)
      if(u*m<=fOverG(y)) done<-T
      samples[i]<-y
    }
  }
  return(list(samples=samples,tries=tries))
}

Nsim<-10^4
X<-AR(Nsim,fTildeOverG,rnorm,M)
empAccRate<-Nsim/X$tries #0.8791982
K<-M*empAccRate #2.673372
hist(X$samples,freq=F)
curve(fTilde(x)/K,add=T,col=4)
acf(X$samples)

kFromIntegral<-integrate(fTilde,-Inf,Inf) #2.658681 with absolute error < 1.3e-06


#5.5
m<-18
n<-32
k<-12
SuppX<-seq(max(0,k-n),min(k,m))

massFunc<-function(x,m,n,k){
  choose(m,x)*choose(n,k-x)/choose(m+n,k)
}

probs<-massFunc(SuppX,m,n,k)

rhypergeom<-function(n,probs,supp){
  samples<-rep(NA,n)
  cumprobs<-cumsum(probs)
  for(i in 1:n){
    u<-runif(1)
    j<-1
    while(u>cumprobs[j]) j<-j+1
    samples[i]<-supp[j]
  }
  return(samples)
}

Nsim<-10^4
X<-rhypergeom(Nsim,probs,SuppX)
hist(X,freq=F)
hist(rhyper(Nsim,m,n,k),add=T,col=4,freq=F)
