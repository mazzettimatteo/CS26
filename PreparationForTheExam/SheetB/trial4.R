#1.4 #2.7# 4.10

#1.4
Nsim<-10^4
U<-runif(Nsim)
X<- 1-2*log(-log(U))
hist(X,freq=F)
Fx<-quote(exp(-exp(-(x-1)/2)))
fx<-D(Fx,"x")
f<-function(x) eval(fx)
curve(f,add=T,col=6)

#2.7
#a
Nsim<-10^4
U<-runif(Nsim)
Xp<-5*sqrt(-log(1-U))
hist(Xp,freq=F)
#b
E<-rexp(Nsim)
Xe<-sqrt(E)
hist(Xe,freq=F)
#c
par(mfrow=c(1,2))
hist(Xp,freq=F)
hist(Xe*5,freq=F)

#4.10
h<-function(x) sqrt(x)
h.f<-function(x) h(x)*dbeta(x,4,2)
curve(h,0,1)
curve(h.f,0,1)
integrate(h.f,0,1) #.8080808 with absolute error < 2.9e-09

IS<-function(n){
  x_i<-rbeta(n,2,2)
  weight<-dbeta(x_i,4,2)/dbeta(x_i,2,2)
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
est<-cumsum(vals)/1:Nsim
est[Nsim] #0.8114234
err<-sqrt(cumsum((vals-est)^2))/1:Nsim
err[Nsim] #0.007379824
plot(est,type='l')
lines(est+2*err,col=10)
lines(est-2*err,col=10)
