#1.3
Nsim<-10^4
U<-runif(Nsim)
X<-2*((-log(1-U))^(2/3))
hist(X,freq=F)
Fx<-quote(1-exp(-(x/2)^(3/2)))
fx<-D(Fx,"x")
f<-function(x) eval(fx)
curve(f,add=T,col=4)

#2.6
#a
par(mfrow=c(1,2))
Nsim<-10^4
U<-runif(Nsim)
Xp<-2-3*log(-log(U))
hist(Xp,freq=F)
#b
E<-rexp(Nsim)
Xe<- -log(E)
hist(Xe,freq=F)
#c
par(mfrow=c(1,1))
hist(Xp,freq=F)
hist(Xe*3 +2,freq=F,add=T,col=4)

#4.9
h<-function(x) x^2
h.f<-function(x) h(x)*dlogis(x)
curve(f,-10,10)
curve(h.f,-10,10)
integrate(h.f,-Inf,Inf) #3.289868 with absolute error < 0.00014

IS<-function(n){
  x_i<-rt(n,df=3)
  weight<-dlogis(x_i)/dt(x_i,df=3)
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
est<-cumsum(vals)/(1:Nsim)
est[Nsim] #3.334525
err<-sqrt(cumsum((vals-est)^2))/(1:Nsim)
err[Nsim] #0.07356363
plot(est,type="l")
lines(est+2*err,col=4) 
lines(est-2*err,col=4)
