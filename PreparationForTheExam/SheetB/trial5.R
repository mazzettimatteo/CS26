#2.8 4.1

#2.8
#a
Nsim<-10^4
U<-runif(Nsim)
Xp<-4*sqrt(-2*log(1-U))
hist(Xp,freq=F)
#b
Z1<-rnorm(Nsim)
Z2<-rnorm(Nsim)
Xz<-sqrt(Z1^2+Z2^2)
hist(Xz,freq=F)
#c
hist(Xp,freq=F)
hist(Xz*4,add=T,freq=F,col=4)

#4.1
h<-function(x) exp((-x^2)/2 +2)*gamma(1/2)/sqrt(pi)
h.f<-function(x) h(x)*dt(x,1)
curve(h,-15,15)
curve(h.f,-15,15)
integrate(h.f,-Inf,Inf) #3.865633 with absolute error < 2.8e-06

IS<-function(n){
  x_i<-rnorm(n,0,sqrt(9))
  weight<-dt(x_i,1)/dnorm(x_i,0,sqrt(9))
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
est<-cumsum(vals)/(1:Nsim)
est[Nsim] #3.814825
err<-sqrt(cumsum((vals-est)^2))/1:Nsim
err[Nsim] # 0.0562081

plot(est,type='l')
lines(est+2*err,col=4)
lines(est-2*err,col=4)
