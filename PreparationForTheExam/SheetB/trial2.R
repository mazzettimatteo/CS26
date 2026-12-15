#1.2
Nsim<-10^4
U<-runif(Nsim)
X<- 3*tan((U-0.5)*pi)-1
hist(X,freq=F)
#let's calculate the pdf of X using the derivative procedure D
Fx<-quote(0.5+(1/pi)*atan((x+1)/3))
fx<-D(Fx,"x")
massFunc<-function(x) eval(fx)
curve(massFunc,add=T,col=4)


#2.5
#a
Nsim<-10^4
U<-runif(Nsim)
Xpit<- -log(1-U)/0.4
hist(Xpit,freq=F)
#b
Z1<-rnorm(Nsim)
Z2<-rnorm(Nsim)
Xz<-(Z1^2 + Z2^2)/2
hist(Xz,freq=F)
#c
par(mfrow=c(1,2))
hist(Xpit,freq=F)
hist(10*Xz/4,freq=F)


#4.8
par(mfrow=c(1,1))
h<-function(x) exp(-x^2)
h.f<-function(x) h(x)*dunif(x,0,4)
curve(h,-2,2)
curve(h.f,-2,2)
integrate(h.f,lower=-2,upper=2) #0.2205203 with absolute error < 2.4e-15

IS<-function(n){
  x_i<-rnorm(n)
  weight<-dunif(x_i,0,4)/dnorm(x_i)
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
estimate<-cumsum(vals)/(1:Nsim)
estimate[Nsim] # 0.2217776
error<-sqrt(cumsum((vals-estimate)^2))/(1:Nsim)
error[Nsim] # 0.002537277
plot(estimate,type='l')
lines(estimate+2*error,col=4)
lines(estimate-2*error,col=4)