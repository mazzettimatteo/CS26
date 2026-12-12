#Exercises: 1.1, 2.4, 4.7

#ex1.1
Nsim<-10^4
U<-runif(Nsim)
X<- -5*log((1/U)-1)-2
hist(X,freq=F)

#ex2.4
#a
Nsim<-10^4
U<-runif(Nsim)
Xpit<- -3+2*qnorm(U)
hist(Xpit,freq=F)
#b
U1<-runif(Nsim)
U2<-runif(Nsim)
Xunif<-sqrt(-2*log(U1))*cos(2*pi*U2)
hist(Xunif,freq=F)
#c
par(mfrow=c(2,2))
hist(Xpit,freq=F)
hist(-2*Xunif-3,freq=F)
hist(2*Xunif-3,freq=F)
hist(rnorm(Nsim,-3,sd=sqrt(4)))


#ex4.7
par(mfrow=c(1,1))
h<-function(x) 2*(x^2)*log(1+x)
h.f<-function(x) h(x)*dexp(x,rate=2)
curve(h,from=0,to=15)
curve(h.f,from=0,to=15)
integrate(h.f,lower=0,upper=Inf) #0.8613286 with absolute error < 7.4e-05

IS<-function(n){
  x_i<-rexp(n)
  weight<-dexp(x_i,rate=2)/dexp(x_i)
  return(h(x_i)*weight)
}

Nsim<-10^4
vals<-IS(Nsim)
estimateIS<-cumsum(vals)/(1:Nsim)
estimateIS[Nsim] #0.8573996
error<-sqrt(cumsum((vals-estimateIS)^2))/(1:Nsim)
error[Nsim] #0.008843952
plot(estimateIS,type="l")
lines(estimateIS+2*error,col=4)
lines(estimateIS-2*error,col=4)

MC<-function(n){
  x_i<-rexp(n,rate=2)
  return(h(x_i))
}
valsMC<-MC(Nsim)
estimateMC<-cumsum(valsMC)/(1:Nsim)
estimateMC[Nsim] #0.9629899
errorMC<-sqrt(cumsum((valsMC-estimateMC)^2))/(1:10^4)
errorMC[Nsim] # 0.03567579
plot(estimateMC,type="l")
lines(estimateMC+2*errorMC,col=4)
lines(estimateMC-2*errorMC,col=4)
