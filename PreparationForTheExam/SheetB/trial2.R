#1.2
Nsim<-10^4
U<-runif(Nsim)
X<- 3*tan((U-0.5)*pi)-1
hist(X,freq=F)
#let's calculate the pdf of X using the derivative dunction D
Fx<-quote(0.5+(1/pi)*atan((x+1)/3))
fx<-D(Fx,"x")
massFunc<-function(x) eval(fx)
curve(massFunc,add=T,col=4)