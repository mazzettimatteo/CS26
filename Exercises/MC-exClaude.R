#Consider the integral I from -Inf to +Inf of cos(x)*e^{(x^2)/-2}.
#Note that the density of gaussian N(mu=m,standard deviation=s) is (1/sqrt(2*pi*s)) * e^{(-(x-m)^2)/(2*(s)^2)} 
#So f=N(0,1); we need to multiply and divide the integral for 1/sqrt(2*pi)


h<-function(x) sqrt(2*pi)*cos(x)
h.f<-function(x) h(x)*dnorm(x)
integrate(h.f,lower=-Inf,upper=Inf)

MC<-function(n){
  x_i<-rnorm(n)
  return(h(x_i))
}
Nsim<-10^4
vals<-MC(Nsim)
estimates<-cumsum(vals)/(1:Nsim)
estimates[Nsim]
error<-sqrt(cumsum((estimates-vals)^2))/(1:Nsim)
error[Nsim]

plot(estimates,type='l')
lines(estimates+2*error,col=4)
lines(estimates-2*error,col=4)






