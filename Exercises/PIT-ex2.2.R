set.seed(1)

#PIT: from Unif to Logistic
Nsim<-10^4
U<-runif(Nsim) #U is uniform distrib. in (0,1)
mu<-0
beta<-1
XpitLogist<- (-beta*log((1/U)-1)+mu)
XrealLogist<-rlogis(Nsim,mu,beta)

par(mfrow=c(1,2))
hist(XpitLogist,freq=F)
curve(dexp(x),col="red",add=TRUE)
hist(XrealLogist,freq=F)
curve(dexp(x),col="red",add=TRUE)


#PIT: from Unif to Cauchy
mu<-1
sigma<-1
XpitCauchy<-tan((U-0.5)*pi)*sigma+mu
XrealCauchy<-rcauchy(Nsim,mu,sigma)
par(mfrow=c(1,2))
hist(XpitCauchy, freq=F)
hist(XrealCauchy, freq=F)

