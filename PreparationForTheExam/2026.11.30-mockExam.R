#Es1 PIT
Nsim<-10^4
U<-runif(Nsim)
X<-(1/2)*log(1- log(1-U)/sqrt(2) )

hist(X, freq=F)


#Es2 
#A)
Nsim<-10^4
U<-runif(Nsim)
X<- 3-sign(U-(1/2))*log(1-2*abs(U-(1/2)))
hist(X,freq=F)
#B)
lambda1<-4 #chosen by me, the relationship should work for all lambda1,lambda2
lambda2<-2
E1<-rexp(Nsim,lambda1)
E2<-rexp(Nsim,lambda2)
Y<- lambda1*E1-lambda2*E2
hist(Y)
#C)
par(mfrow=c(1,2))
hist(Y,freq=F)
hist(X-3,freq=F)

