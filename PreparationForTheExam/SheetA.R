#---------------------------SheetA---------------------------

##PIT exercises 1.x

#ex1.1
set.seed(11)
Nsim<-10^4
U<-runif(Nsim)
X<- 4-2*log(1/U -1)
hist(X,freq=F)

#ex1.2
set.seed(12)
Nsim<-10^4
U<-runif(Nsim)
X<- 2-3*log(-log(U)) 
hist(X)

#ex1.3
set.seed(13)
Nsim<-10^4
U<-runif(Nsim)
X<-4*(-log(1-U))^(1/3)
hist(X,freq=F)

#ex1.4
set.seed(14)
Nsim<-10^4
U<-runif(Nsim)
X<- log(1-0.5*log(1-U))/3
hist(X,freq=F)

#ex1.5
set.seed(15)
Nsim<-10^4
U<-runif(Nsim)
X<-2/((1-U)^(1/5))-2
hist(X,freq=F)


##General Transformation Methods exercises 2.x

#ex2.1
set.seed(21)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<- 5-2*sign(U-0.5)*log(1-2*abs(U-0.5))
hist(Xpit,freq=F)
#b)
E1<-rexp(Nsim)
E2<-rexp(Nsim)
Xexp<-E1-E2
hist(Xexp,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xexp,freq=F)
hist(0.5*Xpit-(5/2), freq=F)

#ex2.2
set.seed(22)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-4+2*tan(pi*(U-0.5))
hist(Xpit,freq=F)
#b)
Z1<-rnorm(Nsim)
Z2<-rnorm(Nsim)
Xcau<-Z1/Z2
hist(Xcau,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xpit,freq=F)
hist(2*Xcau+4,freq=F)

#ex2.3
set.seed(23)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-3+4*log(U/(1-U))
hist(Xpit,freq=F)
#b)
E1=rexp(Nsim)
E2=rexp(Nsim)
Xexp<-log(E1/E2)
hist(Xexp,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xpit,freq=F)
hist(4*Xexp+3,freq=F)

#ex2.4
set.seed(24)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-5+3*qnorm(U)
hist(Xpit,freq=F)
#b)
U1<-runif(Nsim)
U2<-runif(Nsim)
Z1<-sqrt(-2*log(U1))*cos(2*pi*U2)
Z2<-sqrt(-2*log(U1))*sin(2*pi*U2)
par(mfrow=c(1,2))
hist(Z1,freq=F)
hist(Z2,freq=F)
#c)
par(mfrow=c(1,4))
hist(Z1,freq=F)
hist(Z2,freq=F)
hist((1/3)*Xpit-(5/3),freq=F)
hist((-1/3)*Xpit+(5/3),freq=F)

#ex2.5
set.seed(25)
#a)
Nsim<-10^4
U<-runif(Nsim)
Xpit<-(-1/3)*log(1-U)
hist(Xpit,freq=F)
#b)
Z1<-rnorm(Nsim)
Z2<-rnorm(Nsim)
Xnorm<-(Z1^2 + Z2^2)/2
hist(Xnorm,freq=F)
#c)
par(mfrow=c(1,2))
hist(Xnorm,freq=F)
hist(3*Xpit,freq=F)



##AR exercises 3.x

#ex3.1
par(mfrow=c(1,1))

fTilde<-function(x){
  exp(-(x^2)/2)/(1+(x^2))
}
fTildeOverG<-function(x){
  fTilde(x)/dt(x, df=5)
}
curve(fTilde,-100,100,col="blue")
curve(fTildeOverG,-100,100,add=T,col="red")

mTilde<-optimize(fTildeOverG,interval =c(-10,10),maximum=T)$objective

rg<-function(x){
  rt(x,df=5)
}

AR<-function(nsim,fOverG,rg,m){
  x<-rep(0,nsim)
  tries<-0
  for(i in 1:nsim){
    done<-FALSE
    while(!done){
      tries<-tries+1
      y<-rg(1)
      u<-m*runif(1)
      if(u<=fOverG(y)){
        done<-TRUE}
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

Nsim=10^4
x=AR(Nsim,fTildeOverG,rg,mTilde) 
tries=x$tries
hist(x$samples,freq=F,breaks=30)

empAccRate=Nsim/tries
K_ar=empAccRate*mTilde #normailizing constant for fTilde
integralRes=integrate(fTilde,lower=-Inf,upper=Inf)
K_int=integralRes$value

curve(fTilde(x)/K,add=T,col="blue")
acf(x$samples)

#ex3.2
library(extraDistr)#install.packages("extraDistr")

Nsim<-10^4

fTilde<-function(x){
  exp(-abs(x))/sqrt(1+(x^2))
}
fTildeOverG<-function(x){
  fTilde(x)/dlaplace(x,mu=0,sigma=2)
}
rg<-function(x){
  rlaplace(x,mu=0,sigma=2)
}

curve(fTilde, col="blue",from=-100,to=100)
curve(fTildeOverG,col="red",from=-100,to=100,add=T)

mTilde=optimize(fTildeOverG,maximum = T,interval=c(-20,20))$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(0,n)
  tries<-0
  for(i in 1:n){
    done<-FALSE
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-TRUE
    }
    x[i]<-y
  }
  return (list(samples=x,tries=tries))
}

x<-AR(Nsim,fTildeOverG,rg,mTilde)
empAccRate<-Nsim/x$tries
K<-empAccRate*mTilde

hist(x$samples,freq=F,breaks=30)
curve(fTilde(x)/K,col="blue",add=T)
acf(x$samples)

#ex3.3
fTilde <- function(x){
  (x^(2.5)) * ((1-x)^(3.5))
}

fTildeOverG <- function(x){
  fTilde(x) / dunif(x, min = 0, max = 1)
}

curve(fTildeOverG, from = 0, to = 1)

mTilde <- optimize(fTildeOverG, interval = c(0, 1), maximum = TRUE)$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(1,n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

x<-AR(Nsim,fTildeOverG,runif,mTilde)
empAccRate<-Nsim/x$tries
K<-mTilde*empAccRate

hist(x$samples,freq=F,breaks=30)
curve(fTilde(x)/K,add=T,col="blue")

acf(x$samples)

#ex3.4
fTilde<-function(x){
  exp(-2*x)/(1+x^2)
}
fTildeOverG<-function(x){
  fTilde(x)/dexp(x)
}
curve(fTildeOverG,from=0, to=100)
mTilde<-optimize(fTildeOverG,interval=c(0,5),maximum = T)$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(1:n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

x<-AR(Nsim,fTildeOverG,rexp,mTilde)
empAccRate<-Nsim/x$tries
K<-empAccRate*mTilde

hist(x$samples,freq=F)
curve(fTilde(x)/K,from=0,to=5,add=T,col="blue")
acf(x$samples)

#ex3.5
fTilde<-function(x){
  (1+x^2)*exp(-(x^2)/2)
}
fTildeOverG<-function(x){
  fTilde(x)/dnorm(x,mean=0,sd=sqrt(2))
}
curve(fTildeOverG,from=-100,to=100)
mTilde<-optimize(fTildeOverG,interval=c(0,10),maximum=T)$objective

AR<-function(n,fOverG,rg,m){
  x<-rep(1:n)
  tries<-0
  for(i in 1:n){
    done<-F
    while(!done){
      tries<-tries+1
      u<-m*runif(1)
      y<-rg(1)
      if(u<=fOverG(y)) done<-T
    }
    x[i]<-y
  }
  return(list(samples=x,tries=tries))
}

rg<-function(x){
  rnorm(x,mean=0,sd=sqrt(2))
}

x<-AR(Nsim,fTildeOverG,rg,mTilde)
empAccRate<-Nsim/x$tries
K<-mTilde*empAccRate

hist(x$samples,freq=F)
curve(fTilde(x)/K,col="blue",add=T)
