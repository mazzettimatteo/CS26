#1
f<-function(x){
  (exp(-x^2 -1))/(pi*(1+log(x^2 +sqrt(2))))
}
fOverG<-function(x){
  f(x)/dt(x,df=5)
}
curve(fOverG, -10,10)
M<-optimize(fOverG,maximum=T,interval=c(-10,10))$objective

Nsim<-10^4 #number of samples we want
sampled<-NULL 
iters<-0 #total loop iterations
while(length(sampled)<Nsim){ #repeat untill we have Nsim samples
  u<-runif(1,min=0,max=M) #generate U~Unif(0,M)
  y<-rt(1,df=5) #generate a candidate Y~Studente(degree_of_freedom=5)
  if(u<=fOverG(y)){ 
    sampled<-c(sampled,y) #append sample
  }
  iters<-iters+1 #increase iters counter
}

measuredProb=Nsim/iters #estimate of the probability
k_f=measuredProb*M #calculate the normalizing constant for f

normalizedF<-function(x){
  f(x)/k_f
}

hist(sampled,freq=F)
curve(normalizedF,-10,10,add=T)
acf(sampled) 


#2
Nsim<-10^4
U<-runif(Nsim)
X<-(-3)*log(1/U -1)+7
hist(X,freq=F)


#4
NegBin<-function(x,n,p){ #P(X=x)
  (gamma(x+n)/(gamma(n)*factorial(x)))*(p^n)*(1-p)^x
}

max_x=100 #the support of x is {0,1,2,...} but for computational pourposes we stop at 100
probs<-NULL
suppX<-0:max_x

for(i in 1:(max_x+1)){ #because loops starts at 1 in R
  x<-suppX[i] #so suppX[1] is 0, suppX[2] is 1 and so on
  probs[i]<-NegBin(x,n=10,p=0.5) #probs is the pmf: probs[1] is P(X=1)
}
cumulativeProbs<-cumsum(probs)

Nsim<-10^4
samples<-numeric(Nsim)

for(j in 1:Nsim){
  u=runif(1)
  for(i in 1:(max_x+1)){ 
    if(u<=cumulativeProbs[i]){ #if u is in interval [p_i-1, p_i], which means u<=p_i
      samples[j]<-suppX[i] #then we have found the corrisponding value, determined by the support of X
      break
    }
  }
}

par(mfrow=c(1,2))
hist(samples,freq=F)
hist(rnbinom(Nsim,10,0.5), freq=F)


#3
h<-function(x) exp(-(x^2)+5)
curve(h,from=-15,to=15)
h.f<-function(x) h(x)*dcauchy(x)
curve(h.f,from=-15,to=15)
truth<-integrate(h.f,lower=-Inf,upper=Inf) #result with numerical integration

importanceSampling<-function(n){
  x<-rnorm(n,mean=0,sd=sqrt(15)) #generating x_i based on distribution g
  weight<-dcauchy(x)/dnorm(x,mean=0,sd=sqrt(15)) #weight is the ratio between f and g
  h.weight=h(x)*weight #h*f/g
  return(h.weight)
}

Nsim<-10^4
vals<-importanceSampling(Nsim) #summatory values before dividing them by n
estimates<-(cumsum(vals))/(1:Nsim)
mean(vals) #same as the last val of estimates, is our result
error<-sqrt(cumsum((vals-estimates)^2))/(1:Nsim) 

plot(estimates,type='l')
lines(estimates+2*error,col="blue") #the 2 comes from the CLT, is more or less the quantile 0.975, so the confidence bar is about 95%
lines(estimates-2*error,col="blue")

