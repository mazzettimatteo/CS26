#Ex. 2.18

#A
#first define f, g and the ratio (fx / dnorm, the s.gaussian)
fx <- function(x){ #unnormalized f, so f tilde
  exp(-x^2/2)*(sin(6*x)^2 + 3*(cos(x)^2)*(sin(4*x)^2)+1)
}
fx.over.g <- function(x){
  fx(x)/dnorm(x)
}

#start with plotting in small values, [-10, 10] then visualize and restrict the area we're interested in. 
#For a standard gaussian the values are between [-3,3]

m <- optimize(fx.over.g, interval=c(-6,6),maximum = T)$objective #this actually is M.tilde. In optimize start firstly with a larger interval

curve(fx.over.g, -10,10) #plot of the ratio f/g, the line y=m is the upper bound to this graph (if such m doesn't exist => ERROR)
curve(fx,-6,6, ylim=c(-1,7))
curve(m*dnorm(x),-6,6, col="red",add=T) #the candidate distribution (times m) should look as an upper bound for f
curve(15*dnorm(x),-6,6, col="blue",add=T) #here we eyeballed 15, its not the best but it works

#B
AR.sampling <- function(n, f, g, rg, m, report=TRUE){ #general AR algorithm implementation
  x <- rep(0,n)
  tries <- 0
  for(i in 1:n){
    done <- FALSE
    while(!done){
      tries <- tries+1
      y <- rg(1)
      u <- m*runif(1)
      if(u< (f(y)/g(y))) done <- TRUE
    }
    x[i] <- y
  }
  if (report) cat("Performed", tries, "attempts to get", n, "(pseudo)random numbers from density f")
  return(list(x=x,tries=tries))
}

n <- 2500
x <- AR.sampling(n,f=fx,g=dnorm,rg=rnorm,m=m)
#x is a list of pairs, x$x are the samples

#C 
#pay attention! here, norm.c = 1/k from the lectures
#see also curve() command below: we use f/norm.c and not fnorm.c so indeed, norm.c=1/k
emp.a.rate<-n/x$tries #empirical acceptance rate
norm.c <- m*(n/x$tries) #normalizing constant to transform ftilde into f
norm.c
hist(x$x, freq=F, breaks=30)
curve(fx(x), c(-6,6), add=T, col="red") #plot f tilde
curve(fx(x)/norm.c,c(-6,6),add=T,col="blue") #plot normalized f

acf(x$x) #checks if samples are i.i.d.