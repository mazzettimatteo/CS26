### Question 4
N <- 10
p <- 0.5
x <- seq(0,50)

### Inverse Transform
probs <- dnbinom(x=x,size=N,prob=p)

rnegbin <- function(n,probs,x){
  values <- rep(NA,n)
  Probs <- cumsum(probs)
  for(i in 1:n){
    u <- runif(1)
    j <- 1
    while(u>Probs[j]) j <- j+1
    values[i] <- x[j]
  }
  return(values)
}

Nsim <- 10^4
sam <- rnegbin(Nsim,probs,x)
hist(sam)
hist(rnbinom(Nsim,N,prob=p),add=T,col=4)