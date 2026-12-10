#Exercise 3.4

h<-function(x) exp(-(x-3)^2/3)+exp(-(x-6)^2/2) 
curve(h,-5,10,col="red")
f2<-function(x) h(x)*dnorm(x) #integrand h*f
curve(f2,-5,5)
integrate(f2,-Inf,Inf) #result with numerical integration

#point a.
# It's a mathematical analysis exercise: useful but lengthy.
# Insights of the results: search for "Product of two normal DENSITIES"


#point b.
Nsim <- 10^3 
x=rnorm(Nsim) #generating x_i directly from f = N(0,1) (classic MC, no weights)
hn <- mean(h(x)) #MC estimate of E_f[h(X)] (strong LLN)
err <- mean((h(x)-hn)^2)/Nsim #estimated VARIANCE of the estimator: take sqrt() to get the standard error

#point c.
Nsim <- 10^3
x <- runif(Nsim,min=-8,max=-1) #the choice of g~Unif is not valid 'cause Supp(g) is not a subset of Supp(h x f) so the estimate is wrong
weit <- dnorm(x)/dunif(x,-8,-1) #weight is the ratio between f and g
hnIS <- mean(h(x)*weit) #IS estimate: mean of h*f/g
errIS <- mean((h(x)*weit-hnIS)^2)/Nsim #estimated variance of the IS estimator (sqrt for the standard error)

#let's enlarge the support of the Unif to get a closer result
Nsim <- 10^3
x <- runif(Nsim,min=-8,max=8) #now Supp(g) covers almost all the mass of h*f (outside [-8,8] it is ~0)
weit <- dnorm(x)/dunif(x,-8,8) #weight is the ratio between f and g
new_hnIS <- mean(h(x)*weit) #new IS estimate, close to the integrate() result
new_errIS <- mean((h(x)*weit-hnIS)^2)/Nsim #careful: it uses the OLD hnIS, it should be new_hnIS