rm(list=ls())

# last update: 19 December 2025

# Summary: random-walk Metropolis Hastings MCMC ----
# in this code we implement a toy example of 
# Metropolis Hastings algorithm
# with a univariate target
# a random-walk type proposal using a uniform [-a,a] step
# by means of a general function which requires:
# - greekpi (the target density possibly up to a proportionality constant)
# - nsim  (number of MCMC simulations to be sampled from the Markov Chain)
# - initialstate (stating state)
# - a (tuning parameter of the random-walk proposal around the current state)


# computational trick to avoid overflow and remove the min(1,...) evaluation ----
# a different-but-equivalent  
# implementation of the acceptance/rejection auxiliary draw
# i.e. auxiliary Bernoulli experiment E_{t+1}
# with success probability alpha(x,y)
# by means of a draw of omega ~ unif[0,1]
# so that 
# E_{t+1}=1 
# <===>
# omega < alpha(x,y)
# <===>
# log(omega) < log(alpha(x,y))


target=function(x){
  # target object of mode "function"
dnorm(x,mean=2,sd=4)
}

curve(target(x),from=-12,to=16,col="red",lwd=3)

# function which implements th MH algorithm
# with RW proposal 
# for simulating 
# a Markov Chain with UNIVARIATE 
# invariant distribution "target"

# nsim - number of simulations 
# a - is a real positive tuning parameter 
# initialstate - is  the initial state
# greek pi - is a function corresponding to the target distribution which I would like to simulate from in order to approximate a quantity I=E_{greekpi}[h(theta)]

# MH algorithm with "Random Walk" proposal (RW)

mh1_rw_unif = function(nsim,initialstate,a,greekpi){

#=================             METROPOLIS-HASTINGS
#================= "approximate simulation" from greekpi(x)
#================= obtained though the simulation of a Markov Chain
#================= with "greekpi" as stationary distribution
#================= (RW proposal with uniform innovation)

#      tuning parameters: * a * set the support of the Uniform innovation in [-a,a]
#                         which is used to propose a new "candidate"
#                         [a must be a positive real]        
#                         

theta=rep(NA,nsim+1)

# initial state of the chain
theta[1]=initialstate

for(t in 1:nsim){

# x
x=theta[t]  # state of the chain at the current time t

# draw a candidate for the next/future state of the chain at time (t+1)
# y [Y_{t+1}]
thetaprop = x + runif(1,min=-a,max=a)

omega = runif(1,min=0,max=1)

# ACCEPT=(omega<min(c(greekpi(thetaprop)/greekpi(theta[t]),1)))
ACCEPT=(log(omega)<log(greekpi(thetaprop))-log(greekpi(theta[t])))

# (ACCEPT is an object of mode "logical" TRUE or FALSE) 
# Bernoulli event corresponding to the acceptance (TRUE) of the candidate
# otherwise rejection (FALSE)

?ifelse
theta[t+1] <- ifelse(ACCEPT,thetaprop,theta[t])
}

return(theta)
}



# Experience the effect on the simulation output obtained by changing
# (1) the starting state 
# (2) the tuning parameter a 
# Provide comments on the qualitative and quantitative effects 
# on the behaviour of the realized finite portion of the Markov Chain

target

set.seed(123)
starting_point <- 30 # INITIAL STATE 
# start far from the "center" of the target distribution 
#starting_point <- 0 # INITIAL STATE 
# start close to the "center" of the target distribution 

unifa=4  # TUNING PARAMETER
# use little medium large values of a 

sim1=mh1_rw_unif(nsim = 1000,initialstate = starting_point,a=unifa,greekpi = target)

plot(sim1,type="b",xlab="t",ylab=expression(theta[t]))
plot(sim1,type="b",xlab="t",ylab=expression(X[t]))
title(main="Trace plot of the Markov chain produced by means of MH with RW proposal")

abline(h=2)

sum((sim1[1:999]-sim1[2:1000])==0)

theta

# comments?
  
sum(sim1[2:1000]==sim1[1:999])/length(sim1)

# comments?

target
mean(sim1)               # what I am trying to approximate? E_{target}[X]

# comments?

sim1[1:50]
mean(sim1[-(1:50)])     # 
sim1[1]
unifa
plot(sim1[1:50],type="l")
plot(sim1[1:500],type="l")

par(mfcol=c(2,1))
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa))

title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))


var(sim1)/length(sim1)
sqrt(var(sim1)/length(sim1))

acf(sim1)

# now we change the value of a
unifa=2
# and the value on nsim

set.seed(1234)
sim1=mh1_rw_unif(nsim = 5000,initialstate = starting_point,a=unifa,greekpi = target)
length(sim1)

mean(sim1)

sum(sim1[2:5000]==sim1[1:4999])/length(sim1)

# The acf (mainly positive values, sometimes relatively high and close to the maximum [=1])
# has an impact on the approximation error 
# which is going to be larger than what we have in the i.i.d. case

plot(sim1[1:500],type="l")
plot(sim1,type="l")
acf(sim1)


# focus on the difficult point of estimating the approximation error ----
# not only estimating the inefficiency factor i.e. the ESS
# but also the asymptotic variance

sim1_with_burn_in <- sim1[-c(1:100)]

mean(sim1_with_burn_in)
var(sim1_with_burn_in)/length(sim1_with_burn_in)
sqrt(var(sim1_with_burn_in)/length(sim1_with_burn_in)) # **WRONG** evaluation of the approximation error in MCMC 

mean(sim1_with_burn_in)-1.96*sqrt(var(sim1_with_burn_in)/length(sim1_with_burn_in))
mean(sim1_with_burn_in)+1.96*sqrt(var(sim1_with_burn_in)/length(sim1_with_burn_in))

length(sim1_with_burn_in)

# estimate in a correct way the approximation error
# taking into account possible positive autocorrelations & the asymptotic variance

library(LaplacesDemon)
?MCSE
MCSE(sim1_with_burn_in)    # this is the function that you can use for etimating the approxiamation error i.e. the standard deviation of the sample mean of the siumulated values

ESS(sim1_with_burn_in)
length(sim1_with_burn_in)

# the following is the 
# appropriate evaluation of the approximation error in MCMC 
MCSE(sim1_with_burn_in)    

mean(sim1_with_burn_in)-1.96*MCSE(sim1_with_burn_in)
mean(sim1_with_burn_in)+1.96*MCSE(sim1_with_burn_in)

MCSE(sim1_with_burn_in)   
MCSE(sim1_with_burn_in,method="sample.variance")   
?MCSE
sqrt(var(sim1_with_burn_in)/ESS(sim1_with_burn_in))


acf(sim1)

mean(sim1_with_burn_in)-1.96*MCSE(sim1_with_burn_in,method="sample.variance")
mean(sim1_with_burn_in)+1.96*MCSE(sim1_with_burn_in,method="sample.variance")

# another way of **costly** estimating the approximation error ----
# is repeating i.i.d the whole MCMC approxiamation .....

nrep=1000
rec_mcmc_approx <- c()
for( j in 1:nrep){
  unifa=2
  sim1=mh1_rw_unif(5000,starting_point,unifa,target)
  rec_mcmc_approx <- c(rec_mcmc_approx,mean(sim1[-c(1:100)]))
}

# note that while each sim1 contains a finite portion of the Markov chain 
# the vector of nrep realizations from 
# mean(sim1)
# contains realizations from i.i.d. copies of empirical means

hist(rec_mcmc_approx)
mean(rec_mcmc_approx)
abline(v=2,lwd=2,col="red")
sqrt(mean((rec_mcmc_approx-2)^2))
# to be compared with 
MCSE(sim1_with_burn_in)
# and 
MCSE(sim1_with_burn_in,method="sample.variance")
# while 
sqrt(var(sim1_with_burn_in)/length(sim1_with_burn_in)) # it is way out too little


unifa=10  # ANOTHER VALUE OF THE TUNING PARAMETER unifa

sim1=mh1_rw_unif(5000,starting_point,unifa,target)

plot(sim1,type="l")

# SOME REMARKS

### let us have a look at the autocorrelations
acf(sim1)
help(acf)

par(mfrow=c(1,1))

acf(sim1)

# let us make sure that we understand what is an autocorrelation at lag h ----

# what are the following naive estimators? 

head(cbind(sim1[-1],sim1[-5000]))

cor(sim1[-1],sim1[-5000])
cor(sim1[-(1:2)],sim1[-(4999:5000)])

# abline(h=cor(sim1[-1],sim1[-5000]), lty=3)
# abline(h=cor(sim1[-(1:2)],sim1[-(4999:5000)]), lty=3)

str(acf(sim1))
acf(sim1)$acf
acf(sim1)$acf[1:3]

# acf(sim1)$acf[i] is the acf at lag h=(i-1) #
# in fact 
acf(sim1)$acf[1]
# correspond to lag h=0
acf(sim1)



sim1_with_burn_in <- sim1[-c(1:100)]
mean(sim1_with_burn_in)-1.96*MCSE(sim1_with_burn_in,method="sample.variance")
mean(sim1_with_burn_in)+1.96*MCSE(sim1_with_burn_in,method="sample.variance")

hist(sim1_with_burn_in,prob=TRUE)
curve(target,add=TRUE,col="red",lwd=2)



# graphical overview of the comparative performance ----
## check the COMPARATIVE PERFORMANCE 
## of alternative MH (random walk) algorithms 
## with uniform innovation 
## and different tuning step-length parameters

par(mfcol=c(2,1))
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa), xlab="t \n")
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations",xlab="t \n")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))

# # win.graph()
par(mfcol=c(1,1))
hist(sim1[500:length(sim1)],probability=T)
curve(target(x),from=-20,to=20,col="red",add=T)


unifa=10
sim1=mh1_rw_unif(5000,starting_point,unifa,target)
acf(sim1)

par(mfcol=c(2,1))
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa), xlab="t \n")
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations", xlab="t \n")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))







par(mfcol=c(1,1))
hist(sim1[500:length(sim1)],probability=T)
curve(target(x),from=-20,to=20,col="red",add=T)


unifa=1000
sim1=mh1_rw_unif(1000,20,unifa,target)

par(mfcol=c(2,1))
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa), xlab="t \n")
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations", xlab="t \n")
abline(2,0)

acf(sim1)

title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))

acf(sim1)

#library(help=LaplacesDemon)

unifa=2
sim1=mh1_rw_unif(5000,20,unifa,target)

par(mfcol=c(2,1))
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa), xlab="t \n")
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations", xlab="t \n")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))

unifa=10
sim1=mh1_rw_unif(5000,20,unifa,target)

par(mfcol=c(2,1))
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa), xlab="t \n")
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations", xlab="t \n")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))


# Moral of the story: with the first choice of a=0.2 
# we may need more than 500 iterations to access the 
# region of stationarity

# Moreover with the choice a=0.2 the 
# sample mean would be very much biased!!


# make a single picture of the comparative performance

par(mfrow=c(3,2))

unifa=0.2
sim1=mh1_rw_unif(5000,30,unifa,target)
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa))
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))
unifa=2
sim1=mh1_rw_unif(5000,30,unifa,target)
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa))
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))
unifa=10
sim1=mh1_rw_unif(5000,30,unifa,target)
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa))
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))







# make a single picture of the comparative performance
# and save it as a pdf file

mydir <- getwd()
pdf(paste(mydir,"2.pdf",sep="/"),width = 14, height = 7)

par(mfrow=c(3,2))

unifa=0.2
sim1=mh1_rw_unif(5000,30,unifa,target)
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa))
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))
unifa=2
sim1=mh1_rw_unif(5000,30,unifa,target)
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa))
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))
unifa=10
sim1=mh1_rw_unif(5000,30,unifa,target)
plot(sim1[1:100],type="l",main=paste("First 100 iterations - a =",unifa))
title(sub=paste("Mean estimate =",round(mean(sim1),4)," - RAW Variance estimate =",round(var(sim1),4)))
plot(sim1[500:length(sim1)],type="l",main="Removed/burnt the first 500 simulations")
abline(2,0)
title(sub=paste("Mean estimate =",round(mean(sim1[501:length(sim1)]),4)," - RAW Variance estimate =",round(var(sim1[501:length(sim1)]),4)))

dev.off()



# Appendix on simulating a Bernoulli trial by means of a uniform draw ----

# if you want to simulate an event which is TRUE
# with probability p (say p=0.2)
alpha <- p <- 0.2
# you can simulate a uniform random variable omega
omega <- runif(1)
# and then compute 
omega < p
log(omega) < log(p)

# alternatively, you can use a Bernoulli/LOGICAL 
# random draw
# with  probability alpha of acceptance/TRUE
alpha <- p <- 0.2
sample(c(TRUE,FALSE),prob=c(alpha,1-alpha),size=1)
# or 
as.logical(rbinom(1,prob=p,size=1))


omega <- runif(10000)

table(log(omega) < log(p))


# to simulate from a Bernoulli you can use also this

?rbinom
table(rbinom(n=10000,size=1,prob=p))

# 
# to simulate from a Bernoulli you can use also that
sample(c(0,1),prob=c(1-p,p))[1]
