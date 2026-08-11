rm(list=ls())

#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
### This session will exemplify how one can simulate from 
### a Markov chain
### in both DISCRETE and continuous cases
### of the state space
#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@

# Simulation of Markov Chains: --------------------

# * Toy example #01: discrete state space ---------

#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
# Markov Chain simulation on a discrete state space
# with only two states
# script_S={1,2}
#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@

script_S <- c(1,2)        # discrete state space

# Two main ingredients: (1) start (2) transition ----

# (1) start ----
x_0 <- 2 ## starting value of the chain

## [from a degenerate distribution with mass 1 at state s=2]

# if I have to write a starting distribution degenerate at s=2 [skip this line at the beginning]
mu <- c(0,1)

# (2) transition ----

alpha <- 0.2      # setting up the TPM (Transition Probability Matrix)
beta <- 0.5
tpm <- matrix(c(1-alpha,alpha,beta,1-beta),nrow=2,byrow=T)
tpm             #  [end of] setiting up the TPM (Transition Probability Matrix) 
P <- tpm

# check it is a tpm? 

# Now that we have set up the 2 ingredients of the Markov Chain
# we can start simulating the initial states 
# (a finite portion of the entire path) of the stochastic process

# Simulating the initial portion of the entire realization of the stochastic process ----

# Let us start the chain from a degenerate initial distribution at X_0=1
nsample <- 10 # [increase the number of simulations]
#nsample <- 2000
#nsample <- 200000 

chain <- rep(NA,nsample+1) # vector that will store
                           # all the simulated values
# chain[1] <- x_0
chain[1] <- sample(x=script_S,size=1,prob=mu)

# starting value x_0 assigned to chain[1]
t <- 1

chain
# set.seed(123)
chain

t <- 1
for(t in 1:nsample){
  chain[t+1]<-sample(x=script_S,size=1,prob=tpm[chain[t],])
  #   print(chain)
}

mu
x_0
tpm
length(chain)
script_S
chain



# What does come out from the functionals of the empirical distribution i.e. from the summaries of the many realitations? ---- 
# Is it a random result which looks stabilizing/converging to a (a.s. degenerate) limit? ----

chain
#plot(chain,ylim=c(0,4))
plot(0:(length(chain)-1),chain,ylim=c(0,4),type="b",pch=16,lty=3,main="trace plot odf the Markov Chain",xlab="t (time index)",ylab=expression(X[t]))
# 

table(chain)
prop.table(table(chain))

#chain

mean(chain)
mean(chain==1)

# Some magic distribution plays a role for this limit ..... ---- 
# [1] it has to do with the notion of stationarity of a stochastic process 
# [2] it has to do with the notion of invariant distribution w.r.t. a transition [rule/matrix/kernel]

# sum(pi_star*c(1,2))

tpm
# try to set x_0=1 and nsample=1
# and compare the final result of mean(chain)
# with the case where x_0=2 and nsample=1 ....

# .... elaborate appropriate comments 


### Now let us start providing some evidence of 
### the **stability** of the behaviour of the initial stream 
### of one finite portion of the sample path 
### of the Markov chain of suitable length

nsample<-200 #  length of the initial part of the sample path 
#  of our Markov chain (stochastic process) 

chain<-rep(NA,nsample+1) # vector that will hold
# all the simulated values

# Let us start from x_0=1

x_0 <- 1
chain[1]<-x_0             # starting value x_0 assigned to chain[1]
for(t in 1:nsample){
  chain[t+1]<-sample(script_S,size=1,prob=tpm[chain[t],])
}

mean(chain)       # our first example of empirical mean [h(x)=x]
mean(chain==2)    # our second example of empirical mean [h(x)=I_{1}(x)]
table(chain)      
prop.table(table(chain))



# Let us start the chain from another value x_0=2 ----

x_0 <- 2
chain[1]<-x_0             # starting value x_0 assigned to chain[1]
for(t in 1:nsample){
  chain[t+1]<-sample(script_S,size=1,prob=tpm[chain[t],])
}

mean(chain)       # our first example of empirical mean [h(x)=x]
mean(chain==2)    # our second example of empirical mean [h(x)=I_{1}(x)]
table(chain)      
prop.table(table(chain))

# we experienced **approximately** the same empirical mean no matter what is the initial POINT we start the chain from!! [initial distribution can be regarded as and is in fact degenerate at that point!!]

# Let us look at the stabilization of the empirical mean as long as the number of sampled states increases

tpm
runningmeans <- cumsum(chain)/(1:length(chain))
plot(1:length(chain),runningmeans)
title(main="stabilization of the running means")
runningmeans[length(runningmeans)]


# Let us look at the stabilization of the empirical mean of the indicator function of state s=1 (relative frequency) as long as the number of sampled states increases ----

state <- 1
runningmeans <- cumsum(chain==state)/(1:length(chain))
plot(1:length(chain),runningmeans)
title(main="stabilization of the running relative frequencies \n of occurrence of state 1")
runningmeans[length(runningmeans)]




mu <- c(0,1)
mu <- c(1,0)

mu
tpm
# is mu invariant w.r.t. P=tmp ?

t(mu)%*%tpm # distribution [marginal] of X_1 
(t(mu)%*%tpm)%*%tpm # distribution [marginal] of X_2
((t(mu)%*%tpm)%*%tpm)%*%tpm  # distribution [marginal] of X_3

# keep going ....

t(mu)%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm
t(mu)%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm

t(mu)%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm

tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm


mu <- t(mu)%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm

mu%*%tpm

mu
mu%*%tpm

prop.table(table(chain))

tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm

mu
tpm
# is mu invariant w.r.t. P=tmp ?

# no it is not 

# any other guess now? 

# is there some proposal for mu_star so that t(mu_star)%*%tpm == t(mu_star)

mu <- c(t(mu)%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm)
mu
tpm
t(mu)%*%tpm

# now let us compare this value with the following entries 
# and try to interpret what is going on 

tpm                                       # 1-step transition probability matrix 
tpm%*%tpm                                 # 2-step transition probability matrix 
tpm%*%tpm%*%tpm                           # 3-step transition probability matrix 
tpm%*%tpm%*%tpm%*%tpm
tpm%*%tpm%*%tpm%*%tpm%*%tpm
tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm
# ...
tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm

# approximately 
P_power_limit <- tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm%*%tpm

mu_special <-  P_power_limit[1,]
mu_special
t(mu_special)%*%tpm
t(mu_special)%*%tpm%*%tpm

# Can I make the Markov chain stationary since the beginnig? (How?) ----

t(tpm)
eigen(t(tpm))
eigen(t(tpm))$vectors[,1]

pi_star <- eigen(t(tpm))$vectors[,1]/sum(eigen(t(tpm))$vectors[,1])
pi_star


t(pi_star)%*%tpm
# pi_star <- eigen(t(tpm))$vector[,1]/sum(eigen(t(tpm))$vector[,1])

# start from the limiting distribution 
pi <- mu <- c(0.7142857, 0.2857143) # initial distribution at time 0  i.e. of X_0

pi <- P_power_limit[1,] # ... indeed approximately "limit"

matrix(pi,nrow=1)%*%tpm             #  distribution at time 1  i.e. of X_1
matrix(pi,nrow=1)%*%tpm%*%tpm       #  distribution at time 2  i.e. of X_2

matrix(pi,nrow=1)%*%tpm%*%tpm%*%tpm
t(tpm)%*%pi_star # 


#### P_power_limit <- .....
pi_star <- P_power_limit[1,]
# for the analytic approach for determining this solution see 
# the document 2024-Stationary-distribution-finite-state.pdf






# * Toy example #02: continuous state space --------------------


#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
# Markov Chain simulation on a continuous state space
# AR(1) process [random walk as a particular case with rho=1]
#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@

# Simulation of an AR(1): look at the "stable" random behaviour of the trajectory ----
# We assume [1] and [2]:
# [1] X_{t+1} = rho * X_{t} + B_{t+1}

# [2] B_1,...,B_{t+1} i.i.d. N(0,1)

# [1]+[2] ==> X_{t+1} ~ N(rho*X_{t},sd=1)

set.seed(123)
mcsize <- 2000

# Setup of the Markov transition kernel corresponding 
# to the distribution of X_{t+1}|X_{t}=present

rho <- 0.99
# rho <- 0.999
rho <- 1.001
# rho  <-  1.002
rho <- 0.7

starting_point <- present <- 100
# starting_point <- present <- 0
chain <- c(starting_point)
for(i in 1:mcsize){
  
  # future <- rnorm(1,mean=0.2*present,sd=sqrt(1))
  # future <- rnorm(1,mean=present)
  # future <- rnorm(1,mean=1.05*present)
  # future <- rnorm(1,mean=2*present)
  
  # try alternative kernels depending on rho
  # rho <- 0.9
  
  future <- rnorm(1,mean=rho*present,sd=sqrt(1))
  chain <- c(chain,future)
  present <- future
  
  # print(present)
  
}


# 

# initialization of the chain at time t=0

# loop for sequential updating from present to the next future time 
# transition kernel (updating) 
# made of a gaussian random draw where the gaussian distribution
# has a mean depending on the present state

print(present)

# final print of the realization of the path up to time t (t=mcsize)
# (realization of the initial portion of the chain)

plot(chain)

plot(chain,type="b")
iterationvec <- seq(1,length(chain))
plot(iterationvec,chain,type="l",main="Trace plot", sub="AR(1) - Random walk",xlab="t",ylab="chain state at time t")


hist(chain,freq=F,n=10)
# hist(chain,freq=F,n=100)
lines(density(chain))
# hist(chain,freq=F,xlim=c(-4,4))

hist(chain[500:mcsize],freq=F,n=10)
# hist(chain,freq=F,n=100)
lines(density(chain))
# hist(chain,freq=F,xlim=c(-4,4))

curve(dnorm(x,mean=0,sd=1/sqrt(1-rho^2)),col="red",add=T)

mean(chain)

plot(chain[1:200])
mean(chain[25:mcsize])


0

sd(chain)
sd(chain[500:mcsize])
1/sqrt(1-rho^2)

# if we want to improve approximation try to remove the inital part of the markov chain 
# which could have been started too far away from the "center of stability" also called "stationary region"
# [thanks Laura!]
mean(chain[500:mcsize])
sd(chain[500:mcsize])

# 

acf(chain)
acf(chain)$acf[2]

# This continuous case example teaches us that things can go well eventually when n increases .... but not necessarily .... the final stability/stationary properties depend on ... what? 

# .... fill the gap

# Redo the AR(1) simulation with a value rho <- 1.001 ----
# If you redo the AR(1) simulation with a value rho <- 1.001you get a completely different (non stationary) type of behaviour  ----
# for which you cannot exploit simulations for approximating quantities of interest  ----



# (left-over code chunck) ----
P <- tpm

mu <- c(0,1)

t(mu)%*%P
t(mu)%*%P%*%P
t(mu)%*%P%*%P%*%P
t(mu)%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P

t(mu)%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P%*%P

# hence P%*%P is the 2-step transition probability matrix

P%*%P

mu_star <- P_power_limit[1,]
t(mu_star)%*%P
(t(mu_star)%*%P)%*%P

P <- tpm

eigen(t(P))
eigen(t(P))$vectors
eigen(t(P))$vectors[,1]
pi <- mu <- eigen(t(P))$vectors[,1]/sum(eigen(t(P))$vectors[,1])

# theoretical expectation with respect to mu

sum(mu*c(1,2))

mean(chain)
pi
pi%*%tpm
pi%*%tpm%*%tpm%*%tpm

