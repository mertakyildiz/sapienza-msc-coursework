rm(list=ls())

# BM 2025-2026 # Lecture week #04 -----------------------------------------

# last update: 2025-10-20

# Simulation from the joint distribution  ---------------------------------
# by means of marginal and conditional simulations

# Simulation of a single random vector (theta,Y) from the Bayesian Model Setup  --------------------------------------
# Bayesian Model setup (theta,Y) ~ j(theta,y)=pi(theta)f(y|theta)

my_prior_a <- 2
my_prior_b <- 2

N <- 20
set.seed(123)
theta <- rbeta(n=1, shape1 = my_prior_a, shape2 = my_prior_b)
theta[1]
y <- rbinom(n=1,size=N,prob=theta[1])
y[1]

cbind(theta,y)

# Simulation i.i.d. of three random vectors (theta_i,Y_i) from BMS --------
# repeat the simulations nrep=3 times

N <- 20
num_rep <- 3
set.seed(123)
theta <- rep(NA,num_rep)
y <- rep(NA,num_rep)

cbind(theta,y)


theta[1] <- rbeta(n=1, shape1 = my_prior_a, shape2 = my_prior_b)
theta[1]
y[1] <- rbinom(n=1,size=N,prob=theta[1])
y[1]

cbind(theta,y)

theta[2] <- rbeta(n=1, shape1 = my_prior_a, shape2 = my_prior_b)
theta[2]
y[2] <- rbinom(n=1,size=N,prob=theta[2])
y[2]

cbind(theta,y)

theta[3] <- rbeta(n=1, shape1 = my_prior_a, shape2 = my_prior_b)
temp <- theta[3] 
y[3] <- rbinom(n=1,size=N,prob=theta[3])
# y[3]
theta[3] <- NA

cbind(theta,y)
# What is the distribution of Y[3] which yielded Y[3]=y[3]? 



# Simulation i.i.d. of 30000 random vectors (theta_i,Y_i) from BMS --------
# to repeat the simulation nrep=30000 times
# we can put it the same code as above 
# into a for(...) loop structure

# Initialization of the matrix holding 30000 i.i.d. simulations
# for the random vector

N <- 20
num_rep <- 30000
set.seed(123)

theta <- rep(NA,num_rep)
y <- rep(NA,num_rep)

head(cbind(theta,y))

for(i in 1:num_rep){
theta[i] <- rbeta(n=1, shape1 = my_prior_a, shape2 = my_prior_b)
y[i] <- rbinom(n=1,size=N,prob=theta[i])
}

cbind(theta,y)
head(cbind(theta,y))


# Compare simulated values vs theoretical distributions -------------------

# Let us try to compare the simulated values of the first column only ...
hist(theta,prob=TRUE, main="Histogram of theta", xlab=expression(theta))
# with the theoretical distribution of theta alone 
# theta ~ pi(theta)
curve(dbeta(x,2,2),add=TRUE,col="red",lwd=2)
legend("topleft", 
       legend=c("Theoretical Beta(2,2)"), 
       col="red", 
       lwd=2, 
       bty="n")
# Let us try to compare the simulated values of the second column only 
# Y ~ m(y)

plot(prop.table(table(y)))

support <- 0:N
library(TailRank)
points(support,dbb(support,N=20,u=my_prior_a,v=my_prior_b),pch=16,col="red")

# Simulation i.i.d. of 30000 random vectors (theta_i,Y_i) from BMS with a single line --------

set.seed(123)
theta_alt <- rbeta(n=num_rep, shape1 = my_prior_a, shape2 = my_prior_b)
y_alt <- rbinom(n=num_rep,size=N,prob=theta_alt)

hist(theta_alt)
plot(prop.table(table(y_alt)))
points(support,dbb(support,N=20,u=my_prior_a,v=my_prior_b),pch=16,col="red")

