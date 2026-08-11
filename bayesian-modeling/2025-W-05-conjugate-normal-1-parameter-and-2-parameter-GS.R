# BM 2025-2026 # Lecture week #05 -----------------------------------------
# last update: 2025-10-17

rm(list=ls())

# Conjugate model example for univariate observables with conditional normal distribution

### 1. Midge wing length data ----

# (small insect with two wings)
# dataset from PH book - Chapter 5

yobs<-c(1.64,1.70,1.72,1.74,1.82,1.82,1.82,1.90,2.08)

hist(yobs)
rug(yobs,lwd=2)

y_bar<-mean(yobs)
y_bar # unbiased FREQUENTIST estimate of the mean
s2<-var(yobs) # unbiased FREQUENTIST estimate of the variance based on (rescaled) sample variance
s2
S2<-mean(yobs^2)-mean(yobs)^2 # genuine sample variance [biased frequentist estimate]
S2
mean(((yobs-mean(yobs))^2)) # genuine sample variance [biased frequentist estimate]

n<-length(yobs)
n

# if we suppose sigma2 KNOWN (and equal to s2 [indeed, we are cheating!])
sigma2<-s2
1/sigma2


### 2. Bayesian inference on the mean  ***conditionally on a known sigma2*** ----

# prior elicitation

# hyper-parameters for the prior on theta only 
mu_0<-1.9           # prior mean / "center" 
sigma2_0<-mu_0^2/4    # prior precision
# why divided by 4? think about the positivity constraints on the wing length

1-pnorm(q=0,mean=mu_0,sd=sqrt(sigma2_0))
pnorm(q=0,mean=mu_0,sd=sqrt(sigma2_0),lower.tail=FALSE)
# Let us check that almost all the prior probability mass is in the positive half-line (0,Inf)

prior<-function(theta) dnorm(theta,mean=mu_0,sd=sqrt(sigma2_0))
# careful about sd (standard deviation) instead of variance
# in the R parametrization/syntax

curve(prior(x),from=-8,to=8,col="red",xlab=expression(theta),ylab="")
curve(prior(x),from=0,to=4,col="red",xlab=expression(theta),ylab="")
curve(prior(x),from=0,to=4,col="red",xlab=expression(theta),ylab="", ylim=c(c(0,10)))

# How can we check that about 95% of the prior probability content is covered within 
# two standard deviations of the mean?

# same distribution, different visualizations

mu_n <-  (1/sigma2_0 * mu_0 + n/sigma2 * y_bar) /(1/sigma2_0 + n/sigma2) # posterior mean
mu_n
sigma2_n <- 1/(1/sigma2_0 + n/sigma2) # posterior variance

posterior<-function(theta) dnorm(theta,mean=mu_n,sd=sqrt(sigma2_n))

#
curve(posterior(x),from=0,to=4,col="blue",xlab=expression(theta),ylab="",add=TRUE,lwd=2,n=1000)

# I can comment that the data precision 

1/sigma2 # single data precision unit
n/sigma2 # all data precision

# is much larger than prior precision ...
1/sigma2_0

# ... hence ...
mu_n
# is very close to 
y_bar

# and compare graphically the two estimates
points(y_bar,0,pch=16,cex=2)
points(mu_n,0,pch=16,cex=1.2,col="blue")

# Let us derive the equal-tail credible interval at level 0.95 of posterior probability

post_ET<-c(qnorm(0.025,mean=mu_n,sd=sqrt(sigma2_n)),
           qnorm(0.975,mean=mu_n,sd=sqrt(sigma2_n)))
post_ET
abline(v=post_ET)

# Let us derive the equal-tail credible interval at level 0.99 of posterior probability
post_ET<-c(qnorm(0.005,mean=mu_n,sd=sqrt(sigma2_n)),
           qnorm(0.995,mean=mu_n,sd=sqrt(sigma2_n)))
abline(v=post_ET,col="red")
post_ET

# how can we derive the hpd?

library(TeachingDemos)
?hpd

post_HPD=hpd(posterior.icdf=qnorm,mean=mu_n,sd=sqrt(sigma2_n),conf=0.99)
post_ET
post_HPD

curve(posterior(x),from=1.5,to=2.2,col="blue",xlab="",ylab="",lwd=2,n=1000)
abline(h=dnorm(post_ET[1],mean=mu_n,sd=sqrt(sigma2_n)))
abline(v=post_HPD,col=4,lty=3,lwd=2)


# Let us compare with the predictive taking into account that the meaning of the x-axis 
# is different for the two densities

predictive=function(new_y) dnorm(new_y,mean=mu_n,sd=sqrt(sigma2_n+sigma2))

curve(predictive,from=1.5,to=2.2,xlab="",ylab="",lwd=2,n=1000,add=TRUE,col="orange")
legend(x="topright",lty=c(1,1),col=c("blue","orange"),legend=c("posterior","predictive"))

# take into account the fact that the two densities 
# describe the distribution resulting from two different quantities:
# the unknown parameter (theta) and the
# unknown new observation (y_new) whose distribution depends on theta

### 3. Bayesian inference on both parameters (with conjugate Normal-Gamma prior) ----

# new 4 prior hyperparameters (ingredients) for the joint prior 

# we guess that the population standard deviation should be 
# about 0.1 (hence variance 0.01)
mu_0  # as previously elicited
kappa_0 <- 1  # what is the meaning? why 1 and not 20?

# we could perhaps denote this hyperparameter as n_0 to be more consistent with 
# the updating conjugate prior-posterior mechanism

# n_0 <- kappa_0 <- 1  # 

sigma2_0 <- 0.01 # 1/0.01 can be interpreted as the center of the gamma distribution for the precision
nu_0 <- 1  # what is the meaning? why 1 and not 20?
# try to compare the shape of the the two 
# different prior distributions corresponding to 
# these two different prior elicitation
# sigma2

# install.packages("invgamma")

library("invgamma")
?dinvgamma
curve(dinvgamma(x,shape=20/2,rate=sigma2_0*20/2),0,0.5,n=10000)
curve(dinvgamma(x,shape=nu_0/2,rate=sigma2_0*nu_0/2),0,0.5,n=10000,add=TRUE,col="red",lwd=2)

sigma2_prior_sim<-1/rgamma(10000,shape=nu_0/2,rate=sigma2_0*nu_0/2)

theta_prior_sim<-rnorm(10000,mean=mu_0,sd=sqrt(sigma2_prior_sim/kappa_0))

# we plot the same sample from the prior distribution at different x-y scales: 

plot(sigma2_prior_sim,theta_prior_sim,xlim=c(0,200),ylim=c(-30,30))
# we can notice that 
# the larger the sigma2 the larger the spread of the theta's

plot(sigma2_prior_sim,theta_prior_sim,xlim=c(0,200),ylim=c(-30,30),pch=".")
plot(sigma2_prior_sim,theta_prior_sim,xlim=c(0,10),ylim=c(-30,30))

omega=cbind(theta_prior_sim,sigma2_prior_sim)

boxplot(omega[,1])

hist(omega[,1])
hist(omega[,1],n=100)
hist(omega[,1],n=500)
hist(omega[,1],n=500,xlim=c(-10,10))
hist(omega[,1],n=500,xlim=c(-5,5))

# the following smoothed-histogram (i.e. density) plot is
# much clearer and more easily interpretable

plot(density(omega[,1],n=500000),xlim=c(-5,5))

mean(omega[,1])
mu_0

# the new posterior parameters for the joint distribution are 
mu_n <- (kappa_0 * mu_0 + n*y_bar)/(kappa_0+n)
kappa_n <- (kappa_0+n)
nu_n <- (nu_0+n)
sigma2_n <- (nu_0*sigma2_0+(n-1)*s2 + (kappa_0*n/kappa_n)*(y_bar-mu_0)^2)/nu_n

mu_n
kappa_n  
nu_n
sigma2_n

prior_H<-c(mu_0,kappa_0,nu_0,sigma2_0)
posterior_H<-c(mu_n,kappa_n,nu_n,sigma2_n)

comparison<-rbind(prior_H,posterior_H)
colnames(comparison)<-c("mu_*","kappa_*","nu_*","sigma2_*")
comparison

### 4. Simulating i.i.d. from the joint posterior distribution for approximating posterior summaries ----

# DIRECT i.i.d simulation from the joint posterior

xi_post_sample<-rgamma(10000,shape=nu_n/2,rate=nu_n*sigma2_n/2)
sigma2_post_sample<-1/xi_post_sample
theta_post_sample<-rnorm(10000,mean=mu_n,sd=sqrt(sigma2_post_sample/kappa_n))

hist(sigma2_post_sample,prob=TRUE)
lines(density(sigma2_post_sample))
points(mean(sigma2_post_sample),0,pch=16,col="blue")
points(median(sigma2_post_sample),0,pch=16,col="orange")


plot(theta_post_sample,sigma2_post_sample,pch=".")
plot(theta_post_sample,sigma2_post_sample,pch=".",ylim=c(0,0.1))
plot(theta_post_sample,sigma2_post_sample,pch=".",ylim=c(0,0.3))

mean(theta_post_sample)
mu_n

mean(1/sigma2_post_sample)
1/sigma2_n

### 5. Bayesian model setup for both parameters (with independent Normal-Gamma priors) ----

#### Now we try to implement a different Bayesian Analysis 
#### based on a different prior elicitation with independent components

# we can use the same prior for the sigma2 parameter 
# same mu_0 and 

xi2_0=mu_0^2/4 # to ensure positivity of theta a priori

### 6. Simulating a Markov Chain for approximating Bayesian inference on both parameters ----
# we implement our GIBBS SAMPLING recipe

nsim=10000

theta_chain=rep(NA,nsim+1)
sigma2_chain=rep(NA,nsim+1)

theta_chain[1]=-100000
sigma2_chain[1]=1


# compute sufficient statistics

y_bar=mean(yobs)
s2=var(yobs)
n=length(yobs)

nu_n = nu_0 + n 

for(t in 1:nsim){
  # update the full conditional normal parameters
  mu_n=(1/xi2_0)/(1/xi2_0+n/sigma2_chain[t])*mu_0+
    (n/sigma2_chain[t])/(1/xi2_0+n/sigma2_chain[t])*y_bar
  xi_n=1/(1/xi2_0+n/sigma2_chain[t])
  # draw from the full conditional for the mean component given the variance
  theta_chain[t+1]=rnorm(1,mean=mu_n,sd=sqrt(xi_n))
  
  # update the full conditional inverse gamma parameters (only one actually needs update nu_n being always the same)
  SSR_theta=(n-1)*s2+n*(y_bar-theta_chain[t+1])^2
  sigma2_n=(nu_0*sigma2_0+SSR_theta)/nu_n
  # draw from the full conditional for the variance component given the CURRENTLY UPDATED mean
  sigma2_chain[t+1]=1/rgamma(1,shape=nu_n/2,rate=nu_n*sigma2_n/2)
}

joint_sim=cbind(theta_chain,sigma2_chain)

dim(joint_sim)

plot(joint_sim)
plot(joint_sim,pch=".")
plot(joint_sim,pch=".",xlim=c(-1,4),ylim=c(0,0.2))

# different posterior conclusions? 
# check posterior sensitivity (robustness) to prior input

# to approximate posterior mean of the theta parameter  ... 

mean(theta_chain)
# 
mean(theta_chain[-(1:500)])
# burn in first 500 samples in the chain because these values can be far away from the region of
# high posterior density, so we should remove them, 


plot(theta_chain,type="l")
plot(theta_chain,type="l",xlim=c(0,10))
plot(theta_chain[-(1:500)],type="l") # trace plot

# to approximate posterior variance of the theta parameter  ... 
var(theta_chain) # measuring uncertainty a posteriori
# or the standard deviation of the theta parameter
sd(theta_chain)

# however a more comprehensive picture from plotting the histogram .... 

hist(theta_chain,prob=TRUE)

absurd_image <- hist(theta_chain,prob=TRUE)
savePlot(absurd_image, type = "png", device = )

# or its smoothed version 

lines(density(theta_chain)) # kernel density estimation 

# why is the plot on the right side of the screen? 

nburnin=500
hist(theta_chain[-(1:nburnin)],prob=TRUE,ylim=c(0,10))
lines(density(theta_chain[-(1:nburnin)]))
# or its smoothed version 

lines(density(theta_chain[-(1:nburnin)]))
lines(density(theta_post_sample),col="blue")

?emp.hpd # when we have results from an MCMC run
emp.hpd(theta_chain[-(1:nburnin)])
diff(emp.hpd(theta_chain[-(1:nburnin)]))

emp.hpd(theta_post_sample)
diff(emp.hpd(theta_post_sample))

# similarly for the variance ....

mean(sigma2_chain[-(1:500)])
var(sigma2_chain[-(1:500)])
sd(sigma2_chain[-(1:500)])

hist(sigma2_chain[-(1:nburnin)],prob=TRUE,ylim=c(0,100))
# or its smoothed version 
lines(density(sigma2_chain[-(1:nburnin)]))

lines(density(sigma2_post_sample),col="blue")

