rm(list=ls())

# Lecture week #03

# last update: 2025-10-16

# From Example in 1.2.1 p.3 PH Book

# 20 individuals have been tested for infection in a remote village
# How rare is the disease?

# 1) PRIOR ELICITATION FOR A CONJUGATE BINOMIAL MODEL
# 2) POSTERIOR ANALYSIS

# PRIOR ELICITATION FOR A CONJUGATE BINOMIAL MODEL

# Find suitable parameters for your prior distribution
# in a conjugate binomial model
# so that
# your prior belief reflect the following statements:

# - a priori the expected success probability (theta) is 0.1
# - your a priori distribution concentrates roughly 0.70 of its mass
#   in the interval [0.05,0.20]

# Exploit the reparameterization r=(mu,psi) to choose a prior -------------

# since mu=E[theta]=shape1/(shape1+shape2) is constrained to be equal to our prior guess mu_0

# we CAN reparametrize the Beta distribution in terms of

# mu = shape1/(shape1+shape2)
# psi = (shape1+shape2)

# shape1 = mu * psi
# shape2 = (1-mu) * psi

# try with mu_0 <- 0.1 and psi_0=2 and check if it is OK
mu <- mu_0 <- 0.1
psi <- psi_0 <- 2

my_prior_a <- mu * psi
# my_prior_a <- 100   

my_prior_b <- (1-mu) * psi
# my_prior_b <- 100    

my_prior_a
my_prior_b

par(mfrow=c(1,1))
curve(
  dbeta(x, shape1=my_prior_a, shape2 = my_prior_b),
  0, 1, n=1000,
  xlab = expression(theta), ylab = expression(pi(theta)), ylim=c(0,10)
  )

# Prior probability content of the interval [0.05,0.20]
pbeta(0.2, shape1=my_prior_a, shape2 = my_prior_b) - 
  pbeta(0.05, shape1=my_prior_a, shape2 = my_prior_b)

# meanwhile ... let us have a look at alternative prior specification 

# weak prior strength (psi parameter)

psi <- 1
curve(
  dbeta(x, shape1= mu*psi, shape2=(1-mu)*psi),
  from=0, to=1, ylim=c(0,20), n=500, add=TRUE, col=3, lwd=2
  )

# weaker prior strength parameter 
psi <- 0.1
curve(
  dbeta(x, shape1= mu*psi, shape2=(1-mu)*psi),
  from=0, to=1, add=TRUE, col="red", lwd=2, n=500, ylim=c(0,10)
  )

# stronger prior strength parameter 
psi <- 20
curve(
  dbeta(x, shape1= mu*psi, shape2=(1-mu)*psi),
  from=0, to=1, add=TRUE, col="blue", lwd=2, n=500
  )

# even stronger prior strength parameter 
psi <- 200
curve(
  dbeta(x, shape1= mu*psi, shape2=(1-mu)*psi),
  from=0, to=1, add=TRUE, col="purple", lwd=2, n=500
  )

# check (approximately) that changing different values of psi we get the same expectation (mu)
mean(rbeta(100000,shape1= mu*psi,shape2=(1-mu)*psi))

# Try to exploit a different idea for conveying our prior knowledge --------

 # - a priori the expected success probability (theta) is 0.1
 # - your a priori distribution concentrates roughly 0.70 of its mass
 #   in the interval [0.05,0.20]

# corresponding to a specific prior elicitation
# namely the one with mu=0.1 and psi=1

mu <- mu_0 <- 0.1
# with this mu fixed as expected value a priori
# which is the psi (a priori) which provides the 
# prior probability content of the interval 
# [0.05,0.2] equal to 0.7 ? 

# let's try with 
psi <- 100;

# psi <- 1.2;
# psi <- 0.8;

curve(dbeta(x,shape1 = mu*psi,shape2 = (1-mu)*psi))

pbeta(0.20,shape1=mu*psi,shape2=(1-mu)*psi)-pbeta(0.05,shape1=mu*psi,shape2=(1-mu)*psi)

# and perhaps we would like this [0.05,0.2) interval to have a specified probability content 
# equal to 0.7 (perhaps we might want to report that most (70%) of our prior distribution is 
# located there)

# the exact computations for the characteristic parameters can be also approximated by simulation 

random_draw_from_prior <- rbeta(10000,shape1=mu*psi,shape2=(1-mu)*psi)

mu
mean(random_draw_from_prior)
mean(random_draw_from_prior>= 0.05 & random_draw_from_prior <= 0.2)

## mmmhhh ... shall we do it by trial and error?
# Let's try psi=200;

psi <- 200
pbeta(0.20,shape1=0.1*psi,shape2=(1-0.1)*psi)-pbeta(0.05,shape1=0.1*psi,shape2=(1-0.1)*psi)

# Now we try a more systematic approach. We define a function of psi ... after fixing mu to be
# equal to a subjectively elicited prior guess mu_0 = 0.1 for the prior mean of theta 
#(with mu_0=0.5 there is no hope to have the above statement to be fulfilled)

prior_prob <- function(psi){
  pbeta(0.20,shape1=mu_0*psi,shape2=(1-mu_0)*psi) - 
    pbeta(0.05,shape1=mu_0*psi,shape2=(1-mu_0)*psi)
}

prior_prob(psi=100)
prior_prob(2)
prior_prob(0.8)
prior_prob(1.2)
prior_prob(2)
prior_prob(4)
prior_prob(20)

# 
par(mfrow=c(1,2))
curve(
  prior_prob(x), from=0.01, to=200, n=1000,
  xlab=expression(psi), ylab="prob", 
  main="prior prob content of\n[0.05,0.2] as a function\nof theta"
  )

# which returns the probability content of the target interval [0.05,0.2]
# graphically ....
abline(h=0.7,col="red",lwd=3)

# and we realize that what we are looking for is the 
# psi_root for which prior_prob(psi_root)==0.7 

lookforpsi <- function(psi){
  out=prior_prob(psi)-0.7
  return(out)
}

# which returns the difference between the probability content of the target interval [0.05,0.2]
# and the target/desired *prior* probability content=0.7

# we can visualize it
curve(lookforpsi,from=2,to=200,xlab=expression(psi),ylab=expression(lookforpsi(psi)))
abline(h=0)

# try to find the root of the (appropriately vertically shifted [by 0.7]) function lookforpsi(...)

# a more general version of the previous function: can you tell the difference? 
lookforpsi <- function(psi,target_prob=0.7){
  pbeta(0.20,shape1=mu_0*psi,shape2=(1-mu_0)*psi) -
  pbeta(0.05,shape1=mu_0*psi,shape2=(1-mu_0)*psi) - 
  target_prob
}


par(mfrow=c(2,1))
curve(prior_prob,from=0.1,to=100,xlab=expression(psi),ylab=expression(prior_prob(psi)))
abline(h=0.7,lwd=3)

curve(lookforpsi(x),from=0.1,to=100,xlab=expression(psi),ylab=expression(lookforpsi(psi)))
abline(h=0,lty=3)


# Use the uniroot(...) function in R 
?uniroot
oo=uniroot(f=lookforpsi,interval=c(0.1,100))
oo
str(oo)

# it returns a "list" object
str(oo)

# the component of the list we are interested in is oo$root
my_psi <- oo$root

prior_prob(oo$root)
lookforpsi(oo$root)

my_prior_a <- mu_0*my_psi
my_prior_b <- (1-mu_0)*my_psi

my_prior_a
my_prior_b

# let's check graphically 

par(mfrow=c(1,2))
curve(prior_prob,from=0.1,to=100,xlab=expression(psi),ylab=expression(prior_prob(psi)))
abline(h=0.7,lwd=3,lty=3)
abline(v=oo$root,lwd=3,col="blue",lty=3)

curve(lookforpsi(x),from=0.1,to=100,xlab=expression(psi),ylab=expression(lookforpsi(psi)))
abline(h=0,lty=3)
abline(v=oo$root,lty=3,col="blue")

par(mfrow=c(1,1))
curve(dbeta(x,shape1=my_prior_a,shape2=my_prior_b))


# POSTERIOR ANALYSIS

# suppose we have observed y_obs=0 successes
# in a binomial trial out of N=20 attempts (tests)

y_obs <- 0
N <- 20

# a. derive the posterior distribution (conjugate updating formula) -------

my_posterior_a <- my_prior_a + y_obs # alpha_post = alpha_prior + y
my_posterior_b <- my_prior_b + (N-y_obs) # beta_post = beta_prior + N - y


h_posterior <- c(a=my_posterior_a,b=my_posterior_b)
h_posterior


# a. PRIOR TO POSTERIOR UPDATE

# Provide basic posterior summaries ---------------------------------------

# b. POINT ESTIMATE

# POSTERIOR DISTRIBUTION: 
# point-estimate ===> synthetic summaries

# can you report the posterior mean? [exact and approximate]

mu_posterior <- (my_posterior_a)/(my_posterior_a+my_posterior_b)
mu_posterior # exact -> alpha_post / (alpha_post + beta_post)

post_sample=rbeta(10000,shape1=my_posterior_a,shape2 = my_posterior_b)
mean(post_sample) # approximate


# can you report the posterior median? [exact and approximate]

bayes_point_estimate_median <-qbeta(0.5,shape1=my_posterior_a,shape2 = my_posterior_b)
bayes_point_estimate_median # exact

median(post_sample) # approximate

# can you report the posterior mode? [exact and approximate]

(my_posterior_a-1)/(my_posterior_a+my_posterior_b-2)
# exact -> (alpha_post - 1) / (alpha_post + beta_post - 2)

uu <- optim(
  fn=dbeta, par = 0.1, control=list(fnscale=-1),
  shape1=my_posterior_a, shape2=my_posterior_b,
  method="BFGS"
  )
bayes_point_estimate_mode <- uu$par
bayes_point_estimate_mode # approximate

### ASIDE 

# what about the posterior variance? 
# don't you remember the formula? 

# this is the formula ...
# exact
my_posterior_a*my_posterior_b /
  (
    (my_posterior_a+my_posterior_b+1)*(my_posterior_a+my_posterior_b)^2
  )

var(post_sample) # approximate


# Compute ET and HPD interval estimates -----------------------------------

# c. INTERVAL  ESTIMATE

posterior_cdf <- function(x){
  pbeta(x,shape1=my_posterior_a,shape2=my_posterior_b)
}

posterior_qf <- function(x){
  qbeta(x,shape1=my_posterior_a,shape2=my_posterior_b)
}

# POSTERIOR DISTRIBUTION: 
# interval-estimate ===> equal tail 
# corresponding to posterior probability 1-alpha

alpha=0.05

interval_estimate_equal_tail <- c(posterior_qf(alpha/2),posterior_qf(1-alpha/2))
interval_estimate_equal_tail


# POSTERIOR DISTRIBUTION: 
# interval-estimate ===> HPD

library(TeachingDemos)

hpd_95=hpd(posterior.icdf=posterior_qf, conf=0.95, tol=0.00000001)
hpd_95

# Comparing the widths...
diff(interval_estimate_equal_tail)>=diff(hpd_95) # if FALSE, you made some errors...
# HPD interval must always be shorter (or equal length) than the ET interval for this distribution

# d. HYPOTHESIS TESTING

# if theta represent the disease prevalence in the population 
# from which we have tested N=20 people and y_obs=0 resulted infected
# how can we test whether the disease affects no more than than 10% of the population? 


# POSTERIOR DISTRIBUTION: 
# hypothesis testing

# for composite hypothesis [where H_0 correspond to an interval of values of theta]
# one need to look at its posterior probability content
# and decide according to whether this is a sufficiently large probability 
# value to support H_0 rather than H_1 
# one can consider 0.5 as a minimal threshold for deciding in favor of that hypothesis


# H_0 : theta <= 0.1     [0,0.1]= Theta_0
# H_1 : theta > 0.1      (0.1,1]= Theta_1

posterior_H0 <- posterior_cdf(0.1)
posterior_H0

# Should we accept H0?
posterior_H0>0.5

# or, equivalently...

# Posterior odds of H0
posterior_odds_01 <- posterior_H0/(1-posterior_H0)
posterior_odds_01

posterior_odds_01>1

# which is the conclusion according to the Bayes Factor? 

# Prior prob. of H0
prior_H0 <- pbeta(0.1,shape1 = my_prior_a,shape2=my_prior_b)
prior_H0

# Prior odds of H0
prior_odds_01 <- prior_H0/(1-prior_H0)
prior_odds_01

# Bayes Factor in favor of H0 against H1
BF01=(posterior_odds_01/prior_odds_01)
BF01

BF01>1 # condition for accepting H0

# Test a point-null hypothesis H_0 : theta=theta_0 against a bidirectional alternative -------------------
## if I want to test a point-null hypothesis 

# H_0 : theta=theta_0=0.1
#  against a composite (bidirectional) alternative
# H_1 : theta != theta_0=0.1

# we should look at the credible interval and decide in favor of H_0 if theta_0 is inside the 
# credible interval at a suitably large posterior probability content

theta0 <- 0.1

(theta0>=hpd_95[1] & theta0<=hpd_95[2])   # condition for accepting H0


# Posterior predictive analysis -----------------------------------------------------

# how can I derive the formula of the posterior predictive? 
# See computations made at the blackboard! 

# how did I model it? 
# try to simulate from it

# try to compare simulated relative frequencies with theoretical probabilities

# try to compute approximate and exact summaries of the distribution 

library(TailRank)

# Posterior predictive distribution Y_new|y~BetaBinom(N,a+y,b+N-y)

N_new <- 20
support_new <- 0:N_new
prob_posterior_pred=dbb(support_new,N=N_new,u=my_posterior_a,v=my_posterior_b)
sum(prob_posterior_pred)

# Posterior predictive distribution representation

plot(support_new,prob_posterior_pred,type="h",ylab="probability")
points(support_new,prob_posterior_pred,col="red",pch=16)
title(main="Posterior predictive Beta-binomial\ndistribution")

# Expected value E[Y_new|y]

sum(support_new*prob_posterior_pred)

# Comparison with E[Y|theta_hat] with theta_hat=a_post/(a_post+b_post) 

N_new*mu_posterior

# or 

sum(support_new*dbinom(support_new,size=N_new,prob=mu_posterior))

# Median ME[Y_new|y]

min(support_new[cumsum(prob_posterior_pred)>=0.5])

# Mode MO[Y_new|y]

support_new[prob_posterior_pred==max(prob_posterior_pred)] 

# Simulate from the posterior predictive distribution

# Sample a single value

rbb(n=1,N=N_new,u=my_posterior_a,v=my_posterior_b)

# Two-steps procedure

# 1. simulate from the posterior distribution theta~Beta(a_post,b_post)
set.seed(12345)
sample_posterior_theta <- rbeta(n=1,shape1=my_posterior_a,shape2=my_posterior_b) 
sample_posterior_theta

# 2. simulate from the sampling distribution Y|theta~Binom(N,theta)
set.seed(12345)
sample_y_given_theta <- rbinom(n=1,size=N_new,prob=sample_posterior_theta) 
sample_y_given_theta

sample_posterior_pred <- sample_y_given_theta # value sampled from the posterior predictive distribution

c(y=sample_y_given_theta,theta=sample_posterior_theta) # simulation from the joint variable (Y,theta)

# How to sample 1000 values?

rbb(n=1000,N=N_new,u=my_posterior_a,v=my_posterior_b)

# Two-steps procedure

# 1. simulate 1000 thetas from the posterior distribution theta~Beta(a_post,b_post)
set.seed(12345)
sample_posterior_theta=rbeta(n=1000,shape1=my_posterior_a,shape2=my_posterior_b) 
sample_posterior_theta

# 2. simulate 1000 Ys from the sampling distribution Y|theta~Binom(N,theta)
set.seed(12345)
sample_y_given_theta=rbinom(n=1000,size=N_new,prob=sample_posterior_theta) 
sample_y_given_theta 

sample_posterior_pred=sample_y_given_theta # values sampled from the posterior predictive distribution

cbind(y=sample_y_given_theta,theta=sample_posterior_theta) # simulations from the joint variable (Y,theta)

# How to approximate the summaries (mean, median and mode)?

# approx. mean
mean(sample_posterior_pred)

# approx. median
cumsum_posterior_pred=cumsum(prop.table(table(sample_posterior_pred)))
min(as.numeric(names(cumsum_posterior_pred)[cumsum_posterior_pred>0.5]))
# or
median(sample_posterior_pred,type=1) 

# approx. mode
as.numeric(names(table(sample_posterior_pred))[table(sample_posterior_pred)==max(table(sample_posterior_pred))])

# Compare simulated relative frequencies with theoretical probabilities

sum(prob_posterior_pred)

# Posterior predictive distribution representation

round(prob_posterior_pred,3) # exact probs
prop.table(table(sample_posterior_pred)) # approx. probs

plot(support_new,prob_posterior_pred,type="h",ylab="probability")
points(support_new,prob_posterior_pred,col="red",pch=16)
points(support_new,
       c(prop.table(table(sample_posterior_pred)),rep(0,(N_new+1-length(prop.table(table(sample_posterior_pred)))))),
         col="blue",pch=16)
title(main="Posterior predictive Beta-binomial\ndistribution (exact vs approx.)")

