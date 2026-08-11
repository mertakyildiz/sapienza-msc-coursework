rm(list=ls())

# BM 2025-2026 # Lecture week #02 -----------------------------------------

# last update: 2025-10-09

# Example in 1.2.1 p.3 PH Book (Binomial Model) --------------------------------------------
# 20 individuals have been tested for infection in a remote village
# How rare is the disease?

# Binomial conditional statistical model with a uniform prior distribution
# Binomial conditional statistical model with a Beta prior distribution

# 1) LET US START WITH A SIMPLE UNIFORM PRIOR ELICITATION  ---------------------
# indeed it is a particular case 
# WITHIN A CONJUGATE CLASS OF PRIORS FOR THE BINOMIAL MODEL

# In the next classes, we will extend the prior elicitation in order to 
# find suitable hyper-parameters for our 
# prior distribution within the conjugate class of priors for the binomial model
# so that our prior belief can reflect the following statements:

# - a priori the expected success probability (theta) is 0.1
# - our a priori distribution concentrates roughly 0.70 of its mass
#   in the interval [0.05,0.20]

# Explore the family of Beta distribution by plotting a few examples --------

?dbeta

curve(dbeta(x,shape1=0.3,shape2=0.3),
      xlab=expression(theta),
      ylab=expression(pi(theta)),
      main="Beta density",ylim=c(0,8))
abline(v=0.5,lty=8,col="gray")

# How can I visualize the prior expectation of theta?

curve(dbeta(x,shape1=1,shape2=1),
      xlab=expression(theta),
      ylab=expression(pi(theta)),main="Beta density",
      ylim=c(0,8))
abline(v=0.5,lty=3,col="gray")

curve(dbeta(x,shape1=50,shape2=1),
      xlab=expression(theta),
      ylab=expression(pi(theta)),
      main="Beta density",n=1000)
abline(v=50/51,lty=3,col="gray")

# Let us start with a "starting" uniform prior not necessarily satisfying the previous prior 
# assessments.

# -- flat/uniform prior
my_prior_a <- 1
my_prior_b <- 1

# Perhaps we can the ask what happens if we elicit a different prior 
# my_prior_a <- 3
# my_prior_b <- 3
# 
# my_prior_a <- 2
# my_prior_b <- 18

h_prior <- c(a=my_prior_a, b=my_prior_b)  
h_prior # prior hyperparameters

curve(dbeta(x,shape1=my_prior_a,shape2=my_prior_b), 
      ylim=c(0,2), xlab=expression(theta),
      ylab=expression(pi[h]~(theta)))
segments(0,0,0,1,lty=4, col = "red")
segments(1,0,1,1,lty=4, col = "red")
title(main="prior distribution")

# Let us evaluate the corresponding prior statements in terms of expected value and probability
# content of a specific interval of theta values

mu_prior <- my_prior_a /(my_prior_b+my_prior_a) # mean of the Beta prior 
mu_prior

# prior prob of [0.05,0.2]
pbeta(0.2,shape1=my_prior_a,shape2 = my_prior_b) - pbeta(0.05,shape1=my_prior_a,shape2 = my_prior_b)

# plot showing the rectangle between [0.05,0.2]
curve(dbeta(x,shape1=my_prior_a,shape2=my_prior_b), 
      ylim=c(0,2), xlab=expression(theta),
      ylab=expression(pi[h]~(theta)))
segments(0.05,0,0.05,1,lty=4,col="blue")
segments(0.2,0,0.2,1,lty=4,col="blue")

# ...simply corresponding to the area of the rectangle with
# base=0.15 and height=1!

# 2) POSTERIOR ANALYSIS ---------------------------------------------------

# suppose we have observed y_obs=0 successes
# in a binomial trial out of N=20 attempts (trials)

y_obs <- 0
N <- 20

# a. derive the posterior distribution (conjugate updating formula) -------

# we know the analytic formula for the 
# posterior distribution if the prior is conveniently chosen 
# within the Beta family of distributions

# compute the updated hyperparameter h_post=(a_post,b_post)
my_posterior_a <- my_prior_a + y_obs
my_posterior_b <- my_prior_b + (N-y_obs)

h_posterior <- c(a=my_posterior_a,b=my_posterior_b)
h_posterior

mu_posterior <- (my_prior_a+y_obs)/(my_prior_a+my_prior_b+N)
mu_posterior

# graphical display: prior, posterior, and likelihood -----------------------

# plot the prior
par(mfrow=c(1,1))
curve(dbeta(x,shape1=my_prior_a,shape2=my_prior_b),
      from=0,to=1,col="blue",lwd=2,ylim=c(0,25), # from=0,to=1 limits the x-axis
      xlab=expression(theta),
      ylab=expression(paste(pi(theta),"",~~~"(prior or posterior)")),
      n=1000)
# plot the posterior
curve(dbeta(x,shape1=my_posterior_a,shape2=my_posterior_b),
      add=TRUE,col="orange",lwd=2,n=1000) # add=TRUE draw new line over the previous one

likelihood <- function(theta){
  choose(N,y_obs)*theta^y_obs*(1-theta)^(N-y_obs)
}

# is it a vectorized likelihood in this example? 

curve(20*likelihood(x),add=TRUE,col="red",lwd=2,lty=5)
# the likelihood has overlapped the posterior, because we have a uniform prior which is 1, so the
# posterior is proportional to likelihood, so that they have the exact same shape. 

# constant <- ???
# curve(constant*likelihood(x),add=TRUE,col="red",lwd=2)

legend("topright",legend=c("prior","posterior"),
       col=c("blue","orange"),lty=c(1,1))

points(mu_prior,0,pch=16,cex=1.5,col="blue") # prior mean
points(mu_posterior,0,pch=16,cex=1.5,col="orange") # posterior mean

theta_hat_MLE <- y_obs/N # success/trials is mle of prob of success in a binom dist.
points(theta_hat_MLE,0,pch=16,cex=1.5,col="red")

title(main="from-prior-to-posterior in a conjugate Bayesian analysis\nof a Binomial example")

# prior probability attached to the original 
# [0.05,0.20]
pbeta(0.20,shape1=my_prior_a,shape2=my_prior_b)-
  pbeta(0.05,shape1=my_prior_a,shape2=my_prior_b)

# new updated posterior probability attached to the original 
# [0.05,0.20]

pbeta(0.20,shape1=my_posterior_a,shape2=my_posterior_b+20)-
  pbeta(0.05,shape1=my_prior_a+0,shape2=my_posterior_b+20)


# what if we elicited a different prior guess (say of prior prob 0.7)?
# we should compare the posterior prob of the interval with the elicited prior guess 

# while if I want to see how much my prior beliefs have been updated about the claim 
# that the spread of the disease is lower that 10%, i.e. theta<0.1 ...

pbeta(0.1,shape1=my_prior_a,shape2 = my_prior_b)
pbeta(0.1,shape1=my_posterior_a,shape2 = my_posterior_b)


# b. POINT ESTIMATE -------------------------------------------------------
#    provide basic posterior summaries ---------------------------------------

# POSTERIOR DISTRIBUTION: 
# point-estimate ===> synthetic summaries

# new updated posterior mean

# can you report the posterior mean? [exact or approximate]

my_posterior_a/(my_posterior_a+my_posterior_b) # post_mean = a_post / (a_post + b_post)

post_sample=rbeta(10000,shape1=my_posterior_a,shape2 = my_posterior_b)
mean(post_sample)

# can you report the posterior median? [exact or approximate]

bayes_point_estimate_median <- qbeta(0.5,shape1=my_posterior_a,shape2 = my_posterior_b)
# 50th percentile is the median
bayes_point_estimate_median

points(bayes_point_estimate_median,0,pch=16,cex=0.8,col="cyan")

median(post_sample)

# can you report the posterior mode? [exact or approximate]

# closed-form formula for the mode of a beta density (subject to a>1 and b>1)
(my_posterior_a-1)/(my_posterior_a+my_posterior_b-2) # (a - 1)/(a + b - 2)

# However, if you don't remember the formula you can find a numerical solution, 
# not working on the simulated sample...

unique(table(post_sample))
  
# but by means of the optim(...) function
?optim # finding mode is finding the peak value of this function -> optimization 
uu <- optim(
  fn = dbeta, # the function we want to optimize, beta pdf
  par = 0.1,  # starting guess
  control = list(fnscale=-1), # by default, optim finds the minimum. Multiplying by -1 flips it upside down so minimizing the neg. = maximizing orig. 
  shape1 = my_posterior_a,
  shape2 = my_posterior_b,
  method = "BFGS"
  )

str(uu)

bayes_point_estimate_mode <- uu$par # posterior mode
bayes_point_estimate_mode

abline(v=bayes_point_estimate_mode)

# Have you ever applied an numerical optimization function in R?


# c. INTERVAL  ESTIMATE ---------------------------------------------------
#    compute ET and HPD interval estimates -----------------------------------

posterior_cdf <- function(x){
  pbeta(x,shape1=my_posterior_a,shape2=my_posterior_b)
}

posterior_qf <- function(x){
  qbeta(x,shape1=my_posterior_a,shape2=my_posterior_b)
}

# or equivalently the inverse cdf (same as quantile function)

posterior_icdf <- function(x){
  qbeta(x,shape1=my_posterior_a,shape2=my_posterior_b)
}

# POSTERIOR DISTRIBUTION:   
# interval-estimate ===> equal tail 
# corresponding to posterior probability 1-alpha

alpha=0.05
1-alpha
posterior_qf(alpha/2)
posterior_qf(1-alpha/2)

# qbeta(alpha/2,shape1=my_posterior_a,shape2=my_posterior_b)
# 0.001204883
# pbeta(0.001204883, shape1 = my_posterior_a, shape2 = my_posterior_b)
# 0.02499999 => alpha/2

# Quantile Function Q(p) finds the value of the random variable (theta) such that the total
# probability mass to the left of that value is equal to p.

interval_estimate_equal_tail <- c(posterior_qf(alpha/2),posterior_qf(1-alpha/2))
interval_estimate_equal_tail

pbeta(posterior_qf(1-alpha/2),shape1=my_posterior_a,shape2=my_posterior_b) - pbeta(posterior_qf(alpha/2),shape1=my_posterior_a,shape2=my_posterior_b)

diff(interval_estimate_equal_tail)

# INTERPRETATION: after carrying out the experiment, one can claim that
# the disease prevalence lies in the 95% ET CrI with probability 0.95
# (this intuitive interpretation is not possible in the 
# frequentist inferential framework!)

# However, I can claim that also in the following interval there is 0.95 posterior mass 

c(0,posterior_qf(0.95))

diff(c(0,posterior_qf(0.95))) # the width (or length) of our 95% Equal-Tail Credible Interval.

# For a fixed probability content (like 95%), a narrower interval means we have a more precise 
# estimate.


# POSTERIOR DISTRIBUTION: 
# interval-estimate ===> HPD

# if we need to report an interval estimate, our best answer is 
# an alpha-level [posterior probability] HPD interval 
# HPD = Highest Posterior Density

library(TeachingDemos)
?hpd

hpd_95=hpd(posterior.icdf=posterior_qf, conf=0.95, tol=0.00000001)
hpd_95

# in this example, since we have observed 0 successes, 
# this is indeed very close to
c(0,posterior_qf(0.95))

# Posterior probability mass content of the 95% HPD
pbeta(hpd_95[2],my_posterior_a,my_posterior_b)-
  pbeta(hpd_95[1],my_posterior_a,my_posterior_b)

interval_estimate_hpd <- hpd(posterior.icdf=posterior_qf, conf=0.95)
# NOTE: conf corresponds to the posterior probability content 1-alpha
interval_estimate_hpd

diff(interval_estimate_hpd)  ### see code below 
diff(interval_estimate_equal_tail)


# if theta represent the disease prevalence in the population 
# from which we have tested N=20 people and y_obs=0 resulted infected
# how can we test whether the disease affects less than 10% of the population? 



# d. HYPOTHESIS TESTING ---------------------------------------------------
#    test whether or not the prevalence is smaller or equal than 10% -------------------


# POSTERIOR DISTRIBUTION: 
# hypothesis testing


# for composite hypothesis [where H_0 correspond to an interval of values of theta]
# one need to look at its posterior probability content
# and decide according to whether this is a sufficiently large probability 
# value to support H_0 rather than H_1 
# one can consider 0.5 as a minimal threshold for deciding in favor of that hypothesis


# H_0 : theta <= 0.1     [0,0.1]= Theta_0
# H_1 : theta > 0.1      (0.1,1]= Theta_1

# Let us compute the posterior probability of the null hypothesis [0,0.1]= Theta_0
pbeta(0.1,shape1 = my_posterior_a,shape2=my_posterior_b)
# Let us compute the posterior probability of the alternative hypothesis (0.1,1]= Theta_1
1-pbeta(0.1,shape1 = my_posterior_a,shape2=my_posterior_b)

# Comparison between prior and posterior prob. of H0
prior_H0=pbeta(0.1,shape1 = my_prior_a,shape2=my_prior_b)
prior_H0
posterior_H0=pbeta(0.1,shape1 = my_posterior_a,shape2=my_posterior_b)
posterior_H0

# in order to discount the effect of the prior probability content
# from the posterior probability content and capture the evidence of 
# the only sample in favor of H0, we need to compute the 
# Bayes Factor!

# BF = (posterior odds) / (prior odds)

# Prior odds of H0 -> prior_H0 / prior_H1
prior_odds_01 <- prior_H0/(1-prior_H0)
prior_odds_01

# Posterior odds of H0 -> posterior_H0 / posterior_H1
posterior_odds_01 <- posterior_H0/(1-posterior_H0)
posterior_odds_01

# Bayes Factor in favor of H0 against H1  
BF01=(posterior_odds_01/prior_odds_01)
BF01

# Bayes Factor in favor of H1 against H0
BF10=1/(posterior_odds_01/prior_odds_01)
BF10

# which is the conclusion according to the Bayes Factor? 

BF01>1 # condition for accepting H0

# which is the conclusion of the Bayesian statistical test?

posterior_H0>0.5  # condition for accepting H0

# or, equivalently

posterior_odds_01>1  # condition for accepting H0

## if I want to test a point-null hypothesis 

# H_0 : theta = 0.1 = theta_0
#  against a composite (bidirectional) alternative
# H_1 : theta != 0.1

# we should look at the credible interval and decide in favor of H_0 if theta_0 is inside the 
# credible interval at a suitably large posterior probability content

theta0=0.1

round(interval_estimate_hpd,2)

(theta0>=interval_estimate_hpd[1] & theta0<=interval_estimate_hpd[2]) # condition for accepting H0

# e. PREDICTION -----------------------------------------------------------
#    predictive analysis -----------------------------------------------------

# prior predictive? 
# try to simulate from it
# try to compare simulated relative frequencies with theoretical probabilities
# try to compute approximate and exact expectation 
# posterior predictive? 
# try to simulate from it
# try to compare simulated relative frequencies with theoretical probabilities


# Talking about reparameterization have a look at the following
# library(TailRank)
# ? dbb

# if you cannot install the TailRank try this: 
if (!require("BiocManager", quietly = TRUE)) install.packages("BiocManager")
BiocManager::install("Biobase")


library(rmutil)
?dbetabinom


library(TailRank)
?dbb

# Prior predictive distribution Y~BetaBinom(N,a,b)
support <- 0:20
prob_prior_pred=dbb(support, N=20, u=my_prior_a, v=my_prior_b) 
# exact probabilities for every possible outcome using the prior parameters
sum(prob_prior_pred)

# prior predictive distribution representation
plot(support, prob_prior_pred, type="h", ylab="probability")
points(support, prob_prior_pred, col="red", pch=16)
title(main="Beta binomial distribution")

# Expected value E[Y]

sum(support*prob_prior_pred)

# Comparison with E[Y|theta_hat] with theta_hat=a/(a+b) 

20*mu_prior

# or 

sum(support*dbinom(support,size=20,prob=mu_prior))

# Median ME[Y]

min(support[cumsum(prob_prior_pred)>=0.5]) # min instance of having cum sum >= 0.5 -> median!

# Mode MO[Y]

support[prob_prior_pred==max(prob_prior_pred)] # mode is undefined when a=b=1

# Simulate from the prior predictive distribution

# Sample a single value

rbb(n=1, N=20, u=my_prior_a, v=my_prior_b)

## Two-steps procedure: 
# Step1 (sample theta) - Draw a random prevalence from our Beta prior.
# Step2 (sample Y) - Use that specific theta to flip coins (simulate the Binomial trial).

# 1. simulate from the prior distribution theta~Beta(a,b)
set.seed(12345)
sample_prior_theta = rbeta(n=1, shape1=my_prior_a, shape2=my_prior_b) 
sample_prior_theta

# 2. simulate from the sampling distribution Y|theta~Binom(N,theta)
set.seed(12345)
sample_y_given_theta = rbinom(n=1, size=20, prob=sample_prior_theta) 
sample_y_given_theta

sample_prior_pred=sample_y_given_theta # value sampled from the prior predictive distribution

c(y=sample_y_given_theta,theta=sample_prior_theta) # simulation from the joint variable (Y,theta)

# How to sample 1000 values?

rbb(n=1000, N=20, u=my_prior_a, v=my_prior_b)

# Two-steps procedure

# 1. simulate from the prior distribution theta~Beta(a,b)
set.seed(12345)
sample_prior_theta=rbeta(n=1000,shape1=my_prior_a,shape2=my_prior_b) 
sample_prior_theta

# 2. simulate from the sampling distribution Y|theta~Binom(N,theta)
set.seed(12345)
sample_y_given_theta=rbinom(n=1000,size=20,prob=sample_prior_theta) 
sample_y_given_theta 

sample_prior_pred=sample_y_given_theta # values sampled from the prior predictive distribution

cbind(y=sample_y_given_theta,theta=sample_prior_theta) # simulations from the joint variable (Y,theta)

# How to approximate the summaries (mean, median and mode)?

# approx. mean
mean(sample_prior_pred)

# approx. median
cumsum_prior_pred=cumsum(prop.table(table(sample_prior_pred)))
min(as.numeric(names(cumsum_prior_pred)[cumsum_prior_pred>0.5]))
# or
median(sample_prior_pred,type=1)

# approx. mode
as.numeric(names(table(sample_prior_pred))[table(sample_prior_pred)==max(table(sample_prior_pred))])

