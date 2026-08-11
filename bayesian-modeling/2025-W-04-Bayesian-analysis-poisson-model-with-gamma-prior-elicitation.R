rm(list=ls())

# BM 2025-2026 # Lecture week #04 -----------------------------------------

# last update: 2025-10-23

# Poisson model - CONJUGATE BAYESIAN ANALYSIS
# PRIO<- ELICITATION WITHIN THE GAMMA FAMILY OF DISTRIBUTIONS

# For conditionally i.i.d observations from a Poisson model with rate parameter (expected value)
# equal to theta, suppose that we have set the following conjugate prior on theta:
# \theta~Gamma(shape=s,rate=r)

s <- 3
r <- 3

# do you understand what the following lines of code return?

qgamma(0.5,shape=s,rate=r) # what is this output? --> Median (50th percentile)
qgamma(0.025,shape=s,rate=r) # --> %2.5 percentile

pgamma(2,shape=s,rate=r) - pgamma(0.5,shape=s,rate=r) # what is this output? 
# --> probability mass between 0.5 and 2

# are you able to spot the numerical output in the following graphical representation?

curve(
  dgamma(x,rate=r,shape=s),
  from=0, to=10*sqrt(s/r^2),
  xlab=expression(theta), ylab=expression(pi(theta)),
  main=paste0("Gamma Prior distribution \n ",
              paste0("with rate r=", round(r,1)," and shape s=", round(s,3))
              )
  )

points(qgamma(0.5,shape=s,rate=r),0,col="red",pch=16)
points(qgamma(0.025,shape=s,rate=r),0,col="red",pch=16)

theta_L <- 0.5
theta_U <- 1.5
theta_interval_grid <- seq(theta_L,theta_U,length=1000)
# ?polygon

polygon(
  c(theta_interval_grid,rev(theta_interval_grid)),
  c(0*dgamma(theta_interval_grid,shape=s,rate=r),dgamma(rev(theta_interval_grid),shape=s,rate=r)),
  density = 20)


# Informative prior specification -------------

# Our first goal:

# find suitable hyperparameters (r,s) [r=rate, s=shape] of the gamma prior distribution,
# which turns out to be a conjugate class for the Poisson model to reflect our prior belief on
# the unknown theta parameter [expected value of the number of Poisson events]

# Question: how should I fix the r and s hyperparameter components if 
# I say that my prior (gamma) distribution is centered with:

# mu_0=mean=3
# sigma^2_0=variance=10

# usually we consider the following formal assessments/constraints:
# elicit a prior mean (i.e. guess) [say 3]
# elicit a prior standard deviation (or variance [say 10])

# you need to solve a system of 2 equations with 2 unknowns
# let us fix this values for the prior distribution

r <- 3/10 # mean: s/r = 3 --> s = 3r 
s <- 9/10 # var: s/r^2 = 10 --> 3r/r^2 = 10 --> 3/r = 10, r = 3/10 --> s = 9/10


# let's check by simulating a large number of r.v. i.i.d with that

mean(rgamma(100000,shape=s,rate=r))
# using SLLN = Strong Law of Large Numbers
# we know that this random value should degenerate 
# at mu_0=3 (in the limit) with increasing number of simulations

var(rgamma(100000,shape=s,rate=r))

install.packages("manipulate")
library(manipulate)

manipulate(
  {curve(dgamma(x,rate=r,shape=s),from=0,to=30,
         xlab=expression(theta),ylab=expression(pi(theta)),
         main=paste0("Gamma Prior distribution \n ",
                     paste0("with rate r=",round(r,1),
                            " and shape s=",round(s,3))),n=10000);
    legend(x="topright",legend=c(paste0("rate r=", round(r,3)),
                                 paste0("shape s=",round(s,3)),
                                 paste0("mean =",round(s/r,3)),
                                 paste0("var =",round(s/r^2,3))))
  }
  ,
  r=slider(min=0.1,max=30,step=0.1,initial=10),
  s=slider(min=0.1,max=30,step=0.1,initial=20)
  )

manipulate(
  {curve(dgamma(x,rate=r,shape=s),from=0,to=30,
         xlab=expression(theta),ylab=expression(pi(theta)),
         main=paste0("Gamma Prior distribution \n ",
                     paste0("with rate r=",round(r,1),
                            " and shape s=",round(s,3))),n=2000);
    legend(x="topright",legend=c(paste0("rate r=", round(r,3)),
                                 paste0("shape s=",round(s,3)),
                                 paste0("mean=",round(s/r,3)),
                                 paste0("var =",round(s/r^2,3)),
                                 paste0("P(0,4)=",round(pgamma(4,rate=r,shape=s),3))))
  }
  ,
  r=slider(min=0.1,max=30,step=0.1,initial=3),
  s=slider(min=0.1,max=30,step=0.1,initial=3)
)


# try to modify the code in order to have
# mu_0 and sigma_2_0 as argument of the 2 sliders
gamma_mean <- s/r
gamma_var <- s/r^2
manipulate(
  {
    my_r <- gamma_mean / gamma_var
    my_s <- gamma_mean^2 / gamma_var
    curve(dgamma(x, rate = my_r, shape = my_s), from = 0, to = 40,
          xlab = expression(theta), ylab = expression(pi(theta)),
          main=paste0("Gamma Prior distribution \n ",
                      paste0("prior mean = ", gamma_mean,
                             " prior variance = ", gamma_var)), 
          n = 5000, col="darkgreen", lwd=2, ylim=c(0, 1))
    abline(v=gamma_mean, col="red", lty=2)
    legend(x="topright", legend = c(paste0("rate r=", round(r, 3)),
                                    paste0("shape s=", round(s,3)),
                                    paste0("mean=", round(s/r, 3)),
                                    paste0("var=", round(s/r^2, 3)),
                                    paste0("P(0,4)=", round(pgamma(4, rate = r, shape = s), 3))))
  },
  
  gamma_mean = slider(min=0.01, max = 20, initial = 3, step = 0.1, label = "prior mean"),
  gamma_var=slider(min = 0.1, max = 200, initial = 10, step = 0.1, label = "prior variance")
)

# Conjugate Bayesian analysis for the Poisson model on simulated data ---------

# Our second goal:

# Understand the main tools Bayesian inference
# for the analysis of Poisson count data
# with the help of synthetic data

# Let us simulate "synthetic data"
# in this case count data Y_i from the
# true generating mechanism (random variable)
# Y_i|theta ~ Poisson(theta_cheat)
# We interpret Y as the number of car accidents 
# in Rome on Thursday between 15:00 and 16:00

theta_cheat <- 13 # The truth: 13 accidents per hour
plot(0:35,dpois(0:35,lambda=theta_cheat),type="h")

set.seed(123)
n <- 100
y_obs <- rpois(n,lambda=theta_cheat)
y_obs


sum_y=sum(y_obs) # sufficient statistics
n <- length(y_obs)
n

mean(y_obs) # classical MLE

# 1) Try to assess your prior distribution on theta=(average number of car accidents in Rome on
# Thursday between 15:00 and 16:00) with the help of this graphical tool

s <- 9/10
r <- 3/10

par(mfrow=c(1,1))
curve(dgamma(x,rate=r,shape=s),from=0,to=30,xlab=expression(theta),
      main=paste0("prior"),cex.main=1,1000,ylim=c(0,1), col="blue",lwd=2)

# 2) perform the update of your prior uncertainty based on the observed data

curve(
  dgamma(x, rate=r+n, shape=s+sum(y_obs)),
  from=0, to=30, 
  xlab=expression(theta), main=paste0("prior"), 
  cex.main=0.5,1000, add=TRUE, col="red", lwd=2)
abline(v=mean(y_obs))
length(y_obs)

# Prior mean vs posterior mean
paste0("prior mean: ", s/r) # 3
paste0("posterior mean: ", round((s+sum(y_obs))/(r+n), 3)) # 12.731

# Posterior median
qgamma(0.5,rate=r+n,shape=s+sum(y_obs)) # 12.72748


# Our second goal:

# visually understand how suitable PRIOR hyperparameters (r,s) [r=rate, s=shape] of the gamma 
# distribution
# change in the PRIOR -> POSTERIOR update after some single n=1 or multiple n>1 data
# y_1,...,y_n have been observed
# compare the two distributions graphically

manipulate(
  {par(mfrow=c(2,1), mar=c(2,3,3,1));
    curve(dgamma(x, rate=r, shape=s),
          from=0,to=30,
          xlab=expression(theta), ylab=expression(pi(theta)),
          main=paste0("prior"),cex.main=1.5,1000);
    legend(x="topright",
           legend=c(
             paste0("rate r=", round(r,3)),
             paste0("shape s=", round(s,3)),
             paste0("mean=", round(s/r,3)),
             paste0("var =", round(s/r^2,3)),
             paste0("P(0,4)=", round(pgamma(4,rate=r,shape=s),3))));
    curve(dgamma(x, rate=r+length(y_obs), shape=s+sum(y_obs)),
          from=0,to=30,
          xlab=expression(theta), ylab=expression(pi(theta)),
          main=paste0("posterior"), cex.main=1.5,1000);
    legend(x="topright",
           legend=c(
             paste0("rate r=", round(r+length(y_obs),3)),
             paste0("shape s=",round(s+sum(y_obs),3)),
             paste0("mean=",round((s+sum(y_obs)/(r+length(y_obs))),3)),
             paste0("var =",round(((s+sum(y_obs))/(r+length(y_obs)))^2,3)),
             paste0("P(0,4)=",round(pgamma(4,rate=r+length(y_obs),shape=s+sum(y_obs)),3))))

    abline(v=mean(y_obs),lty=3)
  }
  ,
  r=slider(min=0.1,max=30,step=0.1,initial=3),
  s=slider(min=0.1,max=30,step=0.1,initial=3)

)

par(mfrow=c(1,1))
# re-run the code starting from about line 100
# using a larger value of n (sample size of synthetic data)

# Negative Binomial predictive distributions ---------

# Represent graphically the prior ***predictive*** distribution for a single observation
# corresponding to a prior Gamma distribution with rate r and shape s

?dnbinom

dnbinom(x=3,size=s,prob=r/(r+1)) #theoretical prior predictive distribution
# Given my current uncertainty about the rate, there is a 10.05% chance that exactly 3 
# accidents will occur.
p <- r/(r+1) # probability of success in the underlying sequence of independent Bernoulli trials

support <- 0:35
plot(support,dnbinom(support,prob=p,size=s),type="h")
points(support,dnbinom(support,prob=p,size=s),type="p",pch=16,col="red")
# This represents the "perfect" mathematical prediction of what future data should look like 
# according to our prior

# Draw a large number of simulations (i.i.d.) from that predictive distribution

theta_sim_prior <- rgamma(n=10000,rate=r,shape=s) 
y <- rpois(n=10000,lambda=theta_sim_prior)
# Prior Predictive Simulation

# this is equivalent to running the following loop
y_sim <- rep(NA,10000)

for(i in 1:length(theta_sim_prior)){
  y_sim[i] <- rpois(1,lambda=theta_sim_prior[i])
}

mat <- cbind(theta_sim_prior,y_sim)

head(mat)

mat[300,]
mat[300,2]

# Verify that the distribution of the simulated values is similar to the theoretical prior 
# predictive

plot(prop.table(table(y_sim)))

sim_probs <- prop.table(table(y_sim))
sim_x_values <- as.numeric(names(sim_probs))
points(sim_x_values,sim_probs,type="p",pch=16,col="blue", cex=0.7) # simulation
points(support,dnbinom(support,prob=p,size=s),type="p",pch=16,col="red") # theory


# Represent graphically the posterior ***predictive*** distribution for a single observation

# posterior update
p_star <- (r+n)/(r+n+1) # (r+n) is beta_post
s_star <- s+sum(y_obs) # alpha_post
support <- 0:35
plot(support,dnbinom(support,prob=p_star,size=s_star),type="h",ylim=c(0,0.4))
points(support,dnbinom(support,prob=p_star,size=s_star),type="p",pch=16,col="red")

# if I fix as theta the posterior mean

theta_fix <- (sum(y_obs)+s)/(r+n) # posterior mean: alpha_post / beta_post
theta_fix
points(support,dpois(support,lambda=theta_fix))

# mean of the posterior predictive (negative binomial)
sum(support*dnbinom(support,prob=p_star,size=s_star))
# posterior mean of theta= mean of the (plug-in) Poisson distribution
(s+sum(y_obs))/(r+length(y_obs))

# variance of the posterior predictive
sum(support^2*dnbinom(support,prob=p_star,size=s_star))-sum(support*dnbinom(support,prob=p_star,size=s_star))^2
# variance of the (plug-in) Poisson distribution
sum(support^2*dpois(support,lambda=theta_fix))-sum(support*dpois(support,lambda=theta_fix))^2
# posterior variance of theta
(s+sum(y_obs))/(r+length(y_obs))^2


# updated posterior hyperparameters h*=(alpha_post, beta_post)
alpha_post <- s+sum(y_obs)
beta_post <- r+n

# Plotting the Posterior
curve(dgamma(x, shape = alpha_post, rate = beta_post), 
      from = 0, to = 30,       # Set a reasonable range for x
      col = "red", lwd = 2,    # Standard posterior styling
      main="Posterior dist", ylab = "Density", xlab = "Theta (Rate)")
curve(dgamma(x, shape = s, rate = r), col="blue", lwd=2, add = TRUE)


# Repeat the simulation from the predictive distributions and show what happens
# when the size of the observed sample increase from n=10 to n=500


# Conjugate Bayesian analysis for the Poisson model on real-world data ---------

# Application of the conjugate Poisson-Gamma to real data:
# Students' awards data

rm(list=ls())

d_awards <- read.csv(file="students_awards_poisson_model.csv")
str(d_awards)
head(d_awards)

# Students' id numbers are not sorted. First, let us check whether their are sequential integers...
diff(d_awards$id)
diff(sort(d_awards$id))

#...then we rearrange the rows of the dataset so that the id numbers are in increasing order and
# coerce the id variable to be a factor

d_awards <- d_awards[order(d_awards$id),]
d_awards$id <- factor(d_awards$id)
head(d_awards)
str(d_awards)

# Change the class of the "prog" variable from an integer vector to a factor
table(d_awards$prog)
d_awards$prog <- factor(d_awards$prog,levels=1:3,
                     labels=c("General","Academic","Vocational"))

# Summaries for each variable
summary(d_awards)

# Plot of the number of awards for the entire sample and by study program
f_rel_awards=prop.table(table(d_awards$num_awards))
f_rel_awards

plot(x=0:6,y=f_rel_awards,type="h",ylim=c(0,1),
     main="Number of awards earned by the students\n(overall and by study program)",
     xlab="Number of awards",ylab="")

plot(x=0:6,y=f_rel_awards,type="b",ylim=c(0,1),
     main="Number of awards earned by the students\n(overall and by study program)",
     xlab="Number of awards",ylab="")

for(p in 1:nlevels(d_awards$prog)){
  lines(x=0:6,y=prop.table(table(factor(d_awards$num_awards[d_awards$prog==levels(d_awards$prog)[p]],levels=0:6))),
        type="b",col=(1+p))
}

legend("topright",legend=c("Overall",levels(d_awards$prog)),lty=1,col=1:4)

# Descriptive summaries by study program
aggregate(d_awards$num_awards,by=list(d_awards$prog),mean)
aggregate(d_awards$num_awards,by=list(d_awards$prog),median)
aggregate(d_awards$num_awards,by=list(d_awards$prog),sd)

# Let us focus on the overall number of awards...and use
# the BayesianPoisson-Gamma model to estimate the underlying unknown rate parameter...

# Prior Gamma hyperparameter specification

prior_shape <- 1
prior_rate <- 1

# Sample summaries to update the prior information

s <- sum(d_awards$num_awards)
n <- nrow(d_awards)

# Prior hyperparameter updating

post_shape=prior_shape+s# updated hyperparameter shape after performing the experiment
post_rate=prior_rate+n  # updated hyperparameter rate after performing the experiment


# Let us check the prior distribution and its update into the posterior distribution
# determined through the Bayes' rule

curve(dgamma(x,shape=prior_shape,rate=prior_rate),from=0,to=2,ylim=c(0,8),lty=2)
curve(dgamma(x,shape=post_shape,rate=post_rate),add=TRUE,n=5000)
legend("topright",legend=c("prior distrib.","post distrib."),lty=c(2,1),bty="n")

mean(d_awards$num_awards)

# Point estimate of lambda with the posterior mean

post_mean=post_shape/post_rate
post_mean

# alternative formula exploiting the weighted average interpretation involving the prior and sample mean

w <- n/(prior_rate+n) # weight of the sample information

(1-w)*prior_shape/prior_rate+w*mean(d_awards$num_awards)

# Point estimate of lambda with the posterior mode (available still the shape>=1)

(post_shape-1)/post_rate

# ET 95% credible interval

qgamma(p=c(0.025,0.975),shape=post_shape,rate=post_rate)
abline(v=qgamma(p=c(0.025,0.975),shape=post_shape,rate=post_rate))

# Hypothesis testing example

# H_0: lambda<=1 # average number of awards is at most equal to 1
# H_1: lambda>1

post_prob_H0=pgamma(q=1,shape=post_shape,rate=post_rate)
post_prob_H0
prior_prob_H0=pgamma(q=1,shape=prior_shape,rate=prior_rate)
prior_prob_H0

# Bayes factor

post_odds_H0=post_prob_H0/(1-post_prob_H0)
prior_odds_H0=prior_prob_H0/(1-prior_prob_H0)

BFactorH0=post_odds_H0/prior_odds_H0
BFactorH0

