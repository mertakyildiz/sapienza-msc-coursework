rm(list=ls())

# from Carlin, Gelfand e Smith (1992) 
# Applied Statistics, 41, 389-405
# Hierarchical Bayesian Analysis of Change-Point Problems

# BEST PRACTICE:
# before implementing a GS to perform your Bayesian real data analysis
# with a "new" model
# 
# do first simulate synthetic data from the model (say with n_obs=100) 
# with known TRUE parameter values
# and make inference on the simulated data 

# INGREDIENTS:

# TRUE (fixed, known) parameters

set.seed(1234)
n_obs=100
m_true=30
# n_obs=100*6
# m_true=30*6
lambda_true=1.5
phi_true=3.5

# Let us always start from synthetic data

# i.e. from a *KNOWN* MODEL from which 
# we simulate our dataset to be analyzed

y_firstperiod=rpois(n=m_true,lambda=lambda_true)
y_secondperiod=rpois(n=n_obs-m_true,lambda=phi_true)

y=c(y_firstperiod,y_secondperiod)

plot(y,xlab="t",type="h")
title=(main="Simulated data")

points(1:m_true,y_firstperiod,pch="x",col="red",font=2)
points((m_true+1):n_obs,y_secondperiod,pch="+",col="blue",font=2)

# NOTICE WE CAN color THIS PLOT because WE HAVE SIMULATED OUR DATA!! 
# In a real data application we do not know the change-point time 
# and hence we cannot assign a color.


# We would like to carry out a full Bayesian analysis 
# and perhaps we would like to approximate (among other things)
# (posterior) expectations of the unknown parameters of the statistical model 

# - lambda
# - phi 
# - m



# We will exploit the Gibbs Sampling since we can determine 
# all the full conditionals of pi(lambda,phi,m|y)

# CAREFUL! parameterization of the gamma density in R 

# lambda|y,phi,m ~ Gamma(ip_alpha_rate+m,ip_betip_hape+sum(y))
# phi|y,m,lambda ~ Gamma(ip_a_rate+n-m,ip_b.shape+sum(y))
# m|y,lambda,phi ~ exp(log(lambda)*(newbetip_hape+sum(y[1:m])-1) -lambda*(newalpha_rate+m)
#                      + log(phi)*(ip_b.shape+sum(y[(m+1):n_obs])-1) - phi*(b+n-m)         )  m=1,...,n-1

# fix some (prior) values on the hyperparameters (parameter of the prior distribution)

ip_alpha_rate=0.1
ip_betip_hape=0.2
ip_a_rate=0.1
ip_b.shape=0.7

# what uncertainty on the parameters?


# fix the length of the simulated chains
# and then 
# initialize the corresponding vectors

n_iter=10000

lambda=rep(NA,n_iter+1)
phi=rep(NA,n_iter+1)
m=rep(NA,n_iter+1)

m_support=seq(1,n_obs-1)

# initialize the chain at time t=0 [1]

 lambdip_tart=lambda[1]=1.5
 phistart=phi[1]=3.5
 m_start=m[1]=m_true

# is it fair? maybe ... well, of course not ... but this is certainly a good starting point!

# otherwise try to see what happens with different values like ...

# lambdip_tart=lambda[1]=5
# phistart=phi[1]=7
# m_start=m[1]=60


stat_y_firstperiod=cumsum(y)[-length(y)]
stat_y_secondperiod=sum(y)-stat_y_firstperiod

# for all m in m_support

t=1
for(t in 1:n_iter){

# UPDATE POISSON PARAMETER FOR THE FIRST PERIOD 

lambda[t+1]=rgamma(1,shape=ip_betip_hape+sum(y[1:m[t]]),rate=ip_alpha_rate+m[t])
# if you want to reduce the computational burden 
# you can avoid computing sum(y[1:m[t]]) n_iter time
# and do it only one for each t 
# before starting the Gibbs Sampling

# lambda[t+1]=rgamma(1,shape=ip_betip_hape+stat_y_firstperiod[m[t]],rate=ip_alpha_rate+m[t])

# UPDATE POISSON PARAMETER FOR THE SECOND PERIOD 


phi[t+1]=rgamma(1,shape=ip_b.shape+sum(y[(m[t]+1):n_obs]),rate=ip_a_rate+n_obs-m[t])

# same comment as above
#phi[t+1]=rgamma(1,shape=ip_b.shape+stat_y_secondperiod[m[t]],rate=ip_a_rate+n_obs-m[t])

# UPDATE changepoint 
# using the full-conditional (discrete) masses

# CAREFUL!! we need to rescale on a proper range in order to avoid overflows
# related to exponentials
# (use log-scale!)

logci=log(lambda[t+1])*(stat_y_firstperiod) + log(phi[t+1])*(stat_y_secondperiod) - lambda[t+1]*(m_support)- phi[t+1]*(n_obs-m_support)

# exp(logci)

# back to the natural scale
m_full_conditional_nn=exp(logci-max(logci))

sum(exp(logci-max(logci)))

# NOTE that sample(...) does not need probability masses but *positive* masses (up to proportionality constant)

m[t+1]=sample(x=m_support,size=1,prob=m_full_conditional_nn)


}



jointchain=data.frame(lambda,phi,m)
# have a look at the simulated states of the GS Markov Chain
head(jointchain)
head(m)

# MAIN PARAMETR OF INTEREST 
m_support

# Let us have a look at the results of the simulations:
# let us focus first on the empirical distribution 
# over the discrete support as an approximation of the marginal posterior distribution of the "change-point" parameter m 

plot(m,type="l",main="Trace plot of the \"change-point\" m component")
plot(1:100,m[1:100],type="l",main="Trace plot of the \"change-point\" m component")

table(c(m,m_support))-1
# can you understand why we subtract 1 to all frequencies
# computed by the table(...) function?

plot(prop.table(table(m)))
plot(prop.table(table(c(m,m_support))-1))

prop.table(table(m))
prop.table(table(c(m,m_support))-1)

plot(prop.table(table(c(m,m_support))-1),ylab="approx. posterior prob masses",main="Approximation of the posterior probability distribution of m")

# To compute the "empirical" mode
# corresponding to the approximation of the posterior mode of m 
m_support[which.max(prop.table(table(c(m,m_support))-1))]

points(m_support[which.max(prop.table(table(c(m,m_support))-1))],0,col="red",pch=16,cex=1)

# mean(m==25) 

# but it is interesting to see also the empirical distribution of the continuous lambda in terms of its histogram

hist(lambda)
hist(lambda,prob=TRUE)
hist(phi,prob=TRUE)

hist(lambda,main="...",prob=TRUE)
hist(phi,main="...",prob=TRUE)

# now let us focus on the "quality of the approximation"
# are there signs which should make us worried about possible 
# pratical impact of the approximation error? 

# FIRST OF ALL: TRACE PLOTS to get a feeling about 
# 1) the influence of the starting point 
# and 
# 2) possible impact of autocorrelation 

mean(lambda[-c(1:100)])

plot(lambda,type="l")
acf(lambda)
acf(m)
acf(phi)

plot(phi,type="l")
acf(phi)
length(phi)

mean(phi)
hist(phi)



# how to get an evaluation of the error of approximation
LaplacesDemon::MCSE(phi)
LaplacesDemon::MCSE(phi,method="sample.variance")

# effective sample size and its relation with 
# the evaluation of the error of approximation
LaplacesDemon::ESS(phi)
length(phi)
sd(phi)/sqrt(length(phi)) # wrong evaluation (it ignores autocorrelation)
sd(phi)/sqrt(LaplacesDemon::ESS(phi))

?LaplacesDemon::MCSE
?LaplacesDemon::ESS

plot(m,type="l")
acf(m)
LaplacesDemon::ESS(m)

# THE (MCMC) SUMMARIES

# plot(table(m[]))
# plot(table(m[2500:5001]))

### Now let us explore the result of a simulation 
### from a Markov Chain with stationary distribution 
### corresponding to the (joint) posterior distribution 
### of the parameter of our change-point statistical model of interest

par(mfrow=c(2,2))
hist(m,main="wrong way \n of plotting a discrete distribution")
plot(lambda,phi)
plot(prop.table(table(m)),type="h",main="rigorous way \nof plotting a discrete distribution",ylab="absolute frequencies")
abline(v=m_true,col="red",lwd=3,lty=3)
plot(prop.table(table(c(m,m_support))-1),type="h",main="rigorous way \nof plotting a discrete distribution",ylab="relative frequencies")
abline(v=m_true,col="red",lwd=3)


# NOW LET US PROVIDE SOME INFERENTIAL FINDINGS WITH OUR BAYESIAN ANALYSIS AND COMPARE THEM WITH THE TRUE MODEL PARAMETERS!!

m_support

# one way of summarizing the marginal posterior of m|data
prop.table(table(m))
names(which.max(prop.table(table(m))))

# alternatively
mean(m)



# TWO IMPORTANT THINGS 

# Don't forget to (possibly) remove some of the initial T_0 simulations

# Don't forget to assess posterior uncertainty 


# WHAT ABOUT THE OTHER TWO PARAMETERS?


summary(lambda)
mean(lambda)
quantile(lambda,prob=c(0.025,0.975))
quantile(lambda,seq(0.1,0.9,0.1))

# SIMILARLY FOR phi

summary(phi)
mean(phi)
quantile(phi,prob=c(0.025,0.975))

quantile(phi,seq(0.1,0.9,0.1))

# OTHER FEATURES
# WHICH ARE FUNCTIONS OF ALL OR PART 
# OF THE PARAMETER VECTOR

# axis(1,at=seq(2,100,2),cex=0.5,las=2)
hist(lambda/phi,prob=TRUE)
mean(lambda/phi)
cor(lambda,phi)

# what do you expect if I change (increase) n_obs ?

# what kind of posterior summaries would you report?


# now *you* can use the real data to carry on your first approximate MCMC Bayesian inference!!!

getwd()
disasters=read.csv("coal-mining-disasters.csv")
str(disasters)


plot(disasters$year,disasters$n.disasters,main="Number of fatal accidents in UK coal mining sites\n[real data]",xlab="year",ylab="number of accidents",type="h")

# recycle your previous code but .... careful!!

y=disasters$n.disasters
n_obs=length(y)

m_support=seq(1,n_obs-1)
plot(y,type="h")

set.seed(1234)

# re-use the previous code ......

# and provide: 

# - your Bayesian point estimate of the change point time 
#   by approximating the posterior mode of m

# - your Bayesian point estimate of the change point time 
#   by approximating the posterior mode of m

# - your Bayesian point estimate of the improvement of the 
#   safety conditions measured by the ratio 
#   of the expected number of accident 
#   of the first period over the second period


