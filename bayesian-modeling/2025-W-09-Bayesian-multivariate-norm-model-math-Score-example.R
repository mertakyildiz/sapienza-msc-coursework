# updated version
# last update by LT+CM: 20 November 2025

rm(list=ls())

reading=read.csv("2-reading-tests.csv")
str(reading)

## 22 children were given two reading comprehension exams, 
## one before a certain type of instruction 
## and 
## one after

head(reading)
summary(reading)

# perhaps it is worth mentioning some considerations about the continuity of the data 
# and the normality assumption ....

par(mfrow=c(2,2))
hist(reading[,1],main="Pre",xlab="score",freq=FALSE)
abline(v=apply(reading,2,mean)[1])
box()
hist(reading[,2],main="Post",xlab="score",freq=FALSE)
abline(v=apply(reading,2,mean)[1])
box()

plot(density(reading[,1]))
lines(density(reading[,2]),col="red")


plot(reading,xlab="pre-score",ylab="post-score")
abline(0,1)

# ... and the meaning of the parameters

apply(reading,2,mean)

var(reading) # variance-covariance matrix
cor(reading) # correlation matrix


# compute sample means
y_bar_n=colMeans(reading)


# Let us elicit our prior distributions

mu_0 = c(50,50)
Lambda_0 = matrix(c(25^2,0.5*sqrt(25^2*25^2),0.5*sqrt(25^2*25^2),25^2),nrow=2,ncol=2)
25^2
0.5*sqrt(25^2*25^2)

# can you please justify the choice of these hyperparameters?

mu_0
Lambda_0

nu_0=length(mu_0)+2
S_0=Lambda_0


# what is the prior probability that 
# both average scores are between the range [0,100]?

library(mvtnorm)
?rmvnorm
?pmvnorm

# Exact value of the probability?

lowers=c(0,0)
uppers=c(100,100)

pmvnorm(lower=lowers,upper=uppers,mean=mu_0,sigma=Lambda_0)

# Approximate value of the probability

mc_sample=rmvnorm(n=10000,mean=mu_0,sigma=Lambda_0)

head(mc_sample)

par(mfrow=c(1,1))
plot(mc_sample,pch=".",xlab=expression(theta))
points(reading,pch=16,col="red")

# MC approximation of prior mean vector and variance-covariance matrix

colMeans(mc_sample)
var(mc_sample)

# Prior probability that the single pre-test average scores is between the range [0,100]

mean(mc_sample[,1]<=100 & mc_sample[,1]>=0)

# Prior probability that the single post-test average scores is between the range [0,100]

mean(mc_sample[,2]<=100 & mc_sample[,2]>=0)

# Prior probability that the both average scores are between the range [0,100]

condition1=(mc_sample[,1]<=100 & mc_sample[,1]>=0)
condition2=(mc_sample[,2]<=100 & mc_sample[,2]>=0)

mean(condition1 & condition2)


# what about the PRIOR probability that the *mean* of the second test is greater that the mean of the first test? 

mean(mc_sample[,2]>mc_sample[,1])
abline(0,1)

### Let us implement our first Gibbs sampling 

nsim=10000

gibbs_sample_theta=matrix(99,nrow=nsim,ncol=length(mu_0))

head(gibbs_sample_theta)

gibbs_sample_Sigma=array(88,c(nrow(Lambda_0),ncol(Lambda_0),nsim))

gibbs_sample_Sigma[,,1:3]


# Let's put all the simulations into a 
# matrix with nsim rows
# each row contains the vectorized parameters 
# (vector of means an variance-covariance matrix entries)

gibbs_sample_joint=matrix(NA,nrow=nsim,ncol=length(mu_0)+nrow(Lambda_0)*ncol(Lambda_0))

head(gibbs_sample_joint)

dim(gibbs_sample_joint)

gibbs_sample_joint[,1:length(mu_0)]=gibbs_sample_theta
head(gibbs_sample_joint)
gibbs_sample_joint[,(length(mu_0)+1):ncol(gibbs_sample_joint)]=matrix(c(gibbs_sample_Sigma),ncol=nrow(Lambda_0)*ncol(Lambda_0),byrow=TRUE)
head(gibbs_sample_joint)

colnames(gibbs_sample_joint)=c(paste0("theta[",1:length(mu_0),"]"),paste0("Sigma[",paste(rep(1:ncol(Lambda_0),nrow(Lambda_0)),rep(1:nrow(Lambda_0),each=ncol(Lambda_0)),sep=","),"]"))

head(gibbs_sample_joint)


# Initialization of the GS sampler

# starting/current theta
theta=rep(-1,ncol(reading))

gibbs_sample_theta[1,]=theta
head(gibbs_sample_theta)


set.seed(123)

n=nrow(reading)
nu_n=nu_0+n

for(t in 2:nsim){
  
  # sample Sigma from the current full-conditional
  # or better sample its inverse first
  # using the rWishart(...) function
  
  S_theta= (t(reading)-theta)%*%t((t(reading)-theta))
  
  S_n = S_0 + S_theta
  
  Sigma=solve(rWishart(n=1,df=nu_n,Sigma = solve(S_n))[,,1])
  
  # NOTE THAT Sigma = ... is the syntax for the argument of the rWishart function!! It corresponds to our S argument/parameter of the Wishart
  
  # record the sampled covariance matrix
  gibbs_sample_Sigma[,,t]=Sigma
  # now Sigma is the current/update covariance matrix and we condition on this Sigma matrix to sample the mean vector theta
  
  # compute the new parameters of the full conditionals
  Lambda_n = solve( solve(Lambda_0) + n *solve(Sigma))
  mu_n = Lambda_n%*%(solve(Lambda_0)%*%mu_0 + n *solve(Sigma)%*%y_bar_n)
  theta=c(rmvnorm(n=1,mean=mu_n,sigma=Lambda_n))
  gibbs_sample_theta[t,]=theta
  
}

head(gibbs_sample_theta)
gibbs_sample_Sigma[,,1:3]



head(gibbs_sample_joint)
gibbs_sample_joint[,1:length(mu_0)]=gibbs_sample_theta
head(gibbs_sample_joint)
gibbs_sample_joint[,(length(mu_0)+1):ncol(gibbs_sample_joint)]=matrix(c(gibbs_sample_Sigma),ncol=nrow(Lambda_0)*ncol(Lambda_0),byrow=TRUE)

head(gibbs_sample_joint)
colMeans(gibbs_sample_joint)

colMeans(gibbs_sample_theta)
apply(gibbs_sample_Sigma,c(1,2),mean)

y_bar_n
var(reading)


### We cannot visualize the whole joint posterior distribution ..... but ... we can look at some of its marginals


### We can explore interesting features of the posterior distribution 
### via manipulation of the sampled values


# (approx.) posterior mean of the mean parameter of the pre-score
mean(gibbs_sample_theta[,1])
# (approx.) posterior mean of the mean parameter of the post-score
mean(gibbs_sample_theta[,2])

# Let us investigate on the effectiveness of the 
# instructions between the two tests (pre and post)

# Derived parameter delta=theta_2-theta_1: what is this?

head(gibbs_sample_theta[,2]-gibbs_sample_theta[,1])

# (approx.) posterior mean of the mean difference
mean_delta=mean(gibbs_sample_theta[,2]-gibbs_sample_theta[,1])
mean_delta

par(mfrow=c(1,1))
hist(gibbs_sample_theta[,2]-gibbs_sample_theta[,1],freq=FALSE,xlab=expression(theta[2]-theta[1]),main="Posterior distribution of the mean differnce")
lines(density((gibbs_sample_theta[,2]-gibbs_sample_theta[,1])))
points(mean_delta,0,cex=2,pch=13,col="red")

# (approx.) posterior probability that mean_delta>0
plot(gibbs_sample_theta[,1],gibbs_sample_theta[,2])
abline(0,1)
mean(gibbs_sample_theta[,2]>gibbs_sample_theta[,1]) # relative frequency of the points above 
# the line

### Does this ensure that the the second test (post) will be *almost certainly* more successful 
### than the previous one (pre)?


# can we adjust the previous code in order to 
# sample from the final/posterior predictive distribution of 
# the two scores?

head(gibbs_sample_theta)
gibbs_sample_Sigma[,,1:3]

gibbs_sample_new_y=matrix(NA,nrow=nsim,ncol=length(mu_0))

gibbs_sample_joint=matrix(NA,nrow=nsim,ncol=length(mu_0)+nrow(Lambda_0)*ncol(Lambda_0)+length(mu_0))
# the last length(mu_0) columns will record the sample from the joint/double predictive of a examinee

dim(gibbs_sample_joint)

gibbs_sample_joint[,1:length(mu_0)]=gibbs_sample_theta
head(gibbs_sample_joint)
gibbs_sample_joint[,(length(mu_0)+1):(ncol(gibbs_sample_joint)-length(mu_0))]=array(gibbs_sample_Sigma,c(nrow(Lambda_0)*ncol(Lambda_0),nsim))
head(gibbs_sample_joint)

colnames(gibbs_sample_joint)=c(paste0("theta[",1:length(mu_0),"]"),
                               paste0("Sigma[",paste(rep(1:ncol(Lambda_0),nrow(Lambda_0)),rep(1:nrow(Lambda_0),each=ncol(Lambda_0)),sep=","),"]"),
                               paste0("y[",1:length(mu_0),"]"))

head(gibbs_sample_joint)

# re-initialize

# starting/current theta
theta=c(-1,-1)
gibbs_sample_theta[1,]=theta
head(gibbs_sample_theta)

set.seed(123)

n=nrow(reading)

for(t in 2:nsim){
  
  # sample Sigma from the current full-conditional
  # or better sample its inverse first
  # using the rWishart(...) function
  
  S_theta= (t(reading)-theta)%*%t((t(reading)-theta))
  
  S_n = S_0 + S_theta
  
  Sigma=solve(rWishart(n=1,df=nu_n,Sigma = solve(S_n))[,,1])
  
  # NOTE THAT Sigma = ... is the syntax for the argument of the rWishart function!! It corresponds to our S argument/parameter of the Wishart
  
  # record the sampled covariance matrix
  gibbs_sample_Sigma[,,t]=Sigma
  # now Sigma is the current/update covariance matrix and we condition on this Sigma matrix to sample the mean vector theta
  
  # compute the new parameters of the full conditionals
  Lambda_n = solve( solve(Lambda_0) + n *solve(Sigma))
  mu_n = Lambda_n%*%(solve(Lambda_0)%*%mu_0 + n *solve(Sigma)%*%y_bar_n)
  theta=c(rmvnorm(n=1,mean=mu_n,sigma=Lambda_n))
  gibbs_sample_theta[t,]=theta
  
  gibbs_sample_new_y[t,]=c(rmvnorm(n=1,mean=theta,sigma=Sigma))
  
}



head(gibbs_sample_new_y[,])

head(gibbs_sample_joint)
gibbs_sample_joint[,1:length(mu_0)]=gibbs_sample_theta
head(gibbs_sample_joint)
gibbs_sample_joint[,(length(mu_0)+1):(ncol(gibbs_sample_joint)-2)]=matrix(c(gibbs_sample_Sigma),ncol=nrow(Lambda_0)*ncol(Lambda_0),byrow=TRUE)

dim(gibbs_sample_joint)

gibbs_sample_joint[,7:8]=gibbs_sample_new_y[,]
head(gibbs_sample_joint)


gibbs_sample_joint=gibbs_sample_joint[-1,]

# what is this?
plot(density(gibbs_sample_joint[,7]))
mean(gibbs_sample_joint[,7])

# what is this?
plot(density(gibbs_sample_joint[,8]))
mean(gibbs_sample_joint[,8])

plot(gibbs_sample_joint[,7:8])


plot(gibbs_sample_new_y,xlab="pretest",ylab="posttest");abline(0,1,lwd=2,col=2)
points(gibbs_sample_theta,col="blue",pch=".")


mean(gibbs_sample_joint[,8]>gibbs_sample_joint[,7])

gibbs_sample_new_y=gibbs_sample_new_y[-1,]
mean(gibbs_sample_new_y[,2]>gibbs_sample_new_y[,1])


# what is really relevant for explaining the learning goals:
# the means?
# the dependence structure between the two tests?

# How can you make inference on the correlation coefficient?

# What could be an interesting benchmark value to compare with?

temp=gibbs_sample_Sigma[1,2,]/sqrt(gibbs_sample_Sigma[1,1,]*gibbs_sample_Sigma[2,2,])
hist(temp)

mean(temp>0.5)

theta_hat=apply(gibbs_sample_theta,2,mean)
Sigma_hat=apply(gibbs_sample_Sigma,c(1,2),mean)

plot(reading)

abline(theta_hat[2]-Sigma_hat[1,2]/Sigma_hat[1,1]*theta_hat[1],
       Sigma_hat[1,2]/Sigma_hat[1,1],col="red")

lm(reading[,2]~reading[,1])

# some take home messages: 


# once you have the simulation from the posterior you can approximate many 
# (provided they are consistently estimable under MCMC) functional of the 
# posterior or of the predictive posterior even they do not explicitly enter 
# in the simulation device. 
# Example: the correlation as a function of the elements of the covariance matrix Sigma 


# always keep in mind the difference between the mean score (parameter) and the score (observable)

