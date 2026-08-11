#### BAYESIAN MODEL FOR CATEGORICAL DATA: CONJUGATE ANALYSIS FOR A MULTINOMIAL MODEL

# Last update: 07 November 2025.

### 0. Categorical data representation ----

library("correlationfunnel")

df <- data.frame(eye_color=c("light blue","green","green","brown","light blue","light blue"))
df
binarize(df)
# we check visually that each row has one and only one "1"-value
# and provide the correspondence between 
# categories and their binarization into the same data.frame object
data.frame(df,binarize(df))


# we now verify with R that the sum of each binary row is 1 
apply(binarize(df),1,sum)
rowSums(binarize(df))

# this makes one column possibly redundant since it can be recovered 
# by a linear transformation of the others.
# For instance, the first entries of each row
# (corresponding to the first column of the binary representation)
binarize(df)[,1]
# can be derived from the sub-matrix of the remaining entries 
# (i.e. the last k-1 columns)
binarize(df)[,-1]
# as follows
tibble::tibble(1-apply(binarize(df)[,-1],1,sum))
binarize(df)[,1]

# let us consider the particular case with k=2 categories 
# corresponding to the binary Bernoulli case

df2 <- data.frame(bernoulli_event=c("success","failure","success","success","failure","failure"))
df2                 
# Assume that df2 has been observed:
binarize(df2)
# can you tell what is our *standard representation of the observed Bernoulli realizations* in binarize(df2)?

data.frame(df2,binarize(df2))

# it is the last column corresponding to bernoulli_event__succes

### 1. Data simulation from a multinomial model-----

# Sample size and true values of the parameters

k=3
theta.star=c(0.5,0.3,0.2)
k==length(theta.star)
n=5

## Simulated data from the multinomial distribution 
## with parameters (n=5,theta.star==c(0.5,0.3,0.2))

# ?rmultinom # in the "stats" package 

set.seed(48695)
?rmultinom
# rmultinom(n=1,size=n,prob=theta.star)
s.counts=c(rmultinom(n=1,size=n,prob=theta.star))
# why we have put c(...)?
# how we should handle rmultinom(...)
# when we simulate multiple say 6 i.i.d. copies with 
# rmultinom(n=6,size=n,prob=theta.star)
# t(rmultinom(n=6,size=n,prob=theta.star))

s.counts
f=prop.table(s.counts)
f

### 2. Prior setting -----

# Several packages are available for the Dirichlet distribution...

# ??dirichlet

# install.packages("DirichletReg")
library("DirichletReg")

?rdirichlet

rdirichlet(n=1, alpha = c(1,1,1))
rdirichlet(n=10,alpha=c(1,1,1))
rowSums(rdirichlet(n=10,alpha=c(1,1,1)))

# Visualizing samples from different Dirichlet distributions
# This is one way of getting some graphical idea of what are 
# the different characteristics of these priors.

plot(DR_data(rdirichlet(n=1000,alpha=c(1,1,1))),dim.labels=expression(theta[1],theta[2],theta[3]))
plot(DR_data(rdirichlet(n=1000,alpha=c(5,15,5))),dim.labels=expression(theta[1],theta[2],theta[3]))
# each dot is a single drawing


# let us locate the mode
alpha=c(5,15,5) # we are eliciting an informative prior (not flat, favoring theta_2)
Mo <- (alpha-1)/(sum(alpha)-length(alpha)) # mode (when sum(alpha)>k)
Mo
alpha/sum(alpha)
par(new=TRUE)
plot(DR_data(rbind(Mo)),reset_par=FALSE,cex=4,col="yellow")


plot(DR_data(rdirichlet(n=1000,alpha=c(0.4,0.2,0.1))),dim.labels=expression(theta[1],theta[2],theta[3]))
# dots located on the edges resembles sparse probability mass function

# In order to better understand the coordinate system in this triangle plot

single_point <- matrix(c(0.2,0.7,0.1),nrow=1)
#single_point <- matrix(c(0.005,0.99,0.005),nrow=1)
plot(DR_data(single_point),pch="*",cex=4,,dim.labels=expression(theta[1],theta[2],theta[3]))

# to interpret the graph bear in mind: 
# each vertex correspond to a degenerate distribution
# with all the probability mass concentrated in the support point corresponding 
# to the index of the vertex i.e. the theta_i=1 and theta_j=0 for i!=j
# to get the 3 coordinates of each point follow the "diagonal" projections
# in the direction pointing at the side of the triangle 
# which lies opposite to the vertex 
# using the left-wing alternative direction 
# looking from the side corresponding to the projection)

# you can read the theta_i coordinate 
# on the side of the triangle which  
# departs from the theta_i vertex and has value 1
# corresponding to the vertex

# in order to understand the behavior of the 
# density function with different values of the 
# shape parameter (and concentration)
# you may also consult the animated 3-d plot here 
# https://en.wikipedia.org/wiki/File:LogDirichletDensity-alpha_0.3_to_alpha_2.0.gif


# CONJUGATE BAYESIAN ANALYSIS 


# Prior 1: flat prior Dirich(1,1,1) ======>>>>> Dirich(1+s[1],1+s[2],1+s[3])

hyp.prior1=rep(1,k)

# Let us compare the "shape" of the prior 
# from the visual understanding 
# of the distribution of a large number of simulations from the prior

plot(DR_data(rdirichlet(n=1000,alpha=hyp.prior1)),dim.labels=expression(theta[1],theta[2],theta[3]))

s.counts
f

# with the "shape" of the posterior
# ======>>>>> Dirich(1+s[1],1+s[2],1+s[3])
# from the visual understanding 
# of the distribution of a large number of simulations from the prior

plot(DR_data(rdirichlet(n=1000,alpha=hyp.prior1+s.counts)),dim.labels=expression(theta[1],theta[2],theta[3]))

f
# express your comments

# Prior 2: informative NON-flat prior Dirich(5,15,5) 

hyp.prior2=c(5,15,5)
hyp.prior2/sum(hyp.prior2)
  
# Let us compare the "shape" of the prior 
# from the visual understanding 
# of the distribution of a large number of simulations from the prior

plot(DR_data(rdirichlet(n=1000,alpha=hyp.prior2)),dim.labels=expression(theta[1],theta[2],theta[3]))



# express your comments on the comparison 
# between the two different prior distributions
# corresponding to the current hyp.prior2 and the previous hyp.prior1

# Now let us consider the "shape" of the posterior corresponding
# from the visual understanding 
# of the distribution of a large number of simulations from the current posterior
# ======>>>>> Dirich(5+s[1],15+1+s[2],5+s[3])

plot(DR_data(rdirichlet(n=1000,alpha=hyp.prior2+s.counts)),dim.labels=expression(theta[1],theta[2],theta[3]))

# you should understand why this posterior looks more similar to the prior 

# Prior alpha_0 parameter i.e. strengths or "sample sizes" 
# how effective is the sample in determining the results - sensitivity analysis

hyp.prior=cbind(hyp.prior1,hyp.prior2)
hyp.prior
hyp.prior_alpha_0 = colSums(hyp.prior)
hyp.prior_alpha_0


### 3. Bayesian point estimation (using different priors) -----

# Posterior means corresponding to different priors

hyp.post=t(hyp.prior+s.counts) # function t for transposing
hyp.post # hyperparameters obtained from the first and second prior elicitation
rownames(hyp.post) <- c("hyp.posterior1","hyp.posterior2")

t(hyp.prior)

post.means=hyp.post/rowSums(hyp.post)
prop.table(hyp.post,1)
round(post.means,4)


# Posterior modes

post.modes=(hyp.post-1)/rowSums(hyp.post-1)
round(post.modes,4)

theta.mle=s.counts/n
prop.table(s.counts)
theta.mle
f


# Posterior medians

post.med=rbind(hyp.prior1=qbeta(p=0.5,shape1=hyp.post[1,],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,]),
               hyp.prior2=qbeta(p=0.5,shape1=hyp.post[2,],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,]))
round(post.med,4)


### 4. Bayesian interval estimation -----

## 95% ET intervals

# With the flat prior

ET.95.1=cbind(ET95.lower=qbeta(p=0.025,shape1=hyp.post[1,],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,]),
              ET95.upper=qbeta(p=0.975,shape1=hyp.post[1,],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,]))
round(ET.95.1,4) # returns the credible intervals for theta_1, 2 and 3 under this prior elicitation

# With the informative prior

ET.95.2=cbind(ET95.lower=qbeta(p=0.025,shape1=hyp.post[2,],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,]),
              ET95.upper=qbeta(p=0.975,shape1=hyp.post[2,],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,]))
round(ET.95.2,4) # returns the credible intervals for theta_1, 2 and 3 under this prior elicitation

# with the informative prior elicitation, the width of the credible intervals are narrower so it
# is discriminating much more than the one with a flat prior

## Note: When we have an extreme prior, namely the most extreme is directly assigning values to
# thetas, we won't use the information from the sample. So basically we don't learn anything.
# The other extreme is picking a flat prior which means that don't assign any favor to any value
# a priori. 

# 95% HPD intervals
#
#install.packages("TeachingDemos")
library("TeachingDemos")

# With the flat prior

HPD.95.1=rbind(hpd(qbeta,conf=0.95,shape1=hyp.post[1,1],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,1]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[1,2],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,2]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[1,3],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,3]))
colnames(HPD.95.1)=paste0("HPD95.",c("lower","upper"))
round(HPD.95.1,4)

# With the informative prior

HPD.95.2=rbind(hpd(qbeta,conf=0.95,shape1=hyp.post[2,1],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,1]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[2,2],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,2]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[2,3],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,3]))
colnames(HPD.95.2)=paste0("HPD95.",c("lower","upper"))
round(HPD.95.2,4)

### 5. Increasing the sample size -----

## And when n increases...?
## we are getting more info from the data about the unknown parameter

n=1000

## Simulated data from the multinomial distribution

set.seed(48695)
s.counts=c(rmultinom(n=1,size=n,prob=theta.star))
s.counts
s.counts/sum(s.counts) # relative frequencies
# when the sample size increases, the relative frequencies are getting closer to true values

# your prior elicitation is less critical when we have a larger sample
# the gap between different prior elicitation are getting smaller by the sample size enlarges 


# Posterior means

hyp.post=t(hyp.prior+s.counts)
rownames(hyp.post) <- c("hyp.posterior1","hyp.posterior2")
hyp.post

post.means=hyp.post/rowSums(hyp.post)
round(post.means,4)

# Posterior medians

post.med=rbind(hyp.prior1=qbeta(p=0.5,shape1=hyp.post[1,],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,]),
               hyp.prior2=qbeta(p=0.5,shape1=hyp.post[2,],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,]))
round(post.med,4)

# Posterior modes

post.modes=(hyp.post-1)/rowSums(hyp.post-1)
round(post.modes,4)

theta.mle=s.counts/n
theta.mle

# three location measures (posterior mean/median/mode) are getting more and more similar to each
# other when the sample size is increasing and the sampling dist. converges to multivariate norm.


## 95% ET intervals

# With the flat prior

ET.95.1=cbind(ET95.lower=qbeta(p=0.025,shape1=hyp.post[1,],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,]),
              ET95.upper=qbeta(p=0.975,shape1=hyp.post[1,],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,]))
round(ET.95.1,4)

# With the informative prior

ET.95.2=cbind(ET95.lower=qbeta(p=0.025,shape1=hyp.post[2,],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,]),
              ET95.upper=qbeta(p=0.975,shape1=hyp.post[2,],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,]))
round(ET.95.2,4)


# HPD with the flat prior

HPD.95.1=rbind(hpd(qbeta,conf=0.95,shape1=hyp.post[1,1],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,1]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[1,2],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,2]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[1,3],shape2=hyp.prior_alpha_0[1]+n-hyp.post[1,3]))
colnames(HPD.95.1)=paste0("HPD95.",c("lower","upper"))
round(HPD.95.1,4)

# HPD with the informative prior

HPD.95.2=rbind(hpd(qbeta,conf=0.95,shape1=hyp.post[2,1],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,1]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[2,2],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,2]),
               hpd(qbeta,conf=0.95,shape1=hyp.post[2,3],shape2=hyp.prior_alpha_0[2]+n-hyp.post[2,3]))
colnames(HPD.95.2)=paste0("HPD95.",c("lower","upper"))

round(HPD.95.2,4)


### 6. Visualizing the 2-dim simplex in a 3-dim space -----

library(rgl)

vertices <- rbind(
  c(0, 0, 0),
  c(1, 0, 0),
  c(0, 1, 0),
  c(0, 0, 1)
)

faces <- combn(4,3)

triangles3d(rbind(
  vertices[faces[1,1],],
  vertices[faces[2,1],],
  vertices[faces[3,1],]
), color="red", alpha=0.4)



for(f in 2:3){
  triangles3d(rbind(
    vertices[faces[1,f],],
    vertices[faces[2,f],],
    vertices[faces[3,f],]
  ), color="yellow", alpha=0.4)
}


triangles3d(rbind(
  vertices[faces[1,4],],
  vertices[faces[2,4],],
  vertices[faces[3,4],]
), color="blue", alpha=0.4)

# highlight vertices: the origin first
spheres3d(vertices[1,], radius= 0.03, color = "orange")
# highlight the other vertices
spheres3d(vertices[-1,], radius= 0.03, color = "blue")

edges <- combn(4, 2)
for(e in 1:6){
  shade3d(cylinder3d(rbind(vertices[edges[1,e],],vertices[edges[2,e],]), 
                     radius = 0.02, sides = 30), col="yellow")
}

mtext3d(text=expression(~" "~theta[1]),at=0.1,edge="x+",cex=3,adj=0)
mtext3d(text=expression(" "~" "~" "~" "~theta[2]),at=0.5,edge="y+",cex=3,adj=1)
mtext3d(text=expression(" "~" "~theta[3]),at=0.9,edge="z+",cex=3,adj=1)
axes3d()
title3d(sub = "2-dim symplex representation in the redundant parameterization",line=7,cex=1.5,floating=TRUE)

# Note that the red triangle corresponding to the 
# projection of the 2-dim symplex on the (theta_1,theta_2) plane
# corresponds to 
# the 2-dim symplex representation in the essential parameterization

# mtext3d(text="theta1",at=0.1,edge="x+",cex=1.2,adj=0)
# mtext3d(text="theta2",at=0.5,edge="y+",cex=1.2,adj=1)
# mtext3d(text="theta3",at=0.9,edge="z+",cex=1.2,adj=1)
# rgl.postscript('3dplot.pdf', fmt = 'pdf')


###    Reference for the Dirichlet distribution ----------------------------
# Dirichlet and Related Distributions: Theory, Methods and Applications
# Author(s):Kai Wang Ng, Guo-Liang Tian, Man-Lai Tang
# Print ISBN:9780470688199 |Online ISBN:9781119995784 |DOI:10.1002/9781119995784
# Copyright © 2011 John Wiley & Sons, Ltd
# Book Series:Wiley Series in Probability and Statistics

