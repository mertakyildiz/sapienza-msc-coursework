rm(list=ls())

# Gibbs Sampling: toy example for a bivariate Gaussian target -------------

# last update: 13 November 2025
# §§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§§ ----

##### This is our first implementation of a Gibbs Sampling algorithm 
##### We start with a ***toy example*** of MCMC algorithm

# ### Preliminary illustration of the multivariate normal in R ---------------------

# Visualization of our target bivariate Gaussian distribution ------------

#### Let us visualize the target distribution first 
#### in the case where our target distribution for
#### (X,Y) is a (correlated) bivariate Gaussian with
#### correlation rho=0.7

#we then play with different alternative correlation structures
rho=0.7
#rho=-0.99
#rho=0.99
#rho=0
library(mvtnorm)

# mean vector mu  ...
mu=c(0,0)

# ... and variance-covariance matrix Sigma
Sigma=matrix(c(1,rho,rho,1),ncol=2)

mu
Sigma

# to visualize we need grids of points
xx=seq(-4,4,0.1)
yy=seq(-4,4,0.1)
temp=cbind(rep(xx,length(yy)),rep(yy,each=length(xx)))
length(xx)
length(yy)
str(temp)
# 81^2

zz=matrix(dmvnorm(temp,mean=mu,sigma=Sigma),nrow=length(xx))


# 3-dim interactive visualization via the rgl package ---------------------

library(rgl)
open3d()
persp3d(x=xx,y=yy,z=zz,xlab="X",ylab="Y",zlab="f(x,y)",main=paste("Bivariate Normal - rho =",rho),col="green3")
grid3d(c("x", "y+", "z"), n =20)


# 2-dim static visualization using the contour(...) function ---------------------
# with a 2-dim static visualization 
# of the projected contours of the elliptical regions with equal density
# by means of the contour(...) function
contour(x=xx,y=yy,z=zz,lwd=3) 

# examples of computation of the bivariate density ------------------------
# bivariate density in 3 different (bivariate) points
dmvnorm(c(0,0),mean=mu,sigma=Sigma)
dmvnorm(c(0,1),mean=mu,sigma=Sigma)
dmvnorm(c(0,1),mean=mu,sigma=Sigma)

# arrange all the 3 points into a matrix by row-binding
rbind(c(0,0),c(0,1),c(0,1))
dmvnorm(rbind(c(0,0),c(0,1),c(0,1)),mean=mu,sigma=Sigma)


# **directly*** sample 1000 ***i.i.d.*** from the bivariate Gaussian --------

sample2=rmvnorm(3000,mean=mu,sigma=Sigma)
points(sample2,pch=16)

# ### Illustration of the implementation of a Gibbs sampling ---------------------


# Visualization of full-conditionals  ----------------------------------------------------
#### Let us visualize the full conditionals 
#### for simulating X|Y and Y|X

# but also static 3-dim plot
persp(xx,yy,zz,zlim=c(0,0.35))

# with a title, colors and a better viewpoint 
persp(xx,yy,zz,zlim=c(0,0.35),theta=30,phi=35,col = "lightblue",xlim=c(-4,4),ylim=c(-4,4),main="Bivariate correlated Gaussian density",xlab=expression(theta[1]),ylab=expression(theta[2]),zlab="density")



# we redraw the plot and overlap a RED line/band to highlight the initial full-conditionals
# provided that the first initial point at t=0 is x=0.5 y=-0.8

persp(xx,yy,zz,zlim=c(0,0.35),theta=30,phi=35,col = "lightblue",xlim=c(-4,4),ylim=c(-4,4))

# add a "stripe" highlighting the full-conditional for x|y 
xx=seq(-4,4,0.1)
yy=c(-0.8,-0.75) 
temp=cbind(rep(xx,2),rep(yy,each=length(xx)))
zz=matrix(dmvnorm(temp,mean=mu,sigma=Sigma),nrow=length(xx))
par(new=T)
persp(xx,yy,zz,zlim=c(0,0.35),theta=30,phi=35,col = "red",xlim=c(-4,4),ylim=c(-4,4))

# add a "stripe" highlighting the full-conditional for y|x
xx=c(0.4,0.45)
yy=seq(-4,4,0.1)
temp=cbind(rep(xx,each=length(yy)),rep(yy,2))
zz=matrix(dmvnorm(temp,mean=mu,sigma=Sigma),nrow=length(xx),byrow=T)
par(new=T)
persp(xx,yy,zz,zlim=c(0,0.35),theta=30,phi=35,col = "green",xlim=c(-4,4),ylim=c(-4,4))

title(main="Highlighting full-conditionals in the bivariate normal case")


# Coding a Gibbs sampling with a Bivariate Normal target ---------------------------

# we can get a better understanding 
# by changing values to: 

# - nsim
# - rho
# - theta1_0, theta2_0
# - burn_in

#nsim=30
nsim=1000
#nsim=10000

rho=0.7
# rho=0.99
# rho=0

set.seed(123)
# initialization of the starting point

theta1_0=100
theta2_0=100
# theta1_0=0
# theta2_0=0

present_theta1=theta1_0
present_theta2=theta2_0

theta1sim=c(present_theta1)
theta2sim=c(present_theta2)

cbind(theta1sim, theta2sim)

for(t in 1:nsim){

# generic iteration (updating) at time t 

updated.theta1=rnorm(n=1,mean=rho*present_theta2,sd=sqrt(1-rho^2))
updated.theta2=rnorm(n=1,mean=rho*updated.theta1,sd=sqrt(1-rho^2))

present_theta1=updated.theta1
present_theta2=updated.theta2

theta1sim=c(theta1sim,present_theta1)
theta2sim=c(theta2sim,present_theta2)

}

thetasim=cbind(theta1sim,theta2sim)
head(thetasim)
plot(thetasim,pch=16,cex=1,type="b")
points(thetasim,col="red",pch=".")
# text(thetasim,text=1:length(thetasim),col="red",pch=".")


thetasim
thetasim[,1]

# we can average all the simulations
mean(thetasim[,1])  # approximation of 
mean(thetasim[,2])
var(thetasim[,1])
var(thetasim[,2])
mean(thetasim[,1]*thetasim[,2])

hist(thetasim)
plot(thetasim[,1])



burn_in <- 0
# burn_in <- 40
# burn_in <- 100
# burn_in <- 400

# we (probably) do a better job when we average 
# all the simulations except for the first burn_in
mean(thetasim[(burn_in+1):(nsim+1),1])
mean(thetasim[(burn_in+1):(nsim+1),2])
# here we have approximated theoretical quantities that 
# are related to each of the marginal distributions of the 
# bivariate random vector

# we can perhaps focus on other quantities like the 
# correlation coefficient
# which depends more substantially on the joint distribution structure

cor(thetasim[,1],thetasim[,2])
rho
cor(thetasim[(burn_in+1):(nsim+1),1],thetasim[(burn_in+1):(nsim+1),2])
rho

# an important role in the approximation error 
# is played by the autocorrelation function

acf(thetasim[,1])

nsim=100000



# A more efficient and possibly explicit code  ----------------------------
# initialization
theta1_0=-30
theta2_0=30
present_theta1=theta1_0
present_theta2=theta2_0
theta1sim=rep(NA,nsim+1)
theta2sim=rep(NA,nsim+1)
theta1sim[1]=theta1_0
theta2sim[1]=theta2_0
for(t in 1:nsim){
  
  # generic iteration (updating) at present time t 
  # the future t+1 simulations
  
  theta1sim[t+1]=rnorm(1,mean=rho*theta2sim[t],sd=sqrt(1-rho^2))
  # note in the rnorm(...) there is theta2sim[t]
  theta2sim[t+1]=rnorm(1,mean=rho*theta1sim[t+1],sd=sqrt(1-rho^2))
  # note in the rnorm(...) there is theta1sim[t+1]
  
  }

thetasim=cbind(theta1sim,theta2sim)

plot(theta1sim,theta2sim);abline(h=0);abline(v=0)

# plot(theta1sim,theta2sim,xlim=c(-5,5),ylim=c(-5,5));abline(h=0);abline(v=0)

# first 10 
# plot(theta1sim[1:10],theta2sim[1:10]);abline(h=0);abline(v=0)
# text(theta1sim[1:10]+1,theta2sim[1:10]+1,label=1:10)

mean(theta1sim)
mean(theta2sim)
cor(theta1sim,theta2sim)

burn_in <- 100

cor(theta1sim[-(1:burn_in)],theta2sim[-(1:burn_in)])



# Our Gibbs sampling written as a function!! ------------------------------
gibbs_biv_norm<-function(nsim,theta1_start,theta2_start,rho){
  theta1_sim <- rep(NA,nsim+1)
  theta2_sim <- rep(NA,nsim+1)
  theta1_sim[1] <- theta1_start
  theta2_sim[1] <- theta2_start
  for(t in 1:nsim){
    theta1_sim[t+1]<-rnorm(1,mean=rho*theta2_sim[t],sd=sqrt(1-rho^2))
    theta2_sim[t+1]<-rnorm(1,mean=rho*theta1_sim[t+1],sd=sqrt(1-rho^2))
  }
  gibbssample<-cbind(theta1_sim,theta2_sim)
  return(gibbssample)
}

rho
mygibbs <- gibbs_biv_norm(nsim=10000,theta1_start=10,theta2_start=10,rho=rho)

dim(mygibbs)

mean(mygibbs[-(1:burn_in),1])
mean(mygibbs[-(1:burn_in),2])

var(mygibbs[-(1:burn_in),1])
var(mygibbs[-(1:burn_in),2])

dim(mygibbs)

plot(mygibbs,main="Scatterplot of the joint simulations of the two components")
plot(mygibbs[1:50,1],main="Trace plot of the first component theta1")
plot(mygibbs[,1],main="Trace plot of the first component theta1",type="b")
plot(mygibbs[,1],main="Trace plot of the first component theta1",type="l")
plot(mygibbs[,2],main="Trace plot of the second component theta2",type="b")


acf(mygibbs[,1],main="Autocorrelation at different lags of the simulations of the first component")

acf(mygibbs[,2],main="Autocorrelation at different lags of the simulations of the second component")



# Writing the Gibbs sampling in a less efficient and transparent way --------
gibbs_biv_norm<-function(nsim,theta1,theta2,rho){
gibbssample<-c()
for(g in 1:nsim){
  theta1<-rnorm(1,mean=rho*theta2,sd=sqrt(1-rho^2))
  theta2<-rnorm(1,mean=rho*theta1,sd=sqrt(1-rho^2))
  gibbssample<-c(gibbssample,theta1,theta2)
}
gibbssample<-matrix(gibbssample,nrow=2)
return(gibbssample)
}

mylesseficientgibbs <- gibbs_biv_norm(nsim=30000,theta1=10,theta2=10,rho=-0.7)



# %%% Appendix on the direct simulation of MVN(mu,Sigma) starting from iid Gaussians-------

# to simulate DIRECTLY (with no MCMC) a generic 
# multivariate normal starting from i.i.d multivariate normal
# with mean vector mu ...

mu=c(10,20)

# ...  and variance covariance matrix

Sigma=matrix(c(1,rho,rho,1),ncol=2)

# using singular value decomposition 
dec=svd(Sigma)
eigen(Sigma)

dec
dec$u%*%diag(dec$d)%*%dec$v

# thanks to the matrix A which acts as the "square root of Sigma" or "Sigma^(0.5)"
A=dec$u%*%diag(dec$d)^(0.5)
# so that A%*%t(A) returns Sigma
x=rnorm(2)

x=matrix(rnorm(2000),nrow=2)  # each column of x is a bivariate Gaussian draw with independent components

ysample=(A%*%x+mu)
dim(ysample)
# joint simulations with column vectors as simulations from the corresponding marginals
ysample=t(ysample)
dim(ysample)

xx=seq(mu[1]-4,mu[1]+4,0.1)
yy=seq(mu[2]-4,mu[2]+4,0.1)
temp=cbind(rep(xx,length(yy)),rep(yy,each=length(xx)))
zz=matrix(dmvnorm(temp,mean=mu,sigma=Sigma),nrow=length(xx))

contour(x=xx,y=yy,z=zz) 
points(ysample)

