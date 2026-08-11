### GIBBS SAMPLING FOR BAYESIAN MIXTUREs OF NORMAL DISTRIBUTIONS

### 1. Simulating from a finite mixture normal model -----

# Sample size

N=250

# Parameter setting

theta.true=c(1,6,12)    # group-specific means
tau.true=c(1,2,0.2)     # group-specific precisions (inverse variance)
w.true=c(0.15,0.5,0.35) # mixture weights

C=length(w.true) # number of mixture components

# Equivalent to...
# the weighted sum of group-specific mixture weights * density of the normal having 
# corresponding mean and variance
curve(w.true[1]*dnorm(x,theta.true[1],sqrt(1/tau.true[1])) 
      + w.true[2]*dnorm(x,theta.true[2],sqrt(1/tau.true[2])) 
      + w.true[3]*dnorm(x,theta.true[3],sqrt(1/tau.true[3])),
      from=-5, to=20, main="Sampling distribution: 3-component Normal mixture",
      xlab="y",
      ylab=expression(f*group("(","",".")*y*group("|",list(underline(theta),underline(tau),underline(w)),".")*group(".","",")")),
      lwd=4)

# Simulation of a sample from the 3-component normal mixture

seed=232960

set.seed(seed)
# if we'd use multiform here, we would have hot encoding (z_i = (0,1,0) for instance), but we
# want to see directly the group labels in this example, so we used sample()
true.component=sample(1:C,size=N,replace=TRUE,prob=w.true) 
true.component
1*outer(true.component,1:C,FUN="==") # The outer product of the arrays
# this will return a matrix encodes the group memberships of all observations -> 'hot encoding'

prop.table(table(true.component))

set.seed(seed)
# now we can use true.component to extract the true group means and std. devs in order to 
# simulate y values. We have vector of means and standard deviations
y_sim=rnorm(n=N,mean=theta.true[true.component],sd=sqrt(1/tau.true[true.component]))
hist(y_sim,prob=TRUE,breaks=20,add=TRUE) # theoretical vs empirical distributions

for(i in 1:N){
  rug(y_sim[i],col=(true.component+1)[i])
}

# Sampling from the Dirichlet distribution

library(gtools)

?rdirichlet

### 2. Gibbs sampling algorithm for approximate Bayesian inference on the finite normal mixture ----

gibbsNORMALMIX <-
  function(y_obs,C,
           z0,theta0, # starting values
           n_iter=1000,
           n_burnin=100,
           hyper=list(alpha0=rep(1,C), # hyperpar. of the Dirichlet prior for the mixture weights, flat 
                      theta0=0, tau0=10^(-3), # hyperpar. of the normal priors for the means, weakly informative
                      a0=1, b0=1) # hyperpar. of the Gamma priors for the precisions
                      ){
                           	
    N=length(y_obs) # sample size
                           	
#   PRIOR SPECIFICATION

    alpha0=hyper$alpha0
    theta0=hyper$theta0
    tau0=hyper$tau0
    a0=hyper$a0
    b0=hyper$b0
    

#   STORAGE OF THE POSTERIOR SAMPLES

    Theta=Tau=W=matrix(NA,nrow=n_iter+1,ncol=C)
    colnames(Theta)=paste0("theta[",1:C,"]",sep="")
    colnames(Tau)=paste0("tau[",1:C,"]",sep="")
    colnames(W)=paste0("w[",1:C,"]",sep="")
    
    Theta[1,]=theta0
    Z=z0
    
#   GIBBS SAMPLING
    
    for(l in 1:n_iter){
      
      if(l%%50==0){
        print(paste("ITERATION",l))
      }
      
      N_c=colSums(Z)
      
      W[l+1,]=c(rdirichlet(n=1,alpha=alpha0+N_c))
      
      Tau[l+1,]=rgamma(n=C,shape=a0+N_c/2,
                           rate=b0+colSums(Z*outer(y_obs,Theta[l,],FUN="-")^2)/2)
      
      t_c=tau0+N_c*Tau[l+1,]                            
      delta=N_c*Tau[l+1,]/t_c
      m_c=delta*colSums(Z*y_obs)/N_c+(1-delta)*theta0
      
      Theta[l+1,]=rnorm(n=C,mean=m_c,sd=sqrt(1/t_c))                            
      
      p_numer=t(W[l+1,]*sapply(y_obs,dnorm,mean=Theta[l+1,],sd=sqrt(1/Tau[l+1,])))
      group_lab=apply(p_numer,1,FUN=sample,x=1:C,size=1,replace=TRUE)
      Z=1*outer(group_lab,1:C,FUN="==")
      
    }
    
    
    W=W[-c(1:(n_burnin+1)),,drop=FALSE]

    Tau=Tau[-c(1:(n_burnin+1)),,drop=FALSE]

    Theta=Theta[-c(1:(n_burnin+1)),,drop=FALSE]
    
    return(list(W=W,Theta=Theta,Tau=Tau))
    

}

### 3. Bayesian 2-component normal mixture fitted to the faithful data ----

data(faithful)
?faithful
faithful

hist(faithful$waiting,prob=TRUE,xlab="Waiting time (mn)",main="")

y_obs=faithful$waiting
N=length(y_obs)
C=2

# Initialization

set.seed(seed)
group_lab0=sample(x=1:C,size=N,replace=TRUE,prob=rep(1/C,C))
z0=1*outer(group_lab0,1:C,FUN="==")
z0
theta0=rep(0,C)

set.seed(12345)
gibbs1=gibbsNORMALMIX(y_obs=y_obs,C=2,z0=z0,theta0=theta0,
               n_iter=11000,n_burnin=1000)
str(gibbs1)

# Posterior means

w_est=round(colMeans(gibbs1$W),3)                           	 
w_est
tau_est=round(colMeans(gibbs1$Tau),3)
tau_est
theta_est=round(colMeans(gibbs1$Theta),3)
theta_est

hist(faithful$waiting,prob=TRUE,xlab="Waiting time (mn)",main="",ylim=c(0,0.05))
curve(w_est[1]*dnorm(x,mean=theta_est[1],sd=sqrt(1/tau_est[1]))+
      w_est[2]*dnorm(x,mean=theta_est[2],sd=sqrt(1/tau_est[2])),add=TRUE)

