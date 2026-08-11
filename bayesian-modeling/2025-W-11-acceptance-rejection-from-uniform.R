rm(list=ls())

# 1. Code for A/R implementation in a particular case: beta target + uniform auxiliary  --------------------

# - the auxiliary Y is a Uniform
# - the target is bounded on [0,1] (it is a Beta distribution)
# - (later the more general case of dominance)

# target probability density
curve(dbeta(x,2,4),col="red",lwd=2,ylim=c(0,4),main="Target density")

# 2. Dominance condition of the auxiliary up to constant k  --------------------
curve(dbeta(x,1,1),col="blue",lwd=2,add=TRUE,ylim=c(0,0))
curve(dbeta(x,2,4),col="red",lwd=2,ylim=c(0,4),main="Target density")
# Dominance with k=1 it does not work! try ...
# k=1
k=3
curve(k*dbeta(x,1,1),col="blue",lwd=2,add=TRUE)


k_star <- k
# 3. Can we find an "optimal" k_star? (perhaps to be discussed later)  -------------------- 

ef_target=function(x){
  dbeta(x,2,4)
}

x_grid=seq(0,1,length=100000)
k_star <- max(ef_target(x_grid))
k=k_star # approximate (slightly underestimating the exact maximum)

k <- 3
k_star <- k

# 4. Plot target f_X(.) and dominating k*f_Y(.) densities -------------------- 

curve(dunif(x)*k_star,0,1,xlab="x",ylab=expression(f[X](x)),ylim=c(0,4),lwd=2,col="blue")
curve(dbeta(x,2,4),add=TRUE,col="red",lwd=2)

text(0.8,3.5,labels=expression(k~f[Y](x)))
text(0.8,0.7,labels=expression(f[X](x)),col="red")

legend(x="topleft",lty=1,lwd=2.4,col=c("red","blue"),legend=c("target density","bounding function"))
title(main="A/R")

# 5. Provide the target density and the auxiliary function object with a reference name -------------------- 

k=3
k=k_star
ef_target=function(x){
  dbeta(x,2,4)
}

q_aux=function(y){
  dunif(y)
}


# 6. Implementation of the A/R algorithm -------------------- 

set.seed(1234)
n_sim_aux=300
k=3

i=1
Y=rep(NA,n_sim_aux)
E=rep(NA,n_sim_aux)
for(i in 1:n_sim_aux){
Y[i]=runif(1) # simulate from the auxiliary 
E[i]=rbinom(1,size=1,prob=ef_target(Y[i])/(k*q_aux(Y[i])))
}

# 7. Let us have a look at the simulation of (Y,E) -------------------- 
cbind(Y,E)
head(cbind(Y,E))

hist(Y[E==1],prob=TRUE)
curve(ef_target(x),add=TRUE,col="red",lwd=3)

cbind(Y,E,c("Rej","Acc")[head(E==1)+1])

# 8. Can you select the accepted Y's? -------------------- 

head(E==1)
c("Rej","Acc")[head(E==1)+1]

X <- Y[E==1]

# note the difference in length ....
length(X)


length(Y)

# 9. Let us represent the empirical distribution of the accepted simulations from $Y$ -------------------- 
hist(X,prob=TRUE)

# 10. Can we recognize the shape? Let us superimpose the target! --------------------

curve(ef_target(x),col="red",lwd=3,add=TRUE)


mean(X<=0.3)
mean(Y[E==1]<=0.3)
pbeta(0.3,2,4)



X <- Y
X[E==0] <- NA
head(cbind(Y,E,X))
t(head(cbind(Y,E,X)))

head(cbind(Y,E))
cbind(Y,E)[1:20,]

# Basically, we removed the NA's 
# and we kept only the non missing values
# corresponding to the accepted Y[i]'s
X=Y[E==1]


head(cbind(E,Y))

length(X)
    hist(X,prob=TRUE)
curve(ef_target(x),add=TRUE,col="red",lwd=3)

# 11. Let us focus on the Acceptance event E=1  --------------------

prop.table(table(E))
mean(E)

# 12. Can you tell what theoretical probability this proportion of accepted approximates? --------------------

# 13. This is also related to the efficiency of the A/R -------------------
length(E)
sum(E)
length(X)
mean(E)

1/k

hist(X,prob=TRUE)
curve(ef_target(x),add=TRUE,col="red",lwd=2)

par(mfrow=c(2,1))
hist(Y,prob=TRUE)
rug(Y,col="blue",lwd=2)
hist(Y[E==1],prob=TRUE)
rug(Y[E==1],col="red",lwd=2)
rug(Y[E==0],col="green4",lwd=3)

curve(dbeta(x,2,4),col="red",lwd=2,add=TRUE)
# the density corresponding to the red points
# ...
# can you plot the density corresponding to the green points? 

# 14. Some more randomness in the output of the previous implementation ---- 

# 15. What do we know about the number of accepted simulations out of N=10000 auxiliary simultations? ---- 

# Binomial with N=10000 and p=Pr(E=1)

1/k

# the expected number of accepted simulations are 
# N*p

10000*1/k

# 16. What do we know about the computational effort in order to get a *single* accepted simulation? ---- 



# 17. Attempt to define a general function for implementing the A/R algorithm ---- 

### attempt to provide a general function 
### which implements the acceptance rejection in a general way
### so that we have exactly n simulations in 
### starting from the essential inputs [arguments]
### providing as output not only the accepted simulations but also the 
### computational effort

q_aux=function(x){
  dunif(x)
}

draw_from_q_aux=function(n){
  runif(n)
}

f=function(x){
  dbeta(x,2,4)
}

AR=function(dtarget,dauxiliary,rauxiliary,k){

  count=0
  E=0
  
  while(E==0){
    candidate = rauxiliary(1)
    acc_prob=dtarget(candidate)/(k*dauxiliary(candidate))
    E = sample(c(1,0),prob=c(acc_prob, 1-acc_prob),size=1) # another way of simulating a Bernoulli
    count=count+1
  }
  
  return(list(draw=candidate,computational_effort=count))
  
}

AR(dtarget=q_aux,dauxiliary=q_aux,rauxiliary=draw_from_q_aux,k)

mcsize=1000
draw_vec=rep(NA,mcsize)
effort_vec=rep(NA,mcsize)

for(i in 1:mcsize){
  
  DD=AR(dtarget=f,dauxiliary=q_aux,rauxiliary=draw_from_q_aux,k=k_star)
  draw_vec[i] = DD$draw
  effort_vec[i] = DD$computational_effort

}

# Investigating the distribution of the compuattional effort

hist(draw_vec,freq=FALSE)
curve(f(x),add=TRUE)

plot(prop.table(table(effort_vec)),ylim=c(0,1),pch=16,col="red")
points(1:20,dgeom(0:19,prob=1/k_star))

# NOTE the shift of +1 on the support of the dgeom function!!


