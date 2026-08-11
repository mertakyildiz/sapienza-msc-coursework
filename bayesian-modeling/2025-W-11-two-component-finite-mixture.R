rm(list=ls())

# Definition and plot a univariate mixture density of two normals----

f <- function(yy){
  0.25*dnorm(x=yy,mean=2,sd=3)+0.75*dnorm(x=yy,mean=-8,sd=2)
}

curve(f,from=-20,to=20,ylab=expression(f(y)),xlab=expression(y),col="magenta",lwd=3,n=3000,main=expression(marginal~density~of~Y))


# Simulation of a finite mixture of two normals by marginalization of a completion or "data augmentation" ----

set.seed(123)
n_sim <- 1000

# First simulate the E_i (mixture-label component) ----

E_sim <- rbinom(n=n_sim,prob=0.25,size=1)
table(E_sim)
w_vec <- c(0.75,0.25)
mu_vec <- c(-8,2)
sigma_vec <- c(2,3)

mu_vec[1]
mu_vec[2]

# Prepare for simulating the Y_i component  ----

Y_sim <- rep(NA,n_sim)

head(cbind(E_sim,Y_sim))


# Now simulate each Y_i component corresponding to (i.e. .....) the ....   ----

for(t in 1:n_sim){
  
  Y_sim[t] <- rnorm(n=1,mean=mu_vec[E_sim[t]+1],sd=sigma_vec[E_sim[t]+1])  #  simulating from the conditional distribution of X[t] | Y[t]=...
  
# can you understand why we need to add 1 in E_sim[i]+1 ?  (***)

  }

# Look at the realizations of the bivariate random vectors (Y_i,E_i)  ----

head(cbind(E_sim,Y_sim))

# Look at the histogram of the Y_i components ----

hist(Y_sim,n=30,prob=TRUE,ylim=c(0,0.15))
box()
curve(f,lwd=3,n=3000,main=expression(marginal~density~of~theta),add=TRUE,col="magenta")

Joint_sim <- cbind(E_sim,Y_sim)
head(Joint_sim)

hist(Y_sim,prob=TRUE)

# Final questions: ----

row <- 481  

Joint_sim_question <- Joint_sim

# suppose we know how Joint_sim is produced: 
# Q1) How can we call the following numbers? 
Joint_sim_question
Joint_sim_question[row,]

# How can we call the following numbers? 
Joint_sim_question[,1]  

table(Joint_sim_question[,1])
# How can we call the following numbers? 
Joint_sim_question[,2]
hist(Joint_sim_question[,2],prob=TRUE,main="Mixture of 2 normals: \nquestion about interpretation and inference",ylim=c(0,0.15))
box()
curve(f,add=TRUE)

# How can we call the following single number? 
Joint_sim_question[row,2]
# note: two answers are possible if we look at the corresponding row
Joint_sim_question[row,]

# How can we call the second entry of that row?
Joint_sim_question[row,]

# one answer only if I don't reveal (or I don't know) which is the companion component E
Joint_sim_question[row,1] <- NA
Joint_sim_question[row,] 

# Do we know how to infer the NA? 

points(Joint_sim_question[row,2],0,cex=2,col="orange",pch=17)
abline(v=Joint_sim_question[row,2],lty=3,col="orange")
# take some time to think about ....






# ........................

conditional_prob_E_equal_1 <-  0.25*dnorm(Joint_sim_question[row,2],mean=mu_vec[2],sd=sigma_vec[2])/f(Joint_sim_question[row,2])

conditional_prob_E_equal_1

conditional_prob_E_equal_0 <-  0.75*dnorm(Joint_sim_question[row,2],mean=mu_vec[1],sd=sigma_vec[1])/f(Joint_sim_question[row,2])

conditional_prob_E_equal_0

conditional_prob_E_equal_1+conditional_prob_E_equal_0

# Answer to question (***): 

# ....

# Similar game can be applied to the other component Joint_sim_question[3,1] ....


points(Y_sim,0-E_sim*0.002,col=c("red","blue")[E_sim+1],pch=16,cex=0.25)

