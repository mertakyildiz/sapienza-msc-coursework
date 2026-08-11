### Example 8.2 (Bootstrap estimate of standard error)
library(bootstrap)    #for the law data
?law
str(law)
print(cor(law$LSAT, law$GPA))  # theta^
?law82
str(law82)
print(cor(law82$LSAT, law82$GPA))  # theta

#set up the bootstrap
B <- 200            #number of replicates
n <- nrow(law)      #sample size
R <- numeric(B)     #storage for replicates

#bootstrap estimate of standard error of R
for (b in 1:B) {
  i <- sample(1:n, size = n, replace = TRUE) #randomly select the indices
  LSAT <- law$LSAT[i] #i is a vector of indices
  GPA <- law$GPA[i]
  R[b] <- cor(LSAT, GPA)
}
#output
R
print(mean(R))
sd(R)
print(se.R <- sd(R))
hist(R, prob = TRUE)

# We construct a histogram of a sample to obtain an estimate of the shape of the density function. 
# The histogram is not the density, but in a nonparametric problem, can be viewed as a reasonable 
# estimate of the density. 


### Example 8.3 (Bootstrap estimate of standard error: boot function)

r <- function(x, i) {   # r is the sample correlation
  #want correlation of columns 1 and 2
  cor(x[i,1], x[i,2])
}

library(boot) #for boot function
?boot
data(law)

obj <- boot(data = law, statistic = r, R = 200) # R is the number of bootstrap replicates
obj  # original is obj$t0: the observed value of statistic applied to data
y <- obj$t  # A matrix with sum(R) rows each of which is a bootstrap replicate of the result of calling statistic
y
mean(y)
sd(y)
# mean(obj$t - obj$t0)  # bootstrap estimate of bias
# obj


### Example 8.4 (Bootstrap estimate of bias)  

#sample estimate for n=15
theta.hat <- cor(law$LSAT, law$GPA)

#bootstrap estimate of bias
B <- 2000   #larger for estimating bias
n <- nrow(law)
theta.b <- numeric(B)

for (b in 1:B) {
  i <- sample(1:n, size = n, replace = TRUE)
  LSAT <- law$LSAT[i]
  GPA <- law$GPA[i]
  theta.b[b] <- cor(LSAT, GPA)
}
theta.b
bias <- mean(theta.b - theta.hat)
bias
mean(theta.b) - theta.hat


### Example 8.5 (Bootstrap estimate of bias of a ratio estimate)
data(patch, package = "bootstrap")
patch

n <- nrow(patch)  #in bootstrap package
B <- 2000
theta.b <- numeric(B)
theta.hat <- mean(patch$y) / mean(patch$z)

#bootstrap
for (b in 1:B) {
  i <- sample(1:n, size = n, replace = TRUE)
  y <- patch$y[i]
  z <- patch$z[i]
  theta.b[b] <- mean(y) / mean(z)
}
theta.b
bias <- mean(theta.b) - theta.hat
bias
se <- sd(theta.b)
se
sqrt(sum((theta.b-mean(theta.b))^2)/(B-1))  # same as se, with the closed-form formula
print(list(est=theta.hat, bias = bias, se = se, cv = bias / se))
