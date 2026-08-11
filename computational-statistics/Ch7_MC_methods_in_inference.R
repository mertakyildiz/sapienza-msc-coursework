##########################################
### Monte Carlo Methods for Estimation ###
##########################################

# Example 7.1 (Basic Monte Carlo estimation)
m <- 1000
g <- numeric(m)
for (i in 1:m) {
  x <- rnorm(2)
  g[i] <- abs(x[1] - x[2])
}
est <- mean(g)
est
se <- sqrt(var(g)/m)
se

# estimate of standard error of θ_hat is
sqrt(sum((g - mean(g))^2)) / m
#0.02746332; the exact value se(θ_hat) is 0.02695850

CI.95 <- c(est - 1.96*se, est + 1.96*se)
CI.95


#Example 7.2 (Estimating the MSE of a trimmed mean)
n <- 20
m <- 1000
tmean <- numeric(m)
for (i in 1:m) {
  x <- sort(rnorm(n))
  tmean[i] <- sum(x[2:(n-1)]) / (n-2)
}
mse <- mean(tmean^2)
mse
se <- sqrt(sum((tmean - mean(tmean))^2)) / m
se


# Example 7.3 (MSE of a trimmed mean, cont.)
n <- 20
K <- n/2 - 1
m <- 1000
mse <- matrix(0, n/2, 6)

trimmed.mse <- function(n, m, k, p) {
  #MC est of mse for k-level trimmed mean of contaminated normal pN(0,1) + (1-p)N(0, 100)
  tmean <- numeric(m)
  for (i in 1:m) {
    sigma <- sample(c(1,10), size = n,
                    replace = TRUE, prob = c(p, 1-p))
    x <- sort(rnorm(n, 0, sigma))
    tmean[i] <- sum(x[(k+1):(n-k)]) / (n-2*k)
  }
  mse.est <- mean(tmean^2)
  se.mse <- sqrt(mean((tmean - mean(tmean))^2)) / sqrt(m)
  return(c(mse.est, se.mse))
}

for (k in 0:K) {
  mse[k+1, 1:2] <- trimmed.mse(n=n, m=m, k=k, p=1.0)
  mse[k+1, 3:4] <- trimmed.mse(n=n, m=m, k=k, p=.95)
  mse[k+1, 5:6] <- trimmed.mse(n=n, m=m, k=k, p=.9)
}


# Example 7.4 (Confidence interval for variance)
# the calculation of a 95% upper confidence limit (UCL) for a random sample of size 20 from
# a Normal(0,4) distribution:
n <- 20
alpha <- .05
x <- rnorm(n, mean = 0, sd = 2)
UCL <- (n-1) * var(x) / qchisq(alpha, df = n-1)
UCL


# Example 7.5 (MC estimate of confidence level)
n <- 20
alpha <- .05
UCL <- replicate(1000, expr = {
  x <- rnorm(n, mean = 0, sd = 2)
  (n-1) * var(x) / qchisq(alpha, df = n-1)
} )
sum(UCL > 4) #count the number of intervals that contain sigma^2=4
mean(UCL > 4) #empirical confidence level

p.hat <- mean(UCL > 4)
se <- sqrt((p.hat*(1-p.hat)) / m)
se

# Example 7.6 (Empirical confidence level)
n <- 20
alpha <- .05
UCL <- replicate(1000, expr = {
  x <- rchisq(n, df = 2)
  (n-1) * var(x) / qchisq(alpha, df = n-1)
} )
sum(UCL > 4)
#[1] 773
mean(UCL > 4)
#[1] 0.796


# Example 7.7 (Empirical Type I error rate)
n <- 20
alpha <- .05
m <- 10000 #number of replicates
mu0 <- 500 # H0: µ = 500
sigma <- 100 #the case σ = 100

p <- numeric(m) #storage for p-values
for (j in 1:m) {
  x <- rnorm(n, mu0, sigma)
  ttest <- t.test(x, alternative = "greater", mu = mu0) #H1: µ > 500
  p[j] <- ttest$p.value
}

p.hat <- mean(p < alpha)
se.hat <- sqrt(p.hat * (1-p.hat) / m)
print(c(p.hat, se.hat))


# Example 7.8 (Skewness test of normality)
n <- c(10, 20, 30, 50, 100, 500) #sample sizes
cv <- qnorm(.975, 0, sqrt(6/n)) #critical values for each n

#the function to compute the sample skewness statistic √b1
sk <- function(x) {
  #computes the sample skewness coefficient
  xbar <- mean(x)
  m3 <- mean((x - xbar)^3)
  m2 <- mean((x - xbar)^2)
  return(m3 / m2^1.5)
}

#n is a vector of sample sizes
#we are doing length(n) different simulations
p.reject <- numeric(length(n)) #to store sim. results
m <- 10000 #num. repl. each sim.

for (i in 1:length(n)) {
  sktests <- numeric(m) #test decisions
  for (j in 1:m) {
    x <- rnorm(n[i])
    #test decision is 1 (reject) or 0
    sktests[j] <- as.integer(abs(sk(x)) >= cv[i] )
  }
  p.reject[i] <- mean(sktests) #proportion rejected
}
p.reject
print(rbind(n, p.reject))


## Example 7.9 (Empirical power)
# Use simulation to estimate power and plot an empirical power curve for the t-test
# in Example 7.7.
n <- 20
m <- 1000
mu0 <- 500
sigma <- 100

mu <- c(seq(450, 650, 10)) #alternatives
M <- length(mu)
power <- numeric(M)

for (i in 1:M) {
  mu1 <- mu[i]
  pvalues <- replicate(m, expr = {
    #simulate under alternative mu1
    x <- rnorm(n, mean = mu1, sd = sigma)
    ttest <- t.test(x, 
                    alternative = "greater", mu = mu0)
    ttest$p.value  })
  power[i] <- mean(pvalues <= .05)
}
se <- sqrt(power * (1-power) / m)
se

# The estimated power πˆ(θ) values are now stored in the vector power
# Now plot the empirical power curve, adding vertical error bars at πˆ(θ) +/- 2seˆ(πˆ(θ))
library(ggplot2)
df <- data.frame(mean=mu, power=power,
                 upper=power+2*se, lower=power-2*se)
ggplot(df, aes(x=mean, y=power)) +
  geom_line() +
  geom_vline(xintercept=500, lty=2) +
  geom_hline(yintercept=c(0,.05), lty=1:2) +
  geom_errorbar(aes(ymin=lower, ymax=upper), width = 0.2, lwd=1.5)


## Example 7.10 (Power of the skewness test of normality)
alpha <- .1
n <- 30
m <- 2500
epsilon <- c(seq(0, .15, .01), seq(.15, 1, .05))
N <- length(epsilon)
pwr <- numeric(N)

#critical value for the skewness test
cv <- qnorm(1-alpha/2, 0, sqrt(6*(n-2) / ((n+1)*(n+3))))

for (j in 1:N) { #for each epsilon
  e <- epsilon[j]
  sktests <- numeric(m)
  for (i in 1:m) { #for each replicate
    sigma <- sample(c(1, 10), replace = TRUE,
                    size = n, prob = c(1-e, e))
    x <- rnorm(n, 0, sigma)
    sktests[i] <- as.integer(abs(sk(x)) >= cv)
  }
  pwr[j] <- mean(sktests)
}
se <- sqrt(pwr * (1-pwr) / m)

# plot of power vs the mixing probability ε
df <- data.frame(epsilon=epsilon, power=pwr,
                 upper=pwr+2*se, lower=pwr-2*se)

ggplot(df, aes(x=epsilon, y=power)) +
  geom_line() + labs(x=bquote(epsilon)) +
  geom_hline(yintercept=.1, lty=2) +
  geom_pointrange(aes(ymin=lower, ymax=upper))


## Example 7.11 (Power comparison of tests of normality)
# initialize input and output
library(energy)
alpha <- .1
n <- 30
m <- 2500 #try smaller m for a trial run
epsilon <- .1
test1 <- test2 <- test3 <- numeric(m)

# critical value for the skewness test
cv <- qnorm(1-alpha/2, 0, sqrt(6*(n-2) / ((n+1)*(n+3))))

# estimate power
for (j in 1:m) {
  e <- epsilon
  sigma <- sample(c(1, 10), replace = TRUE,
                  size = n, prob = c(1-e, e))
  x <- rnorm(n, 0, sigma)
  test1[j] <- as.integer(abs(sk(x)) >= cv) #skewness test
  test2[j] <- as.integer(                  #Shapiro-Wilk test
    shapiro.test(x)$p.value <= alpha)
  test3[j] <- as.integer(                  #energy test
    mvnorm.etest(x, R=200)$p.value <= alpha)
}

print(c(epsilon, mean(test1), mean(test2), mean(test3)))
detach(package:energy)

# alternative script for organizing the results in the sim matrix:
library(energy)
alpha <- 0.1
n <- 30
m <- 500 # Using a smaller m for speed; increase for final results
epsilons <- c(seq(0, .3, .05), seq(.4, 1, .1)) # Define your choices of epsilon

# Prepare the Output Matrix
# Columns: epsilon, Power(Skewness), Power(Shapiro), Power(Energy)
sim <- matrix(0, nrow = length(epsilons), ncol = 4)
colnames(sim) <- c("epsilon", "skewness", "shapiro", "energy")

# Critical value for the skewness test
cv <- qnorm(1 - alpha/2, 0, sqrt(6*(n-2) / ((n+1)*(n+3))))

#Outer Loop: Iterate through each epsilon
for (i in 1:length(epsilons)) {
  e <- epsilons[i]
  test1 <- test2 <- test3 <- numeric(m)
  
  # Inner Loop: Replicates for the current epsilon
  for (j in 1:m) {
    sigma <- sample(c(1, 10), replace = TRUE, size = n, prob = c(1-e, e))
    x <- rnorm(n, 0, sigma)
    
    # Skewness test
    test1[j] <- as.integer(abs(sk(x)) >= cv)
    
    # Shapiro-Wilk test
    test2[j] <- as.integer(shapiro.test(x)$p.value <= alpha)
    
    # Energy test (mvnorm.etest)
    test3[j] <- as.integer(mvnorm.etest(x, R=200)$p.value <= alpha)
  }
  
  # Store results in the matrix
  sim[i, ] <- c(e, mean(test1), mean(test2), mean(test3))
}

#Final Output
print(sim)
detach(package:energy)

# plot the empirical estimates of power
plot(sim[,1], sim[,2], ylim = c(0, 1), type = "l",
     xlab = bquote(epsilon), ylab = "power")
lines(sim[,1], sim[,3], lty = 2)
lines(sim[,1], sim[,4], lty = 4)
abline(h = alpha, lty = 3)
legend("topright", 1, c("skewness", "S-W", "energy"),
       lty = c(1,2,4), inset = .02)

