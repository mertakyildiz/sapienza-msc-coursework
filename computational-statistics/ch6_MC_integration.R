# Example 6.1 (Simple Monte Carlo integration)
m <- 10000
x <- runif(m)
theta.hat <- mean(exp(-x))
print(theta.hat)  # simple MC estimator
print(1-exp(-1))  # exact value of the integral in the example


# Example 6.2 (Simple Monte Carlo integration, cont.)
# theta = integral(2,4) {e^-x}dx
m <- 10000
x <- runif(m, min = 2, max = 4)
theta.hat <- mean(exp(-x)) * 2  # (b-a)*g(X)
print(theta.hat)
print(exp(-2) - exp(-4))


# Example 6.3 (Monte Carlo integration, unbounded interval)
x <- seq(.1, 2.5, length = 10)
m <- 10000
u <- runif(m)
cdf <- numeric(length(x))
for (i in 1:length(x)) {
  g <- x[i] * exp(-(u * x[i])^2 / 2)
  cdf[i] <- mean(g) / sqrt(2 * pi) + 0.5
}

# Now the estimates θ_hat for ten values of x are stored in the vector cdf. Compare the 
# estimates with the value Φ(x) computed (numerically) by the pnorm function.
Phi <- pnorm(x)
print(round(rbind(x, cdf, Phi), 3))


# Example 6.4 (Example 6.3, cont.)
x <- seq(.1, 2.5, length = 10)
m <- 10000
z <- rnorm(m)
dim(x) <- length(x)  # allows the apply function to iterate over its elements using MARGIN = 1
p <- apply(x, MARGIN = 1, FUN = function(x, z) {mean(z < x)}, z = z)

# Now the estimates in p for the sequence of x values can be compared to the result of the 
# R normal cdf function pnorm.
Phi <- pnorm(x)
print(round(rbind(x, p, Phi), 3))


## Example 6.5 (Error bounds for MC integration)
# Estimate the variance of the estimator in Example 6.4, and construct approximate 95% confidence
# intervals for the estimate of Φ(2) and Φ(2.5)

x <- 2
m <- 10000
z <- rnorm(m)
g <- (z < x) #indicator: TRUE if z_i < x
v <- mean((g - mean(g))^2) / m #estimate of the variance of the estimator
cdf <- mean(g) # MC estimate of Φ(2)
c(cdf - 1.96 * sqrt(v), cdf + 1.96 * sqrt(v))

# for Φ(2.5)
x <- 2.5
m <- 10000
z <- rnorm(m)
g <- (z < x)
v <- mean((g - mean(g))^2) / m
cdf <- mean(g)
ci <- c(cdf - 1.95 * sqrt(v), cdf + 1.96 * sqrt(v))
round(c(cdf, v), 6)
round(ci, 6)


### Example: Standard MC vs Antithetic estimate ###
n <- 10000
x <- runif(n)
theta.hat <- mean((1+x^2))
print(4/3)
print(theta.hat)
std_mc_sample <- 1 + x^2
var(std_mc_sample)

## Antithetic Estimator:
anti <- 1-x
g1 <- 1 + x^2
g2 <- 1 + anti^2

# Antithetic estimator: average each pair
antithetic_samples <- (g1 + g2) / 2

# Final antithetic estimate
theta.hat.anti <- mean(antithetic_samples)
print(theta.hat.anti)

# Compare variances
var_std <- var(g1)
var_anti <- var(antithetic_samples)

print(var_std)
print(var_anti)


### Example 6.6 (Antithetic variables)
x <- seq(.1, 2.5, length=5)
m <- 10000
u <- runif(m/2) #generate m/2 uniforms
v <- 1 - u #create antithetic pairs
u <- c(u, v)

cdf <- numeric(length(x))
for (i in 1:length(x)) {
  g <- x[i] * exp(-(u * x[i])^2 / 2)
  cdf[i] <- mean(g) / sqrt(2 * pi) + 0.5
}

# encapsulating all in a function, with antithetic toggle
MC.Phi <- function(x, m = 10000, antithetic = TRUE) {
  u <- runif(m/2)
  if (!antithetic) v <- runif(m/2) else
    v <- 1 - u
  u <- c(u, v)
  cdf <- numeric(length(x))
  for (i in 1:length(x)) {
    g <- x[i] * exp(-(u * x[i])^2 / 2)
    cdf[i] <- mean(g) / sqrt(2 * pi) + 0.5
  }
  cdf
}

# A comparison of estimates obtained from a single Monte Carlo experiment is below.
set.seed(123)
Phi <- pnorm(x)
MC1 <- MC.Phi(x, antithetic = FALSE) #standard MC estimates
MC2 <- MC.Phi(x) #antithetic estimates
print(round(rbind(x, MC1, MC2, Phi), 5))

# The approximate reduction in variance can be estimated for given x by a
# simulation under both methods, the simple Monte Carlo integration approach
# and the antithetic variable approach.
R <- 1000
x <- 1.95
MC1 <- MC2 <- numeric(R)

for (i in 1:R) {
  MC1[i] <- MC.Phi(x, m=1000, antithetic = FALSE)
  MC2[i] <- MC.Phi(x, m=1000)
}

print(sd(MC1)) # Std. error of regular MC
print(sd(MC2)) # Std. error with antithetics
print((var(MC1) - var(MC2)) / var(MC1)) # percent variance reduction



### Example 6.7 (Control variate)
m <- 10000
c <- - 12 + 6 * (exp(1) - 1)   #c*
U <- runif(m)  # f(U) control variate
cor(exp(U), U) # cor(g(U), f(U))

T1 <- exp(U)     # g(U)             
T2 <- exp(U) + c * (U - 1/2)  #g(U) + c*(f(U) - mu),  mu = E(f(U))

mean(T1)  #simple MC     #sample mean of g(U)
mean(T2)  #controlled    #sample mean of T2
100*(var(T1) - var(T2)) / var(T1) #percent reduction in variance


### Example 6.8 (MC integration using control variates)
g <- function(u) {  #target function
  exp(-u)/(1+u^2)
}

f <- function(u) {  #control function
  exp(-.5)/(1+u^2)
}

set.seed(510)
u <- runif(10000)
A <- g(u)
B <- f(u)

cor(A, B)
# 0.9740585
c <- -cov(A,B) / var(B) #est of c*

m <- 100000
u <- runif(m)
T1 <- g(u) #standard MC estimate
T2 <- T1 + c*(f(u) - exp(-.5)*pi/4) #control variate estimate

c(mean(T1), mean(T2)) # 0.5253543 0.5250021
c(var(T1), var(T2)) # 0.060231423 0.003124814
(var(T1) - var(T2)) / var(T1) # approximate reduction in variance: 94.8%

p <- cor(A,B)
p
var_reduce <- 100*(p^2) # (100 * p^2)
var_reduce



### Example 6.9 (Control variate and regression)

set.seed(510)
u <- runif(10000)
g <- exp(-u)/(1+u^2)
f <- exp(-.5)/(1+u^2)
mu <- exp(-.5)*pi/4

L <- lm(g ~ f)
L
c.star <-  - L$coeff[2]  # - beta_1
c.star

c("intercept:", L$coeff[1], "slope:", L$coeff[2])

theta.hat <- sum(L$coeff * c(1, mu))  #pred. value at mu (beta.hat_0 + beta.hat_1 * mu)
theta.hat
# OR the alternative way with predict()
theta.hat.alt <- predict(L, newdata = data.frame(f=mu))
theta.hat.alt

se.hat <- summary(L)$sigma
se.hat # root MSE 

summary(L)$sigma^2
var.theta.hat <- (summary(L)$sigma^2)/10000
var.theta.hat

summary(L)$r.squared  # reduction in variance


### Example 6.10 (Control variates and regression, cont.)
u <- runif(10000)
f1 <- exp(-.5) / (1 + u^2)
f2 <- exp(-u) / (1 - exp(-1))
g <- exp(-u) / (1 + u^2)

# fit the multiple regression with two predictors
L2 <- lm(g ~ f1 + f2)

L2$coeff
c.star <- - L2$coeff[2:3]
c.star
mu1 <- exp(-.5) * pi/4
mu2 <- 1
mu <- c(mu1, mu2)

L2$coefficients
c.star <- - L2$coefficients[2:3]
c.star
mu

theta.hat <- sum(L2$coeff * c(1, mu)) #pred. value at mu
theta.hat


# Example 6.11 (Choice of the importance function)

m <- 10000
theta.hat <- se <- numeric(5)
g <- function(x) {
  exp(-x - log(1+x^2)) * (x > 0) * (x < 1) # exp(-x) / (1 + x^2)
}

x <- runif(m) #using f0
fg <- g(x)
theta.hat[1] <- mean(fg)
se[1] <- sd(fg)

x <- rexp(m, 1) #using f1
fg <- g(x) / exp(-x)
theta.hat[2] <- mean(fg)
se[2] <- sd(fg)

x <- rcauchy(m) #using f2
i <- c(which(x > 1), which(x < 0))
x[i] <- 2 #to catch overflow errors in g(x)
fg <- g(x) / dcauchy(x)
theta.hat[3] <- mean(fg)
se[3] <- sd(fg)

u <- runif(m) #f3, inverse transform method
x <- - log(1 - u * (1 - exp(-1)))
fg <- g(x) / (exp(-x) / (1 - exp(-1)))
theta.hat[4] <- mean(fg)
se[4] <- sd(fg)

u <- runif(m) #f4, inverse transform method
x <- tan(pi * u / 4)
fg <- g(x) / (4 / ((1 + x^2) * pi))
theta.hat[5] <- mean(fg)
se[5] <- sd(fg)

rbind(theta.hat, se/sqrt(m))

# Code to display the plot of importance functions
x <- seq(0, 1, .01)
w <- 2
f1 <- exp(-x)
f2 <- (1 / pi) / (1 + x^2)
f3 <- exp(-x) / (1 - exp(-1))
f4 <- 4 / ((1 + x^2) * pi)
g <- exp(-x) / (1 + x^2)

#figure (a)
plot(x, g, type = "l", main = "", ylab = "",
     ylim = c(0,2), lwd = w)
lines(x, g/g, lty = 2, lwd = w)
lines(x, f1, lty = 3, lwd = w)
lines(x, f2, lty = 4, lwd = w)
lines(x, f3, lty = 5, lwd = w)
lines(x, f4, lty = 6, lwd = w)
legend("topright", legend = c("g", 0:4),
       lty = 1:6, lwd = w, inset = 0.02)

#figure (b)
plot(x, g, type = "l", main = "", ylab = "",
     ylim = c(0,3.2), lwd = w, lty = 2)
lines(x, g/f1, lty = 3, lwd = w)
lines(x, g/f2, lty = 4, lwd = w)
lines(x, g/f3, lty = 5, lwd = w)
lines(x, g/f4, lty = 6, lwd = w)
legend("topright", legend = c(0:4),
       lty = 2:6, lwd = w, inset = 0.02)
