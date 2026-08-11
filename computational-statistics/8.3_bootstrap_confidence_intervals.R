### Example 8.9 (Bootstrap confidence intervals for patch ratio statistic)
library(boot)       #for boot and boot.ci
data(patch, package = "bootstrap")

theta.boot <- function(dat, ind) {
  #function to compute the statistic
  y <- dat[ind, 1]
  z <- dat[ind, 2]
  mean(y) / mean(z)
}

y <- patch$y
z <- patch$z
dat <- cbind(y, z)
set.seed(123)
boot.obj <- boot(dat, statistic = theta.boot, R = 2000)

print(boot.obj)
set.seed(123)
?boot.ci
boot.ci(boot.obj, type = c("basic", "norm", "perc"))
print(boot.ci(boot.obj, type = c("basic", "norm", "perc")))

#manual calculations for bootstrap confidence intervals
alpha <- c(.025, .975)

#normal
set.seed(123)
print(boot.obj$t0 + qnorm(alpha) * sd(boot.obj$t))

#basic
set.seed(123)
print(2*boot.obj$t0 - quantile(boot.obj$t, rev(alpha), type=1))

#percentile
set.seed(123)
print(quantile(boot.obj$t, alpha, type=6))


### Example 8.10 (Bootstrap confidence intervals for the correlation statistic)
data(law, package = "bootstrap")
boot.obj <- boot(law, R = 2000,
                 statistic = function(x, i){cor(x[i,1], x[i,2])})
boot.obj
print(boot.ci(boot.obj, type=c("basic","norm","perc")))

# [MBF] calculations for bootstrap confidence intervals
alpha <- c(.025, .975)

#normal
print(boot.obj$t0 + qnorm(alpha) * sd(boot.obj$t))

#basic
print(2*boot.obj$t0 - 
        quantile(boot.obj$t, rev(alpha), type=1))

#percentile
print(quantile(boot.obj$t, alpha, type=6))


### Example 8.11 (Bootstrap t confidence interval)
boot.t.ci <- function(x, B=500, R=100, level=.95, statistic) {
    #compute the bootstrap t CI
    x <- as.matrix(x)
    n <- nrow(x)
    stat <- numeric(B) # will store the B replicates (theta_b)
    se <- numeric(B)   # will store the B SE estimates (se(theta_b))
    
    # this is the 'inner loop' function (step 2c)
    boot.se <- function(x, R, f) {
      #local function to compute the bootstrap
      #estimate of standard error for statistic f(x)
      x <- as.matrix(x)
      m <- nrow(x)
      # this helper function's only job is to find the se for a single sample 'x'
      th <- replicate(R, expr = {
        i <- sample(1:m, size = m, replace = TRUE)
        f(x[i, ])
      })
      return(sd(th))
    }
    
    # this is the "outer loop" (steps 2a, 2b, 2c)
    for (b in 1:B) {
      # (step 2a) sample with replacement from original data
      j <- sample(1:n, size = n, replace = TRUE)
      y <- x[j, ] # this is the b-th sample x^(b)
      
      # (step 2b) compute the statistic for this sample
      stat[b] <- statistic(y)
      
      # (step 2c) compute the SE for this sample 'y'
      # this calls the 'inner loop', its the most expensive line
      se[b] <- boot.se(y, R = R, f = statistic)
    }
    
    # (step 1) compute the observed statistics
    stat0 <- statistic(x)
    
    # (step 2d) compute the t-statistic for all B replicates
    t.stats <- (stat - stat0) / se
    
    # (step 4) compute the overall sample standard deviation
    se0 <- sd(stat)
    
    # (step 3) find the quantiles of the t-statistic list
    alpha <- 1 - level
    Qt <- quantile(t.stats, c(alpha/2, 1-alpha/2), type = 1)
    names(Qt) <- rev(names(Qt))
    
    # (step 5) compute the final confidence limits
    CI <- rev(stat0 - Qt * se0)
  }


### Example 8.12 (Bootstrap t confidence interval for patch ratio statistic)
# Compute a 95% bootstrap t confidence interval for the ratio statistic
dat <- cbind(patch$y, patch$z)

stat <- function(dat) {
  mean(dat[, 1]) / mean(dat[, 2])  # mean(Y)/mean(Z)
}

# B=2000: builds a t-distribution from 2000 values
# R=200: for each of those 2000, run a 200 sample nested bootstrap to find its se. 
ci <- boot.t.ci(dat, statistic = stat, B = 2000, R = 200)

print(ci)

## SUMMARY of the process ##
# 1. Outer Loop (b=1): Grabs a resample of dat, say dat_1. Calculates stat(dat_1).
# 2. Inner Loop (boot.se): To find the SE of dat_1, it resamples dat_1 R=200 times and finds the
#standard deviation of those 200 new statistics.
# 3. The t-statistic t^(1) is calculated and stored.
# 4. This repeats B=2000 times.
# 5. Finally, it uses the 2000 t-statistics to find the quantiles (t*_{alpha/2}, t*_{1-alpha/2})
# and builds the final confidence interval using the formula from Step 5.  
  

### Example 8.13 (BCa bootstrap confidence interval)
boot.BCa <-
  function(x, th0, th, stat, conf = .95) {
    # bootstrap with BCa bootstrap confidence interval
    # th0 is the observed statistic, th is the vector of bootstrap replicates,
    # stat is the function to compute the statistic
    x <- as.matrix(x)
    n <- nrow(x) #observations in rows
    N <- 1:n
    alpha <- (1 + c(-conf, conf))/2
    zalpha <- qnorm(alpha)
    # the bias correction factor
    z0 <- qnorm(sum(th < th0) / length(th))
    # the acceleration factor (jackknife est.)
    th.jack <- numeric(n)
    for (i in 1:n) {
      J <- N[1:(n-1)]
      th.jack[i] <- stat(x[-i, ], J)
    }
    L <- mean(th.jack) - th.jack
    a <- sum(L^3)/(6 * sum(L^2)^1.5)
    
    # BCa conf. limits
    adj.alpha <- pnorm(z0 + (z0+zalpha)/(1-a*(z0+zalpha)))
    limits <- quantile(th, adj.alpha, type=6)
    return(list("est"=th0, "BCa"=limits))
  }


### Example 8.14 (BCa bootstrap confidence interval)
data(patch, package = "bootstrap")
n <- nrow(patch)
B <- 2000
y <- patch$y
z <- patch$z
x <- cbind(y, z)
theta.b <- numeric(B)
theta.hat <- mean(y) / mean(z)

#bootstrap
for (b in 1:B) {
  i <- sample(1:n, size = n, replace = TRUE)
  y <- patch$y[i]
  z <- patch$z[i]
  theta.b[b] <- mean(y) / mean(z)
}

#compute the BCa interval
stat <- function(dat, index) {
  mean(dat[index, 1]) / mean(dat[index, 2]) }

set.seed(123)
boot.BCa(x, th0 = theta.hat, th = theta.b, stat = stat)
