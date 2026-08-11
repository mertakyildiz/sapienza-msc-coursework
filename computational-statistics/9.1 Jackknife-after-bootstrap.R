## Example 9.1 (Jackknife-after-bootstrap)
library(boot)
library(bootstrap)
set.seed(1111)

theta.boot <- function(patch, i) {
  #function to compute the patch ratio statistic
  y <- patch[i, "y"]
  z <- patch[i, "z"]
  mean(y) / mean(z)
}

# contains the 2000 estimates of θ (the ratios). This is the vector θ_hat*
boot.out <- boot(bootstrap::patch,
                 statistic = theta.boot, R=2000)

# boot.array function returns the sample frequencies
A <- boot.array(boot.out)
head(A, 3)
mean(A[, 1] == 0) #the proportion of samples that omit observation (1) 

# jackknife-after-bootstrap to est. se(se)
A <- boot.array(boot.out)
theta.b <- boot.out$t
n <- NROW(patch)
jack.se <- numeric(n)

for (i in 1:n) {
  #in i-th replicate omit all samples with x[i]
  keep <- which(A[, i] == 0) # Find all "universes" where point i does not exist
  jack.se[i] <- sd(theta.b[keep]) # Calculate the SE using ONLY those universes
}

print(boot.obj) #for se_boot
se.bar <- mean(jack.se)
se.se <- sqrt((n-1) * mean((jack.se - se.bar)^2))
print(paste("Jackknife-after-bootstrap est. se(se)=", se.se))

# Logic:
# 1. Run Bootstrap once.
# 2. Look at the 0s in the frequency matrix to find the "leave-one-out" samples for free.
# 3. Compute the variation in SE across those leave-one-out scenarios.


# Example 9.2 (Jackknife-after-bootstrap)
# initialize
data(patch, package = "bootstrap")
y <- patch$y
z <- patch$z
dat <- cbind(y, z)
n <- NROW(dat)
B <- 2000

# jackknife-after-bootstrap step 1: run the bootstrap
theta_boot <- function(dat, ind) {
  # function to compute the statistic
  y <- dat[ind, 1]
  z <- dat[ind, 2]
  mean(y) / mean(z)
}

boot.obj <- boot(dat, statistic = theta_boot, R=2000)
theta.hat <- boot.obj$t0
theta.b <- boot.obj$t
se.boot <- sd(theta.b)

#jackknife-after-bootstrap to est. se(se)
sample.freq <- boot.array(boot.obj)
se.se.reps <- numeric(n)
N <- 1:n
for (i in N) {
  # jackknife-after-bootstrap
  # omit all bootstrap samples that contain obs i
  keep <- which(sample.freq[, i] == 0)
  se.se.reps[i] <- sd(theta.b[keep])
}
print(boot.obj)
se.bar <- mean(se.se.reps)
se.se <- sqrt((n-1) * mean((se.se.reps - se.bar)^2))
se.se


# Example 9.3 (ironslag linear model)
library(DAAG)
ironslag
library(ggplot2)
L1 <- lm(magnetic ~ chemical, data = ironslag) 
cf3 <- round(L1$coefficients, 3)
cap <- paste("Fit: magnetic =", cf3[1], "+", cf3[2], "chemical") 
cap

ggplot(data=ironslag, aes(chemical, magnetic)) +
       geom_point() + geom_smooth(method = "lm") +
         ggtitle(cap)

plot(L1, which = 1:2) #residual plots


# Example 9.4 (mammals data)
library(MASS)
cor(log(mammals$body), log(mammals$brain)) 
summary(mammals)

y <- log(mammals$brain)
x <- log(mammals$body)
L <- lm(y ~ x)
L

cap <- paste("Fit: log(brain) =", round(L$coeff[1],3),
             "+", round(L$coeff[2],3), "log(body)")
ggplot(data = mammals, aes(x, y)) +
  geom_point() + geom_smooth(method = "lm") +
  labs(x = "log(body)", y = "log(brain)", title = cap)
plot(L, which = 1:2)

summary(L)$r.squared
# 0.9207837: 92% of the total variation of Y about its mean is explained by the model
detach("package:MASS", unload = TRUE)


## Example 9.5 (ironslag data, resampling cases)
#setup
x <- ironslag$chemical
y <- ironslag$magnetic
n <- nrow(ironslag)
B <- 2000
L1 <- lm(y ~ x) #estimate the model
b0 <- L1$coefficients[1] #intercept
b1 <- L1$coefficients[2] #slope

#run bootstrap of cases
out <- replicate(B, expr = {
  i <- sample(1:n, n, replace = TRUE) # sample indices
  xstar <- x[i] # x*
  ystar <- y[i] # y*
  Lb <- lm(ystar ~ xstar) # fit model
  s <- summary(Lb)$sigma # residual standard error (RSE)
  c(Lb$coefficients[1], slope=Lb$coefficients[2], s=s)
})

# The replicate loop returns a vector of three statistics on each of the B iterations.
# The output will be a 3×B matrix:
# Row 1: 2000 Intercepts, Row 2: 2000 Slopes, Row 3: 2000 Sigmas (Error terms)
# The rows are the bootstrapped intercepts, slopes, and standard error estimates.

# We take the transpose of the resulting matrix for easier analysis
bootCases <- t(out) # Now a 2000 x 3 matrix.

#calculating the statistics
meanCases <- colMeans(bootCases)
sdCases <- apply(bootCases, 2, "sd") #Bootstrap Standard Error
meanCases
sdCases

# Estimates for the bias of βˆ0 and βˆ1 are found by the usual method for bootstrap
biasInt <- mean(bootCases[,1] - b0) #bias for intercept; E[βˆ0*] - βˆ0
biasSlope <- mean(bootCases[,2] - b1) #bias for slope; E[βˆ1*] - βˆ1

# Summarizing the model and bootstrap estimates:
rbind(estimate=c(b0, b1), bias=c(biasInt, biasSlope),
      se=sdCases[1:2], cv=c(biasInt, cv=biasSlope)/sdCases[1:2])
# coefficient of variation = bias/se


## Example 9.6 (Resampling cases using the boot function)
library(boot)
m <- 2000
stats <- function(dat, i) {
  x <- dat$chemical[i]
  y <- dat$magnetic[i]
  Lb <- lm(y ~ x)
  s <- summary(Lb)$sigma
  c(Lb$coeff[1], slope=Lb$coeff[2], s=s)
}

boot.out <- boot(ironslag, statistic = stats, R=2000)

# Because the statistic function returns a vector of three statistics, the return value 
# of boot has a table with three rows summarizing the three bootstrapped statistics.

boot.out$t0 #original estimates

# To access the bootstrapped slopes, corresponding to index 2 or t2*, extract column 2 
# from the matrix of replicates t, which is a R×3 matrix:
sd(boot.out$t[,2]) #se(slope)

# Alternately, using 'tidy' makes it easier to access the table of estimates:
boottbl <- broom::tidy(boot.out)
boottbl
boottbl$std.error[2]

# A histogram of the bootstrapped slopes with the observed slope indicated by a 
# vertical line
MASS::truehist(boot.out$t[, 2], main="Bootstrapped slopes", xlab = "sloped")
abline(v = boot.out$t0[2], lwd=2)

# The four bootstrap intervals
boot.ci(boot.out, index=2, type=c("norm","perc","basic","bca"))


## Example 9.7 (Resampling errors: mammals data)
# A simple method to compute the modified residuals is to set sd=1 in rstandard. 
# The modified residuals should be centered by subtracting their average. 
# The fitted model from Example 9.4 is saved in object L

##  Some Types of Residuals and How to Compute Them from a Fitted lm Object L
L$resid # raw residuals e_i = y_i - yˆ_i
hatvalues(L) # h_i = h_ii
summary(L)$sigma # sigmaˆ = RMSE
rstandard(L, sd=1) # modified residuals
rstandard(L) # standardized residuals


m.resid <- rstandard(L, sd=1) #compute the modified residuals
r <- m.resid - mean(m.resid) #center the modified residuals

# drawn the bootstrap samples with replacement from the centered modified residuals
m <- 1000
n <- NROW(x)
estsErr <- replicate(m, expr = {
  estar <- sample(r, replace = TRUE, size = n) #randomly sample ε∗
  ystar <- L$fitted.values + estar #set y* = yˆ + ε∗
  Lb <- lm(ystar ~ x) #fit the OLS regression to the n pairs {x*, y*}
  s <- summary(Lb)$sigma
  c(b0=Lb$coeff[1], b1=Lb$coeff[2], s=s)  
})
ests <- t(estsErr)

# Summary statistics for the bootstrapped estimates:
summary(ests)


## Example 9.8 (Resampling errors, continued)
# For the log-log linear model fit to the mammals data in Example 9.4, the model-based 
# bootstrap replicates of Example 9.7 produced the following estimate of se(βˆ_1):

sd(ests[,2])

# The bootstrap estimate of se for the slope should be close to the least squares
# estimate seˆ(βˆ_1), which can be computed by:
s <- summary(L)$sigma
SSx <- (n-1) * var(x)
se.beta1 <- sqrt(s^2 / SSx)
se.beta1

# To compare the estimates for the intercept se(βˆ_0), we compute the regression
# and bootstrap estimates:
s * sqrt(1/n + mean(x)^2 / SSx)
sd(ests[,1])

# A more convenient way to obtain the regression estimates of the standard errors of βˆ_j
# is through the summary.lm method.
betas <- summary(L)$coeff
betas  

# To extract just the standard errors, for example:
betas[, "Std. Error"]


## Example 9.9 (Model-based resampling with the boot function)
# The model-based resampling errors method can be implemented using the boot function,
# but the original model estimate and all of the computations on the residuals must be
# pre-computed, because the data to be sampled in this approach are the modified residuals.

regstats <- function(dat, i) {
  # dat is a data frame (r, x, yhat)
  # r are the modified, centered residuals, yhat are the fits
  ystar <- dat$yhat[i] + dat$r[i]
  xstar <- dat$x[i]
  Lnew <- lm(ystar~xstar)
  Lnew$coefficients
}

# create the data frame with the required values for our bootstrap sampling function regstats
y <- log(mammals$brain)
x <- log(mammals$body)
L <- lm(y~x)
r <- rstandard(L, sd=1)
r <- r - mean(r)
df <- data.frame(r=r, x=x, yhat=L$fitted.values)

head(df)

# Finally we run the bootstrap with R=2000, which is large enough to estimate bias.
boot.obj <- boot(data = df, statistic = regstats, R = 2000)

boot.obj$t0 # original estimates
boot.obj$t # bootstrapped intercepts and slopes

broom::tidy(boot.obj)
