### Example 8.6 (Jackknife estimate of bias)
data(patch, package = "bootstrap")
n <- nrow(patch)
y <- patch$y
z <- patch$z
theta.hat <- mean(y) / mean(z)
print(theta.hat)

#compute the jackknife replicates, leave-one-out estimates
theta.jack <- numeric(n)

for (i in 1:n) {
  theta.jack[i] <- mean(y[-i]) / mean(z[-i])
  bias <- (n - 1) * (mean(theta.jack) - theta.hat)
}

print(bias)  #jackknife estimate of bias


### Example 8.7 (Jackknife estimate of standard error)
theta.jack
se <- sqrt((n-1) * 
             mean((theta.jack - mean(theta.jack))^2))
print(se)


### Example 8.8 (Failure of jackknife)

set.seed(123) #for the specific example given
#change the seed to see other examples

n <- 10
x <- sample(1:100, size = n)
x

#jackknife estimate of se
M <- numeric(n)
for (i in 1:n) {        #leave one out
  y <- x[-i]
  M[i] <- median(y)
}
M  # jackknife medians
Mbar <- mean(M)
Mbar
print(sqrt((n-1)/n * sum((M - Mbar)^2)))  #jackknife estimate of se

#bootstrap estimate of se
Mb <- replicate(1000, expr = {
  y <- sample(x, size = n, replace = TRUE)
  median(y) })
Mb  # bootstrap medians
mean(Mb)
print(sd(Mb)) # bootstrap estimate of se
print(x)
print(M)
print(Mb)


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
