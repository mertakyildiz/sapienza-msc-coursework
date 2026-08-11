## Example 10.1 (Permutation distribution of a statistic)
attach(chickwts)
x <- sort(weight[feed == "soybean"])
y <- sort(weight[feed == "linseed"])
detach(chickwts)


R <- 999 # number of replicates
z <- c(x,y) # pooled sample
K <- 1:26 # N=26
reps <- numeric(R) # storage for replicates
t0 <- t.test(x,y)$statistic

for (i in 1:R) {
  #generate indices k for the first sample
  k <- sample(K, size = 14, replace = FALSE) #indices for new soybean group
  x1 <- z[k] #new soybean group
  y1 <- z[-k] #complement of x1; remaining assigned to the new linseed group
  reps[i] <- t.test(x1,y1)$statistic
}

# compute ASL (p-value): Combine the observed test statistic (t0) with the replicates to
# find the proportion of the randomly permuted statistic was >= the observed statistic
p <- mean(c(t0, reps) >= t0)
p # 0.087

# ASL for two-tail test
2*p # 0.174

# Because the p-value (0.174) is greater than the significance level (α=0.05), we do not 
# reject the null hypothesis!

hist(reps, main = "", freq = FALSE, xlab = "T (p = 0.174)",
     breaks = "scott")
points(t0, 0, cex = 1, pch = 16) #observed T



## Example 10.2 (Permutation distribution of the K-S statistic)
R <- 999
z <- c(x,y)
K <- 1:26
D <- numeric(R) #storage for replicates
options(warn = -1)
D0 <- ks.test(x, y, exact = FALSE)$statistic

for (i in 1:R) {
  #generate indices k for the first sample
  k <- sample(K, size = 14, replace = FALSE)
  x1 <- z[k]
  y1 <- z[-k]
  D[i] <- ks.test(x1, y1, exact = FALSE)$statistic
}

p <- mean(c(D0, D) >= D0)
options(warn = 0)
p

hist(D, main = "", freq = FALSE, xlab = "D (p = 0.47)",
     breaks = "scott")
points(D0, 0, cex = 1, pch = 16) #observed D



## Example 10.3 (Two-sample K-S test)
attach(chickwts)
x <- sort(weight[feed == "sunflower"])
y <- sort(weight[feed == "linseed"])
detach(chickwts)

summary(cbind(x, y))

options(warn = -1)
D0 <- ks.test(x, y, exact = FALSE)$statistic

for (i in 1:R) {
  #generate indices k for the first sample
  k <- sample(1:24, size = 12, replace = FALSE)
  x1 <- z[k]
  y1 <- z[-k]      #complement of x1
  D[i] <- ks.test(x1, y1, exact = FALSE)$statistic
}
p <- mean(c(D0, D) >= D0)
options(warn = 0)
p
