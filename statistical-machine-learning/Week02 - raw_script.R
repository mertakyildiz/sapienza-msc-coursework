
#' ---
#' title: "Statistical Machine Learning"
#' author: "Pierpaolo Brutti"
#' date: "Raw Script | Week 02"
#' ---

# *********************************************************************** #
#                     ** Statistical Machine Learning **                  #
#                         ** Raw Script | Week 02 **                      #
# *********************************************************************** #

# Data --------------------------------------------------------------------

load("ieri_domani.RData")
str(df)
?head
head(
  data.frame(x.train = df$x, 
             y.train = df$y.yesterday, 
             x.test  = df$x, 
             y.test  = NA)
  )

?NaN
?NA

# Train/Test
train <- data.frame(x = df$x, y = df$y.yesterday)
test <- data.frame(x = df$x, y = df$y.tomorrow)
class(train)
?"=="

# Plot
?formula
?par
plot(y~x, train)
plot( y ~ x , train, 
      pch = 21, bg = "orchid", cex = .8
      )

plot( y ~ x , train, 
      pch = 21, bg = "orchid", cex = 5
)

?aggregate
?boxplot
?lm

?points
?colors
colors() # named colors in base-R

# Let's try a simple linear model (in the original 1-dim feature space)
# y = a + b*x + err_i
?lm
?formula

first_mod <- lm(y ~ x, data = train)
first_mod$coefficients
?abline
abline(first_mod, lwd = 3, col = "green")

class(first_mod)

print(train)
plot(train)
summary(train)

print(first_mod)
plot(first_mod)

?plot.lm
summary(first_mod)


# par(mfrow = c(2,2)); plot(first_mod); par(mfrow = c(1,1)); 
# summary(train)
# summary(first_mod)

# Viz
?abline
plot( y ~ x , train, pch = 21, bg = "orchid", cex = .8)
abline(first_mod, lwd = 3, col = "pink")

# Polynomial Regression ---------------------------------------------------

# 3rd degree polynomial regression fit

?poly
fit <- lm( y ~ poly(x, degree = 3), train)
class(fit)

attributes(fit)
summary(fit)

?methods
methods(class = class(fit))

coef(fit)
resid(fit)
fitted(fit)

?predict
?predict.lm
yhat <- predict(fit, newdata = test)

?head
?tail
head(yhat)

# Viz
plot( y ~ x , train, pch = 21, bg = "orchid", cex = .8)
lines( yhat ~ x, train, lwd = 3, col = "pink")

# MSE on training
round( mean( (train$y - yhat)^2 ), 5) # MSE on training
round( sqrt( mean( (train$y - yhat)^2 ) ), 5) # RMSE
summary(train$y)

# Select <d> --------------------------------------------------------------

n  <- nrow(train)  # sample size
ds <- 0:(n - 1)    # polynomial degrees to try
ds

# function to fit polynomial model of degree <d> on training data
fun <- function(d) if (d==0) lm(y ~ 1, train) else lm(y ~ poly(x, degree = d, 
                                                               raw=T), train)
?"for"

# ...to avoid <for>-looping over <ds>, just <apply>!
?apply
# x <- cbind(x1 = 3, x2 = c(4:1, 2:5))
# dimnames(x)[[1]] <- letters[1:8]
# apply(x, 2, mean, trim = .2)
# col.sums <- apply(x, 2, sum)
# row.sums <- apply(x, 1, sum)

?lapply
# x <- list(a = 1:10, beta = exp(-3:3), logic = c(TRUE,FALSE,FALSE,TRUE))
# lapply(x, mean)
# lapply(x, quantile, probs = 1:3/4)
# sapply(x, quantile)
?sapply
fits <- sapply(ds, fun)

fits[1]   # sublist
class( fits[1] )
fits[[1]] # the actual object
class( fits[[1]] )
fits[[2]] # the actual object

# Compute MSE.tr for all degrees (a.k.a. the <deviance>)
?deviance
devi = lapply(fits, deviance)
class(devi)
unlist(devi)

# Compute MSE.tr for all degrees
MSEs.tr <- unlist( lapply(fits, deviance) ) / n
plot(ds, MSEs.tr, type = "b", xlab = "d", ylab = "MSE.tr")


# Compute MSE.te for all degrees...assuming we know the future!
yhats <- lapply(fits, predict) # Prediction
MSEs.te <- unlist(lapply(yhats, 
                         function(yhat) mean((test$y - yhat)^2)
                         )
                  )
plot(ds, MSEs.te, type = "b", col = 4, xlab = "d", ylab = "MSE.te") # Take a look

cat( "Optimal d = ", ds[ which.min(MSEs.te) ] )

# Design Matrix -----------------------------------------------------------

x = seq(.5,3,length=30)
y = 1:length(x)
X = model.matrix(lm(y~poly(x, degree=3, raw=T)))[,]
colnames(X) = c("Intercept","x","x^2","x^3")
head(X)

# Bias vs Var :: Simulation -----------------------------------------------

# Signal
ftrue <- c(0.4342,0.4780,0.5072,0.5258,0.5369,0.5426,
           0.5447,0.5444,0.5425,0.5397,0.5364,0.5329,
           0.5294,0.5260,0.5229,0.5200,0.5174,0.5151,
           0.5131,0.5113,0.5097,0.5083,0.5071,0.5061,
           0.5052,0.5044,0.5037,0.5032,0.5027,0.5023)
x <- seq(.5,3,length = 30)

plot(x, ftrue, type = "l", col = 4, lwd = 5)

# Setup
sigmatrue <- 0.01  # noise level | standard deviation
n <- length(x)     # sample size
B <- 100           # num of sims

# Main function
?rnorm
sim <- function(d){
  y    <- ftrue + rnorm(n, 0, sigmatrue)    # simulate noisy data
  fit  <- lm( y ~ poly( x, degree = d ) )   # fit a degree <d> polynomial
  yhat <- fitted(fit)                       # get the prediction on <x> (the same train & test)
}

### 3rd degree polynomial ###
d <- 3
set.seed(123)   # For reproducibility

# Simulate the data B times 
# (B -> +inf = Truth!)
?replicate
yhats <- replicate( B, sim(d) )       

class(yhats)
dim(yhats)

# Plot the B fits
?matplot
matplot(x, yhats, type = "l", col = rgb(0,0,0,.15), 
        lty = 1, ylim = c(.45, .55) )
# Add the true (regression) function
lines(x, ftrue, lwd = 6, col = 4) # f(x_i)
rug(x)
# Add the average of the B fits
Ehatf <- apply(yhats, 1, mean)
lines(x, Ehatf, lwd = 3, col = "red") # E[f^(x_i)]

# Bias^2 (knowing the true f!) 
# Approximated by B (< +inf) sim's
Bias2 <- ( ftrue - Ehatf )^2
# Variance approximated by B (< +inf) sim's
Var   <- apply(yhats, 1, var)
# Plot Bias^2 + Var
barplot(Bias2 + Var, ylab = "Bias2 + Var", 
        names.arg = round(x, 1), 
        #ylim = c(0, 0.00012),
        ylim = c(0, 0.0008),
        xlab = "x", space = .7)
# Plot Var
barplot(Var, add = T, col = 1, 
        names.arg = " ", space = .7)
# In gray: contribution of the Bias to ErrF
legend("topright", c("Bias2", "Var"), 
       col = c("gray", 1), pch = c(19, 19) )

### 12th degree polynomial ###
d <- 12
set.seed(123)   # For reproducibility

# Simulate the data B times 
# (B -> +inf = Truth!)
yhats <- replicate(B, sim(d))

# Plot the B fits
matplot(x, yhats, type = "l", col = rgb(0,0,0,.15),
        lty = 1, ylim = c(.45, .55))

# Add the true (regression) function
lines(x, ftrue, lwd = 10, col= 4)
rug(x)

# Add the average of the B fits
Ehatf <- apply(yhats, 1, mean)
lines(x, Ehatf, lwd = 3, col = "red")

# Bias^2 (knowing the true f!) 
# Approximated by B (< +inf) sim's
Bias2 <- ( ftrue - Ehatf )^2
# Variance approximated by B (< +inf) sim's
Var   <- apply(yhats, 1, var)
# Plot Bias^2 + Var
barplot(Bias2 + Var, ylab = "Bias2 + Var", 
        names.arg = round(x, 1), 
        #ylim = c(0, 0.00012),
        ylim = c(0, 0.00012),
        xlab = "x", space = .7)
# Plot Var
barplot(Var, add = T, col = 1, 
        names.arg = " ", space = .7)
# In gray: contribution of the Bias to ErrF
legend("topright", c("Bias2", "Var"), col = c("gray", 1), pch = c(19, 19) )

# Exact Analysis: Linear Models -------------------------------------------

ds <- 1:20       # degree
ps <- ds + 1     # num. of parameters

# Bias^2 (exact)
Bias2s <- sapply(ps, 
                 function(p) mean( 
                   ( ftrue - fitted( lm( ftrue ~ poly(x, degree = (p - 1)) ) ) )^2
                   )
                 )
head(Bias2s)

# Variance (exact)
Vars <- ps*(sigmatrue^2)/n
head(Vars)

# Prediction error (exact)
Reds <- Bias2s + Vars # reducible error
head(Reds)

# Plot
barplot(Reds, xlab = "d", ylab = "Reducible error", names.arg = ds, cex.names = .7)
barplot(Vars, add = T, col = 1, names.arg = " ")
legend("topright", c("Bias2", "Var"), 
       col = c("gray", 1), pch = c(19, 19)
)
cat("Best degree d = ", ds[ which.min(Reds) ] )

# Irreducible & Reducible error
Irr   <- rep( sigmatrue^2, length(ps) ) # irreducible error
ErrFs <- Reds + Irr                     # Overall prediction error
barplot( ErrFs, xlab = "d", ylab = "Overall prediction error", names.arg = ds, cex.names = .7)
barplot(Irr, add = T, col = 1, names.arg = " ")
legend("topright", c("Reducible", "Irreducible"), col = c("gray",1), pch = c(19,19))

# Best Model --------------------------------------------------------------

# Best model!
d <- 5
# For reproducibility
set.seed(123)                         
# Simulate the data B times 
# (B -> +inf = Truth!)
yhats <- replicate( B, sim(d) )       
# Plot the B fits
matplot(x, yhats, type = "l", col = rgb(0,0,0,.15), 
        lty = 1, ylim = c(.45, .55) )
# Add the true (regression) function
lines(x, ftrue, lwd = 10, col = 4)
rug(x)
# Add the average of the B fits
Ehatf <- apply(yhats, 1, mean)
lines(x, Ehatf, lwd = 3)

# Bias^2 (knowing the true f!) 
# Approximated by B (< +inf) sim's
Bias2 <- ( ftrue - Ehatf )^2
# Variance approximated by B (< +inf) sim's
Var   <- apply(yhats, 1, var)
# Plot Bias^2 + Var
barplot(Bias2 + Var, ylab = "Bias2 + Var", 
        names.arg = round(x, 1), 
        ylim = c(0, 0.00012),
        xlab = "x", space = .7)
# Plot Var
barplot(Var, add = T, col = 1, 
        names.arg = " ", space = .7)
# In gray: contribution of the Bias to ErrF
legend("topright", c("Bias2", "Var"), col = c("gray", 1), pch = c(19, 19) )

# Optimism! ---------------------------------------------------------------

sigmatrue <- 0.01
ftrue     <- c(0.4342,0.4780,0.5072,0.5258,0.5369,0.5426,0.5447,
               0.5444,0.5425,0.5397,0.5364,0.5329,0.5294,0.5260,
               0.5229,0.5200,0.5174,0.5151,0.5131,0.5113,0.5097,
               0.5083,0.5071,0.5061,0.5052,0.5044,0.5037,0.5032,
               0.5027,0.5023)
x  <- seq(.5, 3, length = 30)
ds <- 1:15
ps <- ds + 1
n  <- 30

Bias2s <- sapply(ps, function(p) 
  mean( ( ftrue - fitted( lm(ftrue ~ poly(x, degree = (p - 1) )) ) )^2 )
)
Vars <- ps*(sigmatrue^2)/n

EMSE.te <- Bias2s + Vars + sigmatrue^2 # expected MSE on test data
OptF    <- 2*(sigmatrue^2)*ps/n  # optimism := expected diff of the test and training errors

EMSE.tr <- EMSE.te - OptF              # prediction error = 

plot(ds, EMSE.tr, type = "b",
     xlab = "d", ylab="E(MSE)", lwd=2)
lines(ds, EMSE.te, type = "b", col = 2, lwd = 2)

legend("topright", c("E(MSE.te)","E(MSE.tr)"), col = c(2,1), pch = 19)

###
rm(list=ls())
load("ieri_domani.RData")
train <- data.frame(x = df$x, y = df$y.yesterday)

# MSE.tr
n   <- nrow(train)
ds  <- 1:15    # poly degrees
ps  <- ds + 1  # num of parameters
# poly fit
fun <- function(d) if (d == 0) lm(y ~ 1, train) else lm(y ~ poly(x, degree = d), 
                                                        train)

# Noise level and true function
sigmatrue <- 0.01
ftrue     <- c(0.4342,0.4780,0.5072,0.5258,0.5369,0.5426,0.5447,0.5444,0.5425,0.5397,
               0.5364,0.5329,0.5294,0.5260,0.5229,0.5200,0.5174,0.5151,0.5131,0.5113,
               0.5097,0.5083,0.5071,0.5061,0.5052,0.5044,0.5037,0.5032,0.5027,0.5023)

# MSE.tr
fits    <- lapply( ds, fun )
MSEs.tr <- unlist( lapply( fits, deviance ) )/n

# ErrF exact (linear models)
Bias2s <- sapply(ps, function(p) 
  mean( ( ftrue - fitted( lm( ftrue ~ poly(df$x, degree = (p - 1) ) ) ) )^2 ) )
Vars  <- ps*( sigmatrue^2 )/n
ErrFs <- Bias2s + Vars + sigmatrue^2

# ErrF estimate replacing E(MSE.tr) with its empirical counterpart (exact OptF)
hatErrFs <- MSEs.tr + (2*sigmatrue^2*ps)/n

# Plot
plot(ds, MSEs.tr, type="b", xlab="d", ylab="ErrF")
lines(ds, hatErrFs, type = "b", col = 2); lines(ds, ErrFs, type = "b", col = 4)
legend("topright",c("ErrF","MSE.tr","MSE.tr + Opt"), col=c(4,1,2), pch=19)
ps[which.min(hatErrFs)]

# Mallow Cp ---------------------------------------------------------------

hatsigma2 <- (n*MSEs.tr)/(n-ps)  # one noise-var estimate for each degree <d>
Cps <- MSEs.tr + (2*hatsigma2*ps)/n  # Cp-score

# Plot
plot(ds, MSEs.tr, type = "b", xlab = "d", ylab = "ErrF")
lines(ds, Cps, type="b", col=2); lines(ds, ErrFs, type="b", col=4)
legend("topright",c("ErrF","MSE.tr","MSE.tr + hatOpt"), col=c(4,1,2), pch=19)
ps[which.min(Cps)]

# AIC/BIC -----------------------------------------------------------------
?AIC
?BIC

AICs <- unlist( lapply(fits, AIC) )
head(AICs)
BICs <- unlist( lapply(fits, BIC) )
head(BICs)

plot(ds, AICs,  type = "b", col = 5, ylab = "Information Cr.", xlab = "d")
lines(ds, BICs, type = "b", col = 6)
legend("topright", c("AIC", "BIC"), col = c(5, 6), lty = 1)

ds[ which.min(AICs) ]  # The same as Cp
ds[ which.min(BICs) ]  # Closer to the theoretical best

# CV ----------------------------------------------------------------------

# K-fold CV (homemade)
d <- 3; K <- 5  # polynomial degree and number of folds
set.seed(123)   # reproducibility

# Create folds (assign random fold-labels to the obs)
?sample
folds <- sample( rep(1:K, length = n) ) # random permute the fold-labels
table(folds)

KCV <- vector() # Init the CV-score vector
# Loop
for (k in 1:K){
  # Fit using obs **not** in the active fold V_k
  fit    <- lm( y ~ poly(x, degree = d ), 
                train, subset = which(folds != k) )
  # Get the X's for obs in the active fold V_k
  x.out  <- train$x[ which(folds == k) ]
  # Predict on the obs in the active fold V_k
  yhat   <- predict(fit, newdata = list( x = x.out ) )
  # Compare with the responses in the active fold V_k
  y.out  <- train$y[ which( folds == k ) ]
  KCV[k] <- mean( ( y.out - yhat )^2 )
}
mean(KCV)    # K-CV estimate

#  Let's make it a bit more "automatic" using the package <boot> (nothing to download)
?boot::cv.glm  
ds <- 1:12     # tuning parameters to try / polynomial degree
set.seed(123)  # reproducibility

require(boot)  # load the package
KCV = sapply(ds, function(d) 
  cv.glm(train, 
         glm(y ~ poly(x, degree = d), train, family = gaussian), 
         K = K )$delta[1])

plot(ds, KCV, type = "b", log = "y", xlab = "d")
ds[ which.min(KCV) ]  # optimal CV-based degree

# LOOCV -------------------------------------------------------------------

# LOOCV for d = 3 (homemade)
oneout <- vector()  # init
for (i in 1:n){
  fit_i  <- lm( y ~ poly(x, degree = d), data = train[-i,] )       # fit on training
  yhat_i <- predict(fit_i, newdata = data.frame(x = train$x[i]) )  # predict on the hold-out
  oneout[i] <- ( train$y[i] -  yhat_i )^2                          # compare
}
mean(oneout) # LOOCV-score

# Short-cut

# Fit on the *whole* training set
fit <- lm(y ~ poly(x, d), train)
# Extract the design matrix
X <- model.matrix(fit)
# Hat matrix (explicit inversion >> not computationally ideal!)
H <- X %*% solve(t(X)%*% X) %*% t(X)
# LOOCV score
mean(
  ( (train$y - predict(fit)) / (1 - diag(H)) )^2 
) 

LOOCV <- sapply(ds, function(d) cv.glm(train, 
                                       glm(y ~ poly(x, degree = d), 
                                           train, family = gaussian) 
)$delta[1] )

plot(ds, LOOCV, type = "b", xlab = "d")
ds[ which.min(LOOCV) ]  # optimal LOOCV degree

# GCV ---------------------------------------------------------------------

ps      <- ds + 1
fun     <- function(d) if (d == 0) lm(y ~ 1, train) else lm(y ~ poly(x, degree = d), train)
fits    <- lapply(ds, fun)
MSEs.tr <- unlist( lapply(fits, deviance) )/n
GCV     <- MSEs.tr / (1 - (ps)/n )^2

plot(ds, GCV, type = "b", xlab = "d")
ds[ which.min(GCV) ] # optimal GCV degree

