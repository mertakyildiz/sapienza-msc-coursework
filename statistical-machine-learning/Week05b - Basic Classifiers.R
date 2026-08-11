#' ---
#' title: "Statistical Machine Learning"
#' author: "Basic Classifiers"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                     ** Statistical Machine Learning **                  #
#                           ** Basic Classifiers **                       #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #

# Daily-sports ------------------------------------------------------------

# Consider the problem of distinguishing human activities performed while
# wearing inertial and magnetic sensor units.
# The dataset is publicly available at the UCI Machine Learning Repository 
# where it is used to classify 19 activities performed by 8 people that 
# wear sensor units on the chest, arms and legs.
# The 5-min signals were acquired at 25 Hz sampling frequency and divided 
# into 5-sec segments so that 480(=60x8) signal segments are obtained for 
# each activity. 
#
# url: https://archive.ics.uci.edu/ml/datasets/Daily+and+Sports+Activities
#
# For this Lab, we will take the results on just 4 activities (walking, 
# stepper, cross trainer, jumping) performed by a single person (#1) and as 
# covariates the measurements taken by all the 9 sensors (x,y,z 
# accelerometers, x,y,z gyroscopes, x,y,z magnetometers) on each of the  5 
# units on torso (T), right arm (RA), left arm (LA), right leg (RL), 
# left leg (LL) for a total of 45 features.

load("daily-sport.RData")
str(dailysport)
summary(dailysport)
table(dailysport$id)

round( cor(dailysport[,-1]), 2)
library(help = corrplot)
require(corrplot)
corrplot(cor(dailysport[,-1]))

#ggplot
#ggcorrplot
# averages aggregated by id-label...
?formula
boxplot(`T-xAcc` ~ id, data = dailysport)
?aggregate
aggregate( `T-xAcc` ~ id, data = dailysport, 
           FUN = mean)

# Alternative way:
# url: https://www.tidyverse.org/           

# Graphically...
library(ggplot2)

qplot(`T-xAcc`, data = dailysport,
      fill = id)

# 30000 obs. of  46 variables...can apply any method we like!

# Train-Test split --------------------------------------------------------

# Pretty useful meta-package
# url: http://topepo.github.io/caret/index.html
# install.packages("caret")
suppressMessages(require(caret, quietly = T))
library(help = caret)
?createDataPartition   # to get balanced train-test split

# Train-Test split
set.seed(13413) # set seed for reproducibility
idx.tr = createDataPartition(y = dailysport$id, 
                             p = .65, list = FALSE)
head(idx.tr)

daily.tr = dailysport[ idx.tr, ]
daily.te = dailysport[-idx.tr, ]

# Take a look (nicely balanced)
table(dailysport$id)
table(daily.tr$id)
table(daily.te$id)

# To avoid problems with the non-standard variable names,  
# let's fix them
names(daily.tr) <- make.names(names(daily.tr))
names(daily.te) <- make.names(names(daily.te))

# LDA ---------------------------------------------------------------------

?formula
library(MASS)
?lda
?scale # standardization = remove the average, scale by the std
# mod0

mod0 = lda(id ~ T.xAcc + T.xGyro + T.xAcc*T.xGyro, 
           data = daily.tr)
pred0 = predict(mod0, daily.te)
table(pred0$class, daily.te$id)

# Fit the LDA model
mod1 = lda(id ~ ., data = daily.tr)
class(mod1)
names(mod1)
mod1$means

# Prediction error on test
pred1 = predict(mod1, daily.te)
names(pred1)

# Take a look
head(pred1$class)        # predicted class
head(pred1$posterior)    # per class posterior prob
tail(pred1$posterior)    # per class posterior prob

# Missclassification error on test...quite an easy problem! 
mean(pred1$class != daily.te$id)*100

# Or, quick and dirty confusion matrix
table(pred1$class, daily.te$id)  #...WOW...*this* never happens!

# Naive Bayes (parametric) ------------------------------------------------

# install.packages("e1071")
suppressMessages(require(e1071, quietly = T))
library(help = e1071)
?naiveBayes    # in practice, this is a diagonal LDA!

# Fit the model
mod2 = naiveBayes(id ~ ., data = daily.tr, type = "raw")
class(mod2)
names(mod2)
summary(mod2)

# Predict on the test set
pred2 = predict(mod2, daily.te[,-1])   # strangely takes a long time
head(pred2)

# Missclassification error on test
mean(pred2 !=  daily.te$id)*100

# Once again...
?confusionMatrix
confusionMatrix(pred1$class, daily.te$id)

# Multiclass Logistic -----------------------------------------------------

# The previous methods do not give "natively" any measure of variable 
# importance. Lets try other "classics"...

suppressWarnings(require(viridis, quietly = T))
suppressWarnings(require(nnet, quietly = T))   # multiclass-logistic
?multinom

# Fit the model
mod3 = multinom(id ~ ., data = daily.tr, maxit = 500)
class(mod3)
names(mod3)

# Take a look at the coeff's and their standard errors
# Each row of values corresponds to a profile of that specific level of the
# response against the baseline level of id = "crosstr.
ss <- summary(mod3)
ss
t(coef(mod3)) # More readable

# 2-tailed z test
z <- ss$coefficients/ss$standard.errors
head(z)
# Drop the intercept and plot the log(|z|)
lz = t(log(abs(z[,-1])))
# Plot
xcol = viridis(nlevels(daily.tr[,1]), alpha = c(1,.7,.5,.3))
plot(c(2,44), range(lz), type = "n",
     xlab = "Variable Index", ylab = "log(|z|)", xlim = c(2,44),
     sub = "(* = significat at 5%)")
xpl <- c(-1, 3*(1:14) + .5, 50)
for (i in 0:7){
  rect(xpl[2*i + 1],  -20, xpl[2*i + 2],  10, 
       col = rgb(0,0,0,.2), border = F)
  text(3*(1:15) - 1, -7, gsub("z","",names(daily.tr[,-1])[3*(1:15)]), 
       cex = .7, pos = 1)
}
abline(h = 0, col = rgb(0,0,0,.3), lty = 1, lwd = 2)
matplot(lz, type = "h", col = xcol, lty = 1, lwd = c(1,3,5,6), 
        add = TRUE)
legend("bottom", rownames(z), col = xcol, lwd = c(1,3,5,6), lty = 1,
       bty = "n", cex = .7, horiz = T)
# The test
p <- (1 - pnorm(abs(z), 0, 1))*2
t(p)
t.res = t(p < 0.05)
t.res
for (i in 1:ncol(t.res)){
  pass = which(t.res[-1,i])
  points(pass, lz[pass,i], pch = "*", col = xcol[i], cex = 2)
}

# The ratio of the probability of choosing one outcome category over the 
# probability of choosing the baseline category (here "crosstr") is often 
# referred as **relative risk** and it is also sometimes referred as 
# **odds** . The **relative risk** is the linear model exponentiated, 
# leading to the fact that the exponentiated regression coefficients 
# are relative risk ratios for a unit change in the predictor variable.
# So extract the coefficients from the model and exponentiate
t(exp(coef(mod3))) # risk ratios

# So, the relative risk ratio for a one-unit increase in the variable 
# "T-yGyro" is 0.277 for being in "jumping" vs. "crosstr".

# We can calculate predicted probabilities for each of our outcome levels 
# using the fitted function.
head(pp <- fitted(mod3))

# Predict on test
pred3 = predict(mod3, daily.te[,-1])
head(pred3)

# Missclassification error on test
table(pred3,  daily.te$id)
mean(pred3 !=  daily.te$id)*100

# knn ---------------------------------------------------------------------

library(help = class)
?class::knn
?class::knn1
?class::knn.cv

start <- Sys.time()
mod6a <- class::knn(daily.tr[,-1], daily.te[,-1], daily.tr[,1], 
                    k = 3, prob = T)
tempo_a <- Sys.time() - start
tempo_a
# Take a look
names(attributes(mod6a))
head(attributes(mod6a)$prob) # strongly "opinionated"!
head(mod6a)
table(mod6a)
table(daily.te$id)
# Confusion matrix on test
table(mod6a, daily.te$id) # not bad, but we could try to tweak "k"

# Faster alternative
suppressMessages(require(FNN, quietly = T))
library(help = FNN)
?FNN::knn

start <- Sys.time()
mod6b <- FNN::knn(daily.tr[,-1], daily.te[,-1], daily.tr[,1], 
                  k = 3, prob = T)
tempo_b <- Sys.time() - start
tempo_b    # way faster!

names(attributes(mod6b))
head( attributes(mod6b)$nn.dist )
table(mod6b)
# Confusion matrix on test
table(mod6b, daily.te$id) # ...exactly the same as before

# Let's do it via <caret>...
# Caret package provides train() method for training our data 
# for various algorithms. We just need to pass different parameter
# values for different algorithms. 
# Before train() method, we will first use trainControl() method. 
# It controls the computational nuances of the train() method.

# In addition, since the dataset is not that small (10k obs),
# we could also go parallel to speed up the cross-validation
# To "spice" things up a bit, let's use only one type of sensors
suppressWarnings(require(doMC, quietly = T))  # parallel backend
registerDoMC(4)                               # register 4 cores

?trainControl

trctrl <- trainControl(method = "repeatedcv", number = 10, repeats = 3)
set.seed(1234) # For reproducibility / be careful
knn_fit <- train(id ~ T.xGyro + T.yGyro + T.zGyro,
                 data = daily.tr, method = "knn",
                 trControl  = trctrl,
                 preProcess = c("center", "scale"),
                 tuneLength = 15   # just provide the number, not the values,
                                   # of the tuning parameters to try (here "k",  
                                   # the number of NN)
                 )
# Take a look
knn_fit
plot(knn_fit) # not that good now...probably we picked the wrong sensor!

# Prediction is more standard using <caret>
test_pred <- predict(knn_fit, newdata = daily.te)
head(test_pred)

# How Accurately our model is working?
confusionMatrix(test_pred, daily.te$id) #...not that accurately...

# ...since we are using only 3 covariates, this failure is easy to visualize...
suppressMessages(require(plotly, quietly = T))
p <- plot_ly(daily.te, x = ~T.xGyro, y = ~T.yGyro, z = ~T.zGyro, 
             size = .1,
             color = ~test_pred, 
             colors = RColorBrewer::brewer.pal(nlevels(test_pred), "Set1") ) %>%
  add_markers() %>%
  layout(scene = list(xaxis = list(title = 'T-xGyro'),
                      yaxis = list(title = 'T-yGyro'),
                      zaxis = list(title = 'T-zGyro')))
p