
#' ---
#' title: "Statistical Machine Learning"
#' author: "Random Forest"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                     ** Statistical Machine Learning **                  #
#                             ** Random Forest **                         #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #

# Packages ----------------------------------------------------------------

# require(C50)
# require("caret")
# require("ggplot2")
# require("gbm")
# require("ipred")
# require("rpart") 
# require("randomForest")

# Load the data -----------------------------------------------------------

suppressMessages(require(ipred,quietly = T))
library(help = ipred)

data(GlaucomaMVF)
?GlaucomaMVF
str(GlaucomaMVF)

# Train & Test ------------------------------------------------------------

suppressMessages(require(caret,quietly = T))
?createDataPartition

set.seed(107)
inTrain = createDataPartition(y = GlaucomaMVF$Class,
                              p = .75,
                              list = FALSE)
head(inTrain)

# Build the datasets
training = GlaucomaMVF[ inTrain, ]
testing  = GlaucomaMVF[-inTrain, ]

# Ensemble Methods --------------------------------------------------------

# Bagging > ipred ---------------------------------------------------------

# suppressMessages(require(ipred,quietly = T))
?bagging

# Fit the model
gbag = bagging(Class ~ ., data = training, coob = TRUE)

# Take a look
gbag
# summary(gbag) # too loooong...
class(gbag)

# Predict
?predict.classbagg
pred.gbag = predict( gbag, newdata = testing[,-67] )
pred.gbag

# Missclassification rate on test
round( mean( pred.gbag != testing$Class )*100, 3)

# Bagging > caret ---------------------------------------------------------

# suppressMessages(require(caret,quietly = T))
?bag

# Bagging > Handmade ------------------------------------------------------

suppressMessages(require(rpart,quietly = T))

# Build the tree & resample
trees <- vector(mode = "list", length = 25)
n <- nrow(training)
bootsamples <- rmultinom(length(trees), n, rep(1, n)/n)
mod <- rpart(Class ~ ., data = training,
             control = rpart.control(xval = 0)
)

# Update the trees
for (i in 1:length(trees))
  trees[[i]] <- update(mod, weights = bootsamples[,i])

# Take a look at the variables selected
table(sapply(trees, function(x) as.character(x$frame$var[1])))

# Predictions 
classprob <- matrix(0, nrow = n, ncol = length(trees))
for (i in 1:length(trees)) {
  classprob[,i] <- predict(trees[[i]], newdata = training)[,1]
  classprob[bootsamples[,i] > 0,i] <- NA
}
avg <- rowMeans(classprob, na.rm = TRUE)
predictions <- factor(ifelse(avg > 0.5, "glaucoma",
                             "normal")
)
predtab <- table(predictions, training$Class)
predtab

# Missclassification error
round(predtab[1,1] / colSums(predtab)[1] * 100)
round(predtab[2,2] / colSums(predtab)[2] * 100)

# Cute plot
suppressMessages(require(ggplot2,quietly = T))

gdata <- data.frame(
  class = rep(training$Class,2),
  avg = rep(avg, 2),
  obs = c(training[["clv"]], training[["lora"]]), 
  var = factor(
    c(rep("clv", nrow(training)),
      rep("lora", nrow(training))
    )
  )
)

qplot(obs, avg, data = gdata, facets = . ~ var,
      col = class,
      xlab = "",
      ylab = "Estimated Class Probability Glaucoma")

# Random Forest -----------------------------------------------------------

suppressMessages(require(randomForest,quietly = T))
?na.action

# Fit the model
rf = randomForest(Class ~ ., data = training, 
                  na.action = na.omit,
                  # mtry = dim(training)[2] - 1,
                  importance = FALSE)

# Take a look
rf

# Variable importance
?importance
rf.imp = importance(rf)
rf.imp = rf.imp[  order(rf.imp, decreasing = T),   ]
rf.imp

# Plot
jnk = barplot( rf.imp, xaxt = "n" )
text(x = jnk - .25, y = -.4, names(rf.imp), 
     xpd = TRUE, srt = 45, cex = .5)

?varImpPlot
varImpPlot(rf, main = "Random Forest")

# A more efficient implementation can be found in the package...

suppressMessages(require(ranger,quietly = T))
library(help = ranger)
?ranger

# Boosting ----------------------------------------------------------------

suppressMessages(require(gbm,quietly = T))
?gbm

# Trasform to numeric
forGBM = training
forGBM$Class = ifelse(forGBM$Class == "glaucoma", 1, 0)
forGBM$Class
gbm.model = gbm(Class ~ ., data = forGBM,
                distribution = "bernoulli",
                verbose = FALSE
                )

# Take a look
summary(gbm.model)

# Some plot
par( mfrow = c(1,2) )
plot(gbm.model, i = "clv")
plot(gbm.model, i = "lora")
par( mfrow = c(1,1) )

# Prediction
?predict.gbm

pred.gbm = predict(gbm.model, newdata = testing[,-67], 
                   type = "response",
                   n.trees = 100)
pred.gbm

# Missclassification rate on test
gbm.class = as.factor( ifelse( pred.gbm > .5, "glaucoma", "normal" )     )
gbm.class

round( mean( gbm.class != testing$Class )*100, 3)

# C5.0 --------------------------------------------------------------------

suppressMessages(require(C50,quietly = T))
?C5.0

# Fit via boosting
C5boost = C5.0(Class ~ ., data = training, trials = 10 )
C5boost
# C5.0Control(earlyStopping  = FALSE)

# Variable importance
C5imp(C5boost)

# Missclassification rate
class(C5boost)
round( mean(predict(C5boost, newdata = testing[,-67]) != testing$Class)*100, 3)
