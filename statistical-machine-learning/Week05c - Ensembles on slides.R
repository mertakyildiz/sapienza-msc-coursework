
#' ---
#' title: "Statistical Machine Learning"
#' author: "Ensembles on Slides"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                     ** Statistical Machine Learning **                  #
#                          ** Ensembles on Slides **                      #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #


# Boostrap ----------------------------------------------------------------

n        <- 1000
original <- 1:n
set.seed(123)
bagged   <- sample(original, size = n, replace = TRUE)
# Observed proportion of OOB observation
length( setdiff(original, bagged) )/n
# Frequency
table( table(bagged) )

# Spam --------------------------------------------------------------------

# Load & Split
load("spam.RData")
head(spam$spam)
spam$spam <- as.factor( ifelse(spam$spam == T, "spam", "email") )
train     <- spam[!spam$testid, -2]
test      <- spam[ spam$testid, -2]
n         <- nrow(train)
m         <- nrow(test)

# Function to calculate accuracy and specificity ( = true negatives)
# url: https://en.wikipedia.org/wiki/Sensitivity_and_specificity
score <- function(phat, truth, name="model") {
  ctable <- table(truth = truth,
                  yhat = (phat > 0.5) 
  )
  accuracy    <- sum(diag(ctable))/sum(ctable)
  specificity <- ctable[1,1]/sum( ctable[1,] )
  data.frame(model = name, accuracy = accuracy, specificity = specificity)
}

# Null model --------------------------------------------------------------

phat.null <- rep( mean(train$spam == "spam"), m)
yhat.null <- ifelse( phat.null > .5,"spam", "email")
# Confusion Matrix
table( Predicted = yhat.null, True = test$spam)
# Score
score(phat.null, test$spam, name = "null")
table(train$spam)

# Classification Tree -----------------------------------------------------

suppressMessages(require(rpart, quietly = T))
fit.tree  <- rpart(spam ~ .,train)
phat.tree <- predict(fit.tree, newdata = test)[,"spam"]
head(phat.tree)
yhat.tree <- ifelse(phat.tree > .5,"spam", "email")
score(phat.tree, test$spam, name = "classification tree")

plot(fit.tree)

suppressMessages(require(rpart.plot, quietly = T))
rpart.plot(fit.tree, type = 0, extra = 1)

phat <- numeric( nrow(test) )
acc  <- NULL
spec <- NULL
B    <- 20
for (b in 1:B){
  use      <- sample(n, size = n, rep = T)
  fit.tree <- rpart(spam ~.,data=train[use,], cp=0.0001)
  phat     <- phat + predict(fit.tree, newdata = test, type = "prob")[,"spam"]
  yhat     <- ifelse( phat/b >.5, "spam", "email")
  acc      <- c( acc, mean( yhat == test$spam ) )
  spec     <- c(spec, score(phat/b, test$spam, name = "bagging")[3])
}

plot(1:B, acc, xlab = "Bagging iterations", ylab = "Accuracy", type = "l")
plot(1:B, spec, xlab = "Bagging iterations", ylab = "Specificity", type = "l")

# Random Forest -----------------------------------------------------------

suppressMessages(require(randomForest,quietly = T))
?randomForest
fit.rf  <- randomForest(spam ~ ., 
                        data = train, 
                        ntree = 100, 
                        importance = T)
phat.rf <- predict(fit.rf, newdata = test, 
                   type = "prob")[,"spam"]
head(phat.rf)
class(fit.rf)

yhat.rf <- predict(fit.rf, newdata = test)
head(yhat.rf)

# Confusion Matrix
table(pred = yhat.rf, truth = test$spam)
score(phat.rf, test$spam, name = "random forest")

# Out-Of-Bag error estimate
plot(fit.rf)

# Variable Importance
?varImpPlot
par(mfrow = c(1,2))
varImpPlot(fit.rf, type = 1)
varImpPlot(fit.rf, type = 2)

# caret -------------------------------------------------------------------

suppressMessages(require("caret",quietly = T))
?trainControl
cv <- trainControl(
  method = "cv",
  number = 10,
  ## Class probability estimates
  classProbs = TRUE,
  ## Classification metrics
  summaryFunction = twoClassSummary
)

# RF
mtryGrid <- data.frame(mtry = c(2, 29, 57) )
rf <- train(
  spam ~ . , train,
  ntree     = 50,
  method    = "rf",
  tuneGrid  = mtryGrid,
  localImp  = TRUE,
  trControl = cv)

# Take a look
rf
plot(rf)
?varImp
plot( varImp(rf) )

# Bagging
bagging <- train(
  spam ~ ., train,
  ntree     = 50,
  method    = "rf",
  tuneGrid  = data.frame(mtry=57),
  localImp  = TRUE,
  trControl = cv)

# Compare
models <- list(
  bagging = bagging,
  rf      = rf)

?resamples
resamps <- resamples(models)
bwplot(resamps)

phats.all   <- extractProb(models, testX = test, testY = test$spam)
phats       <- subset(phats.all, dataType == "Test")
phats$model <- phats$object
plotClassProbs(phats)

# Boosting ----------------------------------------------------------------

# Packages
rm(list=ls())
suppressMessages(require(MASS, quietly = T))  # for Boston data
suppressMessages(require(caret, quietly = T))

# Dati & Split
?Boston
set.seed(123)
?createDataPartition
split  <- createDataPartition(y = Boston$medv, p = 0.7, list = FALSE)
head(split)

train  <- Boston[ split,]
test   <- Boston[-split,-14]
test.y <- Boston[-split, 14]

# cross-validation
cv <- trainControl(
  method  = "repeatedcv",
  number  = 5,
  repeats = 2
)

# Random Forest / 0 tuning
rf <- train(
  medv ~ ., train,
  method    = "rf",
  trControl = cv)

# Boosting / tuning & fit
grid <- expand.grid(
  n.trees           = c(500, 1000, 1500),
  shrinkage         = c(0.01, 0.05),
  interaction.depth = c(2, 4, 5, 6), 
  n.minobsinnode    = c(5, 10)
)

# install.package("gbm")
boost <- train(
  medv ~ . , train,
  method    = "gbm",
  tuneGrid  = grid,
  verbose   = FALSE,
  trControl = cv)

# Take a look
plot(boost)
boost$bestTune

# Performance
models <- list(
  rf    = rf,
  boost = boost
)

?resamples
resamps = resamples(models)
bwplot(resamps, metric = "RMSE")

yhats <- predict(models, newdata = test)
lapply(yhats, function(yhat) sqrt( mean( (yhat - test.y)^2) ) )

predVals <- extractPrediction(models, 
                              testX = test, 
                              testY = test.y)
?plotObsVsPred
plotObsVsPred(predVals)
