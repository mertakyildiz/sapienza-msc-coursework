
#' ---
#' title: "Statistical Machine Learning"
#' author: "Decision Trees 1/2"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                     ** Statistical Machine Learning **                  #
#                          ** Decision Trees 1/2 **                       #
#                          ** (Spring semester) **                        #  
# *********************************************************************** #

# Packages ----------------------------------------------------------------

# require("C50")
# require("caret")
# require("ipred")
# require("party") 
# require("partykit")
# require("rpart")
# require("RWeka")

# Load the data -----------------------------------------------------------

suppressMessages(require(ipred, quietly = T))
library(help = ipred)

data(GlaucomaMVF)
?GlaucomaMVF
str(GlaucomaMVF)

# Train & Test ------------------------------------------------------------

suppressMessages(require(caret, quietly = T))
?createDataPartition

set.seed(107)
inTrain = createDataPartition(y = GlaucomaMVF$Class,
                              p = .75,
                              list = FALSE)
head(inTrain)

# Build the datasets
training = GlaucomaMVF[ inTrain, ]
testing  = GlaucomaMVF[-inTrain, ]

# Simple Trees ------------------------------------------------------------

# <rpart> -----------------------------------------------------------------

suppressMessages(require(rpart, quietly = T))
library(help = rpart)
suppressMessages(require(partykit, quietly = T))
?rpart.control
?rpart
?formula

# Fit the model
glaucoma.rpart = rpart(Class ~ ., data = training,
                       control = rpart.control(xval = 100)
                       )
glaucoma.rpart
#...if your tree is not exactly equal to mine, be happy!
# This is simply an effect of the sensitivity to initial conditions 
# -- or numerical instability if you wish -- of this class of models.
# For this reason we gonna "ensemble" them (e.g. random forest)

plot( glaucoma.rpart )                # Basic plot
text(glaucoma.rpart)

plot( as.party(  glaucoma.rpart  ),   # Better plot
      tp_args = list(id = FALSE)  )

names(glaucoma.rpart)
# "cptable" contains a matrix of information on the optimal 
# prunings based on a complexity parameter.
glaucoma.rpart$cptable
opt = which.min( glaucoma.rpart$cptable[, "xerror"]   )
opt

cp = glaucoma.rpart$cptable[opt, "CP"]
cp

# Prune the tree: although in this case it was already pretty
# simple so no real pruning...
?prune
glaucoma.prune = prune(glaucoma.rpart, cp = cp)
plot( as.party(  glaucoma.prune  ), 
      tp_args = list(id = FALSE)  )

# Take a look at the number of splits induced by the complexity
# parameter.
nsplitopt <- vector(mode = "integer", length = 25)
for (i in 1:length(nsplitopt)) {
  cp <- rpart(Class ~ ., data = training)$cptable
  nsplitopt[i] <- cp[which.min(cp[,"xerror"]), "nsplit"]
}
table(nsplitopt)

# Prediction on test
?predict.rpart

pred.prune = predict(glaucoma.prune, 
                     newdata = testing[,-67], 
                     type = "class" )
pred.prune     # Predictions
testing$Class  # Obs

# Missclassification rate (train)
pred.train = predict(glaucoma.prune, 
                     newdata = training[,-67], 
                     type = "class" )
mean(pred.train != training$Class)*100

# Missclassification rate (test)
mean(pred.prune != testing$Class)*100
round( mean(pred.prune != testing$Class)*100, 3)

# <party> -----------------------------------------------------------------

# More statistically sound split based on hypothesis testing

suppressMessages(require(party,quietly = T))
?ctree

# Fit the model
glaucoma.party = ctree(Class ~ ., data = training)

# Take a look
plot(glaucoma.party)

# Predict on test
pred.part = predict( glaucoma.party, newdata = testing[,-67]  )
pred.part

# Missclassification error on test
round( mean(pred.part != testing$Class)*100, 3)

# C4.5 > Weka (a.k.a. J48) ------------------------------------------------

# Remember to install Weka!
# url: http://www.cs.waikato.ac.nz/ml/weka/

weka = FALSE
if (weka){
  suppressMessages(require(RWeka,quietly = T))
  ?J48
  
  # Fit the model
  j48.tree = J48(Class ~ ., data = training)
  j48.tree
  
  # Take a look
  plot( as.party( j48.tree  )  )
  
  # Options
  ?WOW
  WOW("J48")
  
  # One more try
  j48.tree2 = J48(Class ~ ., data = training,
                  control = Weka_control(R = TRUE, M = 5)
  )
  j48.tree2
  
  # Plot
  plot( as.party( j48.tree2  )  )
  
  # Predict on test
  pred.j481 = predict(j48.tree, newdata = testing[,-67] )
  pred.j482 = predict(j48.tree2, newdata = testing[,-67] )
  
  # Missclassification rate on test
  round( mean(pred.j481 != testing$Class)*100, 3)
  round( mean(pred.j482 != testing$Class)*100, 3)
}

# C5.0 --------------------------------------------------------------------

# This class of method is (in practice) an ensemble tree
suppressMessages(require(C50,quietly = T))

# Fit the model
C5tree = C5.0(Class ~ ., data = training)

# Take a look
C5tree
summary(C5tree)

# Variable importance
?C5imp
C5imp(C5tree)

# Prediction on test
pred.c50 = predict(C5tree, newdata = testing[,-67] )
pred.c50

# Missclassificaton error on test
round( mean(pred.c50 != testing$Class)*100, 3)

# Can also give you back the posterior prob per class
predict(C5tree, newdata = testing[,-67], type = "prob" )
