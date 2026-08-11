#' ---
#' title: "Statistical Machine Learning"
#' author: "Decision Boundaries Zoo"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                    ** Statistical Machine Learning **                   #
#                       ** Decision Boundaries Zoo **                     #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #

# Plotting function -------------------------------------------------------

decisionplot <- function(model, data, class = NULL, predict_type = "class",
                         resolution = 100, showgrid = TRUE, ...) {
  
  if(!is.null(class)) cl <- data[,class] else cl <- 1
  data <- data[,1:2]
  k <- length(unique(cl))
  
  plot(data, col = as.integer(cl)+1L, pch = as.integer(cl)+1L, ...)
  
  # make grid
  r <- sapply(data, range, na.rm = TRUE)
  xs <- seq(r[1,1], r[2,1], length.out = resolution)
  ys <- seq(r[1,2], r[2,2], length.out = resolution)
  g <- cbind(rep(xs, each=resolution), rep(ys, time = resolution))
  colnames(g) <- colnames(r)
  g <- as.data.frame(g)
  
  ### guess how to get class labels from predict
  ### (unfortunately not very consistent between models)
  p <- predict(model, g, type = predict_type)
  if(is.list(p)) p <- p$class
  p <- as.factor(p)
  
  if(showgrid) points(g, col = as.integer(p)+1L, pch = ".")
  
  z <- matrix(as.integer(p), nrow = resolution, byrow = TRUE)
  contour(xs, ys, z, add = TRUE, drawlabels = FALSE,
          lwd = 2, levels = (1:(k-1))+.5)
  
  invisible(z)
}

# Circle data -------------------------------------------------------------

# For reproducibility
set.seed(1000)

# Get the data
suppressMessages(require(mlbench, quietly = T))
x <- mlbench.circle(100)
#x <- mlbench.cassini(100)
#x <- mlbench.spirals(100, sd = .1)
#x <- mlbench.smiley(100)

# Clean up
x <- cbind(as.data.frame(x$x), factor(x$classes))
colnames(x) <- c("x", "y", "class")
head(x)

# Take a look
plot(x[,1:2], bg = as.numeric(x[,3])+5, asp = 1, pch = 21, 
     axes = FALSE, xlab = "", ylab = "", cex = 3)

# KNN ---------------------------------------------------------------------

# Package
suppressMessages(require(caret, quietly = T))

# Fit & Plot
model <- knn3(class ~ ., data = x, k = 1)
decisionplot(model, x, class = "class", main = "kNN (1)", 
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Fit & Plot / higher k
model <- knn3(class ~ ., data = x, k = 10)
decisionplot(model, x, class = "class", main = "kNN (10)", 
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Naive -------------------------------------------------------------------

# Package
suppressMessages(require(e1071, quietly = T))

# Fit & Plot
model <- naiveBayes(class ~ ., data = x)
decisionplot(model, x, class = "class", main = "naive Bayes",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# LDA ---------------------------------------------------------------------

# Package
suppressMessages(require(MASS, quietly = T))

# Fit & Plot
model <- lda(class ~ ., data = x)
decisionplot(model, x, class = "class", main = "LDA",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# QDA ---------------------------------------------------------------------

# Package
suppressMessages(require(MASS, quietly = T))

# Fit & Plot
model <- qda(class ~ ., data = x)
decisionplot(model, x, class = "class", main = "QDA",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Logistic Regression -----------------------------------------------------

# Fit
model <- glm(class ~., data = x, family = "binomial")
# Predict
class(model) <- c("lr", class(model))
predict.lr <- function(object, newdata, ...)
  predict.glm(object, newdata, type = "response") > .5
# Plot
decisionplot(model, x, class = "class", main = "Logistic Regression",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Trees -------------------------------------------------------------------

# Package / CART
suppressMessages(require("rpart", quietly = T))
# Fit & Plot
model <- rpart(class ~ ., data = x)
decisionplot(model, x, class = "class", main = "CART",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")
# Fit & Plot / CART more depth
model <- rpart(class ~ ., data=x,
               control = rpart.control(cp = 0.001, minsplit = 1))
decisionplot(model, x, class = "class", main = "CART (overfitting)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Package 
suppressMessages(require(C50, quietly = T))
# Fit & Plot / Ensemble
model <- C5.0(class ~ ., data = x)
decisionplot(model, x, class = "class", main = "C5.0",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Package 
suppressMessages(require(randomForest, quietly = T))
# Fit & Plot / Ensemble
model <- randomForest(class ~ ., data = x)
decisionplot(model, x, class = "class", main = "Random Forest",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# SVM ---------------------------------------------------------------------

# Package
suppressMessages(require(e1071, quietly = T))

# Fit & Plot / Linear kernel
model <- svm(class ~ ., data = x, kernel="linear")
decisionplot(model, x, class = "class", main = "SVD (linear)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Fit & Plot / Radial kernel
model <- svm(class ~ ., data = x, kernel = "radial")
decisionplot(model, x, class = "class", main = "SVD (radial)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Fit & Plot / Polynomial kernel
model <- svm(class ~ ., data = x, kernel = "polynomial")
decisionplot(model, x, class = "class", main = "SVD (polynomial)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Fit & Plot / Sigmoid kernel
model <- svm(class ~ ., data = x, kernel = "sigmoid")
decisionplot(model, x, class = "class", main = "SVD (sigmoid)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# NN ----------------------------------------------------------------------

# Package
suppressMessages(require(nnet, quietly = T))

# Fit & Plot / Shallow net with 1 unit per layer
model <- nnet(class ~ ., data = x, size = 1, maxit = 1000, trace = FALSE)
decisionplot(model, x, class = "class", main = "NN (1)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Fit & Plot / Shallow net with 2 unit per layer
model <- nnet(class ~ ., data = x, size = 2, maxit = 1000, trace = FALSE)
decisionplot(model, x, class = "class", main = "NN (2)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Fit & Plot / Shallow net with 4 unit per layer
model <- nnet(class ~ ., data = x, size = 4, maxit = 10000, trace = FALSE)
decisionplot(model, x, class = "class", main = "NN (4)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")

# Fit & Plot / Shallow net with 10 unit per layer
model <- nnet(class ~ ., data = x, size = 10, maxit = 10000, trace = FALSE)
decisionplot(model, x, class = "class", main = "NN (10)",
             asp = 1, xlim = c(-1,+1), ylim = c(-1,+1), 
             axes = FALSE, xlab = "", ylab = "")
