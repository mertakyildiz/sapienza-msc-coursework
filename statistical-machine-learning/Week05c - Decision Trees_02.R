
#' ---
#' title: "Statistical Machine Learning"
#' author: "Decision Trees 2/2"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                     ** Statistical Machine Learning **                  #
#                          ** Decision Trees 2/2 **                       #
#                          ** (Spring semester) **                        #  
# *********************************************************************** #

# Plot complex trees ------------------------------------------------------

# Plotting Classification Trees with the plot.rpart and rattle packages

# Packages ----------------------------------------------------------------

suppressMessages(require(rpart, quietly = T))         # Popular decision tree algorithm
suppressMessages(require(rpart.plot, quietly = T))    # Enhanced tree plots
suppressMessages(require(RColorBrewer, quietly = T))  # Color selection for fancy tree plot
suppressMessages(require(party, quietly = T))         # Alternative decision tree algorithm
suppressMessages(require(partykit, quietly = T))      # Convert rpart object to BinaryTree
suppressMessages(require(caret, quietly = T))         # Just a data source for this script

# Get some (other) data ---------------------------------------------------

data(segmentationData)				
?segmentationData
data <- segmentationData[,-c(1,2)]
  
# Make big tree -----------------------------------------------------------

form <- as.formula(Class ~ .)
tree.1 <- rpart(form, data = data, control = rpart.control(minsplit = 20, cp = 0) )

# Plot
plot(tree.1)					
text(tree.1, cex = .5) # Will make a mess of the plot

# (take some time)
?prp
prp(tree.1)					        # Will plot the tree
prp(tree.1, varlen=3)				# Shorten variable names

# Interatively prune the tree (take some time)
new.tree.1 <- prp(tree.1, snip = TRUE)$obj  # interactively trim the tree
prp(new.tree.1)                             # display the new tree

# Another option ----------------------------------------------------------

tree.2 <- rpart(form,data)			# A more reasonable tree
prp(tree.2)                     # A fast plot													
