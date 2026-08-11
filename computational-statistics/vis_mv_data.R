## 5.2 Panel Displays

# Example 5.1 (Scatterplot matrix). We compare the four variables in the iris data for the species
# virginica, in a scatterplot matrix
data(iris)
head(iris)
unique(iris$Species)
#virginica data in first 4 columns of the last 50 obs.
?pairs
pairs(iris[101:150, 1:4])

#to obtain a graph with estimated density curves along the diagonal
panel.d <- function(x, ...) {
  usr <- par("usr") # 1. Save the current coordinate system
  on.exit(par(usr)) # 2. Restore the coordinates when the function finishes (cleanup)
  # 3. Change the coordinates for the current panel
  # usr[1:2] keeps the x-axis the same (to match the scatterplots)
  # 0, .5 sets the y-axis to go from 0 to 0.5
  par(usr = c(usr[1:2], 0, .5))
  lines(density(x))
}

?par
?on.exit

#Before plotting, we apply the scale function to standardize each of the one-dimensional samples.
x <- scale(iris[101:150, 1:4]) # standardization
r <- range(x)
pairs(x, diag.panel = panel.d, xlim = r, ylim = r)

plot(density(x[,1]))
plot(density(x[,2]))
plot(density(x[,3]))
plot(density(x[,4]))

panel.d <- function(x, ...) {
  usr <- par("usr")
  on.exit(par(usr))
  par(usr = c(range(x)[1], range(x)[2], 0, .5))
  lines(density(x))
}
pairs(x, diag.panel = panel.d, xlim = r, ylim = r)

## The lattice package provides functions to construct panel displays.
library(lattice)
?splom

splom(iris[101:150, 1:4]) #plot 1

#for all 3 at once, in color, plot 2
splom(iris[, 1:4], groups = iris$Species)

#for all 3 at once, black and white, plot 3
splom(~iris[1:4], groups = Species, data = iris,
      col = 1, pch = c(1, 2, 3), cex = c(.5, .5, .5))


## 5.3 Correlation Plots
# When a data set has more than about four or five quantitative variables, an array of 
# scatter plots such as the plots produced by 'pairs' or 'splom' in 'lattice' is not 
# helpful for visualizing pairwise association.

# the function 'corrplot' for the visualization of a correlation matrix

#Example 5.2 (Decathlon data)
install.packages("FactoMineR")
library(FactoMineR) #decathlon data
library(corrplot)
data("decathlon")
str(decathlon)

corrMat <- cor(decathlon[, 1:10])
corrplot(corrMat, type = "upper", tl.col = "black", tl.srt = 45)  
  
# To display a similar plot with the correlation coefficients:
corrplot(corrMat, type="upper", method = "square",
         addCoef.col = "black", diag = FALSE)


## 5.4 Surface Plots and 3D Scatter Plots
# The persp (graphics) function draws perspective plots of surfaces over the plane. 

###################
# Surface Plots
###################

# Example 5.3 (Plot bivariate normal density)
#the standard BVN density
f <- function(x,y) {
  (1/2*pi) * exp(-.5 * (x^2 + y^2))
}

y <- x <- seq(-3, 3, length=50)
z <- outer(x, y, f) # compute density for all (x,y)
?outer

persp(x, y, z) #default plot

persp(x, y, z, theta = 45, phi = 30, expand = 0.6,
      ltheta = 120, shade = 0.75, ticktype = "detailed",
      xlab = "X", ylab = "Y", zlab = "f(x,y)")

# Example 5.4 (Add elements to perspective plot). 
#store viewing transformation (transformation matrix) in M
persp(x, y, z, theta = 45, phi = 30,
      expand = .4, box = FALSE) -> M

# add a point
mypoint <- trans3d(0, 0, 0.10,  pmat = M)
?trans3d
points(mypoint, pch = 3 , col= "green")

#add some points along the circle
a <- seq(-pi, pi, pi/16)
newpts <- cbind(cos(a), sin(a)) * 2
newpts <- cbind(newpts, 0, 1) #z=0, t=1; (x, y, z, 1)

N <- newpts %*% M # Multiply the points by the matrix M
points(N[,1]/N[,4], N[,2]/N[,4], col=2) # Calculate 2D screen coordinates

#add lines
x2 <- seq(-3, 3, .1)
y2 <- -x2^2 / 3
z2 <- dnorm(x2) * dnorm(y2)
N <- cbind(x2, y2, z2, 1) %*% M
lines(N[,1]/N[,4], N[,2]/N[,4], col=4)
#or
lines(trans3d(x2, y2, z2, pmat=M))

#add text
x3 <- c(0, 3.1)
y3 <- c(0, -3.1)
z3 <- dnorm(x3) * dnorm(y3) * 1.1
N <- cbind(x3, y3, z3, 1) %*% M
text(N[1,1]/N[1,4], N[1,2]/N[1,4], "f(x,y)")
text(N[2,1]/N[2,4], N[2,2]/N[2,4], bquote(y==-x^2/3))


# Example 5.5 (Surface plot using wireframe (lattice)).
library(lattice)
x <- y <- seq(-3, 3, length=50)

xy <- expand.grid(x, y)
z <- (1/(2*pi)) * exp(-.5 * (xy[,1]^2 + xy[,2]^2))
wireframe(z ~ xy[,1] * xy[,2])
# The wireframe plot looks very similar to the perspective plot of the bvn density


### [MBF] Example: Create Some Data for a Regression
x1 <- rnorm(100)
x2 <- -4 + rpois(100, lambda = 4)
y <- 0.1 * x1 + 0.2 * x2 + rnorm(100)
dat <- data.frame(x1, x2, y)
rm(x1, x2, y)
m1 <- lm(y~x1+x2, data=dat)
summary(m1)

# Create the predictor sequences
x1r <- range(dat$x1)
x1seq <- seq(x1r[1], x1r[2], length=30)
x2r <- range(dat$x2)
x2seq <- seq(x2r[1], x2r[2], length=30)

# Create the z matrix
z <- outer(x1seq, x2seq,
           function(a,b) predict(m1, newdata = data.frame(x1=a, x2=b)))
# It takes every combination of the sequence 'a' and 'b'.
# It asks the model m1: "If x_1 is a and x_2 is b, what is the predicted y?"
# Result: z represents the perfect Regression Plane (the flat sheet).

# Persp with no special settings
persp(x = x1seq, y = x2seq, z = z)

# theta moves the viewing angle left and right
# phi moves it up and down.

persp(x = x1seq, y = x2seq, z = z, zlim = c(-3, 3), theta = 40)
persp(x = x1seq, y = x2seq, z = z, zlim = c(-3, 3), theta = 40, phi = -20)
persp(x = x1seq, y = x2seq, z = z, zlim = c(-3, 3), theta = 40, phi = 30)

# Add points on a perspective plot:
# We want to show where the actual data points are relative to the regression plane.
# 1. Draw the plane AND save the transformation matrix 'res'
res <- persp(x = x1seq, y = x2seq, z = z, zlim = c(-3, 3), theta = 40, phi = -15)

# 2. Transform 3D data coordinates to 2D screen coordinates
mypoints <- trans3d(dat$x1, dat$x2, dat$y, pmat = res)

# 3. Draw the points
points(mypoints, pch=1, col="red")

# {persp} generates "res" as a plot by-product
# 'res' is the perspective transformation matrix (used by trans3d)
# 'mypoints' is a 2-dim value in the "surface of the computer screen" displaying the 3d plot.

# Now draw dotted lines from Predicted to Observed Values
# This took 8-10 tries
# Calculate predicted (vpred) and observed values (vobs)
# Use segments to draw
res <- persp(x = x1seq, y = x2seq, z = z, zlim=c(-3, 3), theta = 40, phi = -15)
mypoints <- trans3d(dat$x1, dat$x2, dat$y, pmat = res)
points(mypoints, pch=1, col="red")

# Calculate where the point SHOULD be on the plane
vpred <- trans3d(dat$x1, dat$x2, fitted(m1), pmat = res)

# Calculate where the point ACTUALLY is
vobs <- trans3d(dat$x1, dat$x2, dat$y, pmat = res)

# Draw lines between (x_pred, y_pred) and (x_obs, y_obs)
segments(vpred$x, vpred$y, vobs$x, vobs$y, col = "red", lty = 2)


# --- extra examples --- #

# Example 1: Simple Right Circular Cone
cone <- function(x, y) {
  sqrt(x^2 + y^2)
}
#prepare variables
x <- y <- seq(-1, 1, length = 30)
z <- outer(x, y, cone) # apply the function cone at every combination of x and y
#plot the 3D surface
persp(x, y, z)

# Example 2: Adding Titles and Labeling Axes to Plot
cone <- function(x, y) {
  sqrt(x^2 + y^2)
}
x <- y <- seq(-1, 1, length = 30)
z <- outer(x, y, cone)
persp(x, y, z,
      main = "Perspective plot of a cone",
      zlab = "height",
      theta = 30, phi = 15,
      col = "orange", shade = 0.4)

# Example 3: Visualizing a simple DEM (Digital elevation model)
z <- 2 * volcano      # Exaggerate the relief
x <- 10 * (1:nrow(z)) # 10 meter spacing (S to N)
y <- 10 * (1:ncol(z)) # 10 meter spacing (E to W)

par(bg = "gray")
persp(x, y, z, theta = 135, phi = 30,
      col = "brown", scale = FALSE,
      ltheta = -120, shade = .75,
      border = NA, box = FALSE)

# Example 4: Visualizing a Surface Using persp()
# 3D surface plot based on a mathematical function sin(sqrt(x^2 + y^2)).
x <- seq(-5, 5, length.out=50)
y <- seq(-5, 5, length.out=50)
z <- outer(x, y, function(x, y) sin(sqrt(x^2 + y^2)) / sqrt(x^2 + y^2))
persp(x, y, z, theta = 30, phi = 30, expand = .5, col = "lightblue")


################################
# Three-dimensional scatterplot
################################

# The cloud (lattice) function produces 3D scatterplots. 
# A possible application of this type of plot is to explore whether there are groups or
# clusters in the data. 
# To apply the cloud function, provide a formula z ~ x*y, where z = f(x, y) is the surface 
# to be plotted. 

# The first part of the following example is a simple application of cloud with groups 
# identified by color.
# The second part of the example illustrates several options.

# Example 5.6 (3D scatterplot).
attach(iris)
?cloud
#basic 3 color plot with arrows along axes
print(cloud(Petal.Length ~ Sepal.Length * Sepal.Width,
            data = iris, groups = Species))

# The iris data has four variables, so there are four subsets of three variables to graph. 
# To see all four plots on the screen, use the more and split options.
# The split arguments determine the location of the plot within the panel display.
print(cloud(Sepal.Length ~ Petal.Length * Petal.Width,
            data = iris, groups = Species, main = "1", pch=1:3,
            scales = list(draw = FALSE), zlab = "SL",
            screen = list(z = 30, x = -75, y = 0)),
      split = c(1, 1, 2, 2), more = TRUE) # upper-left plot (first 2 parameters in split)

print(cloud(Sepal.Width ~ Petal.Length * Petal.Width,
            data = iris, groups = Species, main = "2", pch=1:3,
            scales = list(draw = FALSE), zlab = "SW",
            screen = list(z = 30, x = -75, y = 0)),
      split = c(2, 1, 2, 2), more = TRUE) # upper-right plot

print(cloud(Petal.Length ~ Sepal.Length * Sepal.Width,
            data = iris, groups = Species, main = "3", pch=1:3,
            scales = list(draw = FALSE), zlab = "PL",
            screen = list(z = 30, x = -55, y = 0)),
      split = c(1, 2, 2, 2), more = TRUE) # lower-left plot

print(cloud(Petal.Width ~ Sepal.Length * Sepal.Width,
            data = iris, groups = Species, main = "4", pch=1:3,
            scales = list(draw = FALSE), zlab = "PW",
            screen = list(z = 30, x = -55, y = 0)),
      split = c(2, 2, 2, 2)) # lower-right plot

detach(iris)

# Syntax for cloud: 
# The screen option sets the orientation of the axes.
# Setting draw = FALSE suppresses arrows and tick marks on the axes.
      
# Syntax for print(cloud): 
# To split the screen into n rows and m columns, and put the plot into position (r, c), 
# set split equal to the vector (r, c, n, m).
# more = TRUE: keep the page open
# more = FALSE: finish and display the page


### [MBF] scatter3d

# OpenGL is an "open standards" 3-D software library (most platforms, newer video cards)
# "rgl" is an R package that uses OpenGL routines
# scatter3d is John Fox's R function (in "car") that uses rgl functions in a very convenient way

install.packages("car")
library(car)
install.packages("rlang")
library(rlang)
install.packages("rgl")
library(rgl)

x1 <- rnorm(100)
x2 <- -4 + rpois(100, lambda=4)
y <- 0.1 * x1 + 0.2 * x2 + rnorm(100)
dat <-  data.frame(x1, x2, y) 

?scatter3d
require(car)
scatter3d(y ~ x1 + x2, data=dat)

rgl.snapshot(filename="scat1.png", fmt="png")

# Note: a "formula interface"
# scatter3d handles the creation of "plotting sequences" and the
# perspective/trans3d work is hidden
# left-button mouse click rotates
# middle-button mouse click "zooms"the image

# Just the Scatter, No Plane
scatter3d(y ~ x1 + x2, data=dat, surface=FALSE)
rgl.snapshot(filename="scat2.png", fmt="png")

# Ask For an Ordinary and a Smoothed Regression Surface
scatter3d(y ~ x1 + x2, data=dat, fit=c("linear", "additive"))
rgl.snapshot(filename="scat3.png", fmt="png")


### [MBF] scatterplot3d

# scatterplot3d Works Quite a Bit Like Plot

install.packages("scatterplot3d")
library(scatterplot3d)

x <- rnorm(80)
y <- rpois(80, lambda=7)
z <- 3 + 1.1 * x + 0.4 * y + 15 * rnorm(80)
s3d <- scatterplot3d(x, y, z)


# Note: Not necessary to construct a z matrix (scatterplot3d handles that)
# Many options same name as plot: xlab, ylab, type, etc.
# angle: viewpoint specifier quite unlike other 3d packages

# more arguments
s3d <- scatterplot3d(x, y, z, type = "p", color = "blue",
                     angle = 45, pch = 18, main = "", xlab = "normal x", 
                     ylab = "poisson y", zlab = "linear z")

# scatterplot3d: Also Accepts a "Data Frame" for x

s3d <- scatterplot3d(dat, type = "p", color = "blue",
                     angle = 55, pch = 16, main = "", xlab = "x1", 
                     ylab = "y1", zlab = "y")

# Add a plane from a fitted model!
s3d <- scatterplot3d(dat, type = "p", color = "blue",
                     angle = 55, pch = 16, main = "scatterplot3d")
m1<- lm(y ~ x1 + x2, data=dat)

s3d$plane3d(m1)

# Note s3d is the 3d plot object, it is told to draw plane corresponding to model m1
# That "internalizes" the "translate to 3d coordinates" works that persp
# required us to do explicitly supplies function "xyz.convert" when explicit translation 
# from 3d to 2d is required (in placing text or lines)

# Add Residual Lines: Quite a Bit Like Using persp
s3d <- scatterplot3d(dat, type = "p", color = "blue",
                     angle = 55, pch = 16, main = "scatterplot3d")
s3d$plane3d(m1, lty= "dotted", lwd = 0.7)
obser2d <- s3d$xyz.convert(dat$x1, dat$x2, dat$y)
pred2d <- s3d$xyz.convert(dat$x1, dat$x2, fitted(m1))
segments(obser2d$x, obser2d$y, pred2d$x, pred2d$y, lty=4)



## 5.5 Contour Plots ##
# A contour plot represents a 3D surface (x, y, f(x,y)) in the plane by projecting the level 
# curves f(x,y) = c for selected constants c. 

# Example 5.7 (Contour plot).
?volcano
str(volcano)
head(volcano)
summary(volcano)

#contour plot with labels
?contour
contour(volcano, asp = 1, labcex = 1)

#another version from lattice package
library(lattice)
contourplot(volcano)

# A contour plot with a 3D effect could be displayed in 2D by overlaying the contour lines
# on a color map corresponding to the height. The image function in the graphics package
# provides the color background for the plot.
library(rgl)
example(rgl)

# Example 5.8 (Filled contour plots).
image(volcano, col = terrain.colors(100), axes=FALSE)
contour(volcano, levels = seq(100, 200, by=10), add = TRUE)

filled.contour(volcano, color=terrain.colors, asp = 1)
levelplot(volcano, scales=list(draw=FALSE),
          xlab="", ylab="")


# Example 5.9 (2D histogram). In this example, simulated bivariate normal data is displayed
# in a flat histogram with hexagonal bins.
install.packages("hexbin")
library(hexbin)
x <- matrix(rnorm(4000), 2000, 2)
plot(hexbin(x[,1], x[,2]))

library(ggplot2)
x <- data.frame(x)
ggplot(x, aes(x[,1], x[,2])) + geom_hex()

# Note that the darker colors correspond to the regions where the density is highest,
# and colors are increasingly lighter along radial lines extending from the mode near the origin. 
# The plot exhibits approximately circular symmetry, consistent with the standard bivariate 
# normal density.

install.packages("gplots")
library(gplots)
?hist2d
hist2d(x, nbins = 30, col = c("white", rev(terrain.colors(30))))


#######################################
# Other 2D Representations of Data
#######################################

### Example 5.10 (Andrews curves)
library(DAAG)
attach(leafshape17)

f <- function(a, v) {
  #Andrews curve f(a) for a data vector v in R^3
  v[1]/sqrt(2) + v[2]*sin(a) + v[3]*cos(a)
}

#scale data to range [-1, 1]
x <- cbind(bladelen, petiole, bladewid)
n <- nrow(x)
mins <- apply(x, 2, min) #column minimums
maxs <- apply(x, 2, max) #column maximums
r <- maxs - mins         #column ranges
y <- sweep(x, 2, mins)   #subtract column mins
y <- sweep(y, 2, r, "/") #divide by range
x <- 2 * y - 1           #now has range [-1, 1]

#set up plot window, but plot nothing yet
plot(0, 0, xlim=c(-pi, pi), ylim=c(-3,3),
     xlab="t", ylab="Andrews Curves",
     main="", type="n") #type="n" means set up the axes but not plot

#now add the Andrews curves for each observation
#line type corresponds to leaf architecture
#0=orthotropic, 1=plagiotropic
a <- seq(-pi, pi, len=101)
dim(a) <- length(a) #Trick to make 'a' a matrix so apply() works
for (i in 1:n) {
  g <- arch[i] + 1 # Determine line style (g) based on the group 'arch' (0 or 1)
  y <- apply(a, MARGIN=1, FUN=f, v = x[i,]) # Calculate the curve height (y) for all 101 points in 'a'
  lines(a, y, lty=g)
}
legend(3, c("Orthotropic", "Plagiotropic"), lty = 1:2)
detach(leafshape17)


### Example 5.11 (Parallel coordinates).
library(MASS)
library(lattice)

#trellis.device(color = FALSE) #black and white display
x <- crabs[seq(5, 200, 5), ] #get every fifth obs.
parallelplot(~x[4:8] | sp*sex, x)
# | sp*sex (The Conditioning/Faceting): sp*sex creates a separate panel for every 
# combination of Species (Blue/Orange) and Sex (Male/Female)

x <- crabs[seq(5, 200, 5), ] #get every fifth obs.
a <- x$CW * x$CL #area of carapace
x[4:8] <- x[4:8] / sqrt(a) #adjust for size
parallelplot(~x[4:8] | sp*sex, x)


### Example 5.12 (Segment plot). 
x <- MASS::crabs[seq(5, 200, 5), ] #get every fifth obs.
x <- subset(x, sex == "M")         #keep just the males
a <- x$CW * x$CL                   #carapace area
x[4:8] <- x[4:8]/sqrt(a)           #adjust for size

#use default color palette
#palette(gray(seq(.4, .95, len = 5))) #use gray scale
palette(rainbow(6)) #or use color
?stars
stars(x = x[4:8], draw.segments = TRUE,
      labels = levels(x$sp), nrow = 4,
      ylim = c(-2, 10), key.loc = c(3, -1))

#after viewing, restore the default colors
palette("default")


