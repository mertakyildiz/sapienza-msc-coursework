
#' ---
#' title: "Statistical Machine Learning"
#' author: "Random Kitchen Sinks"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                    ** Statistical Machine Learning **                   #
#                         ** Random Kitchen Sinks **                      #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #


# Bull-eye data (by hand) -------------------------------------------------

# For reproducibility
set.seed(123)

n <- 200
angles <- runif(n, min=0, max=2*pi)
radii  <- runif(n, min=rep(c(0,3), length.out=n),
               max=rep(c(1,4), length.out=n))
x1 <- radii*cos(angles)
x2 <- radii*sin(angles)
y  <- factor(ifelse(radii > 1, 0, 1))
df <- data.frame(x1=x1, x2=x2, y=y)

par(pty="s")
colo1 <- RColorBrewer::brewer.pal(3, "PuOr")[c(1,3)]
plot(x2 ~ x1, data=df, pch = 21, bg = colo1[y],
     asp = 1, axes = FALSE, xlab = "", ylab = "")

# Random Feature ----------------------------------------------------------

# install.packages("expandFunctions")
# url: https://cran.r-project.org/web/packages/expandFunctions/index.html
library(help = expandFunctions)
suppressMessages(require(expandFunctions, quietly = T))
?raptMake
?rapt

# For reproducibility
set.seed(1235)

# Builder
my.rFfs <- raptMake(p = 2, q = 30, 
                    WdistOpt = list(sd = 1),
                    bDistOpt = list(min = -pi, max = pi)
                    )
names(my.rFfs)
# Here are the first few W_j...
head( t(my.rFfs$W) )

# ...and the corresponding b_j
head(my.rFfs$b)

# Build
rm.feat <- rapt( as.matrix( df[,c("x1","x2")] ), my.rFfs)

# Take a look
head(rm.feat)
class(rm.feat)
dim( rm.feat )

# Apply
df.augmented <- data.frame(y = df$y, cos( rm.feat ) )

# More viz ----------------------------------------------------------------

# Create a 100*100 2D grid
plotting.grid <- with(df, expand.grid(x1 = seq(from = min(x1), to = max(x1), length.out = 100), 
                                      x2 = seq(from = min(x2), to = max(x2), length.out = 100))
                      )

# Apply the transformation to that grid	
featurized.grid <- cos(rapt(as.matrix(plotting.grid), my.rFfs))

# Clean grids for plotting
x1_grid <- sort( unique(plotting.grid$x1) )
x2_grid <- sort( unique(plotting.grid$x2) )

# Have a look
par(mfrow=c(2,2))
par(pty="s")
for (i in 1:4) {
  # Extract heights
  z_grid <- matrix( featurized.grid[,i], ncol = 100 )
  # Image plot
  image(x = x1_grid, y = x2_grid, z = z_grid, 
        col = viridis::inferno(100, alpha = .7),
        asp = 1, axes = FALSE,
        xlab = "", ylab = "",
        main = paste("Random Fourier feature no.", i))
  contour(x = x1_grid, y = x2_grid, z = z_grid,
          nlevels = 6, col = "yellow", add = T)
}		  

# 3D plot
suppressMessages(require(plotly, quietly = T))

# Let's take a look at the 3rd Random Fourier feature
z_grid <- matrix( featurized.grid[,3], ncol = 100 )

p0 <- plot_ly(x = ~x1_grid, y = ~x2_grid, z = ~z_grid, 
              opacity = .98,
              type = "surface") %>% add_surface(
                contours = list(
                  z = list(
                    show           = TRUE,
                    usecolormap    = TRUE,
                    highlightcolor = "#ff0000",
                    project = list(z = TRUE)
                  )
                )
              )
p0 %>% hide_colorbar() %>% layout(
  scene = list(xaxis = list(title = "x1"),
               yaxis = list(title = "x2"),
               zaxis = list(title = "3rd Random Fourier") ) )
# Remark:
# The features have random orientations, wavelengths, and phase off-sets
# Any model we build is going to be a linear combination of these random cosine waves

# Logistic ----------------------------------------------------------------

glm.rks <- glm(y ~ ., data = df.augmented, family="binomial")   #...uhmmm...looks like a familiar error! ^.^')
table(predict(glm.rks, type="response") >= 0.5, df.augmented$y) #...in fact...

# Extract (logistic = linear on the log-odds scale!)
logodds <- coefficients(glm.rks)[1] + featurized.grid %*% coefficients(glm.rks)[-1]

# Prepare grids for plotting
x1_grid <- seq( from = min(x1), to = max(x1), length.out = 100)
x2_grid <- seq( from = min(x2), to = max(x2), length.out = 100)
z_grid  <- matrix( logodds, ncol = 100)

# Have a look at the (nonlinear in the original space!) decion boundaries
par(mfrow=c(1,1))
image(x = x1_grid, y = x2_grid, z = z_grid, 
      col = viridis::inferno(100, alpha = .7),
      asp = 1, axes = FALSE,
      xlab = expression(x[1]),
      ylab = expression(x[2]))
points(x2 ~ x1, data=df, pch = 21, bg = colo1[y])
contour(x = x1_grid, y = x2_grid, z = z_grid, col = "yellow", 
        nlevels = 10, add = T)

# 3D plot
suppressMessages(require(plotly, quietly = T))

# data-scatter heights
df$z <- quantile(logodds, .05)*(!(as.numeric(df$y)-1))

p1 <- plot_ly(x = ~x1_grid, y = ~x2_grid, z = ~z_grid, 
              opacity = .98,
              type = "surface") %>% add_surface(
                contours = list(
                  z = list(
                    show=TRUE,
                    usecolormap=TRUE,
                    highlightcolor="#ff0000",
                    project=list(z=TRUE)
                  )
                )
              ) %>% add_trace(data = df, x = ~x1, y = ~x2, z = ~z, 
                              mode = "markers", type = "scatter3d",
                              marker = list(size = 5, color = y, opacity = 0.7, symbol = 104)
                              ) %>% hide_colorbar() 
p1 %>% layout(
  showlegend = F,
  scene = list(xaxis = list(title = "x1"),
               yaxis = list(title = "x2"),
               zaxis = list(title = "log-odds ratio") ) )

