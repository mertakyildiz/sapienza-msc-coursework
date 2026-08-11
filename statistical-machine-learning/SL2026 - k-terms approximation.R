
#' ---
#' title: "Statistical Machine Learning"
#' date: "k-terms approximations"
#' author: "(Spring semester)"
#' 
#' ---

# *********************************************************************** #
#                      ** Statistical Machine Learning **                 #
#                        ** k-terms approximations **                     #
#                           ** (Spring semester) **                       # 
# *********************************************************************** #


# Package -----------------------------------------------------------------

# (Install if needed) and load the some color palettes
# url: https://goo.gl/r2xN0F
# install.packages("viridis")
suppressMessages(require(viridis, quietly = T))
# library(help = viridis)
# ?viridis

# url: http://colorbrewer2.org/
# install.packages("RColorBrewer")
suppressMessages(require(RColorBrewer, quietly = T))
# library(help = RColorBrewer)
# ?brewer.pal

# Choose/define a target function -----------------------------------------

# Doppler function scaled in [0,1]
doppler.fun <-  function(x){
  out = sqrt(x*(1 - x))*sin( (2.1*pi)/(x + 0.05) )
  return(out)
}

# Is it correct? 
# Plot it at different resolutions...

mycol = brewer.pal(3, "Purples")

curve(doppler.fun(x), from = 0, to = 1, asp = 1,
      main = "Doppler function", ylab = "m(x)", xlab = "",
      n = 1001, col = mycol[3], lwd = 4)

suppressWarnings(
  curve(doppler.fun(x), add = TRUE,
        n = 101, col = mycol[2], lwd = 4)
  )

suppressWarnings(
  curve(doppler.fun(x), add = TRUE,
        n = 10, col = mycol[1], lwd = 4)
  )

legend("bottomright", c("n = 1001", "n = 101", "n = 10"),
       col = rev(mycol), lwd = 4, lty = 1, cex = .8, bty = "n")

# Define the basis functions ----------------------------------------------

# Cosine-basis
cos.basis = function(x, j = 4){
  1*(j == 0) + sqrt(2)*cos(pi*j*x)*(j > 0)
}

# Plot the first 3 basis functions
mycol = brewer.pal(3, "Purples")

curve(cos.basis(x,0), n = 501,, ylim = c(-2,2), 
      main = "Cosine-basis in [0,1]", 
      xlab = "", ylab = expression(phi[j](x)),
      col = mycol[1], lwd = 4)
curve(cos.basis(x,1), n = 501, add = T,
      col = mycol[2], lwd = 4)
curve(cos.basis(x,2), n = 501, add = T,
      col = mycol[3], lwd = 4)
legend("bottomleft", c("j = 0", "j = 1", "j = 2"),
       col = mycol, lwd = 4, cex = .8, bty = "n")

# Automate plotting with a loop...
j.max = 5
mycol = viridis(j.max + 1, alpha = .5)
# Open the graphical device
curve(cos.basis(x,0), n = 501,  ylim = c(-2,2), 
      main = "Cosine-basis in [0,1]", 
      xlab = "", ylab = expression(phi[j](x)),
      col = mycol[1], lwd = 3)
# Add the other basis functions
for (idx in 1:j.max){
  curve(cos.basis(x, j = idx), n = 501, add = T,
        col = mycol[idx + 1], lwd = 3)
}
legend("bottom", paste("j =", 0:j.max),
       col = mycol, lwd = 4, cex = .8, bty = "n",
       horiz = T)

# Check the orthonormality ------------------------------------------------

# Quadrature methods for numerical integration (many different flavors)
# url: https://en.wikipedia.org/wiki/Numerical_integration
?integrate

# Check that the basis functions have 2-norm (in [0,1]) equal to 1
# using anonymous functions
n0 = integrate(function(x, j) cos.basis(x,j)^2, lower = 0, upper = 1, j = 0)
n0
names(n0)
n0$value

n1 = integrate(function(x, j) cos.basis(x,j)^2, lower = 0, upper = 1, j = 1)
n1

# Loop over j and save in a vector
j.max = 100
n.vec = rep(NA, j.max + 1)  # initialize output vector
for (idx in 0:j.max){
  out = integrate(function(x, j) cos.basis(x,j)^2, lower = 0, upper = 1, j = idx)
  n.vec[idx+1] = out$value
}
# Take a look
n.vec

# Check that the basis functions are orthogonal (in [0,1])
integrate(function(x, j1, j2) cos.basis(x, j1)*cos.basis(x, j2), lower = 0, upper = 1, 
          j1 = 0, j2 = 1)

integrate(function(x, j1, j2) cos.basis(x, j1)*cos.basis(x, j2), lower = 0, upper = 1, 
          j1 = 0, j2 = 2)

integrate(function(x, j1, j2) cos.basis(x, j1)*cos.basis(x, j2), lower = 0, upper = 1, 
          j1 = 1, j2 = 2)

# Loop over j1 and j2 and save in a upper triangular matrix
# Use tryCatch to overcome numerical error that will break the loop
# In this case, for large values of j1 and j2, we will have numerical problems 
# (highly oscillating integrands) resulting in NA
?tryCatch

j.max = 100
o.mat = matrix(NA, j.max + 1, j.max + 1)
verbose = FALSE

for (idx1 in 0:(j.max-1)){
  for(idx2 in (idx1+1):j.max){
    if (verbose){
      cat('--- (j1 = ', idx1, ', j2 = ', idx2, ') ---\n', sep = "")
    }
    foo = tryCatch(
      integrate(function(x, j1, j2) cos.basis(x, j1)*cos.basis(x, j2), 
                lower = 0, upper = 1, j1 = idx1, j2 = idx2)$value,
      error = function(e) NA
    )
    o.mat[idx1+1,idx2] = foo
  }
}

# Take a look
c( mean = mean(o.mat, na.rm = TRUE), SD = sd(o.mat, na.rm = TRUE) )
round( o.mat, 6 )[1:10,1:10]
image( o.mat, col = viridis(10), asp = 1,
       axes = FALSE,
       main = "Doppler function :: Inner product matrix",
       xlab = "Cosine-basis"
       )         # ...shown specularly reflected...

#...the "problematic" NA are the light spots in the otherwise dark region...

# Expand the Doppler ------------------------------------------------------

# Evaluate the Fourier coefficients of the Doppler under our Cosine-basis
j.max   <- 200
f.coeff <- rep(NA, j.max+1)
for (idx in 0:j.max){
  foo = tryCatch(
    integrate(function(x, j) doppler.fun(x) * cos.basis(x,j),
              lower = 0, upper = 1, j = idx)$value,
    error = function(e) NA
  )
  f.coeff[idx + 1] = foo
}

# Visualize the Fourier coefficients
head(f.coeff)
plot(f.coeff, type = "h", 
     main = "Doppler function :: Fourier coefficients",
     sub = "Cosine-basis",
     ylab = expression(beta[j]))

# Time to rebuild/approximate our Doppler with an n-term (linear)
# approximation.

# Let's make a function for this purpose...
proj.cos <- function(x, f.coeff, j.max = 10){
  out = rep(0, length(x))
  for(idx in 0:j.max){
    if ( !is.na(f.coeff[idx + 1]) ){
      out = out + f.coeff[idx + 1] * cos.basis(x, j = idx)
    }
  }
  return(out)
}

# Visualize some n-terms approximations
j.seq = c(5, 10, 25, 50, 100, 150)
mycol = viridis(length(j.seq), alpha = .7)

# Divide the graphical device
par(mfrow = c(2,3))
for (idx in 1:length(j.seq)){
  # Original function
  curve(doppler.fun(x), from = 0, to = 1, 
        main = paste(j.seq[idx], "-term approximation", sep = ""),
        sub  = "Doppler function VS Cosine basis",
        xlab = "", ylab = expression(m[J](x)),
        n = 1001, col = gray(.8), lwd = 3)
  # Add approximation
  curve(proj.cos(x, f.coeff = f.coeff, j.seq[idx]),
        n = 1001, col = mycol[idx], lwd = 4,
        add = TRUE)
}
