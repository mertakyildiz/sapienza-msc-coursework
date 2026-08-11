
#' ---
#' title: "Statistical Machine Learning"
#' author: "Gaussian Processes Simulation"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                   ** Statistical Machine Learning **                    #
#                   ** Gaussian Processes Simulation **                   #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #


# Functions ---------------------------------------------------------------

library(MASS)

gaussprocess <- function(from = 0, to = 1, K = function(s, t) {min(s, t)},
                         start = NULL, m = 1000) {
  # Simulates a Gaussian process with a given kernel
  #
  # args:
  #   from: numeric for the starting location of the sequence
  #   to: numeric for the ending location of the sequence
  #   K: a function that corresponds to the kernel (covariance function) of
  #      the process; must give numeric outputs, and if this won't produce a
  #      positive semi-definite matrix, it could fail; default is a Wiener
  #      process
  #   start: numeric for the starting position of the process; if NULL, could
  #      be randomly generated with the rest
  #   m: positive integer for the number of points in the process to simulate
  #
  # return:
  #   A data.frame with variables "t" for the time index and "xt" for the value
  #   of the process
  
  t <- seq(from = from, to = to, length.out = m)
  Sigma <- sapply(t, function(s1) {
    sapply(t, function(s2) {
      K(s1, s2)
    })
  })
  
  path <- mvrnorm(mu = rep(0, times = m), Sigma = Sigma)
  if (!is.null(start)) {
    path <- path - path[1] + start  # Must always start at "start"
  }
  
  return(data.frame("t" = t, "xt" = path))
}


# Brownian motion ---------------------------------------------------------

sim1 <- gaussprocess()
plot(sim1, type = "l",
     main = "Brownian motion (Wiener process)",
     ylab = "x(t)")

# Gaussian kernel ---------------------------------------------------------

sim2 <- gaussprocess(K = function(s,t) exp(-16*(s-t)^2))
plot(sim2, type = "l",
     main = "Gaussian Kernel | Smooth",
     ylab = "x(t)")

sim3 <- gaussprocess(K = function(s,t) exp(-1600*(s-t)^2))
plot(sim3, type = "l",
     main = "Gaussian Kernel | Less Smooth",
     ylab = "x(t)")

sim4 <- gaussprocess(K = function(s,t) exp(-1.6*(s-t)^2))
plot(sim4, type = "l",
     main = "Gaussian Kernel | Very Smooth",
     ylab = "x(t)")

# Others ------------------------------------------------------------------

sim5 <- gaussprocess(K = function(s,t) 1/(1 + abs(s-t)))
plot(sim5, type = "l",
     main = "Another Stationary Kernel",
     ylab = "x(t)")


# Fractional Brownian Motion
# alpha = .5 >> Ordinary Brownian Motion
sim6 <- gaussprocess(K = function(s,t, alpha = .1) .5*(s^(2*alpha) + t^(2*alpha) - 
                                                         abs(s - t)^(2*alpha) ) 
                     )
plot(sim6, type = "l",
     main = "Fractional Brownian Motion | Less dependent",
     ylab = "x(t)")


sim7 <- gaussprocess(K = function(s,t, alpha = .9) .5*(s^(2*alpha) + t^(2*alpha) - 
                                                         abs(s - t)^(2*alpha) ) 
                     )
plot(sim7, type = "l",
     main = "Fractional Brownian Motion | More dependent",
     ylab = "x(t)")


