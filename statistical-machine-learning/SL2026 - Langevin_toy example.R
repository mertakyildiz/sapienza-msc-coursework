
#' ---
#' title: "Statistical Machine Learning"
#' author: "Langevin Sampler | Toy Example"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                     ** Statistical Machine Learning **                  #
#                    ** Langevin Sampler | Toy Example **                 #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #

# Packages ----------------------------------------------------------------

# Load required packages
suppressMessages( library(mvtnorm, quietly = T) )
suppressMessages( library(ggplot2, quietly = T) )
suppressMessages( library(dplyr, quietly = T) )

# True density ------------------------------------------------------------

# True density for contour plotting
true_density <- function(x, y, m = 2, s2 = 1, pr = .5) {
  mu1 <- c(-m, -m)
  mu2 <- c(m, m)
  sigma <- s2*diag(2)
  p1 <- dmvnorm(cbind(x, y), mean = mu1, sigma = sigma)
  p2 <- dmvnorm(cbind(x, y), mean = mu2, sigma = sigma)
  return( pr * p1 + (1 - pr) * p2)
}

# Log target density
log_target_density <- function(x, m = 2, s2 = 1, pr = .5) {
  mu1 <- c(-m, -m)
  mu2 <- c(m, m)
  sigma <- s2*diag(2)
  
  log_p1 <- dmvnorm(x, mean = mu1, sigma = sigma, log = TRUE)
  log_p2 <- dmvnorm(x, mean = mu2, sigma = sigma, log = TRUE)
  
  mm <- max(log_p1, log_p2)
  return(mm + log(pr * exp(log_p1 - mm) + (1 - pr) * exp(log_p2 - mm)))
}

# Numerical gradient of log-density
grad_log_target <- function(x, eps = 1e-4, m = 2, s2 = 1, pr = .5) {
  grad <- numeric(length(x))
  for (i in 1:length(x)) {
    x_forward <- x
    x_backward <- x
    x_forward[i] <- x_forward[i] + eps
    x_backward[i] <- x_backward[i] - eps
    grad[i] <- (log_target_density(x_forward, m = m, s2 = s2, pr = pr) - 
                  log_target_density(x_backward, m = m, s2 = s2, pr = pr)) / (2 * eps)
  }
  return(grad)
}

# Sampler -----------------------------------------------------------------

# Langevin sampler
langevin_sampler <- function(n_samples, step_size, init, 
                             m = 2, s2 = 1, pr = .5) {
  samples <- matrix(0, nrow = n_samples, ncol = 2)
  x <- init
  for (i in 1:n_samples) {
    grad <- grad_log_target(x, m = m, s2 = s2, pr = pr)
    x <- x + (step_size^2 / 2) * grad + step_size * rnorm(2)
    samples[i, ] <- x
  }
  return(samples)
}

# Langevin trajectories
langevin_trajectories <- function(n_particles, n_steps, step_size, init,
                                  m = 2, s2 = 1, pr = .5) {
  paths <- array(0, dim = c(n_particles, n_steps, 2))
  for (i in 1:n_particles) {
    x <- init
    for (t in 1:n_steps) {
      grad <- grad_log_target(x, m = m, s2 = s2, pr = pr)
      x <- x + (step_size^2 / 2) * grad + step_size * rnorm(2)
      paths[i, t, ] <- x
    }
  }
  return(paths)
}

# Simulate ----------------------------------------------------------------

### For reproducibility
set.seed(123)

### Setup
my_s2 <- .5
my_pr <- .3
my_nsamp <- 5000
my_init <- c(0,0)
my_step <- .5

### Run the sampler
samples <- langevin_sampler(n_samples = my_nsamp, 
                            step_size = my_step, 
                            init = my_init,
                            s2 = my_s2, pr = my_pr)
df_samples <- data.frame(x = samples[,1], y = samples[,2])

### Plot

# Create a grid for contours and gradient vectors
x_seq <- seq(-4, 4, length.out = 20)
y_seq <- seq(-4, 4, length.out = 20)
grid <- expand.grid(x = x_seq, y = y_seq)

# Compute gradient vector field
gradients <- t(apply(grid, 1, grad_log_target, 
                     s2 = my_s2, pr = my_pr))
grid$u <- gradients[, 1]
grid$v <- gradients[, 2]

# Scale vectors for plotting
scale_factor <- 0.2
grid <- grid %>%
  mutate(xend = x + scale_factor * u,
         yend = y + scale_factor * v)

# Create a dense grid for contours
contour_grid <- expand.grid(x = seq(-5, 5, length.out = 100),
                            y = seq(-5, 5, length.out = 100))
contour_grid$density <- true_density(contour_grid$x, contour_grid$y,
                                     s2 = my_s2, pr = my_pr)

# Final plot with samples, contours, and gradient vector field
ggplot() +
  geom_point(data = df_samples, aes(x, y), alpha = 0.3, linewidth = 0.5) +
  geom_contour(data = contour_grid, aes(x, y, z = density), bins = 10, color = "black") +
  geom_segment(data = grid, aes(x = x, y = y, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.1, "cm")), color = "red", alpha = 0.4) +
  #theme_minimal() +
  theme_void() +
  coord_fixed() +
  ggtitle("Langevin Samples with Contours and Gradient Vector Field")

# Trajectory --------------------------------------------------------------

# Sample paths for <my_nparts> particles, each with <my_nsteps> Langevin' steps
# set.seed(123)
my_nparts <- 2
my_nsteps <- 75
#my_init <- c(0,0)
#my_init <- rnorm(2)

paths <- langevin_trajectories(n_particles = my_nparts, 
                               n_steps = my_nsteps, 
                               step_size = 1.2, 
                               init = my_init,
                               s2 = my_s2, pr = my_pr
                               )

# Convert array to long-format data frame
df_paths <- do.call(rbind, lapply(1:my_nparts, function(i) {
  data.frame(
    particle = i,
    step = 1:my_nsteps,
    x = paths[i, , 1],
    y = paths[i, , 2]
  )
}))

## Plot: Trajectories + Gradient Field + Contours
ggplot() +
  geom_path(data = df_paths, aes(x = x, y = y, 
                                 group = particle, 
                                 color = as.factor(particle)
                                 ),
            alpha = 0.6, linewidth = 0.7) +
  geom_contour(data = contour_grid, aes(x, y, z = density), bins = 10, color = "black") +
  geom_segment(data = grid, aes(x = x, y = y, 
                                xend = xend, yend = yend),
               arrow = arrow(length = unit(0.1, "cm")), color = gray(.75), alpha = 0.6) +
  #theme_minimal() +
  theme_void() +
  theme(legend.position = "none") +
  coord_fixed() + 
  ggtitle("Trajectories of Langevin Particles")

