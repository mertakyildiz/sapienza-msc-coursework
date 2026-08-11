#' ---
#' title: "Statistical (Methods in Machine) Learning"
#' author: "Neural Tangent Kernel | Toy Example"
#' date: "(Spring semester)"
#' ---

# *********************************************************************** #
#                         ** Statistical Learning **                      #
#                 ** Neural Tangent Kernel | Toy Example **               #
#                          ** (Spring semester) **                        # 
# *********************************************************************** #

# Packages ----------------------------------------------------------------

library(torch)
library(ggplot2)
library(dplyr)
source("utils_ntk.R")    # all custom functions required

# Create dirs to store GIFs
dir.create("gifs", showWarnings = FALSE)

# Random initializations --------------------------------------------------

set.seed(1)
torch_manual_seed(1)

x <- torch_linspace(-5, 5, 5000)$unsqueeze(2) # x-grid
m <- 100    # width
count <- 3  # how many to generate
depth <- 2

# FWD pass to look at intial random curve
curves <- lapply(seq_len(count), function(i) {
  f <- simple_net(width = m, bias = TRUE, alpha = 1,
                  zero_output = FALSE, hidden_layers = depth)
  data.frame(
    x = as.numeric(as_array(x$squeeze())),
    y = as.numeric(as_array(f(x)$detach()$squeeze())),
    run = paste0("init_", i)
  )
}) |> bind_rows()

# Plot
ggplot(curves, aes(x, y, group = run, colour = run)) +
  geom_line(show.legend = FALSE) +
  coord_cartesian(xlim = c(-4, 4)) +
  labs(x = "x", y = "f(x | \u03B8)", title = "Random network initializations")

# Training with GD | single init ------------------------------------------

xin <- torch_tensor(c(-3, 0.5), dtype = torch_float())$unsqueeze(2)
yin <- torch_tensor(c(2, -1), dtype = torch_float())$unsqueeze(2)

m <- 100     # width
alpha <- 1
depth <- 2
f <- simple_net(width = m, bias = TRUE, alpha = alpha,
                zero_output = FALSE, hidden_layers = depth)

# Initial tangent kernel
tk0 <- ntk(f, xin)$tk   
# Loss
losses <- gd(f, xin, yin, alpha = alpha, iters = 500, lr = 1e-3, progress_bar = FALSE)
# Final tangent kernel
tk1 <- ntk(f, xin)$tk   

cat("Initial tangent kernel:\n")
print(as_array(tk0))
cat("\nFinal tangent kernel:\n")
print(as_array(tk1))
cat("\nRelative NTK change:", 
    norm(as_array(tk1 - tk0), "F") / norm(as_array(tk0), "F"), "\n")

# Fitted function
fit_curve <- data.frame(
  x = as.numeric(as_array(x$squeeze())),
  y = as.numeric(as_array(f(x)$detach()$squeeze()))
)

train_pts <- data.frame(
  x = as.numeric(as_array(xin$squeeze())),
  y = as.numeric(as_array(yin$squeeze()))
)

ggplot(fit_curve, aes(x, y) ) +
  geom_line() +
  geom_point(data = train_pts, aes(x, y, col = I("red") ), 
             inherit.aes = FALSE, size = 3) +
  coord_cartesian(xlim = c(-4, 4)) +
  labs(x = "x", y = "f(x | \u03B8)", title = "Trained network")

# Loss-plot
loss_df <- data.frame(step = seq_along(losses), loss = losses)

ggplot(loss_df, aes(step, loss)) +
  geom_line() +
  scale_y_log10() +
  labs(x = "Step", y = "Loss", title = "Training loss")

# Training with GD | multiple inits ---------------------------------------

# Training across random initializations (get a GIF)
# To render faster while experimenting, 
# reduce `anim_count`, `anim_iters`, or the grid size.
anim_m <- 100
anim_bias <- TRUE
anim_count <- 100
anim_depth <- 2
anim_alpha <- 1
anim_iters <- 100
anim_steps_per_iter <- 5
anim_lr <- 1e-3

x_anim <- torch_linspace(-4, 4, 500)$unsqueeze(2)

training_anim_curves <- collect_training_gd_frames(
  x_grid = x_anim,
  xin = xin,
  yin = yin,
  width = anim_m,
  count = anim_count,
  hidden_layers = anim_depth,
  bias = anim_bias,
  alpha = anim_alpha,
  zero_output = FALSE,
  iters = anim_iters,
  steps_per_iter = anim_steps_per_iter,
  lr = anim_lr,
  progress_bar = TRUE
)

training_anim_points <- data.frame(
  x = as.numeric(as_array(xin$squeeze())),
  y = as.numeric(as_array(yin$squeeze()))
)

# GD-Training | animation-preview
# Static preview of the final animation 
last_training_frame <- max(training_anim_curves$frame)

ggplot(dplyr::filter(training_anim_curves, frame == last_training_frame),
       aes(x, y, group = net, col = net ) ) +
  geom_line(alpha = 0.35) +
  geom_point(data = training_anim_points,
             aes(x, y), inherit.aes = FALSE, size = 3) +
  coord_cartesian(xlim = c(-4, 4), ylim = c(-4, 4)) +
  theme(legend.position = "none") +
  labs(
    x = "x",
    y = "f(x | \u03B8)",
    title = sprintf("Width=%s after %s GD steps", 
                    anim_m, last_training_frame)
  )

# GIF renderer | it may take some time
# Run this chunk after installing gganimate and gifski:
# install.packages(c("gganimate", "gifski"))
library(gganimate)

p_train_anim <- ggplot(training_anim_curves,
                       aes(x, y, group = net, col = net)) +
  geom_line(alpha = 0.35) +
  geom_point(data = training_anim_points,
             aes(x, y), inherit.aes = FALSE, size = 3) +
  coord_cartesian(xlim = c(-4, 4), ylim = c(-4, 4)) +
  theme(legend.position = "none") +
  labs(
    x = "x",
    y = "f(x, w)",
    title = "Width={anim_m}; GD step {frame_time}"
  ) +
  transition_time(frame) +
  ease_aes("linear")

animate(
  p_train_anim,
  nframes = anim_iters + 1,
  fps = 10,
  start_pause = 5,
  renderer = gifski_renderer(
    sprintf("gifs/train_r_alpha%.1e_lr%.1e.gif", anim_alpha, anim_lr)
  )
)

# Weight Norm Change by Width ---------------------------------------------

iters  <- 500
lr     <- 1e-3
widths <- c(10, 100, 1000)

results <- lapply(widths, function(width) {
  f <- simple_net(width = width, bias = TRUE, alpha = 1,
                  zero_output = FALSE, hidden_layers = 2)
  w0 <- parameters_to_vector(f, grads = FALSE)$detach()
  losses <- numeric(0)
  budges <- numeric(0)
  
  for (i in seq_len(iters)) {
    losses <- c(losses, gd(f, xin, yin, alpha = 1, iters = 1, lr = lr,
                           progress_bar = FALSE))
    w <- parameters_to_vector(f, grads = FALSE)$detach()
    budges <- c(budges, as.numeric(torch_norm(w - w0)$item() / torch_norm(w0)$item()))
    if (tail(losses, 1) < 1e-10) break
  }
  
  data.frame(width = width, step = seq_along(losses),
             loss = losses, relative_weight_change = budges)
}) |> bind_rows()


# Plot of weight-change
ggplot(results, aes(step, relative_weight_change, colour = factor(width))) +
  geom_line() +
  labs(x = "Step", y = "|| \u03B8(t) - \u03B8(0)|| / ||\u03B8(0)||",
       colour = "Width", title = "Relative weight change")


# Plot of width-loss
ggplot(results, aes(step, loss, colour = factor(width))) +
  geom_line() +
  scale_y_log10() +
  labs(x = "Step", y = "Loss", colour = "Width", 
       title = "Training loss by width")

# Convergence ellipses ----------------------------------------------------

xin2   <- xin
yin2   <- as.numeric(as_array(yin$squeeze()))
center <- yin2

# ellipse_alphas <- 10^seq(-2, 3, length.out = 7)
ellipse_alphas <- 1 # no scaling (baseline)
length <- 80

ellipse_histories <- lapply(ellipse_alphas, function(a) {
  collect_scaled_tk_history(
    alpha = a,
    xin = xin2,
    yin = yin,
    width = 100,
    hidden_layers = 2,
    bias = TRUE,
    zero_output = TRUE,
    lr = 3e-4,
    steps = length,
    steps_per_snapshot = 10,
    progress_bar = FALSE
  )
})

ellipse_data <- build_ellipse_history_df(
  histories = ellipse_histories,
  center = center,
  scale = 30,
  length = length,
  ellipse_n = 200
)

# Ellipses final frame
last_frame <- max(ellipse_data$ellipses$frame)

ell_final <- dplyr::filter(ellipse_data$ellipses, frame == last_frame)
pts_path <- dplyr::filter(ellipse_data$points, frame <= last_frame)

xin2_num <- as.numeric(as_array(xin2$squeeze()))

p_ellipses <- ggplot() +
  geom_path(data = ell_final,
            aes(x, y, group = alpha, colour = alpha), linewidth = 1) +
  geom_path(data = pts_path,
            aes(y1, y2, group = alpha, colour = alpha), alpha = 0.45) +
  geom_point(data = pts_path,
             aes(y1, y2, colour = alpha), alpha = 0.55, size = 1.6) +
  geom_point(aes(x = center[1], y = center[2]), size = 3) +
  coord_cartesian(xlim = c(-1, 5), ylim = c(-4, 2)) +
  labs(
    x = sprintf("y1 = f(x1 = %s | \u03B8(t))", signif(xin2_num[1], 4)),
    y = sprintf("y2 = f(x2 = %s | \u03B8(t))", signif(xin2_num[2], 4)),
    colour = "alpha",
    title = "Ellipses from scaled two-point NTKs"
  )

# Take a look
p_ellipses

# Optional GIF animation 
# library(gganimate)

p_anim <- ggplot() +
  geom_path(data = ellipse_data$ellipses,
            aes(x, y, group = interaction(alpha, frame), colour = alpha),
            linewidth = 1) +
  geom_point(data = ellipse_data$points,
             aes(y1, y2, colour = alpha), alpha = 0.7, size = 1.8) +
  geom_point(aes(x = center[1], y = center[2]), size = 3) +
  coord_cartesian(xlim = c(-1, 5), ylim = c(-4, 2)) +
  labs(
    x = sprintf("y1 = f(x1 = %s, | \u03B8(t))", signif(xin2_num[1], 4)),
    y = sprintf("y2 = f(x2 = %s, | \u03B8(t))", signif(xin2_num[2], 4)),
    colour = "alpha",
    title = "Ellipses, frame {frame_time}"
  ) +
  transition_time(frame) +
  ease_aes("linear")

animate(p_anim, nframes = length, fps = 10,
        renderer = gifski_renderer("gifs/ellipses_r.gif"))
