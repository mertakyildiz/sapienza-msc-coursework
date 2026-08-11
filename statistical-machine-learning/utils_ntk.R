
# Requires the R package `torch`

library(torch)

`%||%` <- function(x, y) if (is.null(x)) y else x

SimpleNet <- nn_module(
  "SimpleNet",
  initialize = function(width,
                        bias = TRUE,
                        zero_output = TRUE,
                        alpha = 1,
                        hidden_layers = 1,
                        act = "relu") {
    self$width <- as.integer(width)
    self$bias <- bias
    self$zero_output <- zero_output
    self$alpha <- alpha
    self$hidden_layers <- as.integer(hidden_layers)
    self$act <- act

    if (!act %in% c("relu", "tanh")) {
      stop("act must be either 'relu' or 'tanh'")
    }
    if (self$hidden_layers < 1) {
      stop("hidden_layers must be >= 1")
    }

    self$layers <- nn_module_list()

    # Input layer: 1 -> width
    self$layers$append(nn_linear(1, self$width, bias = bias))

    # Hidden layers: width -> width
    if (self$hidden_layers > 1) {
      for (i in seq_len(self$hidden_layers - 1)) {
        self$layers$append(nn_linear(self$width, self$width, bias = bias))
      }
    }

    # Output layer: width -> 1
    self$out <- nn_linear(self$width, 1, bias = bias)

    # Store initial weights for zero_output = TRUE. These are non-trainable
    # tensor copies used to compute f(x, w) - f(x, w0).
    self$init_weights <- list()
    self$init_biases <- list()
    all_layers <- c(as.list(self$layers), list(self$out))
    for (i in seq_along(all_layers)) {
      layer <- all_layers[[i]]
      self$init_weights[[i]] <- layer$weight$detach()$clone()
      if (bias) {
        self$init_biases[[i]] <- layer$bias$detach()$clone()
      } else {
        self$init_biases[[i]] <- NULL
      }
    }
  },

  activation = function(x) {
    if (self$act == "relu") {
      nnf_relu(x)
    } else {
      torch_tanh(x)
    }
  },

  forward_base = function(x, use_initial = FALSE) {
    h <- x
    all_layers <- c(as.list(self$layers), list(self$out))

    for (i in seq_along(all_layers)) {
      if (use_initial) {
        h <- torch_matmul(h, self$init_weights[[i]]$t())
        if (!is.null(self$init_biases[[i]])) {
          h <- h + self$init_biases[[i]]
        }
      } else {
        h <- all_layers[[i]](h)
      }

      # Activation after every layer except the final output layer
      if (i < length(all_layers)) {
        h <- self$activation(h)
      }
    }
    h
  },

  forward = function(x) {
    out <- self$forward_base(x, use_initial = FALSE)
    if (self$zero_output) {
      out <- out - self$forward_base(x, use_initial = TRUE)
    }
    self$alpha * out
  }
)

simple_net <- function(width,
                       bias = TRUE,
                       zero_output = TRUE,
                       alpha = 1,
                       hidden_layers = 1,
                       act = "relu",
                       ...) {
  SimpleNet(width = width,
            bias = bias,
            zero_output = zero_output,
            alpha = alpha,
            hidden_layers = hidden_layers,
            act = act)
}

parameters_to_vector <- function(model, grads = FALSE) {
  vals <- list()
  for (p in model$parameters) {
    v <- if (grads) p$grad else p
    if (is.null(v)) {
      vals[[length(vals) + 1]] <- torch_zeros_like(p)$reshape(c(-1))
    } else {
      vals[[length(vals) + 1]] <- v$reshape(c(-1))
    }
  }
  torch_cat(vals)
}

ntk <- function(model, inp) {
  # Calculate the neural tangent kernel on inputs.
  # Returns list(features = gradient feature map, tk = tangent kernel).
  out <- model(inp)
  s <- out$size()
  n <- s[[1]]
  outdim <- s[[2]]
  if (outdim != 1) {
    stop("cannot handle output dim higher than 1 for now")
  }

  p <- parameters_to_vector(model, grads = FALSE)$numel()
  features <- torch_zeros(c(n, p), dtype = inp$dtype, device = inp$device)

  for (i in seq_len(n)) {
    model$zero_grad()
    autograd_backward(out[i, 1], retain_graph = TRUE)
    features[i, ] <- parameters_to_vector(model, grads = TRUE)
  }

  tk <- torch_matmul(features, features$t())
  list(features = features, tk = tk)
}

mse_loss <- function(pred, target) {
  torch_mean((pred - target)^2)
}

gd <- function(model, xdata, ydata,
               iters = 100,
               lr = 1e-3,
               alpha = 1,
               save_every = -1,
               run_dir = ".",
               progress_bar = TRUE,
               eps = 1e-10) {
  # Run SGD with square loss. Updates the supplied model in place.
  opt <- optim_sgd(model$parameters, lr = lr)
  losses <- numeric(0)

  if (save_every != -1 && !dir.exists(run_dir)) {
    dir.create(run_dir, recursive = TRUE)
  }

  litem <- -1
  for (i in seq_len(iters)) {
    step_idx <- i - 1

    if (save_every != -1 && step_idx %% save_every == 0) {
      fname <- file.path(run_dir, sprintf("%06d_model_%.4f.pt", step_idx, litem))
      torch_save(model, fname)
    }

    out <- model(xdata)
    loss <- (1 / (alpha^2)) * mse_loss(out, ydata)
    litem <- as.numeric(loss$item()) * (alpha^2)
    losses <- c(losses, litem)

    if (progress_bar && (i == 1 || i == iters || i %% max(1, floor(iters / 10)) == 0)) {
      message(sprintf("iter %d/%d loss=%.8g", i, iters, litem))
    }

    if (litem < eps) {
      return(losses)
    }

    opt$zero_grad()
    autograd_backward(loss)
    opt$step()
  }

  losses
}

linear_gd <- function(A, b, x0,
                      iters = 100,
                      lr = 1e-3,
                      alpha = 1,
                      save_every = -1,
                      run_dir = ".",
                      eps = 1e-10,
                      progress_bar = TRUE) {
  x <- torch_tensor(as_array(x0), dtype = x0$dtype, device = x0$device, requires_grad = TRUE)
  opt <- optim_sgd(list(x), lr = lr)
  losses <- numeric(0)
  litem <- -1

  if (save_every != -1 && !dir.exists(run_dir)) {
    dir.create(run_dir, recursive = TRUE)
  }

  for (i in seq_len(iters)) {
    step_idx <- i - 1
    if (save_every != -1 && step_idx %% save_every == 0) {
      fname <- file.path(run_dir, sprintf("%06d_weight_%.4f.pt", step_idx, litem))
      torch_save(x, fname)
    }

    out <- torch_matmul(A, x - x0)
    loss <- (1 / (alpha^2)) * mse_loss(out$squeeze(), b)
    litem <- as.numeric(loss$item()) * (alpha^2)
    losses <- c(losses, litem)

    if (progress_bar && (i == 1 || i == iters || i %% max(1, floor(iters / 10)) == 0)) {
      message(sprintf("iter %d/%d loss=%.8g", i, iters, litem))
    }

    if (litem < eps) {
      return(losses)
    }

    opt$zero_grad()
    autograd_backward(loss)
    opt$step()
  }

  losses
}

# Convert a 2x2 kernel matrix into ellipse parameters
# Radii are inverse eigenvalues and angle is computed from the 
# first eigenvector.
kernel_to_angle <- function(A) {
  if (inherits(A, "torch_tensor")) {
    A <- as_array(A$detach())
  }
  eig <- eigen(A, symmetric = TRUE)
  # R <eigen> returns eigenvalues in descending order
  ord <- order(eig$values)
  vals <- eig$values[ord]
  vecs <- eig$vectors[, ord, drop = FALSE]
  q1 <- vecs[1, ]
  angle <- atan2(q1[2], q1[1]) * 180 / pi
  list(width = 1 / vals[1], height = 1 / vals[2], angle = angle)
}

ellipse_points <- function(center, width, height, angle, n = 200) {
  theta <- seq(0, 2 * pi, length.out = n)
  a <- width / 2
  b <- height / 2
  phi <- angle * pi / 180
  x <- a * cos(theta)
  y <- b * sin(theta)
  data.frame(
    x = center[1] + x * cos(phi) - y * sin(phi),
    y = center[2] + x * sin(phi) + y * cos(phi)
  )
}

# Train one model and collect the two-point output trajectory and scaled NTK
# trajectory used by the Ellipses section.
collect_scaled_tk_history <- function(alpha,
                                      xin,
                                      yin,
                                      width = 100,
                                      hidden_layers = 2,
                                      bias = TRUE,
                                      zero_output = TRUE,
                                      lr = 3e-4,
                                      steps = 200,
                                      steps_per_snapshot = 10,
                                      progress_bar = FALSE) {
  model <- simple_net(width = width, bias = bias, alpha = alpha,
                      zero_output = zero_output,
                      hidden_layers = hidden_layers)
  ys <- list()
  scaled_tks <- list()
  models <- list()

  for (i in seq_len(steps)) {
    tk <- ntk(model, xin)$tk / (alpha^2)
    y <- model(xin)$detach()
    scaled_tks[[i]] <- tk$detach()$clone()
    ys[[i]] <- as.numeric(as_array(y$squeeze()))
    models[[i]] <- model

    gd(model, xin, yin, alpha = alpha, iters = steps_per_snapshot, lr = lr,
       progress_bar = progress_bar)
  }

  list(
    alpha = alpha,
    ys = do.call(rbind, ys),
    scaled_tks = scaled_tks,
    models = models
  )
}

# Build a data frame of ellipse outlines plus model-output points for a list of
# histories returned by collect_scaled_tk_history().
build_ellipse_history_df <- function(histories,
                                     center,
                                     scale = 30,
                                     length = NULL,
                                     ellipse_n = 200) {
  if (is.null(length)) {
    length <- min(vapply(histories, function(h) length(h$scaled_tks), integer(1)))
  }

  ellipse_rows <- list()
  point_rows <- list()
  row_id <- 1
  point_id <- 1

  for (j in seq_along(histories)) {
    h <- histories[[j]]
    alpha_label <- paste0("alpha=", signif(h$alpha, 4))
    n_frames <- min(length, length(h$scaled_tks), nrow(h$ys))

    for (i in seq_len(n_frames)) {
      pars <- kernel_to_angle(h$scaled_tks[[i]])
      e <- ellipse_points(center = center,
                          width = pars$width * scale,
                          height = pars$height * scale,
                          angle = pars$angle,
                          n = ellipse_n)
      e$frame <- i
      e$alpha <- alpha_label
      e$alpha_value <- h$alpha
      ellipse_rows[[row_id]] <- e
      row_id <- row_id + 1

      point_rows[[point_id]] <- data.frame(
        frame = i,
        alpha = alpha_label,
        alpha_value = h$alpha,
        y1 = h$ys[i, 1],
        y2 = h$ys[i, 2]
      )
      point_id <- point_id + 1
    }
  }

  list(
    ellipses = do.call(rbind, ellipse_rows),
    points = do.call(rbind, point_rows)
  )
}

# Collect frame-by-frame network curves for the "Training with Gradient Descent"
# GIF section. In the loop:
#   1. create many random networks, 
#   2. draw their initial curves, 
#   3. repeatedly run a few GD steps on each network
#   4. redraw all curves
collect_training_gd_frames <- function(x_grid,
                                       xin,
                                       yin,
                                       width = 100,
                                       count = 100,
                                       hidden_layers = 2,
                                       bias = TRUE,
                                       alpha = 1,
                                       zero_output = FALSE,
                                       iters = 100,
                                       steps_per_iter = 5,
                                       lr = 1e-3,
                                       progress_bar = FALSE) {
  nets <- lapply(seq_len(count), function(i) {
    simple_net(width = width,
               bias = bias,
               alpha = alpha,
               zero_output = zero_output,
               hidden_layers = hidden_layers)
  })

  curve_rows <- list()
  row_id <- 1

  # Frame 0 is the initial state
  for (net_id in seq_along(nets)) {
    y_grid <- nets[[net_id]](x_grid)$detach()$squeeze()
    curve_rows[[row_id]] <- data.frame(
      frame = 0L,
      net = paste0("init_", net_id),
      x = as.numeric(as_array(x_grid$squeeze())),
      y = as.numeric(as_array(y_grid))
    )
    row_id <- row_id + 1
  }

  for (frame in seq_len(iters)) {
    if (progress_bar && (frame == 1 || frame == iters ||
                         frame %% max(1, floor(iters / 10)) == 0)) {
      message(sprintf("animation frame %d/%d", frame, iters))
    }

    for (net_id in seq_along(nets)) {
      gd(nets[[net_id]], xin, yin,
         alpha = alpha,
         iters = steps_per_iter,
         lr = lr,
         progress_bar = FALSE)

      y_grid <- nets[[net_id]](x_grid)$detach()$squeeze()
      curve_rows[[row_id]] <- data.frame(
        frame = as.integer(frame),
        net = paste0("init_", net_id),
        x = as.numeric(as_array(x_grid$squeeze())),
        y = as.numeric(as_array(y_grid))
      )
      row_id <- row_id + 1
    }
  }

  do.call(rbind, curve_rows)
}
