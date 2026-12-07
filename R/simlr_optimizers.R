# ==============================================================================
#           SIMLR Optimizer Object System (Final Corrected Version)
# ==============================================================================
# This file provides a modular S3-based system for handling different
# optimization strategies within the simlr algorithm. It is designed to be
# robust, correct, and easily extensible.
#
# Main functions:
#   - create_optimizer(): Constructor to initialize a chosen optimizer.
#   - optimizer_step(): Generic function to perform one optimization step.
# ==============================================================================

# Optimizers that exist but are not offered by list_simlr_optimizers()
.simlr_internal_optimizers <- c("lbfgs", "random_search", "random_gradient")

# TRUE only if ANTsR defines an update rule for `type`.  Accepts either naming
# of the generic (`optimizer_step.<type>` or `step.<type>`), and looks only in
# the ANTsR namespace so methods from other packages do not count.
.simlr_optimizer_exists <- function(type) {
  if (!is.character(type) || length(type) != 1L || is.na(type) ||
      type == "default") {
    return(FALSE)
  }
  ns <- asNamespace("ANTsR")
  any(vapply(paste0(c("optimizer_step.", "step."), type), function(f) {
    is.function(get0(f, envir = ns, inherits = FALSE))
  }, logical(1)))
}

#' Create and Initialize a SIMLR Optimizer
#'
#' This factory function creates an optimizer object that holds the state and
#' update logic for a chosen optimization strategy.
#'
#' @param optimizer_type A string identifying the optimizer. One of:
#'   "hybrid_adam" (Adam direction with Armijo line search - robust),
#'   "adam" (Adam with a learning rate schedule - fast),
#'   "nadam" (Nesterov-accelerated Adam - fast and robust),
#'   "sgd_momentum" (SGD with momentum and learning rate schedule - classic),
#'   "armijo_gradient" (steepest descent with robust Armijo backtracking line search - maximally robust).
#' @param vmats The list of initial V matrices, used to set up the dimensions
#'   of the optimizer's internal state variables.
#' @param ... Additional hyperparameters for the optimizer (e.g., `beta1`, `beta2`).
#'
#' @return An optimizer object (a list with a class attribute).
#' @export
create_optimizer <- function(optimizer_type = "hybrid_adam", vmats, ...) {

  if (!.simlr_optimizer_exists(optimizer_type)) {
    stop("Unknown optimizer '", paste(optimizer_type, collapse = ", "),
         "'. Available optimizers: ",
         paste(sort(unique(c(list_simlr_optimizers(),
                             .simlr_internal_optimizers))), collapse = ", "),
         call. = FALSE)
  }
  
  # Initialize the state list, which will hold momentum, etc. for each modality
  state <- lapply(vmats, function(v) {
    list(
      # For Adam, Nadam, RMSprop
      m = v * 0,          # 1st moment vector (momentum)
      v = v * 0,          # 2nd moment vector (raw)
      v_max = v * 0,      # For AMSGrad variant of Adam
      
      # For Adagrad
      g_sum_sq = v * 0,   # Sum of squared gradients
      
      # For standard SGD with Momentum
      momentum = v * 0,
      
      # For Line Search methods
      last_step_size = 1.0    )
  })
  
  # The optimizer object is a list containing its type, state, and params
  optimizer <- list(
    type = optimizer_type,
    state = state,
    params = list(...) # Store any extra params like beta1, beta2, learning rates
  )
  
  # Assign a class based on the type, which enables S3 dispatch
  class(optimizer) <- c(optimizer_type, "simlr_optimizer")
  if (inherits(optimizer, "lbfgs")) {
    # fail here, not on a later step (checked on the class, which is what
    # dispatches to optimizer_step.lbfgs, so e.g. a named type is covered)
    .lbfgs_check_params(optimizer$params$memory, optimizer$params$learning_rate)
  }

  return(optimizer)
}


#' Reset Optimizer State
#'
#' Resets the internal state (momentum, second moments, etc.) of an optimizer.
#' Useful when the optimization needs to restart from a previous best state.
#'
#' @param optimizer The optimizer object.
#' @param vmats The current V matrices to get the correct dimensions.
#' @return The optimizer object with reset state.
#' @export
reset_optimizer_state <- function(optimizer, vmats) {
  for (k in seq_along(optimizer$state)) {
    v_zero <- vmats[[k]] * 0
    optimizer$state[[k]]$m <- v_zero
    optimizer$state[[k]]$v <- v_zero
    optimizer$state[[k]]$v_max <- v_zero
    optimizer$state[[k]]$vhat <- v_zero
    optimizer$state[[k]]$momentum <- v_zero
    optimizer$state[[k]]$g_sum_sq <- v_zero
    optimizer$state[[k]]$Eg2 <- v_zero
    optimizer$state[[k]]$Edx2 <- v_zero
    optimizer$state[[k]]$last_step_size <- 1.0
    # lbfgs: a restart must not reuse curvature pairs or the previous iterate
    optimizer$state[[k]][c("s_list", "y_list", "prev_V", "prev_g", "H")] <- NULL
  }
  return(optimizer)
}

#' Take One Optimization Step
#'
#' This is a generic S3 function that dispatches to the correct update rule
#' based on the optimizer's class.
#'
#' This generic was previously called `step()`. It was renamed because an
#' exported `step()` generic masked [stats::step()] (stepwise model selection)
#' whenever ANTsR was attached. Methods are now named `optimizer_step.<type>`.
#'
#' @param optimizer The optimizer object from `create_optimizer()`.
#' @param i The index of the modality currently being updated.
#' @param V_current The current V matrix for modality `i`.
#' @param descent_gradient The Riemannian DESCENT gradient (-grad(E)) for V_current.
#' @param ... Additional arguments required by the specific method (e.g.,
#'   `full_energy_function` for line searches, `learning_rate` for others).
#'
#' @return A list containing `updated_V` and the updated `optimizer` object.
#' @export
optimizer_step <- function(optimizer, i, V_current, descent_gradient, ...) {
  UseMethod("optimizer_step")
}


#' @export
optimizer_step.hybrid_adam <- function(optimizer, i, V_current, descent_gradient, full_energy_function, ...) {
  # This method uses Adam to find a direction and a backtracking line search
  # to find the optimal step size. It is robust and parameter-free.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta1 <- params$beta1 %||% 0.9
  beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  
  # Adam state is updated with the descent gradient.
  # The sign doesn't matter for the v_max term as it's squared.
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)
  state$v_max <- pmax(state$v_max, state$v)
  
  # The search direction is the Adam-proposed update vector (a descent direction)
  # We use the raw momentum `m` here, as bias correction is tricky with line search
  search_direction <- state$m / (sqrt(state$v_max) + epsilon)
  
  # Perform line search along this descent direction
  optimal_step_size <- .robust_backtracking_linesearch(
    V_current = V_current,
    descent_direction = search_direction,
    ascent_gradient = -descent_gradient, # The ascent grad is needed for the slope term
    energy_function = full_energy_function,
    initial_step_size = state$last_step_size # Use history for a smart guess
  )
  
  # Store state for next iteration
  # If we took a good step, guess a slightly larger one next time (expansion).
  # If the step was zero, reset to 1.0 to escape flat regions.
  state$last_step_size <- if (optimal_step_size > 1e-9) optimal_step_size * 1.5 else 1.0
  optimizer$state[[i]] <- state
  
  # The final updated parameter is a step ALONG the descent direction
  updated_V <- V_current + optimal_step_size * search_direction
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.random_search <- function(optimizer, i, V_current, descent_gradient,
                               full_energy_function, ...) {
  # This optimizer performs random search around V_current.
  # It proposes n_trials random perturbations and picks the candidate
  # that yields the lowest energy (greedy). If no energy function is given,
  # it returns a single perturbation.
  state <- optimizer$state[[i]]
  params <- optimizer$params
  n_trials <- params$n_trials %||% 16L
  noise_scale <- params$noise_scale %||% 0.1
  args <- list(...)
  lr <- args$learning_rate %||% params$learning_rate %||% 0.01
  
  best_V <- V_current
  best_energy <- Inf
  
  if (!is.null(full_energy_function)) {
    # Evaluate current energy
    current_energy <- full_energy_function(V_current, return_raw = FALSE)
    best_energy <- current_energy
  }
  
  for (t in seq_len(n_trials)) {
    noise <- matrix(rnorm(length(V_current)), nrow = nrow(V_current))
    perturb <- lr * noise_scale * noise
    candidate <- V_current + perturb
    
    if (!is.null(full_energy_function)) {
      cand_energy <- tryCatch(
        full_energy_function(candidate, return_raw = FALSE),
        error = function(e) Inf
      )
      if (cand_energy < best_energy) {
        best_energy <- cand_energy
        best_V <- candidate
      }
    } else {
      # No energy function → just take the first perturbation
      best_V <- candidate
      break
    }
  }
  
  optimizer$state[[i]] <- state
  return(list(updated_V = best_V, optimizer = optimizer))
}

#' @export
optimizer_step.random_gradient <- function(optimizer, i, V_current, descent_gradient,
                                 full_energy_function, ...) {
  # This optimizer ignores the actual gradient and generates a random one.
  # It then uses backtracking line search to find an acceptable step size.
  
  descent_gradient = descent_gradient * (-1.0)  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  epsilon <- params$epsilon %||% 1e-8
  
  # Generate a random gradient of the same shape as V_current
  rand_grad <- matrix(rnorm(length(V_current)), nrow = nrow(V_current))
  
  # Normalize gradient to unit RMS, then scale
  rms <- sqrt(mean(rand_grad^2))
  if (rms > 0) rand_grad <- rand_grad / (rms + epsilon)
  
  # Proposed descent direction is the random gradient
  search_direction <- rand_grad
  
  # Perform line search along this direction
  optimal_step_size <- .robust_backtracking_linesearch(
    V_current = V_current,
    descent_direction = search_direction,
    ascent_gradient = -rand_grad, # slope term consistency
    energy_function = full_energy_function,
    initial_step_size = state$last_step_size %||% 1.0
  )
  
  # Store updated step size for next call
  state$last_step_size <- if (optimal_step_size > 1e-9) optimal_step_size * 1.5 else 1.0
  optimizer$state[[i]] <- state
  
  updated_V <- V_current + optimal_step_size * search_direction
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.adam <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Standard Adam: momentum + adaptive RMSprop, no cumulative max
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta1 <- params$beta1 %||% 0.9
  beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001
  myit <- args$myit %||% params$myit %||% 1  # Current iter for bias correction
  # Update moments
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)  # Standard v, no v_max
  # Bias correction
  m_hat <- state$m / (1 - beta1^myit)
  v_hat <- state$v / (1 - beta2^myit)  # Standard: forgetful, not cumulative
  update_direction <- m_hat / (sqrt(v_hat) + epsilon)
  # Update
  updated_V <- V_current + learning_rate * update_direction
  optimizer$state[[i]] <- state
  params$myit <- myit + 1  # Increment for next
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.gd <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Naive gradient descent with exponential learning rate decay
  # update: V_{t+1} = V_t + η_t * d
  state <- optimizer$state[[i]]
  params <- optimizer$params
  
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 1e-6
  decay_rate    <- params$decay_rate %||% 1e-3
  
  # Track iteration count in state
  state$iter <- (state$iter %||% 0) + 1

  # Exponential decay schedule
  effective_lr <- learning_rate * exp(-decay_rate * state$iter)

  # Normalize gradient to ensure stable steps even when objective is sharp
  g_norm <- sqrt(sum(descent_gradient^2))
  if (g_norm > 1e-12) descent_gradient <- descent_gradient / g_norm

  # Compute update
  updated_V <- V_current + effective_lr * descent_gradient
  # Update state
  optimizer$state[[i]] <- state
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}



#' @export
optimizer_step.rmsprop <- function(optimizer, i, V_current, descent_gradient, ...) {
  # RMSprop: Root Mean Square Propagation
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta <- params$beta %||% 0.9 # Decay rate for squared gradients
  epsilon <- params$epsilon %||% 1e-8
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001

  # Update the exponentially decaying average of squared gradients
  state$v <- beta * state$v + (1 - beta) * (descent_gradient^2)
  
  # Update step is scaled by the root of this average
  update_direction <- descent_gradient / (sqrt(state$v) + epsilon)
  updated_V <- V_current + learning_rate * update_direction
  
  optimizer$state[[i]] <- state
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.adagrad <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Adagrad: Adaptive Gradient Algorithm
  # This optimizer is particularly effective for sparse data as it adapts the
  # learning rate for each parameter based on the history of its gradients.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  epsilon <- params$epsilon %||% 1e-8
  # Adagrad is sensitive to the learning rate; a higher default is common.
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.1 

  # --- 1. Accumulate the sum of squared gradients ---
  # The state variable g_sum_sq keeps a running total of the squared
  # gradient for every parameter.
  state$g_sum_sq <- state$g_sum_sq + descent_gradient^2
  
  # --- 2. Calculate the adaptive update ---
  # The update step is scaled by the root of the historical sum.
  # Parameters that have received large gradients in the past will have
  # smaller updates, while parameters with small past gradients will have
  # larger updates.
  
  
  adaptive_denominator <- sqrt(state$g_sum_sq) + epsilon
  updated_V <- V_current + learning_rate * (descent_gradient / adaptive_denominator)
    
  # --- 3. Update and return state ---
  optimizer$state[[i]] <- state
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.sgd_momentum <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Classic SGD with momentum and a learning rate.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta <- params$beta %||% 0.9
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.01

  # Update momentum with the descent gradient
  state$momentum <- beta * state$momentum + (1 - beta) * descent_gradient

  # Normalize update direction for stability
  m_norm <- sqrt(sum(state$momentum^2))
  update_dir <- state$momentum
  if (m_norm > 1e-12) update_dir <- update_dir / m_norm

  # Update parameter by taking a step ALONG the momentum descent direction
  updated_V <- V_current + learning_rate * update_dir
  optimizer$state[[i]] <- state
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}



#' @export
optimizer_step.ls_adam <- function(optimizer, i, V_current, descent_gradient, full_energy_function, ...) {
  # This method uses standard Adam to determine the search direction and R's
  # `optimize` function to perform a line search for the step size.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta1 <- params$beta1 %||% 0.9; beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  args <- list(...)
  myit <- args$myit %||% params$myit %||% 1
  
  # --- 1. Get Standard Adam Search Direction ---
  
  # Update state with the descent gradient
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)
  state$v_max <- pmax(state$v_max, state$v) # AMSGrad correction for stability
  
  # Bias correction for momentum and adaptive learning rate
  m_hat <- state$m / (1 - beta1^myit)
  v_hat <- state$v_max / (1 - beta2^myit)
  
  # The standard Adam search direction (without Nesterov)
  search_direction <- m_hat / (sqrt(v_hat) + epsilon)
  
  # --- 2. Perform Line Search with `optimize` ---
  
  lineSearchRange <- params$lineSearchRange %||% c(-1e2, 1e2)
  lineSearchTolerance <- params$lineSearchTolerance %||% 1e-3
  lineSearchTolerance <- params$lineSearchTolerance %||% 1e-3
  lineSearchRange = c( -1, 1. ) * 1e2 # * state$last_step_size

  line_search_result <- tryCatch({
      optimize(
        f = function(step_size) {
          V_proposed <- V_current + step_size * search_direction
          return(full_energy_function(V_proposed))
        },
        interval = lineSearchRange,
        tol = lineSearchTolerance
      )
  }, error = function(e) {
      warning(paste("`optimize` line search failed for ls_adam:", e$message, ". Using zero step."))
      return(list(minimum = 0))
  })
  
  optimal_step_size <- line_search_result$minimum
  
  # --- 3. Update Parameter and State ---
  
  updated_V <- V_current + optimal_step_size * search_direction
  optimizer$state[[i]] <- state
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.ls_rmsprop <- function(optimizer, i, V_current, descent_gradient, full_energy_function, ...) {
  # This method uses RMSprop to determine the search direction and R's
  # `optimize` function to perform a line search for the step size.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta <- params$beta %||% 0.9 # Decay rate, often called rho in RMSprop
  epsilon <- params$epsilon %||% 1e-8
  
  # --- 1. Get RMSprop Search Direction ---
  
  # Update the exponentially decaying average of squared gradients
  state$v <- beta * state$v + (1 - beta) * (descent_gradient^2)
  
  # The search direction is the raw gradient, scaled by the root of the average
  search_direction <- descent_gradient / (sqrt(state$v) + epsilon)

  # --- 2. Perform Line Search with `optimize` ---
  
  lineSearchRange = params$lineSearchRange %||% c(-1e2, 1e2)
  lineSearchTolerance = params$lineSearchTolerance %||% 1e-3
  lineSearchTolerance <- params$lineSearchTolerance %||% 1e-3
  lineSearchRange = c( -1, 1. ) * 1e2 # * state$last_step_size

  line_search_result <- tryCatch({
      optimize(
        f = function(step_size) {
          V_proposed <- V_current + step_size * search_direction
          return(full_energy_function(V_proposed))
        },
        interval = lineSearchRange,
        tol = lineSearchTolerance
      )
  }, error = function(e) {
      warning(paste("`optimize` line search failed for ls_rmsprop:", e$message, ". Using zero step."))
      return(list(minimum = 0))
  })
  
  optimal_step_size <- line_search_result$minimum
  
  # --- 3. Update Parameter and State ---
  
  updated_V <- V_current + optimal_step_size * search_direction
  optimizer$state[[i]] <- state
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}

# ==============================================================================
#           NEW OPTIMIZER: Nadam Direction with `optimize` Line Search
# ==============================================================================
#' @export
optimizer_step.ls_nadam <- function(optimizer, i, V_current, descent_gradient, full_energy_function, ...) {
  # This method uses Nadam to determine the search direction and R's built-in
  # `optimize` function to perform a high-precision line search for the step size.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta1 <- params$beta1 %||% 0.9; beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  args <- list(...)
  myit <- args$myit %||% params$myit %||% 1
  # --- 1. Get Nadam Search Direction ---
  
  # Update state with the descent gradient
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)
  
  # Bias correction
  m_hat <- state$m / (1 - beta1^myit)
  v_hat <- state$v / (1 - beta2^myit)
  
  # Nesterov look-ahead component
  nesterov_m_hat <- (beta1 * m_hat) + ((1 - beta1) * descent_gradient) / (1 - beta1^myit)
  
  # This is the "smart" descent direction
  search_direction <- nesterov_m_hat / (sqrt(v_hat) + epsilon)
  
  # --- 2. Perform Line Search with `optimize` ---
  
  # Get search range and tolerance from params, with sensible defaults
  lineSearchRange <- params$lineSearchRange %||% c(0, 1e4)
  lineSearchTolerance <- params$lineSearchTolerance %||% 1e-3
  lineSearchRange = c( -1, 1. ) * 1e2 # * state$last_step_size
  line_search_result <- tryCatch({
      optimize(
        f = function(step_size) {
          # Propose a step along the descent direction and evaluate its energy
          V_proposed <- V_current + step_size * search_direction
          return(full_energy_function(V_proposed))
        },
        interval = lineSearchRange,
        tol = lineSearchTolerance
      )
  }, error = function(e) {
      warning(paste("`optimize` line search failed:", e$message, ". Using zero step."))
      return(list(minimum = 0))
  })
  
  optimal_step_size <- line_search_result$minimum
  
  # --- 3. Update Parameter and State ---
  
  updated_V <- V_current + optimal_step_size * search_direction
  
  # The Adam state is updated regardless of the step taken
  optimizer$state[[i]] <- state
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}



#' @export
optimizer_step.amsgrad <- function(optimizer, i, V_current, descent_gradient, ...) {
  # AMSGrad optimizer
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta1 <- params$beta1 %||% 0.9
  beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001
  myit <- args$myit %||% params$myit %||% 1
  
  # Init state
  state$m <- state$m %||% (V_current * 0)
  state$v <- state$v %||% (V_current * 0)
  state$vhat <- state$vhat %||% (V_current * 0)
  
  # Update biased moments
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)
  
  # Maintain max of past v's
  state$vhat <- pmax(state$vhat, state$v)
  
  # Bias correction
  m_hat <- state$m / (1 - beta1^myit)
  
  # Update step
  updated_V <- V_current + learning_rate * m_hat / (sqrt(state$vhat) + epsilon)
  
  optimizer$state[[i]] <- state
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.adadelta <- function(optimizer, i, V_current, descent_gradient, ...) {
  # AdaDelta update rule
  # Using descent_gradient (d = -g), so the update is + (RMS_dx/RMS_g) * d
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  rho     <- params$rho %||% 0.95
  epsilon <- params$epsilon %||% 1e-6
  
  # Init state if missing
  state$Eg2 <- state$Eg2 %||% (V_current * 0)
  state$Edx2 <- state$Edx2 %||% (V_current * 0)
  
  # Accumulate descent_gradient squared (equivalent to gradient squared)
  state$Eg2 <- rho * state$Eg2 + (1 - rho) * (descent_gradient^2)
  
  # Compute update
  RMS_dx <- sqrt(state$Edx2 + epsilon)
  RMS_g  <- sqrt(state$Eg2 + epsilon)
  
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 1.0
  
  delta_x <- learning_rate * (RMS_dx / RMS_g) * descent_gradient
  
  # Update parameters
  updated_V <- V_current + delta_x
  
  # Accumulate updates squared
  state$Edx2 <- rho * state$Edx2 + (1 - rho) * (delta_x^2)
  
  optimizer$state[[i]] <- state
  return(list(updated_V = updated_V, optimizer = optimizer))
}


# Check lbfgs tuning parameters (NULL means "use the default").
.lbfgs_check_params <- function(memory = NULL, learning_rate = NULL) {
  if (!is.null(memory) &&
    (!is.numeric(memory) || length(memory) != 1 || !is.finite(memory) ||
      memory < 1 || memory != round(memory))) {
    stop("lbfgs: `memory` must be a single whole number >= 1", call. = FALSE)
  }
  if (!is.null(learning_rate) &&
    (!is.numeric(learning_rate) || length(learning_rate) != 1 ||
      !is.finite(learning_rate) || learning_rate <= 0)) {
    stop("lbfgs: `learning_rate` must be a single finite number > 0",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Apply the L-BFGS inverse-Hessian estimate to v (two-loop recursion), with
# H0 = I. s_list and y_list hold the stored curvature pairs, oldest first.
# With every pair kept this equals the dense BFGS update of the identity, but
# needs O(m n) memory instead of O(n^2).
.lbfgs_apply_H <- function(s_list, y_list, v) {
  m <- length(s_list)
  if (m == 0) return(v)
  rho <- vapply(seq_len(m), function(j) 1 / sum(s_list[[j]] * y_list[[j]]),
                numeric(1))
  a <- numeric(m)
  q <- v
  for (j in rev(seq_len(m))) {
    a[j] <- rho[j] * sum(s_list[[j]] * q)
    q <- q - a[j] * y_list[[j]]
  }
  r <- q
  for (j in seq_len(m)) {
    b <- rho[j] * sum(y_list[[j]] * r)
    r <- r + (a[j] - b) * s_list[[j]]
  }
  r
}

#' @export
optimizer_step.lbfgs <- function(optimizer, i, V_current, descent_gradient,
                                 full_energy_function = NULL, ...) {
  # Limited-memory BFGS step on the flattened parameters. Works for vector,
  # matrix or array parameters.
  #
  # Sign convention: `descent_gradient` is d = -grad(E). The curvature pair
  # therefore uses the ASCENT gradient g = -d:
  #   s = V_k - V_{k-1},   y = g_k - g_{k-1} = -(d_k - d_{k-1}),
  # so that s'y > 0 for a convex E. The search direction is
  #   p = -H g = H d,
  # where H is the L-BFGS inverse-Hessian estimate built from the last
  # `memory` (default 10) pairs with H0 = I (two-loop recursion; H is never
  # formed, so memory use is O(memory * n), not O(n^2)). Pairs with s'y <= 0
  # are not stored. On the first step, or when the new pair fails the
  # curvature condition, the step uses the supplied descent direction d.
  #
  # Step length: with `full_energy_function`, a backtracking Armijo line
  # search along p chooses the step t, starting from 1 for a curvature step
  # (the natural quasi-Newton step) and from lr otherwise, so the energy never
  # increases. If no acceptable step exists along H d, the stored pairs are
  # discarded and the search is repeated along d; if that also fails, V is
  # left unchanged. Without `full_energy_function`, the learning rate scales
  # the step exactly once: V_{k+1} = V_k + lr * p.
  state <- optimizer$state[[i]]
  params <- optimizer$params
  args <- list(...)
  lr <- args$learning_rate %||% params$learning_rate %||% 0.1
  memory <- params$memory %||% 10L
  .lbfgs_check_params(memory, lr)

  # V's shape, with its dimnames and other attributes: candidates and the
  # result are written into a copy of V_current
  as_V <- function(v) {
    out <- V_current
    storage.mode(out) <- "double"
    out[] <- v
    out
  }

  V_vec <- as.vector(V_current)
  d_vec <- as.vector(descent_gradient)
  n <- length(V_vec)
  if (length(d_vec) != n || !all(is.finite(d_vec))) {
    # no usable direction: leave V (and the curvature history) unchanged
    return(list(updated_V = V_current, optimizer = optimizer))
  }
  g_vec <- -d_vec  # ascent gradient of E

  s_list <- state$s_list
  y_list <- state$y_list
  if (!is.list(s_list) || !is.list(y_list) || length(s_list) != length(y_list) ||
      any(lengths(s_list) != n) || any(lengths(y_list) != n)) {
    s_list <- list()
    y_list <- list()
  }

  step_dir <- d_vec  # fallback: the supplied descent direction
  used_curvature <- FALSE
  if (!is.null(state$prev_V) && !is.null(state$prev_g) &&
      length(state$prev_V) == n && length(state$prev_g) == n) {
    s <- V_vec - state$prev_V
    y <- g_vec - state$prev_g
    sy <- sum(s * y)
    if (is.finite(sy) && sy > 1e-12) {
      s_list <- c(s_list, list(s))
      y_list <- c(y_list, list(y))
      if (length(s_list) > memory) {
        keep <- seq.int(length(s_list) - memory + 1L, length(s_list))
        s_list <- s_list[keep]
        y_list <- y_list[keep]
      }
      curv_dir <- .lbfgs_apply_H(s_list, y_list, d_vec)
      if (all(is.finite(curv_dir))) {
        step_dir <- curv_dir
        used_curvature <- TRUE
      } else {
        s_list <- list()
        y_list <- list()
      }
    }
  }

  if (is.function(full_energy_function)) {
    # the energy is defined on V's original shape (and dimnames)
    E_vec <- function(v) full_energy_function(as_V(v))
    t <- .robust_backtracking_linesearch(
      V_current = V_vec, descent_direction = step_dir,
      ascent_gradient = g_vec, energy_function = E_vec,
      initial_step_size = if (used_curvature) 1 else lr
    )
    if (t == 0 && used_curvature) {
      # H d gave no acceptable decrease: discard the curvature estimate
      s_list <- list()
      y_list <- list()
      step_dir <- d_vec
      t <- .robust_backtracking_linesearch(
        V_current = V_vec, descent_direction = step_dir,
        ascent_gradient = g_vec, energy_function = E_vec,
        initial_step_size = lr
      )
    }
    # a rejected step leaves V exactly as it was (0 * step_dir could be NaN)
    V_vec_new <- if (t > 0) V_vec + t * step_dir else V_vec
  } else {
    # Apply step (learning rate applied once)
    V_vec_new <- V_vec + lr * step_dir
  }

  # Save state (ascent gradient, for the next curvature pair)
  state$H <- NULL
  state$s_list <- s_list
  state$y_list <- y_list
  state$prev_V <- V_vec
  state$prev_g <- g_vec
  optimizer$state[[i]] <- state

  return(list(updated_V = as_V(V_vec_new), optimizer = optimizer))
}



# ==============================================================================
#           NEW OPTIMIZER: Bidirectional Armijo Gradient
# ==============================================================================
#' @export
optimizer_step.bidirectional_armijo_gradient <- function(optimizer, i, V_current, descent_gradient, full_energy_function, ...) {
  # This method tries both the provided descent_gradient and its negation, using a robust
  # Armijo backtracking line search to find an energy-reducing step. It is maximally robust
  # to incorrect gradient directions and guarantees an energy-reducing step if possible.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  epsilon <- params$epsilon %||% 1e-12
  
  # Normalize the descent_gradient to unit Frobenius norm
  dir_norm <- sqrt(sum(descent_gradient^2))
  if (dir_norm < epsilon) {
    # Stationary point: no update
    return(list(updated_V = V_current, optimizer = optimizer))
  }
  norm_direction <- descent_gradient / dir_norm
  
  # Perform bidirectional line search
  result <- .bidirectional_linesearch(
    V_current = V_current,
    descent_direction = norm_direction,
    ascent_gradient = -descent_gradient,  # grad(E)
    energy_function = full_energy_function,
    initial_step_size = state$last_step_size %||% 1.0
  )
  
  optimal_step_size <- result$step_size
  selected_direction <- result$direction
  
  # Update last_step_size: expand if successful, reset if failed/tiny
  state$last_step_size <- if (optimal_step_size > 1e-9) optimal_step_size * 1.5 else 1.0
  optimizer$state[[i]] <- state
  
  # Apply the step
  updated_V <- V_current + optimal_step_size * selected_direction
  
  return(list(updated_V = updated_V, optimizer = optimizer))
}

# --- Internal Helper for Bidirectional Line Search ---

#' @keywords internal
.bidirectional_linesearch <- function(V_current, descent_direction, ascent_gradient,
                                     energy_function, initial_step_size = 1.0,
                                     alpha = 1e-4, beta = 0.5, min_step = 1e-12) {
  # Tries both descent_direction and its negation, returning the direction and step size
  # that satisfies the Armijo condition with the largest step size. Returns zero step
  # and original direction if neither works.
  
  # Try positive direction
  pos_result <- .robust_backtracking_linesearch(
    V_current = V_current,
    descent_direction = descent_direction,
    ascent_gradient = ascent_gradient,
    energy_function = energy_function,
    initial_step_size = initial_step_size,
    alpha = alpha,
    beta = beta,
    min_step = min_step
  )
  
  # Try negative direction. Only the trial direction is negated: the gradient
  # of E at V_current is the same whichever way we move, so the Armijo slope
  # for -d is <grad(E), -d> = -<grad(E), d>. (Negating ascent_gradient too
  # would reproduce the slope of +d, so -d was never accepted whenever +d was
  # an ascent direction.)
  neg_result <- .robust_backtracking_linesearch(
    V_current = V_current,
    descent_direction = -descent_direction,
    ascent_gradient = ascent_gradient,
    energy_function = energy_function,
    initial_step_size = initial_step_size,
    alpha = alpha,
    beta = beta,
    min_step = min_step
  )

  # Select the direction with the larger step size
  if (pos_result >= neg_result && pos_result > 0) {
    return(list(step_size = pos_result, direction = descent_direction))
  } else if (neg_result > 0) {
    return(list(step_size = neg_result, direction = -descent_direction))
  } else {
    # Silently return 0 step size - the caller (main loop) will handle reversion
    return(list(step_size = 0, direction = descent_direction))
  }
  }

#' @export
optimizer_step.vsgd <- function(optimizer, i, V_current, descent_gradient, ...) {
  state <- optimizer$state[[i]]
  params <- optimizer$params
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001
  sigma <- params$sigma %||% 0.1  # Variational noise scale
  # Variational sample: descent_gradient + Gaussian noise ~ N(0, sigma^2 * I)
  var_desc <- descent_gradient + matrix(rnorm(length(descent_gradient), sd = sigma), nrow(V_current), ncol(V_current))
  # SGD with momentum on variational descent_gradient
  state$m <- 0.9 * (state$m %||% (V_current * 0)) + 0.1 * var_desc

  # Normalize update direction for stability
  m_norm <- sqrt(sum(state$m^2))
  update_dir <- state$m
  if (m_norm > 1e-12) update_dir <- update_dir / m_norm

  updated_V <- V_current + learning_rate * update_dir
  optimizer$state[[i]] <- state
  return(list(updated_V = updated_V, optimizer = optimizer))
}


#' @export
optimizer_step.riemannian_adam <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Adam in the tangent space. As in optimizer_step.adam, the moments are
  # accumulated on the DESCENT gradient (-grad(E)) and the update is ADDED:
  #   V_new = V + lr * P_V( m_hat / (sqrt(v_hat) + eps) ),
  # where P_V projects onto the tangent space at V.
  state <- optimizer$state[[i]]
  params <- optimizer$params
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001
  myit <- args$myit %||% params$myit %||% 1
  beta1 <- params$beta1 %||% 0.9
  beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  # Adam update in tangent space
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)
  m_hat <- state$m / (1 - beta1^myit)
  v_hat <- state$v / (1 - beta2^myit)
  update_tangent <- m_hat / (sqrt(v_hat) + epsilon)
  # "Transport" via projection onto the tangent space at V (approx parallel
  # transport). The projection is not allowed to turn a descent step into a
  # non-descent one (e.g. when the descent direction is purely normal to the
  # constraint surface); then fall back to the plain Adam direction.
  transported_update <- .project_to_tangent(V_current, update_tangent)
  if (!isTRUE(sum(transported_update * descent_gradient) > 0)) {
    transported_update <- update_tangent
  }
  updated_V <- V_current + learning_rate * transported_update
  optimizer$state[[i]] <- state
  params$myit <- myit + 1
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.lars <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Base SGD + layer-wise scaling (adapt to columns)
  descent_gradient = descent_gradient * (-1.0)
  params <- optimizer$params
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001
  # Compute column norms for scaling
  v_norms <- sqrt(colSums(V_current^2))
  g_norms <- sqrt(colSums(descent_gradient^2))
  scales <- v_norms / (g_norms + 1e-8)  # Adaptive per-column lr
  scaled_grad <- sweep(descent_gradient, 2, scales, "*")
  updated_V <- V_current - learning_rate * scaled_grad
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.psgd <- function(optimizer, i, V_current, descent_gradient, ...) {
  descent_gradient = descent_gradient * (-1.0)
  state <- optimizer$state[[i]]
  params <- optimizer$params
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001
  beta <- params$beta %||% 0.9  # Momentum
  # Precondition: Simple diagonal Hessian approx (from state$diag_h)
  state$diag_h <- state$diag_h %||% matrix(1, nrow(V_current), ncol(V_current))
  state$diag_h <- (1 - 0.01) * state$diag_h + 0.01 * descent_gradient^2  # EMA update
  preconditioned_grad <- descent_gradient / (state$diag_h + 1e-8)
  # Momentum
  state$m <- beta * state$m + (1 - beta) * preconditioned_grad
  updated_V <- V_current - learning_rate * state$m
  optimizer$state[[i]] <- state
  return(list(updated_V = updated_V, optimizer = optimizer))
}

#' @export
optimizer_step.armijo_gradient <- function(optimizer, i, V_current, descent_gradient, full_energy_function, ...) {
  # Updated: Added momentum (0.9 decay) for faster convergence; capped backtracks at 20, min alpha=1e-10.
  state <- optimizer$state[[i]]
  params <- optimizer$params
  epsilon <- params$epsilon %||% 1e-12
  # Momentum update (new: blend with previous momentum)
  state$momentum <- if (is.null(state$momentum)) descent_gradient else 0.9 * state$momentum + 0.1 * descent_gradient
  # Use momentum-blended direction
  search_direction <- state$momentum
  # Compute Frobenius norm for normalization (unit direction for consistent scaling)
  dir_norm <- sqrt(sum(search_direction^2))
  if (dir_norm < epsilon) {
    # Stationary point: no update
    return(list(updated_V = V_current, optimizer = optimizer))
  }
  search_direction <- search_direction / dir_norm
  # Perform robust line search along this direction
  optimal_step_size <- .robust_backtracking_linesearch(
    V_current = V_current,
    descent_direction = search_direction,
    ascent_gradient = -descent_gradient, # grad(E)
    energy_function = full_energy_function,
    initial_step_size = state$last_step_size # Warm start from history
  )
  
  # state$last_step_size <- if (optimal_step_size > 1e-10) optimal_step_size * 1.5 else 1.0
  state$last_step_size <- if (optimal_step_size > 1e-10) optimal_step_size * 1.5 else 1.0
  optimizer$state[[i]] <- state
  # Apply the step
  updated_V <- V_current + optimal_step_size * search_direction
  return(list(updated_V = updated_V, optimizer = optimizer))
}

# ==============================================================================
# UPDATED OPTIMIZER: Lookahead with Projection
# ==============================================================================
#' @export
optimizer_step.lookahead <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Lookahead around an Adam inner optimizer, with a tangent-space projection
  # of the blended step; sync period k = max(5, floor(myit / 10)).
  params <- optimizer$params
  args <- list(...)
  myit <- args$myit %||% params$myit %||% 1  # Assume passed from nsa_flow
  k <- params$k %||% max(5, floor(myit / 10))  # Adaptive: rarer sync later
  alpha <- params$alpha %||% 0.5
  # Use Adam as default base optimizer. Read the state back AFTER the Adam
  # step so that its updated moments (m, v) are kept; capturing the state
  # before the call and writing it back afterwards discarded them, so the
  # momentum never accumulated.
  base_result <- optimizer_step.adam(optimizer, i, V_current, descent_gradient, ...)
  V_fast <- base_result$updated_V
  optimizer <- base_result$optimizer
  state <- optimizer$state[[i]]
  # Initialize lookahead state
  state$V_slow <- state$V_slow %||% V_current
  state$step <- state$step %||% 0
  # Update lookahead step
  state$step <- state$step + 1
  if (state$step %% k == 0) {
    state$V_slow <- state$V_slow + alpha * (V_fast - state$V_slow)
    V_fast <- state$V_slow
    # Project blend back to the tangent space at V_current
    delta <- V_fast - V_current
    V_fast <- V_current + .project_to_tangent(V_current, delta)
  }
  optimizer$state[[i]] <- state
  return(list(updated_V = V_fast, optimizer = optimizer))
}

# ==============================================================================
# UPDATED OPTIMIZER: Nadam (Standard Forgetful + Full Bias Correction)
# ==============================================================================
#' @export
optimizer_step.nadam <- function(optimizer, i, V_current, descent_gradient, ...) {
  # Updated: Dropped v_max (use forgetful v_hat); full Nesterov bias correction; increment myit.
  state <- optimizer$state[[i]]
  params <- optimizer$params
  beta1 <- params$beta1 %||% 0.9
  beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  args <- list(...)
  learning_rate <- args$learning_rate %||% params$learning_rate %||% 0.001
  myit <- args$myit %||% params$myit %||% 1
  # Update moments (standard Adam)
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)
  # Bias-corrected m_hat
  m_hat <- state$m / (1 - beta1^myit)
  # NEW: Full Nesterov lookahead with bias: beta1 * m_hat + (1-beta1) * grad / (1-beta1^t)
  nesterov_m_hat <- beta1 * m_hat + ((1 - beta1) * descent_gradient) / (1 - beta1^myit)
  # NEW: Forgetful v_hat (no v_max)
  v_hat <- state$v / (1 - beta2^myit)
  update_direction <- nesterov_m_hat / (sqrt(v_hat) + epsilon)
  # The update step is ALONG the descent direction
  updated_V <- V_current + learning_rate * update_direction
  optimizer$state[[i]] <- state
  params$myit <- myit + 1  # NEW: Increment for next call
  return(list(updated_V = updated_V, optimizer = optimizer))
}

# --- Internal Helper: projection onto the tangent space at V ---

#' @keywords internal
.project_to_tangent <- function(V, D, eps = 1e-12) {
  # Orthogonal projection of D onto the tangent space at V of the constraint
  # surface {V : t(V) %*% V = const}, i.e. onto {D : sym(t(V) %*% D) = 0}.
  # The normal space is {V %*% S : S symmetric}, so P(D) = D - V %*% S where
  # S solves the Lyapunov equation G S + S G = 2 sym(t(V) D), G = t(V) V.
  # For t(V) V = I this reduces to D - V sym(t(V) D). Using that shortcut when
  # V is not orthonormal is not a projection and can reverse the step.
  G <- crossprod(V)
  C <- crossprod(V, D)
  C <- C + t(C)
  eg <- eigen((G + t(G)) / 2, symmetric = TRUE)
  Q <- eg$vectors
  lam <- eg$values
  denom <- outer(lam, lam, "+")
  Ct <- crossprod(Q, C %*% Q)
  St <- Ct / denom
  St[abs(denom) <= eps * max(1, max(abs(lam)))] <- 0
  S <- Q %*% St %*% t(Q)
  D - V %*% S
}

# --- Internal Helper for Robust Line Search ---

#' @keywords internal
.robust_backtracking_linesearch <- function(V_current, descent_direction, ascent_gradient,
                                            energy_function, initial_step_size = 1.0,
                                            alpha = 1e-4, beta = 0.5, min_step = 1e-12) {
  step_size <- initial_step_size
  initial_energy <- tryCatch(energy_function(V_current), error = function(e) {
    warning(paste("Error in initial_energy evaluation:", e$message))
    Inf
  })

  # Slope term: <grad(E), d> (should be negative for descent)
  slope_term <- sum(ascent_gradient * descent_direction)
  if (!is.finite(slope_term) || slope_term >= 0) {
    # Silently return 0 step size if it's not a descent direction (e.g. flat gradient at convergence)
    return(0)
  }

  # --- Optional Expansion Phase ---
  # If the initial_step_size satisfies Armijo, try to expand it slightly to escape scale-traps.
  V_init_test <- V_current + step_size * descent_direction
  init_test_energy <- tryCatch(energy_function(V_init_test), error = function(e) Inf)

  # Only accept if initial_energy is valid
  if (is.finite(initial_energy) && is.finite(init_test_energy) && init_test_energy <= initial_energy + alpha * step_size * slope_term) {
    # It works! Try to expand.
    for (exp_it in 1:3) {
      bigger_step <- step_size / beta # beta is usually 0.5, so this doubles the step
      V_bigger <- V_current + bigger_step * descent_direction
      bigger_energy <- tryCatch(energy_function(V_bigger), error = function(e) Inf)
      if (is.finite(bigger_energy) && bigger_energy <= initial_energy + alpha * bigger_step * slope_term) {
        step_size <- bigger_step
      } else {
        break
      }
    }
    return(step_size)
  }

  # Backtrack until Armijo satisfied or step too small
  while (step_size > min_step) {
    V_candidate <- V_current + step_size * descent_direction
    new_energy <- tryCatch(energy_function(V_candidate), error = function(e) Inf)

    # Armijo condition
    if (is.finite(initial_energy) && is.finite(new_energy) && new_energy <= initial_energy + alpha * step_size * slope_term) {
      return(step_size)
    }
    step_size <- beta * step_size
  }

  # Return 0 without warning to gracefully handle local minima/flat manifolds
  return(0)
}


# ==============================================================================
#           NEW OPTIMIZER: Bidirectional Lookahead
# ==============================================================================
#' @export
optimizer_step.bidirectional_lookahead <- function(optimizer, i, V_current, descent_gradient, full_energy_function, ...) {
  # This method combines lookahead with a bidirectional line search on the Adam-proposed direction.
  # It computes the Adam descent direction, then performs a bidirectional Armijo backtracking line
  # search (trying both the direction and its negation) to find a robust energy-reducing step.
  # Finally, it applies lookahead synchronization for improved generalization and stability.
  # It is robust to incorrect gradient directions and aims to guarantee energy reduction when possible.
  
  state <- optimizer$state[[i]]
  params <- optimizer$params
  
  # Lookahead parameters
  k <- params$k %||% 5       # Sync period
  alpha <- params$alpha %||% 0.5
  
  # Adam parameters (base optimizer)
  beta1 <- params$beta1 %||% 0.9
  beta2 <- params$beta2 %||% 0.999
  epsilon <- params$epsilon %||% 1e-8
  args <- list(...)
  myit <- args$myit %||% params$myit %||% 1
  
  # Initialize lookahead state
  state$V_slow <- state$V_slow %||% V_current
  state$step <- state$step %||% 0
  
  # --- 1. Compute Adam Descent Direction ---
  
  # Update Adam state with the descent gradient
  state$m <- beta1 * state$m + (1 - beta1) * descent_gradient
  state$v <- beta2 * state$v + (1 - beta2) * (descent_gradient^2)
  state$v_max <- pmax(state$v_max, state$v)
  
  # Bias correction for momentum and adaptive learning rate
  m_hat <- state$m / (1 - beta1^myit)
  v_hat <- state$v_max / (1 - beta2^myit)
  
  # The Adam-proposed descent direction (adaptive momentum)
  search_direction <- m_hat / (sqrt(v_hat) + epsilon)
  
  # --- 2. Perform Bidirectional Line Search ---
  
  bidirectional_result <- .bidirectional_linesearch(
    V_current = V_current,
    descent_direction = search_direction,
    ascent_gradient = -descent_gradient,  # grad(E)
    energy_function = full_energy_function,
    initial_step_size = state$last_step_size %||% 1.0
  )
  
  optimal_step_size <- bidirectional_result$step_size
  selected_direction <- bidirectional_result$direction
  
  # Compute the fast updated V using the selected step and direction
  V_fast <- V_current + optimal_step_size * selected_direction
  
  # --- 3. Apply Lookahead Synchronization ---
  
  state$step <- state$step + 1
  if (state$step %% k == 0) {
    state$V_slow <- state$V_slow + alpha * (V_fast - state$V_slow)
    V_fast <- state$V_slow
  }
  
  # Update last_step_size for line search warm-starting
  state$last_step_size <- if (optimal_step_size > 1e-9) optimal_step_size * 1.5 else 1.0
  
  # Save updated state
  optimizer$state[[i]] <- state
  
  return(list(updated_V = V_fast, optimizer = optimizer))
}


# Helper for default values
`%||%` <- function(a, b) if (is.null(a)) b else a

#' List Available SIMLR Optimizers
#'
#' Dynamically returns the names of all optimizer types that ANTsR itself
#' defines an update rule for (`optimizer_step.*`, or `step.*` in older
#' versions).  Methods registered by other packages (e.g. `step.lmRob` from
#' robust) are not optimizers and are never listed.
#' @param torch Logical; if TRUE, returns a predefined list of optimizers compatible with torch.
#' @return A character vector of optimizer names (e.g., "adam", "nadam", etc.)
#' @export
list_simlr_optimizers <- function( torch = FALSE ) {
  fns <- ls(asNamespace("ANTsR"), pattern = "^(optimizer_)?step\\.", all.names = TRUE)
  optimizers <- unique(sub("^(optimizer_)?step\\.", "", fns))
  optimizers <- sort(setdiff(optimizers, c("default", .simlr_internal_optimizers)))
  if ( torch  ) {
    return( c('adabound', 'adagrad', 'adam', 'adamax', 'adamp', 'adamw', 'asgd', 'lars', 'lbfgs', 'lookahead', 'nadam', 'padam', 'pid', 'qhadam', 'qhm', 'radam', 'rmsprop', 'rprop', 'sgd', 'sgd_nesterov', 'sgdp', 'yogi' ) )
  }
  return(optimizers)
}
