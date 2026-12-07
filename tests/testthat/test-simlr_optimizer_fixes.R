# Regression tests for optimizer direction / state / RNG fixes.

quad_target <- function(p, k) matrix(seq_len(p * k) / (p * k), p, k)

test_that("nsa_flow does not change the caller's .Random.seed or RNGkind", {
  old_kind <- RNGkind()
  on.exit(do.call(RNGkind, as.list(old_kind)), add = TRUE)

  set.seed(10)
  Y0 <- matrix(runif(20), 5, 4)
  X0 <- matrix(runif(20), 5, 4)

  # default seed, X0 given
  seed_before <- .Random.seed
  invisible(nsa_flow(Y0, X0, max_iter = 3))
  expect_identical(.Random.seed, seed_before)

  # default seed, X0 = NULL (random perturbation of Y0)
  invisible(nsa_flow(Y0, max_iter = 3))
  expect_identical(.Random.seed, seed_before)

  # non-default RNG kind is preserved
  suppressWarnings(RNGkind("L'Ecuyer-CMRG", "Box-Muller"))
  set.seed(11)
  seed_before <- .Random.seed
  invisible(nsa_flow(Y0, max_iter = 3))
  expect_identical(RNGkind()[1:2], c("L'Ecuyer-CMRG", "Box-Muller"))
  expect_identical(.Random.seed, seed_before)
})

test_that("nsa_flow default seed is deterministic; seed = NULL uses the ambient stream", {
  set.seed(1)
  Y0 <- matrix(runif(20), 5, 4)
  r1 <- nsa_flow(Y0, max_iter = 3)$Y
  set.seed(999)
  r2 <- nsa_flow(Y0, max_iter = 3)$Y
  expect_identical(r1, r2)

  set.seed(5)
  a <- nsa_flow(Y0, max_iter = 3, seed = NULL)$Y
  set.seed(5)
  b <- nsa_flow(Y0, max_iter = 3, seed = NULL)$Y
  set.seed(6)
  d <- nsa_flow(Y0, max_iter = 3, seed = NULL)$Y
  expect_identical(a, b)
  expect_false(identical(a, d))
})

test_that("riemannian_adam steps downhill on a simple quadratic", {
  set.seed(3)
  p <- 10; k <- 3
  Tm <- quad_target(p, k)
  energy <- function(V) sum((V - Tm)^2)
  sym <- function(A) (A + t(A)) / 2
  n_desc <- 0
  for (trial in 1:50) {
    # alternate between orthonormal V with a Riemannian (tangent) descent
    # gradient, as simlr passes, and a general V with a Euclidean gradient
    if (trial %% 2 == 0) {
      V <- qr.Q(qr(matrix(rnorm(p * k), p, k)))
      d <- -2 * (V - Tm)
      d <- d - V %*% sym(crossprod(V, d))
    } else {
      V <- matrix(rnorm(p * k), p, k)
      d <- -2 * (V - Tm)
    }
    opt <- create_optimizer("riemannian_adam", list(V))
    res <- optimizer_step(opt, i = 1, V_current = V, descent_gradient = d,
                          learning_rate = 1e-3, myit = 1)
    if (sum((res$updated_V - V) * d) > 0 && energy(res$updated_V) < energy(V)) {
      n_desc <- n_desc + 1
    }
  }
  expect_equal(n_desc, 50)

  # repeated steps keep decreasing the energy
  V <- matrix(rnorm(p * k), p, k)
  opt <- create_optimizer("riemannian_adam", list(V))
  e0 <- energy(V)
  for (it in 1:20) {
    res <- optimizer_step(opt, 1, V, -2 * (V - Tm), learning_rate = 0.01, myit = it)
    V <- res$updated_V
    opt <- res$optimizer
  }
  expect_lt(energy(V), e0)
})

test_that(".project_to_tangent is the orthogonal tangent projection", {
  set.seed(4)
  V <- matrix(rnorm(24), 8, 3)
  D <- matrix(rnorm(24), 8, 3)
  P <- .project_to_tangent(V, D)
  sym <- function(A) (A + t(A)) / 2
  expect_lt(max(abs(sym(crossprod(V, P)))), 1e-10) # tangent
  expect_equal(.project_to_tangent(V, P), P)        # idempotent
  # orthonormal V: reduces to D - V sym(V'D)
  Q <- qr.Q(qr(V))
  expect_equal(.project_to_tangent(Q, D), D - Q %*% sym(crossprod(Q, D)))
})

test_that(".bidirectional_linesearch tries -d when +d is an ascent direction", {
  Tm <- quad_target(4, 2)
  energy <- function(V) sum((V - Tm)^2)
  V <- Tm + 1
  g <- 2 * (V - Tm) # ascent gradient
  res <- .bidirectional_linesearch(V, descent_direction = g / sqrt(sum(g^2)),
                                   ascent_gradient = g, energy_function = energy)
  expect_gt(res$step_size, 0)
  expect_equal(res$direction, -g / sqrt(sum(g^2)))
  expect_lt(energy(V + res$step_size * res$direction), energy(V))

  # and through simlr's default optimizer: after the minimum is overshot, the
  # Adam momentum still points the old way (an ascent direction for the new
  # gradient); the line search must then step along -d instead of stalling.
  opt <- create_optimizer("bidirectional_lookahead", list(V))
  r1 <- optimizer_step(opt, 1, V, descent_gradient = -2 * (V - Tm),
                       full_energy_function = energy, myit = 1)
  V2 <- Tm - 0.1
  d2 <- -2 * (V2 - Tm)
  r2 <- optimizer_step(r1$optimizer, 1, V2, descent_gradient = d2,
                       full_energy_function = energy, myit = 2)
  m <- r2$optimizer$state[[1]]$m
  expect_lt(sum(m * d2), 0) # momentum direction is an ascent direction here
  expect_lt(energy(r2$updated_V), energy(V2))
})

test_that("lookahead keeps Adam's moment estimates between steps", {
  V <- matrix(1, 3, 2)
  d1 <- matrix(-1, 3, 2)
  d2 <- matrix(-2, 3, 2)
  opt <- create_optimizer("lookahead", list(V))
  r1 <- optimizer_step(opt, 1, V, d1, learning_rate = 0.01, myit = 1)
  expect_equal(r1$optimizer$state[[1]]$m, 0.1 * d1)
  r2 <- optimizer_step(r1$optimizer, 1, r1$updated_V, d2, learning_rate = 0.01, myit = 2)
  expect_equal(r2$optimizer$state[[1]]$m, 0.9 * 0.1 * d1 + 0.1 * d2)
  expect_equal(r2$optimizer$state[[1]]$step, 2)
})

test_that("optimizers honour learning_rate / myit passed through ...", {
  set.seed(7)
  V <- matrix(rnorm(12), 4, 3)
  d <- matrix(rnorm(12), 4, 3)
  for (o in c("lars", "nadam", "rmsprop", "adagrad", "sgd_momentum", "psgd",
              "riemannian_adam")) {
    opt <- create_optimizer(o, list(V))
    s1 <- optimizer_step(opt, 1, V, d, learning_rate = 1e-3, myit = 1)$updated_V - V
    s2 <- optimizer_step(opt, 1, V, d, learning_rate = 1e-1, myit = 1)$updated_V - V
    expect_equal(sqrt(sum(s2^2)) / sqrt(sum(s1^2)), 100, tolerance = 1e-6,
                 label = paste(o, "step ratio"))
  }
  for (o in c("nadam", "riemannian_adam")) {
    opt <- create_optimizer(o, list(V))
    s1 <- optimizer_step(opt, 1, V, d, learning_rate = 1e-2, myit = 1)$updated_V
    s50 <- optimizer_step(opt, 1, V, d, learning_rate = 1e-2, myit = 50)$updated_V
    expect_false(isTRUE(all.equal(s1, s50)), label = paste(o, "uses myit"))
  }
})

test_that("estimate_learning_rate_nsa searches along the descent direction", {
  set.seed(2)
  Y0 <- matrix(runif(50), 10, 5)
  X0 <- matrix(runif(50), 10, 5)
  energy <- function(V) 0.5 * sum((V - X0)^2)
  for (m in c("brent", "grid", "armijo", "golden")) {
    lr <- estimate_learning_rate_nsa(Y0, X0, nsa_energy = energy, method = m,
                                     verbose = FALSE, plot = FALSE)$estimated_learning_rate
    expect_gt(lr, 1e-3, label = paste(m, "learning rate"))
    expect_lt(energy(Y0 + lr * (X0 - Y0)), energy(Y0))
  }
  # the exact line minimiser of this quadratic is alpha = 1
  lr <- estimate_learning_rate_nsa(Y0, X0, nsa_energy = energy, method = "brent",
                                   verbose = FALSE, plot = FALSE)$estimated_learning_rate
  expect_equal(lr, 1, tolerance = 1e-3)
  # default energy (retraction + nonnegativity + defect) also moves off the bound
  lr <- estimate_learning_rate_nsa(Y0, X0, method = "brent", verbose = FALSE,
                                   plot = FALSE)$estimated_learning_rate
  expect_gt(lr, 1e-6)
})

test_that("nsa_flow never returns a point worse than its start", {
  set.seed(8)
  for (trial in 1:5) {
    Y0 <- matrix(rnorm(100), 20, 5)
    X0 <- pmax(Y0 + matrix(rnorm(100, sd = 0.05), 20, 5), 0)
    e0 <- 0.5 * sum((pmax(Y0, 0) - X0)^2)
    r <- nsa_flow(Y0, X0, w = 0, max_iter = 1)
    expect_lte(0.5 * sum((r$Y - X0)^2), e0 + 1e-12)
  }
})

test_that("nsa_flow returns a constrained Y even when no iteration beats the start", {
  # X0 is non-negative with orthogonal (disjoint-support) columns, and Y0 is
  # X0 plus small negatives where X0 is zero, so the cleaned-up start
  # pmax(Y0, 0) = X0 has zero energy and no iteration can improve on it.
  p <- 40; k <- 4
  X0 <- matrix(0, p, k)
  for (j in seq_len(k)) X0[((j - 1) * 10 + 1):(j * 10), j] <- seq(0.5, 1, length.out = 10)
  Y0 <- X0
  Y0[X0 == 0] <- -seq(0.01, 0.1, length.out = sum(X0 == 0))
  r <- nsa_flow(Y0, X0 = X0, w = 0.5, max_iter = 20, apply_nonneg = TRUE,
                retraction = "none", optimizer = "adam")
  expect_equal(r$best_Y_iteration, 0)
  expect_gte(min(r$Y), 0)
  expect_equal(unname(r$Y), X0)
})

test_that("lbfgs: first step moves along the supplied descent direction, lr applied once", {
  # E(V) = sum(V^2); descent gradient d = -grad(E) = -2 V.
  E <- function(V) sum(V^2)
  V <- c(1, 2)
  opt <- create_optimizer("lbfgs", vmats = list(V))
  r <- optimizer_step(opt, 1, V, -2 * V, learning_rate = 0.5)
  # Previously this went uphill to c(1.5, 3) with E = 11.25.
  expect_lt(E(r$updated_V), E(V))
  expect_equal(r$updated_V, V + 0.5 * (-2 * V))  # = c(0, 0)
  expect_equal(E(r$updated_V), 0)

  # learning_rate stored in params is used the same way
  opt2 <- create_optimizer("lbfgs", vmats = list(V), learning_rate = 0.25)
  r2 <- optimizer_step(opt2, 1, V, -2 * V)
  expect_equal(r2$updated_V, V + 0.25 * (-2 * V))
})

test_that("lbfgs: later step uses the curvature pair and still decreases sum(V^2)", {
  E <- function(V) sum(V^2)
  d <- function(V) -2 * V
  V0 <- c(1, 2)
  opt <- create_optimizer("lbfgs", vmats = list(V0), learning_rate = 0.25)
  r1 <- optimizer_step(opt, 1, V0, d(V0))
  V1 <- r1$updated_V
  expect_lt(E(V1), E(V0))
  expect_length(r1$optimizer$state[[1]]$s_list, 0)  # no curvature yet

  r2 <- optimizer_step(r1$optimizer, 1, V1, d(V1))
  V2 <- r2$updated_V
  st <- r2$optimizer$state[[1]]
  Hv <- function(v) .lbfgs_apply_H(st$s_list, st$y_list, v)
  # The pair (s, y) with y the ASCENT-gradient difference satisfies s'y > 0,
  # so it was stored, and the secant condition H y = s holds.
  expect_length(st$s_list, 1)
  s <- V1 - V0
  y <- -(d(V1) - d(V0))
  expect_gt(sum(s * y), 0)
  expect_equal(Hv(y), s)
  expect_lt(E(V2), E(V1))
  # The step is lr * H d (lr applied once)
  expect_equal(V2, V1 + 0.25 * Hv(d(V1)))
})

test_that("lbfgs decreases a non-isotropic quadratic on every step, including curvature steps", {
  set.seed(452)
  p <- 4; k <- 2; n <- p * k
  Q <- qr.Q(qr(matrix(rnorm(n * n), n, n)))
  A <- Q %*% diag(c(1, 2, 5, 10, 20, 40, 60, 80)) %*% t(Q)
  b <- rnorm(n)
  E <- function(V) { v <- as.vector(V); 0.5 * sum(v * (A %*% v)) - sum(b * v) }
  d <- function(V) matrix(-(A %*% as.vector(V) - b), p, k)

  V <- matrix(rnorm(n), p, k)
  opt <- create_optimizer("lbfgs", vmats = list(V), learning_rate = 0.01)
  n_curv <- 0
  for (it in 1:20) {
    r <- optimizer_step(opt, 1, V, d(V))
    expect_equal(dim(r$updated_V), c(p, k))
    expect_lt(E(r$updated_V), E(V))
    if (length(r$optimizer$state[[1]]$s_list) > 0) {
      n_curv <- n_curv + 1
      # curvature-scaled step is still a descent direction
      p_dir <- as.vector(r$updated_V - V)
      expect_gt(sum(p_dir * as.vector(d(V))), 0)
    }
    opt <- r$optimizer
    V <- r$updated_V
  }
  expect_gte(n_curv, 15)  # curvature pairs were actually used
})

test_that("lbfgs falls back to the descent direction when the curvature condition fails", {
  # A concave pair (s'y < 0) must not update H; the step is lr * d.
  V0 <- c(1, 1)
  opt <- create_optimizer("lbfgs", vmats = list(V0), learning_rate = 0.1)
  r1 <- optimizer_step(opt, 1, V0, c(1, 0))   # d = (1, 0) -> V1 = (1.1, 1)
  V1 <- r1$updated_V
  d1 <- c(2, 0)                                # |grad| grows along s: s'y < 0
  expect_lt(sum((V1 - V0) * (-(d1) - (-c(1, 0)))), 0)
  r2 <- optimizer_step(r1$optimizer, 1, V1, d1)
  expect_length(r2$optimizer$state[[1]]$s_list, 0)
  expect_equal(r2$updated_V, V1 + 0.1 * d1)
})

test_that("lbfgs with full_energy_function never increases the energy, even with a large lr", {
  set.seed(452)
  p <- 4; k <- 2; n <- p * k
  Q <- qr.Q(qr(matrix(rnorm(n * n), n, n)))
  A <- Q %*% diag(c(1, 2, 5, 10, 20, 40, 60, 80)) %*% t(Q)
  b <- rnorm(n)
  E <- function(V) { v <- as.vector(V); 0.5 * sum(v * (A %*% v)) - sum(b * v) }
  d <- function(V) matrix(-(A %*% as.vector(V) - b), p, k)
  Emin <- E(matrix(solve(A, b), p, k))
  V0 <- matrix(rnorm(n), p, k)

  for (lr in c(0.5, 1)) {
    run <- function(n_it, ...) {
      V <- V0
      opt <- create_optimizer("lbfgs", vmats = list(V), learning_rate = lr)
      Es <- E(V)
      for (it in seq_len(n_it)) {
        r <- optimizer_step(opt, 1, V, d(V), ...)
        expect_equal(dim(r$updated_V), c(p, k))
        opt <- r$optimizer; V <- r$updated_V; Es <- c(Es, E(V))
      }
      Es
    }
    # with the line search every step decreases E and the iterates converge
    Es_ls <- run(60, full_energy_function = E)
    expect_true(all(diff(Es_ls) <= 0))
    expect_lt(tail(Es_ls, 1) - Emin, 1e-6)
    # and it does at least as well as the fixed step after a few iterations
    Es_fixed <- run(3)
    expect_lte(Es_ls[4], Es_fixed[4])
  }
})

test_that("lbfgs line search: reviewer example and a step with no possible decrease", {
  E <- function(V) sum(V^2)
  V <- c(1, 2)
  opt <- create_optimizer("lbfgs", vmats = list(V), learning_rate = 0.5)
  r <- optimizer_step(opt, 1, V, -2 * V, full_energy_function = E)
  expect_lt(E(r$updated_V), E(V))
  # at the minimum (zero gradient) the step is zero: V is unchanged
  r0 <- optimizer_step(opt, 1, c(0, 0), c(0, 0), full_energy_function = E)
  expect_equal(r0$updated_V, c(0, 0))
})

test_that("lbfgs line search resets H when the curvature step cannot decrease E", {
  # The stored pair passes the curvature condition, but E is finite only on
  # the diagonal, which the supplied direction d follows and H d leaves; the
  # step must fall back to d with the curvature history discarded.
  E <- function(V) if (abs(V[1] - V[2]) < 1e-12) sum(V^2) else Inf
  opt <- create_optimizer("lbfgs", vmats = list(c(1, 1)), learning_rate = 0.1)
  opt$state[[1]]$prev_V <- c(0, 1)
  opt$state[[1]]$prev_g <- c(1, 0)
  V <- c(1, 1)
  # s = (1, 0), y = (2, 2) - (1, 0) = (1, 2): s'y > 0, so the pair is used
  Hd <- .lbfgs_apply_H(list(c(1, 0)), list(c(1, 2)), -2 * V)
  expect_gt(abs(Hd[1] - Hd[2]), 1e-6)
  r <- optimizer_step(opt, 1, V, -2 * V, full_energy_function = E)
  expect_lt(E(r$updated_V), E(V))
  expect_length(r$optimizer$state[[1]]$s_list, 0)
})

test_that("lbfgs keeps only `memory` curvature pairs and never forms H", {
  # 30,000 coefficients: a dense inverse Hessian would need 7.2 GB
  set.seed(1)
  V <- matrix(rnorm(30000), 3000, 10)
  E <- function(V) sum(V^2)
  opt <- create_optimizer("lbfgs", vmats = list(V), learning_rate = 0.1,
                          memory = 3)
  for (it in 1:6) {
    r <- optimizer_step(opt, 1, V, -2 * V)
    expect_lt(E(r$updated_V), E(V))
    opt <- r$optimizer; V <- r$updated_V
  }
  st <- opt$state[[1]]
  expect_null(st$H)
  expect_length(st$s_list, 3)
  # a few n-vectors of state, not an n x n matrix
  expect_lt(as.numeric(object.size(st)), 20 * 8 * 30000)
})

test_that("lbfgs with full memory matches the dense BFGS update of the identity", {
  set.seed(452)
  n <- 6
  Q <- qr.Q(qr(matrix(rnorm(n * n), n, n)))
  A <- Q %*% diag(c(1, 2, 5, 10, 20, 40)) %*% t(Q)
  d <- function(V) -(A %*% V)[, 1]
  V <- rnorm(n)
  opt <- create_optimizer("lbfgs", vmats = list(V), learning_rate = 0.02)
  H <- diag(n); prev_V <- NULL; prev_g <- NULL
  for (it in 1:5) {
    g <- -d(V); step <- d(V)
    if (!is.null(prev_V)) {
      s <- V - prev_V; y <- g - prev_g; rho <- 1 / sum(s * y)
      H <- (diag(n) - rho * tcrossprod(s, y)) %*% H %*%
        (diag(n) - rho * tcrossprod(y, s)) + rho * tcrossprod(s)
      step <- as.vector(H %*% d(V))
    }
    expected <- V + 0.02 * step
    r <- optimizer_step(opt, 1, V, d(V))
    expect_equal(r$updated_V, expected)
    prev_V <- V; prev_g <- g
    opt <- r$optimizer; V <- r$updated_V
  }
})

test_that("lbfgs keeps dimnames, including for the energy's trial points", {
  dn <- list(paste0("f", 1:3), c("a", "b"))
  target <- matrix(1, 3, 2, dimnames = dn)
  E <- function(V) {
    stopifnot(identical(dimnames(V), dn))
    sum((V - target)^2)
  }
  V <- matrix(c(3, 0, 2, -1, 4, 2), 3, 2, dimnames = dn)
  opt <- create_optimizer("lbfgs", vmats = list(V), learning_rate = 0.1)
  # step 1 is a gradient step, step 2 a curvature step (which reaches the
  # minimum of this quadratic); without dimnames every trial was rejected
  for (it in 1:2) {
    r <- optimizer_step(opt, 1, V, -2 * (V - target), full_energy_function = E)
    expect_identical(dimnames(r$updated_V), dn)
    expect_lt(E(r$updated_V), E(V))
    opt <- r$optimizer; V <- r$updated_V
  }
})

test_that("lbfgs never turns a rejected or non-finite direction into NaN", {
  E <- function(V) sum(V^2)
  V <- c(1, 2)
  opt <- create_optimizer("lbfgs", vmats = list(V), learning_rate = 0.1)
  for (bad in list(c(Inf, -1), c(NaN, 1), c(NA, 1))) {
    r <- optimizer_step(opt, 1, V, bad, full_energy_function = E)
    expect_equal(r$updated_V, V)
    r <- optimizer_step(opt, 1, V, bad)
    expect_equal(r$updated_V, V)
  }
  # an ascent direction is rejected by the line search: V is unchanged
  r <- optimizer_step(opt, 1, V, 2 * V, full_energy_function = E)
  expect_equal(r$updated_V, V)
})

test_that("reset_optimizer_state() discards lbfgs curvature history", {
  d <- function(V) -2 * V
  V0 <- c(1, 2)
  opt <- create_optimizer("lbfgs", vmats = list(V0), learning_rate = 0.25)
  r1 <- optimizer_step(opt, 1, V0, d(V0))
  r2 <- optimizer_step(r1$optimizer, 1, r1$updated_V, d(r1$updated_V))
  expect_length(r2$optimizer$state[[1]]$s_list, 1)
  reset <- reset_optimizer_state(r2$optimizer, list(V0))
  for (nm in c("s_list", "y_list", "prev_V", "prev_g", "H")) {
    expect_null(reset$state[[1]][[nm]])
  }
  # after a restart from V0, the first step is a plain gradient step again
  # (stale history would pair V0 with the pre-reset iterate)
  r <- optimizer_step(reset, 1, V0, d(V0))
  expect_equal(r$updated_V, V0 + 0.25 * d(V0))
  expect_length(r$optimizer$state[[1]]$s_list, 0)
})

test_that("lbfgs rejects invalid tuning parameters up front", {
  V <- c(1, 2)
  for (bad in list(0, -1, 2.5, NA, Inf, c(3, 4), "10")) {
    expect_error(create_optimizer("lbfgs", vmats = list(V), memory = bad),
      "`memory` must be")
  }
  for (bad in list(0, -0.1, NA, NaN, Inf, c(0.1, 0.2), "0.1")) {
    expect_error(create_optimizer("lbfgs", vmats = list(V), learning_rate = bad),
      "`learning_rate` must be")
  }
  # a named optimizer type dispatches to lbfgs, so it is checked too
  expect_error(create_optimizer(c(selected = "lbfgs"), vmats = list(V), memory = 0),
    "`memory` must be")
  # a learning rate passed to the step is checked as well
  opt <- create_optimizer("lbfgs", vmats = list(V))
  expect_error(optimizer_step(opt, 1, V, -2 * V, learning_rate = NA),
    "`learning_rate` must be")
  # memory = 1 is valid and keeps a single pair
  opt <- create_optimizer("lbfgs", vmats = list(V), memory = 1, learning_rate = 0.1)
  for (it in 1:4) {
    r <- optimizer_step(opt, 1, V, -2 * V)
    opt <- r$optimizer; V <- r$updated_V
  }
  expect_length(opt$state[[1]]$s_list, 1)
})
