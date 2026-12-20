fit_mle <- function(x, dist = c("Gamma", "Weibull", "Log-Normal", "Normal")) {
  dist <- match.arg(dist)
  x <- na.omit(x)
  
  n_removed <- 0
  if (dist != "Normal") {
    n_removed <- sum(x <= 0)
    x <- x[x > 0]
  }
  n <- length(x)
  
  if (dist == "Gamma") {
    p_names <- c("shape", "rate")
    init    <- c(mean(x)^2 / var(x), mean(x) / var(x))
    nll     <- function(par) {
      if (par[1] <= 0 || par[2] <= 0) return(Inf)
      -sum(dgamma(x, shape = par[1], rate = par[2], log = TRUE))
    }
    
  } else if (dist == "Weibull") {
    p_names <- c("shape", "scale")
    init    <- c(1.2, mean(x))
    nll     <- function(par) {
      if (par[1] <= 0 || par[2] <= 0) return(Inf)
      -sum(dweibull(x, shape = par[1], scale = par[2], log = TRUE))
    }
    
  } else if (dist == "Log-Normal") {
    p_names <- c("meanlog", "sdlog")
    init    <- c(mean(log(x)), sd(log(x)))
    nll     <- function(par) {
      if (par[2] <= 0) return(Inf)
      -sum(dlnorm(x, meanlog = par[1], sdlog = par[2], log = TRUE))
    }
    
  } else if (dist == "Normal") {
    p_names <- c("mu", "sigma")
    init    <- c(mean(x), sd(x))
    nll     <- function(par) {
      if (par[2] <= 0) return(Inf)
      -sum(dnorm(x, mean = par[1], sd = par[2], log = TRUE))
    }
  }
  
  fit         <- optim(par = init, fn = nll, method = "BFGS", hessian = TRUE)
  theta_hat   <- setNames(fit$par, p_names)
  max_ll      <- -fit$value
  convergence <- fit$convergence
  
  fisher_info    <- fit$hessian
  var_cov_matrix <- solve(fisher_info) #To get inverse of fisher_info
  se             <- setNames(c(sqrt(var_cov_matrix[1, 1]), sqrt(var_cov_matrix[2, 2])), p_names)
  
  eps   <- 1e-6
  score <- c(
    -(nll(theta_hat + c(eps, 0)) - nll(theta_hat - c(eps, 0))) / (2 * eps),
    -(nll(theta_hat + c(0, eps)) - nll(theta_hat - c(0, eps))) / (2 * eps)
  )
  names(score) <- p_names
  
  wald_ci <- cbind(
    Lower = theta_hat - 1.96 * se,
    Upper = theta_hat + 1.96 * se
  )
  
  cutoff <- max_ll - 0.5 * qchisq(0.95, df = 1)
  
  prof_ll <- function(t1) {
    opt2 <- optimize(
      function(t2) -nll(c(t1, t2)),
      interval = c(theta_hat[2] * 0.1, theta_hat[2] * 5),
      maximum  = TRUE
    )
    opt2$objective
  }
  
  lower_bound <- if (dist %in% c("Gamma", "Weibull")) {
    max(1e-5, theta_hat[1] - 5 * se[1])
  } else {
    theta_hat[1] - 5 * se[1]
  }
  
  ci_low  <- uniroot(function(t1) prof_ll(t1) - cutoff, c(lower_bound, theta_hat[1]))$root
  ci_high <- uniroot(function(t1) prof_ll(t1) - cutoff, c(theta_hat[1], theta_hat[1] + 5 * se[1]))$root
  
  grid_t1 <- seq(ci_low - 0.5 * se[1], ci_high + 0.5 * se[1], length.out = 50)
  prof_df <- data.frame(
    param1         = grid_t1,
    profile_loglik = sapply(grid_t1, prof_ll)
  )
  
  list(
    dist         = dist,
    n_used       = n,
    n_removed    = n_removed,
    convergence  = convergence,
    par          = theta_hat,
    loglik       = max_ll,
    score        = score,
    fisher_info  = fisher_info,
    vcov         = var_cov_matrix,
    se           = se,
    wald_ci      = wald_ci,
    profile_ci   = c(Lower = ci_low, Upper = ci_high),
    profile_data = prof_df,
    profile_cut  = cutoff,
    aic          = 4 - 2 * max_ll,
    bic          = 2 * log(n) - 2 * max_ll
  )
}