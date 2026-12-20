
# ============================================================
# STS3409 GROUP ASSIGNMENT 1
# MLE ENGINE - VERSION 2
# Improved optimization and score validation
# ============================================================


fit_mle_v2 <- function(x,
                       dist = c("Gamma", "Weibull",
                                "Log-Normal", "Normal")) {
  
  # ----------------------------------------------------------
  # 1. Select distribution and clean data
  # ----------------------------------------------------------
  
  dist <- match.arg(dist)
  
  x <- x[is.finite(x)]
  
  if (dist != "Normal") {
    x <- x[x > 0]
  }
  
  n <- length(x)
  
  if (n < 3) {
    stop("Insufficient observations.")
  }
  
  if (any(!is.finite(x))) {
    stop("Data contains non-finite values.")
  }
  
  if (sd(x) <= 0) {
    stop("Data must have positive variation.")
  }
  
  
  # ----------------------------------------------------------
  # 2. Define negative log-likelihood
  #    Optimize using transformed parameters
  # ----------------------------------------------------------
  
  if (dist == "Gamma") {
    
    p_names <- c("shape", "rate")
    
    initial <- log(c(
      mean(x)^2 / var(x),
      mean(x) / var(x)
    ))
    
    nll_eta <- function(eta) {
      
      par <- exp(eta)
      
      -sum(dgamma(
        x,
        shape = par[1],
        rate = par[2],
        log = TRUE
      ))
    }
    
    
  } else if (dist == "Weibull") {
    
    p_names <- c("shape", "scale")
    
    initial <- log(c(1.2, mean(x)))
    
    nll_eta <- function(eta) {
      
      shape <- exp(eta[1])
      scale <- exp(eta[2])
      
      log_z <- log(x / scale)
      
      log_density <- log(shape) -
        log(scale) +
        (shape - 1) * log_z -
        exp(shape * log_z)
      
      if (any(!is.finite(log_density))) {
        return(Inf)
      }
      
      -sum(log_density)
    }
    
    
  } else if (dist == "Log-Normal") {
    
    p_names <- c("meanlog", "sdlog")
    
    initial <- c(
      mean(log(x)),
      log(sd(log(x)))
    )
    
    nll_eta <- function(eta) {
      
      meanlog <- eta[1]
      sdlog <- exp(eta[2])
      
      -sum(dlnorm(
        x,
        meanlog = meanlog,
        sdlog = sdlog,
        log = TRUE
      ))
    }
    
    
  } else {
    
    p_names <- c("mu", "sigma")
    
    initial <- c(
      mean(x),
      log(sd(x))
    )
    
    nll_eta <- function(eta) {
      
      mu <- eta[1]
      sigma <- exp(eta[2])
      
      -sum(dnorm(
        x,
        mean = mu,
        sd = sigma,
        log = TRUE
      ))
    }
  }
  
  
  # ----------------------------------------------------------
  # 3. Maximum Likelihood Optimization
  # ----------------------------------------------------------
  
  fit <- optim(
    par = initial,
    fn = nll_eta,
    method = "BFGS",
    hessian = TRUE,
    control = list(
      maxit = 10000,
      reltol = 1e-12
    )
  )
  
  if (fit$convergence != 0) {
    stop(paste(
      "Optimization did not converge:",
      fit$message
    ))
  }
  
  
  # ----------------------------------------------------------
  # 4. Transform estimates to original parameter scale
  # ----------------------------------------------------------
  
  if (dist %in% c("Gamma", "Weibull")) {
    
    theta_hat <- exp(fit$par)
    
    jacobian <- diag(theta_hat)
    
  } else if (dist == "Log-Normal") {
    
    theta_hat <- c(
      fit$par[1],
      exp(fit$par[2])
    )
    
    jacobian <- diag(c(1, theta_hat[2]))
    
  } else {
    
    theta_hat <- c(
      fit$par[1],
      exp(fit$par[2])
    )
    
    jacobian <- diag(c(1, theta_hat[2]))
  }
  
  names(theta_hat) <- p_names
  
  
  # ----------------------------------------------------------
  # 5. Maximum Log-Likelihood
  # ----------------------------------------------------------
  
  max_ll <- -fit$value
  
  
  # ----------------------------------------------------------
  # 6. Analytical Score Functions
  # ----------------------------------------------------------
  
  if (dist == "Gamma") {
    
    a <- unname(theta_hat[1])
    b <- unname(theta_hat[2])
    
    score <- c(
      shape = sum(log(x) + log(b) - digamma(a)),
      rate = n * a / b - sum(x)
    )
    
    
  } else if (dist == "Weibull") {
    
    a <- unname(theta_hat[1])
    b <- unname(theta_hat[2])
    
    z <- x / b
    
    score <- c(
      shape = sum(
        1 / a + log(z) - z^a * log(z)
      ),
      
      scale = sum(
        a / b * (z^a - 1)
      )
    )
    
    
  } else if (dist == "Log-Normal") {
    
    mu <- unname(theta_hat[1])
    sigma <- unname(theta_hat[2])
    
    y <- log(x) - mu
    
    score <- c(
      meanlog = sum(y / sigma^2),
      sdlog = sum(-1 / sigma + y^2 / sigma^3)
    )
    
    
  } else {
    
    mu <- unname(theta_hat[1])
    sigma <- unname(theta_hat[2])
    
    y <- x - mu
    
    score <- c(
      mu = sum(y / sigma^2),
      sigma = sum(-1 / sigma + y^2 / sigma^3)
    )
  }
  
  
  # ----------------------------------------------------------
  # 7. Observed Information Matrix
  # ----------------------------------------------------------
  
  hessian_eta <- fit$hessian
  
  eigen_values <- eigen(
    hessian_eta,
    symmetric = TRUE,
    only.values = TRUE
  )$values
  
  if (any(!is.finite(eigen_values)) ||
      min(eigen_values) <= 0) {
    
    stop("Hessian is not positive definite.")
  }
  
  vcov_eta <- solve(hessian_eta)
  
  # Delta method: transform covariance to original scale
  
  vcov_original <- jacobian %*%
    vcov_eta %*%
    t(jacobian)
  
  # Observed information on original parameter scale
  
  observed_info <- solve(vcov_original)
  
  
  # ----------------------------------------------------------
  # 8. Standard Errors
  # ----------------------------------------------------------
  
  se <- sqrt(diag(vcov_original))
  
  names(se) <- p_names
  
  
  # ----------------------------------------------------------
  # 9. Wald 95% Confidence Intervals
  # ----------------------------------------------------------
  
  wald_ci <- cbind(
    Lower = theta_hat - 1.96 * se,
    Upper = theta_hat + 1.96 * se
  )
  
  
  # ----------------------------------------------------------
  # 10. AIC and BIC
  # ----------------------------------------------------------
  
  k <- length(theta_hat)
  
  aic <- 2 * k - 2 * max_ll
  
  bic <- log(n) * k - 2 * max_ll
  
  
  # ----------------------------------------------------------
  # 11. Return Results
  # ----------------------------------------------------------
  
  return(list(
    
    dist = dist,
    
    n_used = n,
    
    convergence = fit$convergence,
    
    message = fit$message,
    
    par = theta_hat,
    
    loglik = max_ll,
    
    score = score,
    
    observed_info = observed_info,
    
    hessian_eta = hessian_eta,
    
    vcov = vcov_original,
    
    se = se,
    
    wald_ci = wald_ci,
    
    aic = aic,
    
    bic = bic,
    
    optimizer = fit
    
  ))
}