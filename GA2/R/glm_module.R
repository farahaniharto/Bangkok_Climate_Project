# GA2 Module 2: Generalized Linear Models (GLM)
# Initial model-fitting helper. Final family/link selection must be justified
# with response characteristics and diagnostics in the report.

fit_ga2_glm <- function(data, response, predictors = c("Season", "Year"),
                        family_name = c("gaussian", "poisson", "Gamma"),
                        link = NULL) {
  family_name <- match.arg(family_name)

  needed <- unique(c(response, predictors))
  missing_cols <- setdiff(needed, names(data))
  if (length(missing_cols)) {
    stop("Columns not found: ", paste(missing_cols, collapse = ", "))
  }

  model_data <- data[, needed, drop = FALSE]
  model_data <- model_data[stats::complete.cases(model_data), , drop = FALSE]

  if (!is.numeric(model_data[[response]])) {
    stop("The response variable must be numeric.")
  }

  if (family_name %in% c("poisson", "Gamma") &&
      any(model_data[[response]] < 0, na.rm = TRUE)) {
    stop(family_name, " GLM requires a non-negative response.")
  }

  if (family_name == "Gamma" && any(model_data[[response]] <= 0, na.rm = TRUE)) {
    stop("Gamma GLM requires strictly positive response values.")
  }

  if (family_name == "poisson" &&
      any(abs(model_data[[response]] - round(model_data[[response]])) > 1e-8)) {
    stop("Poisson GLM requires count-valued response data.")
  }

  if (is.null(link)) {
    link <- switch(
      family_name,
      gaussian = "identity",
      poisson = "log",
      Gamma = "log"
    )
  }

  fam <- switch(
    family_name,
    gaussian = stats::gaussian(link = link),
    poisson = stats::poisson(link = link),
    Gamma = stats::Gamma(link = link)
  )

  formula <- stats::reformulate(predictors, response = response)
  fit <- stats::glm(formula, data = model_data, family = fam)

  list(
    fit = fit,
    coefficients = summary(fit)$coefficients,
    deviance = stats::deviance(fit),
    null_deviance = fit$null.deviance,
    AIC = stats::AIC(fit),
    BIC = stats::BIC(fit),
    dispersion = summary(fit)$dispersion,
    data = model_data
  )
}

ga2_glm_diagnostics <- function(fit) {
  if (!inherits(fit, "glm")) stop("Input must be a fitted glm object.")

  data.frame(
    fitted = stats::fitted(fit),
    response_residual = stats::residuals(fit, type = "response"),
    pearson_residual = stats::residuals(fit, type = "pearson"),
    deviance_residual = stats::residuals(fit, type = "deviance"),
    leverage = stats::hatvalues(fit),
    cooks_distance = stats::cooks.distance(fit)
  )
}
