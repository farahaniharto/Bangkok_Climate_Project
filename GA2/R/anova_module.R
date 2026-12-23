# GA2 Module 1: Hypothesis Testing and ANOVA
# Farahani – initial reusable analysis functions

run_oneway_anova <- function(data, response, group = "Season") {
  if (!all(c(response, group) %in% names(data))) {
    stop("Selected response or grouping variable is not available.")
  }

  analysis_data <- data[, c(response, group)]
  names(analysis_data) <- c("response", "group")
  analysis_data <- analysis_data[complete.cases(analysis_data), ]
  analysis_data$group <- droplevels(as.factor(analysis_data$group))

  if (nlevels(analysis_data$group) < 2L) {
    stop("At least two non-empty groups are required.")
  }

  group_sizes <- table(analysis_data$group)
  if (any(group_sizes < 2L)) {
    stop("Each group must contain at least two observations.")
  }

  fit <- stats::aov(response ~ group, data = analysis_data)
  model_summary <- summary(fit)[[1]]
  residuals_fit <- stats::residuals(fit)

  shapiro_result <- if (length(residuals_fit) >= 3L &&
                        length(residuals_fit) <= 5000L) {
    stats::shapiro.test(residuals_fit)
  } else {
    NULL
  }

  bartlett_result <- tryCatch(
    stats::bartlett.test(response ~ group, data = analysis_data),
    error = function(e) NULL
  )

  posthoc <- if (nlevels(analysis_data$group) >= 3L) {
    stats::TukeyHSD(fit)
  } else {
    NULL
  }

  list(
    data = analysis_data,
    fit = fit,
    anova_table = model_summary,
    group_summary = do.call(
      rbind,
      lapply(split(analysis_data$response, analysis_data$group), function(x) {
        c(n = length(x), mean = mean(x), sd = stats::sd(x), median = stats::median(x))
      })
    ),
    shapiro = shapiro_result,
    bartlett = bartlett_result,
    tukey = posthoc
  )
}
