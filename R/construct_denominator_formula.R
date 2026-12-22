construct_denominator_formula <- function(
  vars,
  line,
  treatment_history
) {
  # Include baseline covariates and optional time-varying confounder
  predictors <- c(vars$baseline, vars$tv_conf)

  # Include prior treatment history
  if (line > 1L) {
    history <- switch(
      treatment_history,
      full = paste0(".prior_treatment", seq_len(line - 1L)),
      previous = ".prior_treatment"
    )

    predictors <- c(predictors, history)
  }

  # Construct treatment assignment formula
  stats::reformulate(
    termlabels = predictors,
    response = vars$treatment
  )
}
