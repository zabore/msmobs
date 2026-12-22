#' Fit a marginal structural model
#'
#' Fit a marginal structural model for a right-censored
#' time-to-event outcome using pooled logistic regression.
#'
#' @param formula A formula with a [survival::Surv()] response
#'   and baseline covariates on the right-hand side. Baseline
#'   covariates should be specified as additive variable names
#'   (e.g., `age + comorbidity`). Transformations, interactions,
#'   and other derived covariates should be constructed in
#'   `data` before fitting the model. The package determines
#'   the model-specific formula structure and includes baseline
#'   covariates as main effects where applicable.
#'   Survival times must be measured relative to each patient's
#'   initial treatment assignment. Observed survival times must
#'   be positive and finite.
#' @param data A data frame containing one row per patient per
#'   treatment line. Baseline covariates and survival outcomes
#'   are repeated across treatment lines within each patient.
#'   Consecutive treatment lines may have the same treatment
#'   category. Missing values are not permitted in required columns.
#'   Column names `.line`, `.prior_treatment`, `.tstop`, and
#'   `.event`, as well as names consisting of `.prior_treatment`
#'   followed by one or more digits (e.g., `.prior_treatment1`,
#'   `.prior_treatment2`), are reserved for internal use.
#' @param id Patient identifier column.
#' @param treatment Treatment category column. Must be a factor with
#'   at least two levels. Every treatment category must be represented
#'   at every observed treatment line. The first factor level serves
#'   as the reference category in the treatment assignment models.
#'   A warning is issued if fewer than 10 patients receive a given
#'   treatment at any treatment line.
#' @param tstart Numeric column indicating the start time of each
#'   treatment line relative to the patient's initial treatment
#'   assignment. The first treatment line must start at time zero
#'   for each patient. Times must be expressed in the same units
#'   as the survival outcome. Treatment start times must be
#'   unique within each patient. All treatment start times
#'   must precede the patient's observed survival time.
#' @param tv_conf Optional time-varying confounder column.
#' @param period_width Width of the time intervals used for
#'   pooled logistic regression, in the same units as the
#'   survival outcome. Treatment is assumed to remain constant
#'   within each interval, with treatment changes occurring
#'   within an interval reflected in the subsequent interval.
#' @param stabilizer Method of weight stabilization.
#' @param trunc_pct Percentile to truncate weights at
#' @param treatment_history Specification of prior treatment history
#'   in the weight models. One of `"full"` (default), which includes
#'   separate main effects for treatment assignments at all preceding
#'   treatment lines, or `"previous"`, which includes only the
#'   immediately preceding treatment assignment. The specification
#'   applies to both the denominator and stabilized numerator models.
#'   No treatment history predictors are included at the initial
#'   treatment line.
#'
#' @details
#' Treatment assignment probabilities are estimated separately at
#' each treatment line using multinomial logistic regression.
#' Denominator models include baseline covariates, the current
#' time-varying confounder (if specified), and prior treatment
#' history according to `treatment_history`. A warning is issued
#' if a treatment assignment model does not converge.
#'
#' @returns An object of class `msmobs`.
#'
#' @importFrom survival Surv
#' @export
msmobs <- function(
  formula,
  data,
  id,
  treatment,
  tstart,
  tv_conf = NULL,
  period_width = 1,
  stabilizer = c("unstabilized", "conditional", "marginal"),
  trunc_pct = 0.99,
  treatment_history = c("full", "previous")
) {
  # Capture the model call
  call <- match.call()

  # Resolve configuration
  stabilizer <- match.arg(stabilizer)
  treatment_history <- match.arg(treatment_history)

  # Resolve column references
  vars <- list(
    id = rlang::as_name(rlang::ensym(id)),
    treatment = rlang::as_name(rlang::ensym(treatment)),
    tstart = rlang::as_name(rlang::ensym(tstart)),
    tv_conf = rlang::enexpr(tv_conf)
  )

  if (!is.null(vars$tv_conf)) {
    vars$tv_conf <- rlang::as_name(vars$tv_conf)
  }

  # Validate inputs
  validated <- validate_inputs(
    formula = formula,
    data = data,
    vars = vars,
    period_width = period_width,
    trunc_pct = trunc_pct
  )

  vars <- validated$vars
  response <- validated$response

  # Prepare treatment-line dataset
  treatment_data <- prepare_treatment_data(
    data = data,
    vars = vars,
    response = response
  )

  # Validate treatment-line dataset
  validate_treatment_data(
    data = treatment_data,
    vars = vars
  )

  # Fit denominator models
  denominator_models <- fit_denominator_models(
    data = treatment_data,
    vars = vars,
    treatment_history = treatment_history
  )

  # Extract observed denominator probabilities
  denominator <- extract_observed_probabilities(
    probabilities = denominator_models$probabilities,
    treatment = treatment_data[[vars$treatment]]
  )

  # Estimate weights

  # Fit outcome model

  # Construct results

  # Return model object
  structure(
    list(
      call = call,
      formula = formula,
      treatment_data = treatment_data,
      denominator_models = denominator_models,
      denominator = denominator,
      coefficients = NULL,
      conf.int = NULL
    ),
    class = "msmobs"
  )
}
