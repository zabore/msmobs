#' Fit a marginal structural model
#'
#' Fit a marginal structural model for a right-censored
#' time-to-event outcome using pooled logistic regression.
#'
#' @param formula A formula with a [survival::Surv()] response
#'   and baseline covariates on the right-hand side. Survival
#'   times must be measured relative to each patient's initial
#'   treatment assignment.
#' @param data A data frame containing one row per patient per
#'   treatment line. Baseline covariates and survival outcomes
#'   are repeated across treatment lines within each patient.
#'   Consecutive treatment lines may have the same treatment
#'   category.
#' @param id Patient identifier column.
#' @param treatment Treatment category column.
#' @param tstart Numeric column indicating the start time of each
#'   treatment line relative to the patient's initial treatment
#'   assignment. The first treatment line must start at time zero
#'   for each patient. Times must be expressed in the same units
#'   as the survival outcome.
#' @param tv_conf Optional time-varying confounder column.
#' @param period_width Width of the time intervals used for
#'   pooled logistic regression, in the same units as the
#'   survival outcome. Treatment is assumed to remain constant
#'   within each interval, with treatment changes occurring
#'   within an interval reflected in the subsequent interval.
#' @param stabilizer Method of weight stabilization.
#' @param trunc_pct Percentile to truncate weights at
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
  trunc_pct = 0.99
) {
  # Capture the model call
  call <- match.call()

  # Resolve configuration
  stabilizer <- match.arg(stabilizer)

  if (
    !is.numeric(trunc_pct) ||
      length(trunc_pct) != 1L ||
      is.na(trunc_pct) ||
      trunc_pct < 0 ||
      trunc_pct > 1
  ) {
    stop("`trunc_pct` must be a percentile between 0 and 1.")
  }

  if (
    !is.numeric(period_width) ||
      length(period_width) != 1L ||
      !is.finite(period_width) ||
      period_width <= 0
  ) {
    stop("`period_width` must be a positive finite number.")
  }

  # Resolve formula
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("`formula` must be a two-sided formula.")
  }

  # Resolve data
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.")
  }

  # Resolve baseline covariate names
  baseline_covs <- all.vars(formula[[3L]])

  if (length(baseline_covs) == 0L) {
    stop("At least one baseline covariate must be specified.")
  }

  # Resolve column references
  vars <- list(
    id = rlang::as_name(rlang::ensym(id)),
    treatment = rlang::as_name(rlang::ensym(treatment)),
    tstart = rlang::as_name(rlang::ensym(tstart)),
    tv_conf = rlang::enexpr(tv_conf),
    baseline = baseline_covs
  )

  if (!is.null(vars$tv_conf)) {
    vars$tv_conf <- rlang::as_name(vars$tv_conf)
  }

  # Validate required columns
  required_cols <- unique(c(
    unlist(vars, use.names = FALSE),
    all.vars(formula[[2L]])
  ))

  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0L) {
    stop(
      "Required columns not found in `data`: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  # Validate survival outcome
  response <- eval(
    formula[[2L]],
    envir = data,
    enclos = environment(formula)
  )

  if (!inherits(response, "Surv")) {
    stop("The left-hand side of `formula` must be a Surv object.")
  }

  if (!identical(attr(response, "type"), "right")) {
    stop("Only right-censored survival outcomes are supported.")
  }

  # Check types / data formats
  if (!is.factor(data[[vars$treatment]])) {
    stop("The treatment column must be a factor.")
  }

  if (nlevels(data[[vars$treatment]]) < 2L) {
    stop("The treatment factor must have at least two levels.")
  }

  tstart_values <- data[[vars$tstart]]

  if (
    !is.numeric(tstart_values) ||
      any(!is.finite(tstart_values)) ||
      any(tstart_values < 0)
  ) {
    stop(
      "The treatment start time column must contain nonnegative finite numbers."
    )
  }

  # Validate patient-specific time origins
  initial_tstart <- tapply(
    tstart_values,
    data[[vars$id]],
    min
  )

  if (any(initial_tstart != 0, na.rm = TRUE)) {
    stop("The first treatment line must start at time zero for each patient.")
  }

  if (!is.null(vars$tv_conf) && !is.numeric(data[[vars$tv_conf]])) {
    stop("The time-varying confounder column must be numeric.")
  }

  # Process inputs

  # Construct analytical datasets

  # Estimate weights

  # Fit outcome model

  # Construct results

  # Return model object
  structure(
    list(
      call = call,
      formula = formula,
      coefficients = NULL,
      conf.int = NULL
    ),
    class = "msmobs"
  )
}
