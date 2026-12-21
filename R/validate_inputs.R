validate_inputs <- function(
  formula,
  data,
  vars,
  period_width,
  trunc_pct
) {
  # Validation logic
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

  # Validate reserved column names
  reserved_cols <- c(".line", ".prior_treatment", ".tstop", ".event")

  conflicting_cols <- names(data)[
    names(data) %in%
      reserved_cols |
      grepl("^\\.prior_treatment[0-9]+$", names(data))
  ]

  if (length(conflicting_cols) > 0L) {
    stop(
      "Input data contain reserved column names: ",
      paste(conflicting_cols, collapse = ", ")
    )
  }

  # Resolve baseline covariate names
  vars$baseline <- all.vars(formula[[3L]])

  if (length(vars$baseline) == 0L) {
    stop("At least one baseline covariate must be specified.")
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

  # Validate missing values in required columns
  missing_value_cols <- required_cols[
    vapply(
      data[required_cols],
      anyNA,
      logical(1)
    )
  ]

  if (length(missing_value_cols) > 0L) {
    stop(
      "Required columns contain missing values: ",
      paste(missing_value_cols, collapse = ", ")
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

  # Validate missing values in survival response
  if (anyNA(response)) {
    stop("The survival response must not contain missing values.")
  }

  # Validate survival times
  survival_times <- response[, "time"]

  if (any(!is.finite(survival_times) | survival_times <= 0)) {
    stop("Survival times must be positive finite numbers.")
  }

  # Validate within-patient consistency
  patient_rows <- split(
    seq_len(nrow(data)),
    data[[vars$id]],
    drop = TRUE
  )

  patient_vars <- c(
    as.list(data[vars$baseline]),
    list(
      survival_time = response[, "time"],
      survival_status = response[, "status"]
    )
  )

  inconsistent_vars <- names(patient_vars)[
    vapply(
      patient_vars,
      function(x) {
        any(vapply(
          patient_rows,
          function(i) length(unique(x[i])) > 1L,
          logical(1)
        ))
      },
      logical(1)
    )
  ]

  if (length(inconsistent_vars) > 0L) {
    stop(
      "Patient-level variables must be constant within patients: ",
      paste(inconsistent_vars, collapse = ", ")
    )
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

  # Validate unique treatment start times within patients
  if (anyDuplicated(data[c(vars$id, vars$tstart)]) > 0L) {
    stop("Treatment start times must be unique within each patient.")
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

  # Validate treatment timing relative to survival
  if (any(tstart_values >= survival_times)) {
    stop("Treatment start times must precede the observed survival time.")
  }

  if (!is.null(vars$tv_conf) && !is.numeric(data[[vars$tv_conf]])) {
    stop("The time-varying confounder column must be numeric.")
  }

  # Return resolved inputs
  list(
    vars = vars,
    response = response
  )
}
