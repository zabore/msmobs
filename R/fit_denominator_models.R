fit_denominator_models <- function(
  data,
  vars,
  treatment_history
) {
  # Identify treatment lines and categories
  lines <- sort(unique(data$.line))
  treatments <- levels(data[[vars$treatment]])

  # Initialize model storage
  models <- vector("list", length(lines))
  names(models) <- as.character(lines)

  # Initialize probability matrix
  probabilities <- matrix(
    NA_real_,
    nrow = nrow(data),
    ncol = length(treatments),
    dimnames = list(NULL, treatments)
  )

  # Initialize diagnostic storage
  ppd <- vector("list", length(lines))

  convergence <- data.frame(
    .line = lines,
    convergence = NA_integer_
  )

  # Fit a separate model at each treatment line
  for (i in seq_along(lines)) {
    k <- lines[i]

    # Subset treatment data
    rows <- which(data$.line == k)
    d <- data[rows, , drop = FALSE]

    # Construct denominator formula
    formula <- construct_denominator_formula(
      vars = vars,
      line = k,
      treatment_history = treatment_history
    )

    # Fit treatment assignment model
    model <- nnet::multinom(
      formula = formula,
      data = d,
      trace = FALSE,
      model = TRUE,
      na.action = stats::na.fail
    )

    # Check fitted treatment categories
    if (!identical(model$lev, treatments)) {
      stop(
        "Fitted treatment categories do not match the expected ",
        "categories at treatment line ",
        k,
        ".",
        call. = FALSE
      )
    }

    # Record convergence status
    convergence$convergence[i] <- model$convergence

    if (model$convergence != 0L) {
      warning(
        "Denominator model did not converge at treatment line ",
        k,
        ".",
        call. = FALSE
      )
    }

    # Retain fitted model
    models[[i]] <- model

    # Calculate PPD diagnostics
    ppd[[i]] <- data.frame(
      .line = k,
      calculate_ppd(model)
    )

    # Predict treatment probabilities
    probabilities[rows, ] <-
      predict_treatment_probabilities(model, d)
  }

  # Combine PPD diagnostics across treatment lines
  ppd <- do.call(rbind, ppd)
  rownames(ppd) <- NULL

  # Return denominator model results
  list(
    models = models,
    probabilities = probabilities,
    ppd = ppd,
    convergence = convergence
  )
}
