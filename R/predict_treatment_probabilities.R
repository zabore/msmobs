predict_treatment_probabilities <- function(model, data) {
  # Generate treatment assignment probabilities
  probs <- stats::predict(
    model,
    newdata = data,
    type = "probs"
  )

  # Identify treatment categories
  levels <- model$lev

  # Reconstruct probabilities for binary treatments
  if (length(levels) == 2L) {
    probs <- cbind(1 - probs, probs)
  } else if (is.null(dim(probs))) {
    # Restore matrix dimensions for a single multinomial prediction
    probs <- matrix(probs, nrow = 1L)
  }

  # Assign treatment category names
  colnames(probs) <- levels

  probs
}
