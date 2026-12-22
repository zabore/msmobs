extract_observed_probabilities <- function(
  probabilities,
  treatment
) {
  # Check positional alignment
  if (length(treatment) != nrow(probabilities)) {
    stop(
      "The number of treatment assignments must equal ",
      "the number of probability matrix rows.",
      call. = FALSE
    )
  }

  # Identify columns corresponding to observed treatments
  columns <- match(
    as.character(treatment),
    colnames(probabilities)
  )

  # Check that all observed treatments are represented
  if (anyNA(columns)) {
    stop(
      "All observed treatments must correspond to ",
      "probability matrix columns.",
      call. = FALSE
    )
  }

  # Extract observed treatment probabilities
  probabilities[
    cbind(seq_len(nrow(probabilities)), columns)
  ]
}
