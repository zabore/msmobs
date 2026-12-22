calculate_ppd <- function(model) {
  # Count patients by treatment category in the fitted sample
  counts <- table(stats::model.response(model$model))

  # Count design matrix columns
  df <- length(model$coefnames)

  # Calculate patients per degree of freedom
  data.frame(
    treatment = names(counts),
    n = as.integer(counts),
    df = df,
    ppd = as.numeric(counts) / df
  )
}
