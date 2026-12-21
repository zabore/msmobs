validate_treatment_data <- function(data, vars) {
  # Count patients by treatment line and treatment category
  counts <- table(data$.line, data[[vars$treatment]])

  # Identify unrepresented treatment categories
  missing_groups <- which(counts == 0L, arr.ind = TRUE)

  if (nrow(missing_groups) > 0L) {
    groups <- paste0(
      "Line ",
      rownames(counts)[missing_groups[, 1L]],
      ", treatment ",
      colnames(counts)[missing_groups[, 2L]]
    )

    stop(
      "Every treatment category must be represented at every treatment line. ",
      "Missing treatment groups:\n  ",
      paste(groups, collapse = "\n  "),
      call. = FALSE
    )
  }

  # Identify treatment groups with small sample sizes
  sparse_groups <- which(counts < 10L, arr.ind = TRUE)

  if (nrow(sparse_groups) > 0L) {
    groups <- paste0(
      "Line ",
      rownames(counts)[sparse_groups[, 1L]],
      ", treatment ",
      colnames(counts)[sparse_groups[, 2L]],
      ": ",
      counts[sparse_groups],
      " patients"
    )

    warning(
      "Fewer than 10 patients in the following treatment groups:\n  ",
      paste(groups, collapse = "\n  "),
      call. = FALSE
    )
  }

  invisible(NULL)
}
