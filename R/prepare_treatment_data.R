prepare_treatment_data <- function(data, vars, response) {
  # Order observations chronologically within patients
  row_order <- order(
    data[[vars$id]],
    data[[vars$tstart]]
  )

  data <- data[row_order, , drop = FALSE]
  response <- response[row_order, , drop = FALSE]

  # Identify rows belonging to each patient
  patient_rows <- split(
    seq_len(nrow(data)),
    data[[vars$id]],
    drop = TRUE
  )

  # Initialize treatment history variables
  data$.line <- integer(nrow(data))
  data$.prior_treatment <- data[[vars$treatment]][
    rep(NA_integer_, nrow(data))
  ]

  # Derive treatment history within patients
  for (i in patient_rows) {
    data$.line[i] <- seq_along(i)

    data$.prior_treatment[i] <- data[[vars$treatment]][
      c(NA_integer_, i[-length(i)])
    ]
  }

  # Return treatment-line dataset
  data
}
