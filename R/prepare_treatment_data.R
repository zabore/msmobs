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

  # Extract time variables
  tstart_values <- data[[vars$tstart]]
  survival_times <- response[, "time"]
  survival_status <- response[, "status"]

  # Initialize treatment history variables
  data$.line <- integer(nrow(data))
  data$.prior_treatment <- data[[vars$treatment]][
    rep(NA_integer_, nrow(data))
  ]
  data$.tstop <- numeric(nrow(data))
  data$.event <- integer(nrow(data))

  # Derive treatment history within patients
  for (i in patient_rows) {
    # Treatment history
    data$.line[i] <- seq_along(i)

    data$.prior_treatment[i] <- data[[vars$treatment]][
      c(NA_integer_, i[-length(i)])
    ]

    # Treatment interval information
    last_row <- i[length(i)]

    data$.tstop[i] <- c(
      tstart_values[i[-1L]],
      survival_times[last_row]
    )

    data$.event[last_row] <- as.integer(
      survival_status[last_row]
    )
  }

  # Return treatment-line dataset
  data
}
