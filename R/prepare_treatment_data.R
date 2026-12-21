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

  # Initialize full treatment history variables
  max_lines <- max(lengths(patient_rows))

  history_cols <- character(max_lines - 1L)

  for (k in seq_along(history_cols)) {
    history_cols[k] <- paste0(".prior_treatment", k)

    data[[history_cols[k]]] <- data[[vars$treatment]][
      rep(NA_integer_, nrow(data))
    ]
  }

  # Derive treatment history within patients
  for (i in patient_rows) {
    # Treatment history
    data$.line[i] <- seq_along(i)

    data$.prior_treatment[i] <- data[[vars$treatment]][
      c(NA_integer_, i[-length(i)])
    ]

    # Full prior treatment history
    for (k in seq_len(length(i) - 1L)) {
      data[[history_cols[k]]][i[seq.int(k + 1L, length(i))]] <-
        data[[vars$treatment]][i[k]]
    }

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
