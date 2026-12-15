## code to prepare `msm_example` dataset goes here

# Generate the msmobs example dataset ------------------------------------------
#
# Simulate an observational cohort with sequential treatment assignment,
# baseline confounding, time-varying confounding, and a right-censored
# survival outcome.
#
# This is a simplified adaptation of the simulation mechanism used in
# the methodological study underlying msmobs.
#
# All follow-up times are measured in months.

set.seed(123)

# Simulation settings ----------------------------------------------------------

n <- 500L
max_lines <- 3L
treatments <- c("A", "B", "C")

# Patient-level characteristics ------------------------------------------------

patients <- data.frame(
  id = seq_len(n),
  age = round(rnorm(n, mean = 60, sd = 10)),
  comorbidity = rbinom(n, size = 1, prob = 0.3),
  L = rnorm(n),
  censor_time = pmin(rexp(n, rate = 0.02), 36)
)

# Sequential treatment and survival simulation ---------------------------------

histories <- vector("list", n)

for (i in seq_len(n)) {
  # Initialize patient characteristics
  age <- patients$age[i]
  age_std <- (age - 60) / 10
  comorbidity <- patients$comorbidity[i]
  L <- patients$L[i]
  censor_time <- patients$censor_time[i]

  # Initialize treatment history
  tstart <- 0
  n_B <- 0L
  n_C <- 0L

  records <- vector("list", max_lines)

  for (k in seq_len(max_lines)) {
    # 1. Assign treatment -------------------------------------------------------
    #
    # Treatment probabilities depend on baseline covariates,
    # the current confounder, and prior treatment history.
    # Treatment A is the reference category.

    eta <- c(
      A = 0,
      B = -0.2 +
        0.3 * age_std +
        0.4 * comorbidity +
        0.5 * L +
        0.3 * n_B,
      C = -0.4 -
        0.2 * age_std +
        0.5 * comorbidity +
        0.6 * L +
        0.3 * n_C
    )

    probabilities <- exp(eta) / sum(exp(eta))

    treatment <- sample(
      treatments,
      size = 1,
      prob = probabilities
    )

    # Record the observed treatment assignment
    records[[k]] <- data.frame(
      id = i,
      age = age,
      comorbidity = comorbidity,
      treatment = treatment,
      tstart = tstart,
      L = L
    )

    # Update cumulative treatment history
    n_B <- n_B + as.integer(treatment == "B")
    n_C <- n_C + as.integer(treatment == "C")

    # 2. Generate a potential event time ----------------------------------------
    #
    # The event hazard depends on baseline covariates,
    # current treatment, and the current confounder.

    log_hazard <- log(0.025) +
      0.3 * age_std +
      0.5 * comorbidity +
      0.4 * L -
      0.3 * as.integer(treatment == "B") -
      0.5 * as.integer(treatment == "C")

    event_time <- tstart +
      rexp(
        1,
        rate = exp(log_hazard)
      )

    # 3. Generate a potential next treatment decision ---------------------------
    #
    # Treatment line durations vary across patients.
    # No further treatment decisions occur after the final line.

    next_start <- if (k < max_lines) {
      tstart + runif(1, min = 3, max = 9)
    } else {
      Inf
    }

    # 4. Resolve the survival outcome -------------------------------------------
    #
    # If death or censoring occurs before the next treatment
    # decision, the patient's observed history is complete.

    if (min(event_time, censor_time) <= next_start) {
      time <- min(event_time, censor_time)
      status <- as.integer(event_time <= censor_time)

      break
    }

    # 5. Update the time-varying confounder --------------------------------------
    #
    # The next confounder value depends on its previous value
    # and the treatment received during the current line.

    L_next <- 0.6 *
      L -
      0.4 * as.integer(treatment == "B") -
      0.7 * as.integer(treatment == "C") +
      rnorm(1, mean = 0, sd = 0.7)

    # 6. Determine whether another treatment decision occurs ---------------------
    #
    # Patients with higher confounder values are more likely
    # to proceed to another treatment decision.
    #
    # Otherwise, they remain on their current treatment
    # until death or censoring.

    p_continue <- plogis(0.5 + 0.4 * L_next)

    if (runif(1) > p_continue) {
      time <- min(event_time, censor_time)
      status <- as.integer(event_time <= censor_time)

      break
    }

    # Advance to the next treatment line
    tstart <- next_start
    L <- L_next
  }

  # Assemble the patient's observed treatment history
  history <- do.call(rbind, records)

  # Attach the patient-level survival outcome to every row
  history$time <- time
  history$status <- status

  histories[[i]] <- history
}

# Assemble the analytical dataset ----------------------------------------------

msm_example <- do.call(rbind, histories)

msm_example$treatment <- factor(
  msm_example$treatment,
  levels = treatments
)

msm_example$comorbidity <- factor(
  msm_example$comorbidity,
  levels = c(0, 1),
  labels = c("No", "Yes")
)

msm_example <- msm_example[, c(
  "id",
  "time",
  "status",
  "age",
  "comorbidity",
  "treatment",
  "tstart",
  "L"
)]

rownames(msm_example) <- NULL

# Save the example dataset -----------------------------------------------------
usethis::use_data(msm_example, overwrite = TRUE)
