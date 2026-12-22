vars <- list(
  id = "id",
  treatment = "treatment",
  tstart = "tstart",
  baseline = c("age", "comorbidity"),
  tv_conf = "L"
)

dat <- prepare_treatment_data(
  data = msm_example,
  vars = vars,
  response = with(msm_example, survival::Surv(time, status))
)

denom_full <- fit_denominator_models(
  data = dat,
  vars = vars,
  treatment_history = "full"
)

test_that("denominator fitting returns the expected components", {
  expect_identical(
    names(denom_full),
    c("models", "probabilities", "ppd", "convergence")
  )

  expect_identical(names(denom_full$models), c("1", "2", "3"))

  for (model in denom_full$models) {
    expect_s3_class(model, "multinom")
    expect_s3_class(model$model, "data.frame")
  }

  expect_identical(dim(denom_full$probabilities), c(817L, 3L))
  expect_identical(dim(denom_full$ppd), c(9L, 5L))
  expect_identical(dim(denom_full$convergence), c(3L, 2L))
})

test_that("each denominator model uses the appropriate treatment line", {
  for (k in 1:3) {
    rows <- which(dat$.line == k)
    model <- denom_full$models[[as.character(k)]]

    expect_equal(nrow(model$model), length(rows))

    expect_identical(
      unname(stats::model.response(model$model)),
      dat$treatment[rows]
    )

    expect_equal(
      model$model$age,
      dat$age[rows]
    )

    expect_equal(
      model$model$L,
      dat$L[rows]
    )
  }
})

test_that("combined denominator probabilities are valid", {
  p <- denom_full$probabilities

  expect_true(is.matrix(p))
  expect_identical(colnames(p), levels(dat$treatment))
  expect_false(anyNA(p))
  expect_true(all(p >= 0 & p <= 1))
  expect_equal(rowSums(p), rep(1, nrow(dat)))
})

test_that("denominator probabilities align with treatment data rows", {
  for (k in 1:3) {
    rows <- which(dat$.line == k)

    expected <- predict_treatment_probabilities(
      denom_full$models[[as.character(k)]],
      dat[rows, , drop = FALSE]
    )

    expect_equal(
      unname(denom_full$probabilities[rows, , drop = FALSE]),
      unname(expected)
    )
  }
})

test_that("PPD diagnostics are assembled correctly across lines", {
  expected <- data.frame(
    .line = rep(1:3, each = 3L),
    treatment = rep(c("A", "B", "C"), times = 3L),
    n = c(196L, 165L, 139L, 78L, 87L, 51L, 44L, 33L, 24L),
    df = rep(c(4L, 6L, 8L), each = 3L)
  )

  expected$ppd <- expected$n / expected$df

  expect_equal(denom_full$ppd, expected)
})

test_that("convergence diagnostics agree with fitted models", {
  expected <- vapply(
    denom_full$models,
    function(model) as.integer(model$convergence),
    integer(1L)
  )

  expect_identical(denom_full$convergence$.line, 1:3)

  expect_equal(
    denom_full$convergence$convergence,
    unname(expected)
  )
})

test_that("previous treatment history is respected across lines", {
  result <- fit_denominator_models(
    data = dat,
    vars = vars,
    treatment_history = "previous"
  )

  expect_equal(
    result$ppd$df,
    rep(c(4L, 6L, 6L), each = 3L)
  )

  rows <- which(dat$.line <= 2L)

  expect_equal(
    result$probabilities[rows, , drop = FALSE],
    denom_full$probabilities[rows, , drop = FALSE]
  )

  expect_identical(
    attr(result$models[["3"]]$terms, "term.labels"),
    c("age", "comorbidity", "L", ".prior_treatment")
  )
})

test_that("denominator models can omit a time-varying confounder", {
  v <- vars
  v$tv_conf <- NULL

  result <- fit_denominator_models(
    data = dat,
    vars = v,
    treatment_history = "full"
  )

  expect_equal(
    result$ppd$df,
    rep(c(3L, 5L, 7L), each = 3L)
  )

  for (model in result$models) {
    expect_false("L" %in% attr(model$terms, "term.labels"))
  }

  expect_identical(dim(result$probabilities), c(817L, 3L))
  expect_false(anyNA(result$probabilities))
})

test_that("binary denominator models are fitted across treatment lines", {
  d <- msm_example

  d$treatment <- factor(
    ifelse(d$treatment == "A", "A", "B"),
    levels = c("A", "B")
  )

  d <- prepare_treatment_data(
    data = d,
    vars = vars,
    response = with(d, survival::Surv(time, status))
  )

  result <- fit_denominator_models(
    data = d,
    vars = vars,
    treatment_history = "full"
  )

  expect_identical(dim(result$probabilities), c(817L, 2L))
  expect_identical(colnames(result$probabilities), c("A", "B"))
  expect_false(anyNA(result$probabilities))

  expect_equal(
    rowSums(result$probabilities),
    rep(1, nrow(d))
  )

  expect_equal(
    result$ppd$df,
    rep(c(4L, 5L, 6L), each = 2L)
  )

  for (k in 1:3) {
    rows <- which(d$.line == k)

    expected <- predict_treatment_probabilities(
      result$models[[as.character(k)]],
      d[rows, , drop = FALSE]
    )

    expect_equal(
      unname(result$probabilities[rows, , drop = FALSE]),
      unname(expected)
    )
  }
})

test_that("denominator fitting supports a single treatment line", {
  d <- dat[dat$.line == 1L, , drop = FALSE]

  result <- fit_denominator_models(
    data = d,
    vars = vars,
    treatment_history = "full"
  )

  expect_identical(names(result$models), "1")
  expect_identical(dim(result$probabilities), c(500L, 3L))
  expect_identical(dim(result$ppd), c(3L, 5L))
  expect_identical(dim(result$convergence), c(1L, 2L))

  expect_equal(
    result$probabilities,
    denom_full$probabilities[dat$.line == 1L, , drop = FALSE]
  )
})

test_that("denominator probabilities respect input row ordering", {
  rows <- rev(seq_len(nrow(dat)))

  result <- fit_denominator_models(
    data = dat[rows, , drop = FALSE],
    vars = vars,
    treatment_history = "full"
  )

  expect_equal(
    result$probabilities,
    denom_full$probabilities[rows, , drop = FALSE],
    tolerance = 1e-6
  )
})
