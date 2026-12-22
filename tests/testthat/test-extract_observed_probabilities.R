p <- matrix(
  c(
    0.2,
    0.3,
    0.5,
    0.4,
    0.4,
    0.2,
    0.1,
    0.7,
    0.2,
    0.6,
    0.1,
    0.3
  ),
  nrow = 4L,
  byrow = TRUE,
  dimnames = list(NULL, c("A", "B", "C"))
)

trt <- factor(
  c("C", "A", "B", "C"),
  levels = c("A", "B", "C")
)

test_that("observed multinomial probabilities are extracted correctly", {
  result <- extract_observed_probabilities(p, trt)

  expect_identical(result, c(0.5, 0.4, 0.7, 0.3))
})

test_that("extraction is independent of treatment factor level ordering", {
  t <- stats::relevel(trt, ref = "C")

  result <- extract_observed_probabilities(p, t)

  expect_identical(result, c(0.5, 0.4, 0.7, 0.3))
})

test_that("extraction is independent of probability column ordering", {
  m <- p[, c("C", "A", "B"), drop = FALSE]

  result <- extract_observed_probabilities(m, trt)

  expect_identical(result, c(0.5, 0.4, 0.7, 0.3))
})

test_that("observed binary probabilities are extracted correctly", {
  m <- matrix(
    c(
      0.2,
      0.8,
      0.6,
      0.4,
      0.7,
      0.3
    ),
    nrow = 3L,
    byrow = TRUE,
    dimnames = list(NULL, c("A", "B"))
  )

  t <- factor(c("B", "A", "B"))

  result <- extract_observed_probabilities(m, t)

  expect_identical(result, c(0.8, 0.6, 0.3))
})

test_that("character treatment assignments are supported", {
  result <- extract_observed_probabilities(
    p,
    as.character(trt)
  )

  expect_identical(result, c(0.5, 0.4, 0.7, 0.3))
})

test_that("a single observed probability is extracted correctly", {
  result <- extract_observed_probabilities(
    p[1L, , drop = FALSE],
    trt[1L]
  )

  expect_identical(result, 0.5)
})

test_that("extraction respects observation ordering", {
  rows <- c(4L, 2L, 1L, 3L)

  result <- extract_observed_probabilities(
    p[rows, , drop = FALSE],
    trt[rows]
  )

  expect_identical(result, c(0.3, 0.4, 0.5, 0.7))
})

test_that("mismatched treatment vector lengths are rejected", {
  expect_error(
    extract_observed_probabilities(p, trt[-1L]),
    "The number of treatment assignments must equal"
  )

  expect_error(
    extract_observed_probabilities(p, c(as.character(trt), "A")),
    "The number of treatment assignments must equal"
  )
})

test_that("unrecognized treatment categories are rejected", {
  expect_error(
    extract_observed_probabilities(p, c("C", "A", "B", "D")),
    "All observed treatments must correspond to"
  )
})

test_that("missing treatment assignments are rejected", {
  t <- trt
  t[1L] <- NA

  expect_error(
    extract_observed_probabilities(p, t),
    "All observed treatments must correspond to"
  )
})
