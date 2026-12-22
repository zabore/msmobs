# One-time setup log for msmobs — NOT meant to be re-run as a whole.
# Individual use_* calls (use_package(), use_r(), use_test(), etc.)
# are safe to re-run/repeat; create_package(), use_git(), use_github(),
# and use_github_action() are not.
library(usethis)

# One-time setup to create a new token
git_vaccinate()
create_github_token()
gitcreds::gitcreds_set()

# Create the package skeleton
create_package("C:\\Users\\ZABORE2\\repos\\msmobs")

# Put it under version control and push to GitHub
use_git()
use_github(private = TRUE)

# Set up a directory to save this script
use_directory("dev")
use_build_ignore("dev")

# Create license
use_mit_license("Emily Zabor")

# Documentation workflow
use_roxygen_md()
use_package_doc()
use_readme_rmd()

# Setup testing infrastructure
use_testthat()

# Setup continuous integration - R CMD check and code coverage
use_github_action("check-standard")
usethis::use_github_action("test-coverage")

# Changelog and contribution scaffolding
usethis::use_news_md()
usethis::use_code_of_conduct("emily.zabor@gmail.com")
usethis::use_lifecycle_badge("experimental")

# Check fail without any actual tests, set a placeholder
usethis::use_test("placeholder")

# Adding rlang for easy selection
usethis::use_package("rlang")
usethis::use_package("survival")

## Build basic scaffold

# Model interface
usethis::use_r("msmobs")
usethis::use_test("msmobs")

# S3 methods
usethis::use_r("print")
usethis::use_test("print")
usethis::use_r("summary")
usethis::use_test("summary")
usethis::use_r("plot")
usethis::use_test("plot")

## Establish example data
usethis::use_data_raw("msm_example")
usethis::use_r("data")

## Offload input validation to another script
usethis::use_r("validate_inputs")
usethis::use_test("validate_inputs")

## Create function to prep treatment data (for weighting model)
usethis::use_r("prepare_treatment_data")
usethis::use_test("prepare_treatment_data")

## Create function to validate treatment data
usethis::use_r("validate_treatment_data")
usethis::use_test("validate_treatment_data")

## Add dependency for multinomial logistic
usethis::use_package("nnet")

## Create denominator formulas
usethis::use_r("construct_denominator_formula")
usethis::use_test("construct_denominator_formula")

## Function to compute PPD
usethis::use_r("calculate_ppd")
usethis::use_test("calculate_ppd")

## Extract treatment probabilities
usethis::use_r("predict_treatment_probabilities")
usethis::use_test("predict_treatment_probabilities")

## Fit denominator models
usethis::use_r("fit_denominator_models")
usethis::use_test("fit_denominator_models")

## Derive observed treatment probability
usethis::use_r("extract_observed_probabilities")
usethis::use_test("extract_observed_probabilities")
