# Compares located errors with an exhaustive search, see helper-reference.R. This takes too long for
# CRAN, where only a few records are compared: see test-reference.R
skip_on_cran()
skip_if_not_installed("highs")
describe_optimal("highs")
