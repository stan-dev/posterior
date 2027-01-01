test_that("summarise_draws works correctly", {
  x <- as_draws_df(example_draws())
  sum_x <- summarise_draws(x)
  expect_true(all(default_convergence_measures() %in% names(sum_x)))
  expect_true(all(c("q5", "q95") %in% names(sum_x)))
  expect_equal(sum_x$variable, variables(x))
  expect_equal(mean(x$mu), as.numeric(sum_x$mean[sum_x$variable == "mu"]))

  sum_x <- summarise_draws(x, mean, median)
  expect_true(all(c("mean", "median") %in% names(sum_x)))

  sum_x <- summarise_draws(x, default_mcse_measures())
  expect_true(all(c("mcse_q5", "mcse_q95") %in% names(sum_x)))

  sum_x <- summarise_draws(x, ~quantile(.x, probs = c(0.4, 0.6)))
  expect_true(all(c("40%", "60%") %in% names(sum_x)))

  x[1, 1] <- NA
  sum_x <- summarise_draws(x)
  expect_true(is.na(sum_x[1, "q5"]))
  expect_true(all(c("q5", "q95") %in% names(sum_x)))
})

test_that("aliases of summarise_draws work", {
  x <- as_draws_array(example_draws())
  sum_x <- summarise_draws(x)
  sum_x2 <- summarize_draws(x)
  expect_equal(sum_x, sum_x2)
  sum_x3 <- summary(x)
  expect_equal(sum_x, sum_x3)
})

test_that("summarise_draws errors if name 'variable' is used", {
  x <- example_draws()
  variable <- function(x) mean(x)
  expect_error(
    summarise_draws(x, "variable"),
    "Name 'variable' is reserved in 'summarise_draws'"
  )
})

test_that("summarise_draws default method works", {
  expect_identical(
    summarise_draws(matrix(1:20, 10, 2)),
    summarise_draws(as_draws_matrix(matrix(1:20, 10, 2)))
  )
})

test_that("summarise_draws doesn't error for empty draws", {
  expect_identical(
    summarise_draws(empty_draws_array()),
    empty_draws_summary()
  )
})

test_that("summarise_draws and summary work for rvars", {
  d <- as_draws_rvars(example_draws())
  d_theta <- draws_rvars(x = d$theta)
  names(d_theta) <- "d$theta"
  ref <- summarise_draws(d_theta)

  expect_identical(summarise_draws(d$theta), ref)
  expect_identical(summary(d$theta), ref)
})

test_that("summarise_draws warns if all variable names are reserved", {
  x <- subset_draws(as_draws_df(example_draws()), variable = "mu")
  variables(x) <- ".log_weight"
  expect_warning(summarize_draws(x), "no variables with unreserved names")
})

test_that("summarise_draws supports tibble::set_num_opts correctly", {
  x <- example_draws()
  expect_output(
    print(summarise_draws(x, .num_args = list(sigfig = 2, notation="dec"))),
    "mu\\s+4.2\\s+"
  )
})

test_that("summarise_draws errors for invalid cores specification", {
  x <- example_draws()
  expect_error(
    summarise_draws(x, .cores = -1),
    "'.cores' must be a positive integer"
  )
  expect_error(
    summarise_draws(x, .cores = NULL),
    "Cannot coerce '.cores' to a single integer value"
  )
})


test_that("summarise_draws works with variance()", {
  draws_array <- as_draws_array(example_draws())
  draws_matrix <- as_draws_matrix(draws_array)
  draws_df <- as_draws_df(draws_array)
  draws_list <- as_draws_list(draws_array)
  draws_rvars <- as_draws_rvars(draws_array)

  ref <- data.frame(
    variable = variables(draws_array),
    variance = as.vector(
      apply(draws_array, 3, function(x) var(as.vector(x)))
    ),
    stringsAsFactors = FALSE
  )
  class(ref) <- posterior:::class_draws_summary()
  attr(ref, "num_args") <- list()

  expect_equal(summarise_draws(draws_array, variance), ref)
  expect_equal(summarise_draws(draws_matrix, variance), ref)
  expect_equal(summarise_draws(draws_df, variance), ref)
  expect_equal(summarise_draws(draws_list, variance), ref)
  expect_equal(summarise_draws(draws_rvars, variance), ref)

  # for consistency, draws_matrix and draws_array
  # have the same implementation of variance()
  expect_equal(variance(draws_array), var(as.vector(draws_array)))
  expect_equal(variance(draws_matrix), var(as.vector(draws_matrix)))
})


test_that("draws summaries can be converted to data frames", {
  draws_matrix <- as_draws_matrix(example_draws())

  ref <- data.frame(
    variable = variables(draws_matrix),
    mean = as.vector(colMeans(draws_matrix)),
    # include quantiles here to ensure we test on some negative numbers,
    # which would cause problems if formatted prematurely (#275)
    q5 = as.vector(apply(draws_matrix, 2, quantile, probs = 0.05)),
    q95 = as.vector(apply(draws_matrix, 2, quantile, probs = 0.95)),
    stringsAsFactors = FALSE
  )
  attr(ref, "num_args") <- list()

  expect_equal(as.data.frame(summarise_draws(draws_matrix, mean, quantile2)), ref)
})

test_that("printing a draws_summary keeps column formats set by the user", {
  x <- summarise_draws(example_draws(), "mean", "rhat")
  x$rhat <- tibble::num(x$rhat, digits = 3)
  expect_snapshot(print(x))

  # num_args passed to print() take precedence
  expect_snapshot(print(x, num_args = list(digits = 1)))

  # num_args stored by summarise_draws() do not
  x <- summarise_draws(example_draws(), "mean", "rhat", .num_args = list(sigfig = 2))
  x$rhat <- tibble::num(x$rhat, digits = 3)
  expect_snapshot(print(x))
})

test_that("brms_summary_measures works correctly", {
  x <- example_draws()
  mu <- as.vector(extract_variable_matrix(x, "mu"))

  sum_x <- summarise_draws(x, brms_summary_measures())
  expect_named(sum_x, c("variable", "mean", "sd", "q2.5", "q97.5"))
  expect_equal(as.numeric(sum_x$mean[1]), mean(mu))
  expect_equal(as.numeric(sum_x$sd[1]), sd(mu))
  expect_equal(as.numeric(sum_x$q2.5[1]), quantile(mu, 0.025, names = FALSE))
  expect_equal(as.numeric(sum_x$q97.5[1]), quantile(mu, 0.975, names = FALSE))

  sum_x <- summarise_draws(x, brms_summary_measures(robust = TRUE))
  expect_named(sum_x, c("variable", "median", "mad", "q2.5", "q97.5"))
  expect_equal(as.numeric(sum_x$median[1]), median(mu))
  expect_equal(as.numeric(sum_x$mad[1]), mad(mu))

  sum_x <- summarise_draws(x, brms_summary_measures(names = "brms"))
  expect_named(sum_x, c("variable", "Estimate", "Est.Error", "Q2.5", "Q97.5"))
  expect_equal(as.numeric(sum_x$Estimate[1]), mean(mu))
  expect_equal(as.numeric(sum_x$Q97.5[1]), quantile(mu, 0.975, names = FALSE))

  sum_x <- summarise_draws(x, brms_summary_measures(robust = TRUE, names = "brms"))
  expect_named(sum_x, c("variable", "Estimate", "Est.Error", "Q2.5", "Q97.5"))
  expect_equal(as.numeric(sum_x$Estimate[1]), median(mu))
  expect_equal(as.numeric(sum_x$Est.Error[1]), mad(mu))

  # can be combined with other measures
  sum_x <- summarise_draws(x, brms_summary_measures(), default_convergence_measures())
  expect_true(all(c("mean", "q2.5", "rhat") %in% names(sum_x)))

  expect_error(brms_summary_measures(names = "rstan"), "should be one of")
})
