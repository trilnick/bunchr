# This is a test file for the initial results for bunchr, to be used with the
# testthat package and devtools

# when the function actually runs, I trim the vector and add options for it to
# run faster
context("test_kink")

set.seed(1982)
ability_vec <- 4000 * rbeta(100000, 2, 5)
earning_vec <- sapply(ability_vec, earning_fun, 0.2, 0, 0.2, 0, 1000)

test_that("cf and excluded area", {
  #cf and excluded areas - should not happen when using bunch
  expect_warning(kink_estimator(earning_vec[1:1000], zstar = 1000,  t1 = 0, t2 = 0.1,
                                cf_end =  10,
                                exclude_before = 2, exclude_after = 2, binw = 10,
                                poly_size = 7, convergence = 0.01, max_iter = 100,
                                correct = T, select = T,draw = F),
                 "cf_start not specified, using 20 bins as default")
  expect_warning(kink_estimator(earning_vec[1:1000], zstar = 1000,  t1 = 0, t2 = 0.1,
                                cf_start = 10,
                                exclude_before = 2, exclude_after = 2, binw = 10,
                                poly_size = 7, convergence = 0.01, max_iter = 100,
                                correct = T, select = T,draw = F),
                 "cf_end not specified, using 20 bins as default")
})

test_that("equal tax rates", {
  expect_error(bunch(earning_vec, t1 = 0, t2 = 0, Tax = 0,
                      cf_start = 10, cf_end = 10,
                      exclude_before = 2, exclude_after = 2, binw = 50 , draw = F),
               "No change in marginal tax rate - can't calculate elasticity!")

  expect_error(bunch(earning_vec, zstar = 1000, t1 = 0.2, t2 = 0.1, Tax = 0,
                        cf_start = 10, cf_end = 10,
                        exclude_before = 1, exclude_after = 1, binw = 50,
                        correct = T, select = F, draw=F),
               "This function only analyzes convex kinks. Set t1 < t2.")

})

# testing if it seems to work #1
estim <- bunch(earning_vec, zstar = 1000, t1 = 0, t2 = 0.2, Tax = 0,
                         cf_start = 50, cf_end = 50,
                         exclude_before = 0, exclude_after = 0, binw = 5,
                         correct = T, select = T, draw=F,
                         nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)

test_that("it actually works", {
  expect_lt(median_e, 0.22)
  expect_gt(median_e, 0.18)
  expect_is(estim, "list")
  expect_length(estim, 7)
  expect_length(estim$booted_e, 100)
  expect_length(estim$booted_Bn, 100)
})

# testing if this works #2: complete inelastic
earning_vec <- sapply(ability_vec, earning_fun, elas = 0, t1 = 0, t2 = 0.2,
                      Tax = 0, zstar = 500)
estim <- bunch(earning_vec, zstar = 500, t1 = 0, t2 = 0.2, Tax = 0,
                cf_start = 20, cf_end = 20,
                exclude_before = 0, exclude_after = 0, binw = 20,
                correct = T, select = T, draw=F,
                nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)

test_that("elasticity estimate is zero", {
  expect_lt(median_e, 0.001)
  expect_gt(median_e, -0.001)
})

# testing if this works #3: different distribution
ability_vec <- 1500*runif(100000,0,2)
earning_vec <- sapply(ability_vec, earning_fun, elas = 0.3, t1 = 0.3, t2 = 0.4,
                      Tax = 0, zstar = 1200)
estim <- bunch(earning_vec, zstar = 1200, t1 = 0.3, t2 = 0.4, Tax = 0,
                cf_start = 50, cf_end = 50,
                exclude_before = 1, exclude_after = 1, binw = 10,
                correct = T, select = T, draw=F,
                nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)
test_that("elasticity estimate is zero", {
  expect_lt(median_e, 0.35)
  expect_gt(median_e, 0.25)
})

# testing if this works #4: same story as #3, wrong zstar in analysis
estim <- bunch(earning_vec, zstar = 1000, t1 = 0.3, t2 = 0.4, Tax = 0,
                cf_start = 50, cf_end = 50,
                exclude_before = 1, exclude_after = 1, binw = 10,
                correct = T, select = T, draw=F,
                nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)
test_that("elasticity estimate is zero", {
  expect_lt(median_e, 0.001)
  expect_gt(median_e, -0.001)
})

# testing if this works #5: robustness check (larger bins, larger excluded area)
estim <- bunch(earning_vec, zstar = 1200, t1 = 0.3, t2 = 0.4, Tax = 0,
                cf_start = 20, cf_end = 20,
                exclude_before = 3, exclude_after = 3, binw = 50,
                correct = T, select = T, draw = F,
                nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)
test_that("elasticity estimate is zero", {
  expect_lt(median_e, 0.35)
  expect_gt(median_e, 0.25)
})

# testing if this works #5: robustness check (larger bins, larger excluded area)
estim <- bunch(earning_vec, zstar = 1200, t1 = 0.3, t2 = 0.4, Tax = 0,
                cf_start = 20, cf_end = 20,
                exclude_before = 3, exclude_after = 3, binw = 50,
                correct = T, select = T, draw = F,
                nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)
test_that("elasticity estimate is zero", {
  expect_lt(median_e, 0.35)
  expect_gt(median_e, 0.25)
})

# more tests #6: really strong bunching, large delta t
ability_vec <- 4000 * rbeta(100000, 2, 5)
earning_vec <- sapply(ability_vec, earning_fun, 0.2, 0, 0.5, 0, 1000)
estim <- bunch(earning_vec, zstar = 1000, t1 = 0, t2 = 0.5, Tax = 0,
                cf_start = 20, cf_end = 20,
                exclude_before = 1, exclude_after = 1, binw = 10,
                correct = T, select = T, draw = F,
                nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)
test_that("elasticity estimate is zero", {
  expect_lt(median_e, 0.25)
  expect_gt(median_e, 0.15)
})

# even more tests #7: adding random elasticity
elas_vec <- 0.2 + rnorm(100000, mean = 0, sd = 0.05)
# need to drop negative elasticities...
ability_vec <- ability_vec[elas_vec >=0 ]
elas_vec <- elas_vec[elas_vec >=0 ]
num <- length(ability_vec)
earning_vec <- rep(NA, num)
# apply earning function separately for each pair of ability and elasticity.
for ( i in 1:num) {
  earning_vec[i] <- earning_fun(ability_vec[i], elas_vec[i], 0, 0.2, 0, 1000)
}
estim <- bunch(earning_vec, zstar = 1000, t1 = 0, t2 = 0.2, Tax = 0,
                cf_start = 20, cf_end = 20,
                exclude_before = 1, exclude_after = 1, binw = 10,
                correct = T, select = T, draw = F,
                nboots = 100, seed = 2016)
median_e <- median(estim$booted_e)
test_that("elasticity estimate is zero", {
  expect_true(mean(elas_vec) > 0.18 & mean(elas_vec) < 0.22)
  expect_lt(median_e, 0.25)
  expect_gt(median_e, 0.15)
})

# clean up
remove(ability_vec, earning_vec, estim, median_e, elas_vec, num)

test_that("kink_estimator documentation cites Chetty et al. (2011) consistently", {
  rd_path <- testthat::test_path("..", "..", "man", "kink_estimator.Rd")
  rd <- if (file.exists(rd_path)) {
    tools::parse_Rd(rd_path)
  } else {
    tools::Rd_db("bunchr")[["kink_estimator.Rd"]]
  }
  rd_text <- paste(unlist(rd), collapse = "")
  chetty_mentions <- regmatches(rd_text, gregexpr("Chetty.{0,60}", rd_text))[[1]]

  expect_true(length(chetty_mentions) >= 2)
  expect_false(any(grepl("2009", chetty_mentions)))
  expect_true(all(grepl("2011", chetty_mentions)))

  src_path <- testthat::test_path("..", "..", "R", "kink_estimator.R")
  if (file.exists(src_path)) {
    src_lines <- readLines(src_path, warn = FALSE)
    src_chetty <- src_lines[grepl("Chetty", src_lines)]
    expect_true(length(src_chetty) >= 2)
    expect_false(any(grepl("2009", src_chetty)))
    expect_true(all(grepl("2011", src_chetty)))
  }
})
