test_that("direct rank lookup works", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  result <- get_rank("mom1", "2010-07-01")
  expect_equal(result$rank, 5)
  expect_equal(result$stan_rank, 0.5)
  expect_equal(result$clan, "talek")
  expect_false(result$used_mom_rank)
})

test_that("young cub gets mother's rank", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  # cub1 born 2010-06-01, lookup in 2010 -> mom1's rank
  result <- get_rank("cub1", "2010-09-01")
  expect_equal(result$rank, 5)
  expect_equal(result$stan_rank, 0.5)
  expect_true(result$used_mom_rank)
})

test_that("cub older than 1.5 years does not get mother's rank", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  # cub2 born 2009-01-01, by 2010-12-01 is ~23 months old
  result <- suppressWarnings(get_rank("cub2", "2010-12-01"))
  expect_true(is.na(result$rank))
  expect_false(result$used_mom_rank)
})

test_that("cub with no mom gets NA", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  result <- suppressWarnings(get_rank("solo", "2010-06-01"))
  expect_true(is.na(result$rank))
  expect_false(result$used_mom_rank)
})

test_that("vectorized ids with single date", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  result <- get_rank(c("mom1", "mom2"), "2010-07-01")
  expect_equal(nrow(result), 2)
  expect_equal(result$rank, c(5, 8))
})

test_that("vectorized ids with matching dates", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  result <- get_rank(c("mom1", "cub1"), c("2010-07-01", "2010-09-01"))
  expect_equal(result$rank, c(5, 5))
  expect_equal(result$used_mom_rank, c(FALSE, TRUE))
})

test_that("mismatched lengths errors", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  expect_error(get_rank(c("mom1", "mom2"), c("2010-01-01", "2010-06-01", "2011-01-01")),
               "Length of ids and dates must match")
})

test_that("unknown id returns NA with warning", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  expect_warning(result <- get_rank("nonexistent", "2010-01-01"),
                 "could not be assigned a rank")
  expect_true(is.na(result$rank))
})

test_that("mom rank uses correct year", {
  use_rank_fixtures()
  on.exit(clear_fixtures(), add = TRUE)

  # cub1 born 2010-06-01, lookup in 2011 -> mom1's 2011 rank (4, 0.6)
  result <- get_rank("cub1", "2011-01-01")
  expect_equal(result$rank, 4)
  expect_equal(result$stan_rank, 0.6)
  expect_true(result$used_mom_rank)
})
