# check_github_status() ---------------------------------------------------

test_that("check_github_status() skips 'countries' measure without GitHub call", {
  result <- check_github_status(
    measure        = "countries",
    repo           = "aux_countries",
    owner          = "RossanaTat",
    release_branch = "20250101_TEST",
    verbose        = FALSE
  )
  expect_false(result$update_gh)
  expect_equal(result$gh_reason, "Skipped")
})

test_that("check_github_status() skips 'missing_data' measure without GitHub call", {
  result <- check_github_status(
    measure        = "missing_data",
    repo           = "aux_missing_data",
    owner          = "RossanaTat",
    release_branch = "20250101_TEST",
    verbose        = FALSE
  )
  expect_false(result$update_gh)
  expect_equal(result$gh_reason, "Skipped")
})

test_that("check_github_status() returns a list with update_gh and gh_reason", {
  result <- check_github_status(
    measure        = "countries",
    repo           = "aux_countries",
    owner          = "RossanaTat",
    release_branch = "20250101_TEST",
    verbose        = FALSE
  )
  expect_type(result, "list")
  expect_named(result, c("update_gh", "gh_reason"))
})

test_that("check_github_status() requires GitHub for non-skipped measures", {
  skip("requires GitHub access")
})
