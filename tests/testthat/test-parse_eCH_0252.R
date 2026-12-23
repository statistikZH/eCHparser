# Snapshot tests: parsed output must match the RDS files in
# testdata/expected/eCH-0252 (created with testdata/parse_and_save_all.R).

test_that("vote files match expected RDS", {
  expect_matches_rds(parse_eCH_0252, "_vote_")
})

test_that("majority info files match expected RDS", {
  expect_matches_rds(parse_eCH_0252_elections_info, "majority-info")
})

test_that("proportional info files match expected RDS", {
  expect_matches_rds(parse_eCH_0252_elections_info, "proportion-info")
})

test_that("majority result files match expected RDS", {
  expect_matches_rds(parse_eCH_0252_elections_result, "majority-result")
})

test_that("proportional result files match expected RDS", {
  expect_matches_rds(parse_eCH_0252_elections_result, "proportion-result")
})
