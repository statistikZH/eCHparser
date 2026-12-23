# Helpers for the eCH-0252 tests (files named helper-*.R are sourced by testthat
# before the tests run).


# PATHS ========================================================================


path_0252_input <- function(...) {
  testthat::test_path("testdata", "input", "eCH-0252", ...)
}

path_0252_expected <- function(...) {
  testthat::test_path("testdata", "expected", "eCH-0252", ...)
}

path_fixture <- function(...) {
  testthat::test_path("testdata", "fixtures", ...)
}

list_0252_input <- function(pattern) {
  list.files(path_0252_input(), pattern = pattern)
}


# SNAPSHOT COMPARISON ==========================================================


#' Parse all input files matching `pattern` and compare with expected RDS
#'
#' Failing expectations don't abort the loop in testthat 3e, so every file is
#' reported individually.
expect_matches_rds <- function(parser, pattern) {

  files <- list_0252_input(pattern)
  testthat::expect_gt(length(files), 0, label = paste("number of files matching", pattern))

  for (file in files) {

    out <- parser(path_0252_input(file))
    testthat::expect_s3_class(out, "data.frame")

    rds <- path_0252_expected(sub("\\.xml$", ".RDS", file))

    if (!file.exists(rds)) {
      warning("No corresponding RDS file found for ", file)
      next
    }

    testthat::expect_equal(out, readRDS(rds), info = paste("File:", file))

  }

}


# INDEPENDENT XML COUNTS =======================================================
# Computed directly with xml2 (not with package code), so they serve as an
# independent check of the parser output.


read_xml_stripped <- function(path) {
  doc <- xml2::read_xml(path)
  xml2::xml_ns_strip(doc)
  doc
}

#' Expected number of rows of parse_eCH_0252_elections_result():
#' one row per candidate result, plus one row per counting circle without
#' resultData.
expected_result_rows <- function(path) {

  doc <- read_xml_stripped(path)
  ccs <- xml2::xml_find_all(doc, "//countingCircleResult")

  sum(vapply(ccs, function(cc) {
    has_data <- length(xml2::xml_find_all(cc, "./resultData")) > 0
    n_cand <- length(xml2::xml_find_all(
      cc, "./resultData//*[self::candidateResult or self::candidateResults]"
    ))
    if (has_data) max(n_cand, 1L) else 1L
  }, integer(1)))

}

#' Sum of a numeric leaf node over the whole file
xml_sum <- function(path, xpath) {
  read_xml_stripped(path) |>
    xml2::xml_find_all(xpath) |>
    xml2::xml_double() |>
    sum()
}

num_sum <- function(x) sum(as.numeric(x), na.rm = TRUE)
