# Unit tests for parse_eCH_0252_elections_info(),
# parse_eCH_0252_elections_result() and join_eCH_0252_infos_results().
# All checks use the existing test data plus the fixtures in testdata/fixtures.


# RESULTS ======================================================================


test_that("result files: contest info and row counts are correct", {

  for (file in list_0252_input("-result_")) {

    path <- path_0252_input(file)
    out <- parse_eCH_0252_elections_result(path)

    expect_equal(nrow(out), expected_result_rows(path), info = file)
    expect_true(all(out$cantonId == 1L), info = file)
    expect_true(all(out$pollingDay == "2070-01-01"), info = file)
    expect_false(anyNA(out$electionGroupIdentification), info = file)

  }

})

test_that("result files: boolean columns are logical", {

  bool_cols <- c(
    "resultData_isFullyCounted",
    "isElectionResultComplete",
    "electedCandidate_isElectedByDraw",
    "elected",
    "candidate_incumbentYesNo"
  )

  files <- c(
    path_0252_input(list_0252_input("-result_")),
    path_fixture(list.files(path_fixture(), pattern = "-result_"))
  )

  for (path in files) {
    out <- parse_eCH_0252_elections_result(path)
    for (col in intersect(bool_cols, names(out))) {
      expect_type(out[[col]], "logical")
    }
  }

})

test_that("majority results: candidate votes are neither lost nor duplicated", {

  for (file in list_0252_input("majority-result")) {
    path <- path_0252_input(file)
    out <- parse_eCH_0252_elections_result(path)
    expect_equal(
      num_sum(out[["countOfVotesTotal"]]),
      xml_sum(path, "//candidateResult/countOfVotesTotal"),
      info = file
    )
  }

})

test_that("proportional results: candidate votes are neither lost nor duplicated", {

  for (file in list_0252_input("proportion-result")) {
    path <- path_0252_input(file)
    out <- parse_eCH_0252_elections_result(path)
    expect_equal(
      num_sum(out[["candidateResults_countOfVotesFromUnchangedBallots"]]),
      xml_sum(path, "//candidateResults/countOfVotesFromUnchangedBallots"),
      info = file
    )
  }

})

test_that("empty result files contain counting circles but no candidates", {

  for (file in list_0252_input("-result_.*_empty_")) {
    out <- parse_eCH_0252_elections_result(path_0252_input(file))
    expect_gt(nrow(out), 0)
    expect_false("candidateIdentification" %in% names(out), info = file)
  }

})

test_that("majority results: elected candidates are flagged", {

  out <- parse_eCH_0252_elections_result(
    path_fixture("eCH-0252_abraxas_majority-result_ZH_elected_2070-01-01.xml")
  )

  # Adding the elected block must not change the number of rows
  expect_equal(nrow(out), 7)
  expect_true(all(c("elected", "electedCandidate_isElectedByDraw") %in% names(out)))

  elected_id <- "1f5c1c78-b0ea-46f7-a679-668529d37d93"
  is_elected <- out$candidateIdentification %in% elected_id

  expect_equal(sum(is_elected), 2) # two counting circles
  expect_true(all(out$elected[is_elected]))
  expect_true(all(!out$electedCandidate_isElectedByDraw[is_elected]))
  expect_true(all(is.na(out$elected[!is_elected])))

})

test_that("proportional results: elected candidates are flagged", {

  out <- parse_eCH_0252_elections_result(
    path_fixture("eCH-0252_abraxas_proportion-result_ZH_elected_2070-01-01.xml")
  )

  expect_equal(nrow(out), 45)
  expect_true(all(c("elected", "electedCandidate_isElectedByDraw") %in% names(out)))

  elected_ids <- c(
    "1643d575-a5ef-41df-ae5e-42da3b0d1896",
    "222e091b-c601-4376-9802-60c98f7aac26",
    "f7e13901-8c9a-4ac1-bc0b-a8c8df42dca1"
  )
  is_elected <- out$candidateIdentification %in% elected_ids

  expect_setequal(unique(out$candidateIdentification[out$elected %in% TRUE]), elected_ids)
  expect_true(all(is.na(out$elected[!is_elected])))

  # Elected by draw: only 222e091b
  by_draw <- out |>
    dplyr::filter(elected %in% TRUE) |>
    dplyr::distinct(candidateIdentification, electedCandidate_isElectedByDraw)
  expect_equal(
    by_draw$candidateIdentification[by_draw$electedCandidate_isElectedByDraw],
    "222e091b-c601-4376-9802-60c98f7aac26"
  )

  # isElectionResultComplete only set for the election with an elected block
  expect_true(all(out$isElectionResultComplete[is_elected]))

})

test_that("result parser fails if there are no electionGroupResult nodes", {

  tmp <- tempfile(fileext = ".xml")
  on.exit(unlink(tmp))
  writeLines(
    paste0(
      '<delivery xmlns="http://www.ech.ch/xmlns/eCH-0252/2"><deliveryHeader></deliveryHeader>',
      "<electionResultDelivery><cantonId>1</cantonId><pollingDay>2070-01-01</pollingDay>",
      "</electionResultDelivery></delivery>"
    ),
    tmp
  )

  expect_error(parse_eCH_0252_elections_result(tmp))

})

test_that("result parser filters by election group ID", {

  path <- path_0252_input("eCH-0252_abraxas_majority-result_ZH_full_2070-01-01.xml")
  id <- "66cd4641-030d-48c5-9e15-51d60cf74249"

  out <- parse_eCH_0252_elections_result(path, electionGroup_ids = id)
  expect_true(all(out$electionGroupIdentification == id))
  expect_equal(nrow(out), 3)

  expect_warning(
    parse_eCH_0252_elections_result(path, electionGroup_ids = c(id, "does-not-exist")),
    "not found"
  )
  expect_error(suppressWarnings(
    parse_eCH_0252_elections_result(path, electionGroup_ids = "does-not-exist")
  ))

})


# INFOS ========================================================================


test_that("info files: contest info and candidates are complete", {

  for (file in list_0252_input("-info_")) {

    path <- path_0252_input(file)
    out <- parse_eCH_0252_elections_info(path)

    expect_true(all(out$cantonId == 1L), info = file)
    expect_true(all(out$pollingDay == "2070-01-01"), info = file)
    expect_type(out$candidate_incumbentYesNo, "logical")

    # Every candidate in the XML appears in the output (and nothing else)
    xml_ids <- read_xml_stripped(path) |>
      xml2::xml_find_all("//candidate/candidateIdentification") |>
      xml2::xml_text() |>
      unique()
    expect_setequal(unique(stats::na.omit(out$candidateIdentification)), xml_ids)

    # Every election in the XML appears in the output
    xml_elections <- read_xml_stripped(path) |>
      xml2::xml_find_all("//electionInformation/election/electionIdentification") |>
      xml2::xml_text() |>
      unique()
    expect_setequal(unique(out$electionIdentification), xml_elections)

  }

})

test_that("info parser filters by domain of influence", {

  path <- path_0252_input("eCH-0252_abraxas_majority-info_ZH_2070-01-01.xml")

  out_all <- parse_eCH_0252_elections_info(path)
  out_ct <- parse_eCH_0252_elections_info(path, doi = "CT")
  out_mu <- parse_eCH_0252_elections_info(path, doi = "MU")

  expect_true(all(out_ct$domainOfInfluence_domainOfInfluenceType == "CT"))
  expect_true(all(out_mu$domainOfInfluence_domainOfInfluenceType == "MU"))
  expect_equal(nrow(out_ct) + nrow(out_mu), nrow(out_all))
  expect_setequal(
    out_ct$candidateIdentification,
    out_all$candidateIdentification[out_all$domainOfInfluence_domainOfInfluenceType == "CT"]
  )

  # Several domains at once
  path_prop <- path_0252_input("eCH-0252_abraxas_proportion-info_ZH_2070-01-01.xml")
  out_prop <- parse_eCH_0252_elections_info(path_prop, doi = c("CH", "CT"))
  expect_equal(nrow(out_prop), nrow(parse_eCH_0252_elections_info(path_prop)))

})

test_that("info parser fails if no election matches the domain of influence", {
  path <- path_0252_input("eCH-0252_abraxas_majority-info_ZH_2070-01-01.xml")
  expect_error(parse_eCH_0252_elections_info(path, doi = "KI"))
})


# JOIN =========================================================================


join_quietly <- function(info_file, result_file) {
  suppressMessages(join_eCH_0252_infos_results(
    parse_eCH_0252_elections_info(path_0252_input(info_file)),
    parse_eCH_0252_elections_result(path_0252_input(result_file))
  ))
}

test_that("majority join keeps all info candidates and all votes", {

  info_file <- "eCH-0252_abraxas_majority-info_ZH_2070-01-01.xml"
  info <- parse_eCH_0252_elections_info(path_0252_input(info_file))

  for (result_file in list_0252_input("majority-result_ZH_(full|counting)")) {

    result <- parse_eCH_0252_elections_result(path_0252_input(result_file))
    joined <- join_quietly(info_file, result_file)

    # No info candidate lost
    expect_true(all(info$candidateIdentification %in% joined$candidateIdentification), info = result_file)

    # Votes neither lost nor duplicated (includes write-ins)
    expect_equal(num_sum(joined$countOfVotesTotal), num_sum(result$countOfVotesTotal), info = result_file)

  }

})

test_that("majority join adds write-in candidates exactly once", {

  info_file <- "eCH-0252_abraxas_majority-info_ZH_2070-01-01.xml"
  info <- parse_eCH_0252_elections_info(path_0252_input(info_file))

  joined <- join_quietly(
    info_file,
    "eCH-0252_abraxas_majority-result_ZH_counting-2_2070-01-01.xml"
  )

  # Write-ins carry their own candidateIdentification, which is not in the info file
  writein <- joined |>
    dplyr::filter(
      !is.na(candidateIdentification),
      !candidateIdentification %in% info$candidateIdentification
    )

  expect_equal(nrow(writein), 1)

  # Election-level info is attached, candidate-level info of others is not
  expect_false(anyNA(writein$election_numberOfMandates))
  expect_true(all(is.na(writein$candidate_dateOfBirth)))

})

test_that("proportional join matches every candidate result", {

  info_file <- "eCH-0252_abraxas_proportion-info_ZH_2070-01-01.xml"

  for (result_file in list_0252_input("proportion-result_ZH_(full|counting)")) {

    result <- parse_eCH_0252_elections_result(path_0252_input(result_file))
    joined <- join_quietly(info_file, result_file)

    # Every (counting circle, candidate) result row finds its way into the join
    result_keys <- result |>
      dplyr::filter(!is.na(candidateIdentification)) |>
      dplyr::distinct(countingCircle_countingCircleId, candidateIdentification)

    joined_keys <- joined |>
      dplyr::distinct(countingCircle_countingCircleId, candidateIdentification)

    expect_equal(
      nrow(dplyr::anti_join(result_keys, joined_keys, by = names(result_keys))),
      0,
      info = result_file
    )

    # Empty lists are dropped
    expect_true(all(joined$list_isEmptyList == "false"))

  }

})
