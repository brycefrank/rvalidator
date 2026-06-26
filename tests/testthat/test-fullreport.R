test_that("fiadb_fullreport_url adds a default output format", {
  url <- fiadb_fullreport_url(
    list(
      snum = 2,
      wc = 102020,
      rselected = "County code and name",
      cselected = "Land Use - Major"
    )
  )

  expect_match(url, "outputFormat=NJSON", fixed = TRUE)
  expect_match(url, "rselected=County%20code%20and%20name", fixed = TRUE)
})

test_that("fiadb_parse_fullreport converts nested data frames to tibbles", {
  text <- paste0(
    '{"citation":"Example citation","estimates":[{"ESTIMATE":1.25,"GRP1":"A"}],',
    '"subtotals":{"GRP1":[{"ESTIMATE":1.25,"GRP1":"A"}]},',
    '"totals":[{"ESTIMATE":1.25,"SE":0.2}],',
    '"metadata":{"grpMeta":[{"LABEL_VAR":"County code and name","GRPID":"GRP1"}],',
    '"warnings":[]}}'
  )

  parsed <- rvalidator:::fiadb_parse_fullreport(text)

  expect_s3_class(parsed$estimates, "tbl_df")
  expect_s3_class(parsed$subtotals$GRP1, "tbl_df")
  expect_s3_class(parsed$totals, "tbl_df")
  expect_s3_class(parsed$metadata$grpMeta, "tbl_df")
  expect_equal(parsed$metadata$grpMeta$LABEL_VAR[[1]], "County code and name")
})
