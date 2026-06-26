test_that("fullreport_url adds a default output format", {
  url <- fullreport_url(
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

test_that("parse_fullreport converts nested data frames to tibbles", {
  text <- paste0(
    '{"citation":"Example citation","estimates":[{"ESTIMATE":1.25,"GRP1":"A"}],',
    '"subtotals":{"GRP1":[{"ESTIMATE":1.25,"GRP1":"A"}]},',
    '"totals":[{"ESTIMATE":1.25,"SE":0.2}],',
    '"metadata":{"grpMeta":[{"LABEL_VAR":"County code and name","GRPID":"GRP1"}],',
    '"warnings":[]}}'
  )

  parsed <- rvalidator:::parse_fullreport(text)

  expect_s3_class(parsed$estimates, "tbl_df")
  expect_s3_class(parsed$subtotals$GRP1, "tbl_df")
  expect_s3_class(parsed$totals, "tbl_df")
  expect_s3_class(parsed$metadata$grpMeta, "tbl_df")
  expect_equal(parsed$metadata$grpMeta$LABEL_VAR[[1]], "County code and name")
})

test_that("parse_fullreport preserves NULL list entries", {
  text <- paste0(
    '{"citation":"Example citation",',
    '"metadata":{"first":"ok","estMeta":null,"last":"still-here","warnings":[]}}'
  )

  parsed <- rvalidator:::parse_fullreport(text)

  expect_true("estMeta" %in% names(parsed$metadata))
  expect_null(parsed$metadata$estMeta)
  expect_equal(parsed$metadata$last, "still-here")
})

fullreport_schema <- function(x) {
  or_else <- function(value, fallback) {
    if (is.null(value)) fallback else value
  }

  list(
    top_level_names = sort(names(x)),
    estimates_cols = if (is.data.frame(x$estimates)) names(x$estimates) else character(),
    totals_cols = if (is.data.frame(x$totals)) names(x$totals) else character(),
    subtotal_names = sort(names(or_else(x$subtotals, list()))),
    subtotal_cols = lapply(or_else(x$subtotals, list()), function(tbl) {
      if (is.data.frame(tbl)) names(tbl) else character()
    }),
    metadata_names = sort(names(or_else(x$metadata, list()))),
    grpmeta_cols = if (is.list(x$metadata) && is.data.frame(x$metadata$grpMeta)) names(x$metadata$grpMeta) else character()
  )
}

test_that("fullreport handles snum 3000 All live stocking x All live stocking", {
  skip_on_cran()
  skip_if_offline()

  report <- fullreport(
    list(
      snum = 3000,
      wc = 502011,
      rselected = "All live stocking",
      cselected = "All live stocking"
    )
  )

  expect_s3_class(report$estimates, "tbl_df")
  expect_gt(nrow(report$estimates), 0)
  expect_type(report$metadata, "list")

  expect_snapshot_value(fullreport_schema(report), style = "json2")
})

test_that("fullreport handles snum 3000 Species x Land Use - Major", {
  skip_on_cran()
  skip_if_offline()

  report <- fullreport(
    list(
      snum = 3000,
      wc = 502011,
      rselected = "Species",
      cselected = "Land Use - Major"
    )
  )

  expect_s3_class(report$estimates, "tbl_df")
  expect_gt(nrow(report$estimates), 0)
  expect_type(report$subtotals, "list")
})
