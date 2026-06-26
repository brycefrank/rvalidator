test_that("fiadb_parameter_names returns the documented names", {
  names <- fiadb_parameter_names()
  index <- fiadb_parameters()

  expect_s3_class(index, "tbl_df")
  expect_equal(
    names,
    c("wc", "snum", "rselected", "cselected", "pselected")
  )
  expect_equal(index$parameter, names)
})

test_that("fiadb_parse_parameter_table parses HTML tables", {
  html <- paste0(
    '<html><body><table>',
    '<tr><th>EVALID</th><th>EVAL_GRP</th></tr>',
    '<tr><td>012025</td><td>ALABAMA 2025</td></tr>',
    '<tr><td>102020</td><td>DELAWARE 2020</td></tr>',
    '</table></body></html>'
  )

  parsed <- rvalidator:::fiadb_parse_parameter_table(html)

  expect_s3_class(parsed, "tbl_df")
  expect_equal(names(parsed), c("EVALID", "EVAL_GRP"))
  expect_equal(parsed$EVALID[[1]], "012025")
  expect_equal(parsed$EVAL_GRP[[2]], "DELAWARE 2020")
})

test_that("fiadb_parse_parameter_table handles malformed tbody rows", {
  html <- paste0(
    '<html><body><table><thead>',
    '<tr><th>STATE</th><th>EVALID</th></tr>',
    '</thead><tbody>',
    '<th scope="row">Alabama</th><td>012025</td>',
    '<th scope="row">Delaware</th><td>102020</td>',
    '</tbody></table></body></html>'
  )

  parsed <- rvalidator:::fiadb_parse_parameter_table(html)

  expect_equal(dim(parsed), c(2, 2))
  expect_equal(parsed$STATE[[1]], "Alabama")
  expect_equal(parsed$EVALID[[2]], "102020")
})
