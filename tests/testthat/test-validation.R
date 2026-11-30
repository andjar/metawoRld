test_that("valid example passes and links are checked", {
  p <- local_project()
  s <- get_schema(p)
  m <- example_metadata(); m$study_id <- "x"
  expect_length(validate_against_schema(m, s$metadata), 0)
  expect_length(validate_against_schema(example_data(), s$data_points), 0)
  expect_length(validate_links(m, example_data(), s), 0)

  d <- example_data(); d$group_id[1] <- "nope"
  expect_match(validate_links(m, d, s), "'nope' not defined in metadata.groups")
})

test_that("type, enum, NA and empty-array rules", {
  p <- local_project()
  s <- get_schema(p)
  d <- example_data()
  d$value1[2] <- NA            # required number missing
  d$statistic_type[3] <- "sd"  # not in enum
  errs <- validate_against_schema(d, s$data_points)
  expect_length(errs, 2)
  expect_match(errs[1], "\\[2\\]\\.value1: required")
  expect_match(errs[2], "'sd' is not one of")

  # zero data points are allowed
  expect_length(validate_against_schema(list(), s$data_points), 0)
  expect_length(validate_against_schema(d[0, ], s$data_points), 0)

  # non-integer n
  d <- example_data(); d$sample_size[1] <- 2.5
  expect_match(validate_against_schema(d, s$data_points), "expected an integer")

  # strict mode
  sch <- list(`_type` = "object", a = list(`_type` = "string"))
  expect_match(validate_against_schema(list(a = "x", b = 1), sch, strict = TRUE), "unknown field")

  # non-finite numbers and large non-integers are rejected
  num_sch <- list(`_type` = "object", n = list(`_type` = "integer"), x = list(`_type` = "number"))
  expect_match(validate_against_schema(list(n = 1e8 + 0.5, x = 1), num_sch), "expected an integer")
  expect_match(validate_against_schema(list(n = 1, x = Inf), num_sch), "expected a number")
})

test_that("duplicate measurement_id, group_id and method_id are rejected", {
  p <- local_project()
  d_dup <- example_data(); d_dup$measurement_id[2] <- "dp1"
  err <- expect_error(add_study_data(p, "dup2020", example_metadata(), d_dup), class = "metawoRld_validation_error")
  expect_true(any(grepl("duplicate id.*dp1", err$validation_errors)))

  d_bad <- example_data(); d_bad$measurement_id[1] <- "dp 1!"
  err2 <- expect_error(add_study_data(p, "badid2020", example_metadata(), d_bad), class = "metawoRld_validation_error")
  expect_true(any(grepl("invalid id", err2$validation_errors)))

  m_dup <- example_metadata()
  m_dup$groups[[2]]$group_id <- "g1"
  err3 <- expect_error(add_study_data(p, "dupg2020", m_dup, example_data()[c(1, 3), ]), class = "metawoRld_validation_error")
  expect_true(any(grepl("metadata.groups\\[\\]\\.group_id: duplicate id", err3$validation_errors)))
})

test_that("data frames from ellmer (list columns) validate as arrays of objects", {
  p <- local_project()
  s <- get_schema(p)
  m <- example_metadata(); m$study_id <- "x"
  m$methods <- data.frame(method_id = "m1", name = "X", unit = "pg/mL")
  m$authors <- c("A", "B")
  expect_length(validate_against_schema(m, s$metadata), 0)
})
