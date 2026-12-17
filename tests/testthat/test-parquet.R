test_that("get_url requests Parquet data", {
  url <- get_url(
    data_table = "tows",
    project_long = "NWFSC Combo",
    add_species = "",
    years = c(2003, 2004),
    vars_long = c("survey_year", "vessel_name")
  )

  expect_match(url, "\\?\\$data_format=parquet&")
  expect_false(grepl("data_format=json", url, fixed = TRUE))
})
