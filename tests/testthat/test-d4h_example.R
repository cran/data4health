test_that("functions returns all example fils when empty", {
  result <- d4h_example()

  expect_true("example_dataset_2023.rds" %in% result)
  expect_true("example_dataset_2024.rds" %in% result)
  expect_true("example_dataset.csv" %in% result)
  expect_true("example_dataset.json" %in% result)
  expect_true("example_dataset.xlsx" %in% result)
  expect_type(result, "character")
})

test_that("functions returns correct file paths", {
  result_json <- d4h_example("example_dataset.json")
  expect_match(result_json, "/extdata/example_dataset.json")
  expect_true(file.exists(result_json))

  result_csv <- d4h_example("example_dataset.csv")
  expect_match(result_csv, "/extdata/example_dataset.csv")
  expect_true(file.exists(result_csv))

  result_xlsx <- d4h_example("example_dataset.xlsx")
  expect_match(result_xlsx, "/extdata/example_dataset.xlsx")
  expect_true(file.exists(result_xlsx))

  result_rds1 <- d4h_example("example_dataset_2023.rds")
  expect_match(result_rds1, "/extdata/example_dataset_2023.rds")
  expect_true(file.exists(result_rds1))

  result_rds2 <- d4h_example("example_dataset_2024.rds")
  expect_match(result_rds2, "/extdata/example_dataset_2024.rds")
  expect_true(file.exists(result_rds2))
})
