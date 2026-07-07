test_that("d4h_load() fails when file does not exist", {
  expect_error(
    d4h_load("nonexistent.csv"),
    "does not exist"
  )
})

test_that("d4h_load() fails when file has no extension", {
  tmp <- tempfile()
  file.create(tmp)
  expect_error(
    d4h_load(tmp),
    "The provided file has no recognizable extension."
  )
  unlink(tmp)
})

test_that("d4h_load() correctly reads a CSV file", {
  df <- data.frame(x = 1:3, y = letters[1:3])
  tmp <- tempfile(fileext = ".csv")
  write.csv(df, tmp, row.names = FALSE)

  result <- d4h_load(tmp)
  expect_s3_class(result, "data.frame")
  expect_identical(result, df)
  expect_message(d4h_load(tmp), "Successfully loaded")
  unlink(tmp)
})

test_that("d4h_load() correctly reads a CSV2 file", {
  df <- data.frame(x = 1:3, y = letters[1:3])
  tmp <- tempfile(fileext = ".csv")
  write.csv2(df, tmp, row.names = FALSE)

  result <- d4h_load(tmp)
  expect_s3_class(result, "data.frame")
  expect_identical(result, df)
  expect_message(d4h_load(tmp), "Successfully loaded")
  unlink(tmp)
})

test_that("d4h_load() correctly reads an RDS file", {
  df <- data.frame(id = 1:2, value = c(10, 20))
  tmp <- tempfile(fileext = ".rds")
  saveRDS(df, tmp)

  result <- d4h_load(tmp)
  expect_s3_class(result, "data.frame")
  expect_identical(result, df)
  expect_message(d4h_load(tmp), "Successfully loaded")
  unlink(tmp)
})

test_that("d4h_load() correctly reads a JSON file", {
  df <- data.frame(a = 1:3, b = c("a", "b", "c"))
  tmp <- tempfile(fileext = ".json")
  jsonlite::write_json(df, tmp, pretty = TRUE)

  result <- d4h_load(tmp)
  expect_s3_class(result, "data.frame")
  expect_identical(result, df)
  expect_message(d4h_load(tmp), "Successfully loaded")
  unlink(tmp)
})

test_that("d4h_load() correctly reads a dbc file", {
  dbc_path <- d4h_example("example_dataset.dbc")
  result <- d4h_load(dbc_path)
  expect_s3_class(result, "data.frame")
  expect_gt(nrow(result), 0)
  expect_message(d4h_load(dbc_path), "Successfully loaded")
})


test_that("d4h_load() correctly reads an XLSX file", {
  df <- data.frame(num = 1:3, txt = c("one", "two", "three"))
  tmp <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(df, tmp)

  result <- d4h_load(tmp)
  expect_s3_class(result, "data.frame")
  expect_equal(as.data.frame(result), df)
  expect_message(d4h_load(tmp), "Successfully loaded")
  unlink(tmp)
})

test_that("d4h_load() correctly reads an multisheet XLSX file", {
  df1 <- data.frame(num = 1:3, txt = c("one", "two", "three"))
  df2 <- data.frame(num = 4:6, txt = c("four", "five", "six"))
  tmp <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list("sheet1" = df1, "sheet2" = df2), tmp)

  expect_message(d4h_load(tmp), "no sheet was specified")
  expect_error(d4h_load(tmp, sheet = "sheet3"), "not a valid sheet")

  result1 <- d4h_load(tmp, sheet = "sheet1")
  expect_s3_class(result1, "data.frame")
  expect_equal(as.data.frame(result1), df1)

  result2 <- d4h_load(tmp, sheet = "sheet2")
  expect_s3_class(result2, "data.frame")
  expect_equal(as.data.frame(result2), df2)

  unlink(tmp)
})

test_that("d4h_load() handles multiples sheets", {
  df1 <- data.frame(number = 1:3, text = c("one", "two", "three"))
  df2 <- data.frame(num = 4:6, txt = c("four", "five", "six"))
  xlsx <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list("sheet1" = df1, "sheet2" = df2), xlsx)

  csv1 <- tempfile(fileext = ".csv")
  csv2 <- tempfile(fileext = ".csv")
  write.csv(df1, csv1, row.names = FALSE)
  write.csv(df2, csv2, row.names = FALSE)

  expect_error(d4h_load(c(csv1, csv2), sheet = "sheet1"),
               "the 'sheet' argument, an Excel file must be provided.")
  expect_error(d4h_load(c(csv1, csv2), sheet = c("sheet1", "sheet2")),
               "the 'sheet' argument, an Excel file must be provided.")
  expect_error(d4h_load(c(xlsx, xlsx), sheet = "sheet1"),
               "the 'sheet' argument, only one Excel file can be provided.")
  expect_error(d4h_load(c(xlsx, xlsx), sheet = c("sheet1", "sheet2")),
               "the 'sheet' argument, only one Excel file can be provided.")
  expect_equal(nrow(d4h_load(c(xlsx, csv1), sheet = "sheet1")), 6)
  expect_equal(nrow(d4h_load(c(xlsx, csv2), sheet = "sheet2")), 6)
  expect_identical(colnames(d4h_load(c(xlsx, csv1), sheet = "sheet1")),
                   c("number", "text"))
  expect_identical(colnames(d4h_load(c(xlsx, csv2), sheet = "sheet2")),
                   c("num", "txt"))
  expect_error(d4h_load(c(xlsx, csv2), sheet = "sheet1"), "do not match")
  expect_error(d4h_load(c(xlsx, csv1), sheet = "sheet2"), "do not match")

  unlink(c(csv1, csv2, xlsx))
})

test_that("d4h_load() fails when unsupported extension is provided", {
  tmp <- tempfile(fileext = ".txt")
  writeLines("a,b\n1,2", tmp)
  expect_error(
    d4h_load(tmp),
    "not yet supported"
  )
  unlink(tmp)
})

test_that("d4h_load() reads supported formats correctly", {
  df <- data.frame(x = 1:3, y = letters[1:3])
  tmpdir <- tempdir()

  # ---- CSV ----
  csv_file <- file.path(tmpdir, "test.csv")
  write.csv(df, csv_file, row.names = FALSE)
  out_csv <- d4h_load(csv_file)
  expect_identical(df, out_csv)

  # ---- RDS ----
  rds_file <- file.path(tmpdir, "test.rds")
  saveRDS(df, rds_file)
  out_rds <- d4h_load(rds_file)
  expect_identical(df, out_rds)

  # ---- JSON ----
  json_file <- file.path(tmpdir, "test.json")
  jsonlite::write_json(df, json_file, pretty = TRUE)
  out_json <- d4h_load(json_file)
  expect_identical(df, out_json)

  # ---- XLSX ----
  xlsx_file <- file.path(tmpdir, "test.xlsx")
  writexl::write_xlsx(df, xlsx_file)
  out_xlsx <- d4h_load(xlsx_file)
  expect_equal(as.data.frame(out_xlsx), df)
})

test_that("d4h_load() merges multiple files correctly", {
  df1 <- data.frame(a = 1:2, b = c("x", "y"))
  df2 <- data.frame(a = 3:4, b = c("z", "w"))

  tmpdir <- tempdir()
  f1 <- file.path(tmpdir, "f1.csv")
  f2 <- file.path(tmpdir, "f2.csv")

  write.csv(df1, f1, row.names = FALSE)
  write.csv(df2, f2, row.names = FALSE)

  out <- d4h_load(c(f1, f2))
  expect_equal(nrow(out), 4)
  expect_identical(colnames(out), c("a", "b"))
  expect_identical(out$a, 1:4)

  expect_message(d4h_load(c(f1, f2)), "Successfully loaded")

  unlink(c(f1, f2))
})

test_that("d4h_load() fails when multiple files have mismatched columns", {
  df1 <- data.frame(a = 1:2, b = 3:4)
  df2 <- data.frame(a = 5:6, c = 7:8)

  tmpdir <- tempdir()
  f1 <- file.path(tmpdir, "file1.csv")
  f2 <- file.path(tmpdir, "file2.csv")

  write.csv(df1, f1, row.names = FALSE)
  write.csv(df2, f2, row.names = FALSE)

  expect_error(
    d4h_load(c(f1, f2)),
    "do not match"
  )

  unlink(c(f1, f2))
})

test_that("d4h_load() detects whether a file has a header,", {
  df1 <- data.frame(X1 = 2:3, X4 = 5:6) # make it seem "headerless"
  df2 <- data.frame(a = 7:8, c = 9:10)

  tmpdir <- tempdir()
  f1 <- file.path(tmpdir, "file1.csv")
  f2 <- file.path(tmpdir, "file2.csv")

  write.csv(df1, f1, row.names = FALSE)
  write.csv(df2, f2, row.names = FALSE)

  expect_message(d4h_load(f1), "missing a header")
  expect_message(d4h_load(f1), "Successfully loaded")
  expect_message(d4h_load(c(f1, f2)), "missing a header")
  expect_message(d4h_load(c(f1, f2)),
                 "Only proceed if you are sure that the columns align")
  expect_message(d4h_load(c(f1, f2)), "Successfully loaded 2")

  expect_identical(colnames(d4h_load(f1)), c("Column_1", "Column_2"))
  expect_identical(colnames(d4h_load(c(f1, f2))), c("a", "c"))

  unlink(c(f1, f2))
})


test_that("d4h_load() works with header parameter correctly,", {
  df1 <- data.frame(X1 = 2:3, X4 = 5:6) # make it seem "headerless"
  df2 <- data.frame(a = 7:8, c = 9:10)

  tmpdir <- tempdir()
  f1 <- file.path(tmpdir, "file1.csv")
  f2 <- file.path(tmpdir, "file2.csv")

  write.csv(df1, f1, row.names = FALSE)
  write.csv(df2, f2, row.names = FALSE)

  # for files without a header
  expect_message(d4h_load(f1), "missing a header")
  expect_message(d4h_load(f1), "A header will be  introduced")
  expect_message(d4h_load(f1), "Successfully loaded")
  expect_identical(colnames(d4h_load(f1)), c("Column_1", "Column_2"))

  expect_message(d4h_load(f1, header = TRUE), "Successfully loaded")
  expect_identical(colnames(d4h_load(f1, header = TRUE)), c("X1", "X4"))
  expect_equal(d4h_load(f1, header = TRUE)[1, 1], 2)

  expect_message(d4h_load(f1, header = FALSE), "A header will be  introduced")
  expect_message(d4h_load(f1, header = FALSE), "Successfully loaded")
  expect_identical(colnames(d4h_load(f1, header = FALSE)),
                   c("Column_1", "Column_2"))
  expect_identical(d4h_load(f1, header = FALSE)[1, 1], "1")

  # for files with header
  expect_message(d4h_load(f2), "Successfully loaded")
  expect_identical(colnames(d4h_load(f2)), c("a", "c"))

  expect_message(d4h_load(f2, header = TRUE), "Successfully loaded")
  expect_identical(colnames(d4h_load(f2, header = TRUE)), c("a", "c"))

  expect_message(d4h_load(f2, header = FALSE), "A header will be  introduced")
  expect_message(d4h_load(f2, header = FALSE), "Successfully loaded")
  expect_identical(colnames(d4h_load(f2, header = FALSE)),
                   c("Column_1", "Column_2"))
  expect_identical(d4h_load(f2, header = FALSE)[1, 1], "a")

  # for multiple files
  expect_message(d4h_load(c(f1, f2)), "missing a header")
  expect_message(d4h_load(c(f1, f2)),
                 "Only proceed if you are sure that the columns align")
  expect_message(d4h_load(c(f1, f2)), "Successfully loaded 2")
  expect_identical(colnames(d4h_load(c(f1, f2))), c("a", "c"))
  expect_identical(d4h_load(c(f1, f2))[1, 1], "1")

  expect_error(d4h_load(c(f1, f2), header = TRUE), "do not match")

  expect_message(d4h_load(c(f1, f2), header = FALSE),
                 "A header will be  introduced")
  expect_message(d4h_load(c(f1, f2), header = FALSE), "Successfully loaded")
  expect_identical(colnames(d4h_load(c(f1, f2), header = FALSE)),
                   c("Column_1", "Column_2"))
  expect_identical(d4h_load(c(f1, f2), header = FALSE)[1, 1], "1")

  unlink(c(f1, f2))
})

### END
