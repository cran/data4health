test_that("d4h_save() fails for non-data.frame input", {
  expect_error(d4h_save(data = 1:3, name = "tmp", format = "csv"),
               "'data' needs to be a data.frame")
})


test_that("d4h_save() fails for invalid format", {
  df <- data.frame(a = 1)
  expect_error(
    d4h_save(df, name = "tmp", format = "txt"),
    "is not in the available"
  )
})

test_that("d4h_save() creates files correctly", {
  df <- data.frame(x = 1:3, y = letters[1:3])

  # Temporary directory for testing
  tmpdir <- tempdir()

  # Supported formats
  formats <- c("csv", "csv2", "rds", "json", "xlsx")

  for (ext in formats) {
    fpath <- file.path(tmpdir, paste0("test_file.", ext))

    # Run function
    d4h_save(df, name = file.path(tmpdir, "test_file"), format = ext)

    # Check file exists
    expect_true(file.exists(fpath))

    # Check that the file can be read back for formats that are easy to test
    if (ext == "csv") {
      df2 <- read.csv(fpath)
      expect_equal(df, df2)
    } else if (ext == "csv2") {
      fpath2 <- file.path(tmpdir, "test_file2.csv2")
      d4h_save(df, name = file.path(tmpdir, "test_file2"), format = "csv2")
      expect_true(file.exists(fpath2))
    } else if (ext == "dbf") {
      df2 <- foreign::read.dbf(fpath, as.is = TRUE)
      expect_equal(df, df2)
    } else if (ext == "rds") {
      df2 <- readRDS(fpath)
      expect_equal(df, df2)
    } else if (ext == "json") {
      df2 <- jsonlite::read_json(fpath, simplifyVector = TRUE)
      expect_equal(df, df2)
    } else if (ext == "xlsx") {
      df2 <- readxl::read_xlsx(fpath)
      expect_equal(as.data.frame(df2), df)
    }
  }
})

test_that("d4h_save() auto-generates a name when name is NULL", {
  df <- data.frame(a = 1:3)
  d4h_save(df)
  # should create at least one file in the working dir starting with data4health
  generated <- list.files(pattern = "^data4health_.*\\.(csv)$")
  expect_gte(length(generated), 1)
  # clean up
  file.remove(generated)
})

test_that("Function behaves correctly when filename includes extension", {
  withr::local_dir(tempdir())
  on.exit({
    file.remove(file.path(tempdir(), "test.csv"))
    file.remove(file.path(tempdir(), "test.rds"))
  })

  df  <- data.frame(a = 1:3)

  expect_message(d4h_save(df, name = "test.csv"),
                 "Creating file 'test.csv'")
  expect_message(d4h_save(df, name = "test.csv", format = "csv"),
                 "Creating file 'test.csv'")
  expect_message(d4h_save(df, name = "test.csv", format = "rds"),
                 "Creating file 'test.csv'")
  expect_message(d4h_save(df, name = "test.csv", format = "rds"),
                 "Filename included an extension")
  expect_message(d4h_save(df, name = "test.rds", format = "rds"),
                 "Creating file 'test.rds'")
  expect_message(d4h_save(df, name = "test.rds"),
                 "Creating file 'test.rds'")
  expect_message(d4h_save(df, name = "test.rds"),
                 "Filename included an extension")
})

### END
