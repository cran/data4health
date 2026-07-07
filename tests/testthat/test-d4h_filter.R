# check tests
test_that("d4h_filter() fails with incorrect input", {
  df <- data.frame(
    Age = c(25, 30, 22),
    Name = c("Alice", "Bob", "Charlie")
  )

  # not a dataframe
  expect_error(d4h_filter("not_a_df", Age = list(over = 25)),
               "`data` must be a data.frame")
  expect_error(d4h_filter(1:3, Age = list(over = 25)),
               "`data` must be a data.frame")
  expect_error(d4h_filter(NULL, Age = list(over = 25)),
               "`data` must be a data.frame")

  # no filter passed
  expect_error(d4h_filter(df),
               "Provide at least one column to filter by")

  # invalid column
  expect_error(d4h_filter(df, Height = list(over = 170)),
               "is not present in the dataframe")

  # invalid filter for numeric
  expect_message(d4h_filter(df, Age = list(include = c(25, 30))),
                 " was converted to ")
})


test_that("d4h_filter() works correctly with numeric filters", {
  df <- data.frame(
    ID = 1:5,
    Age = c(25, 30, 22, 28, 35)
  )

  # over
  result <- d4h_filter(df, Age = list(over = 25))
  expect_s3_class(result, "data.frame")
  expect_true(all(result$Age >= 25))

  # under
  result <- d4h_filter(df, Age = list(under = 28))
  expect_true(all(result$Age <= 28))

  # between
  result <- d4h_filter(df, Age = list(between = c(25, 30)))
  expect_true(all(result$Age >= 25 & result$Age <= 30))

  # successfull message
  expect_message(d4h_filter(df, Age = list(over = 25)),
                 "Successfully filtered the dataset.")

  # input is character
  expect_error(d4h_filter(df, Age = list(between = c("Bob", "Maria"))),
               "however you are trying to filter using")

  # input is dates
  expect_error(d4h_filter(df, Age = list(between = c(as.Date("2020-01-01",
                                                             "2021-01-01")))),
               "however you are trying to filter using")
})

test_that("d4h_filter() works correctly with Date filters", {
  df <- data.frame(
    Name = c("Alice", "Bob", "Charlie", "David"),
    Date = as.Date(c("2023-01-01", "2023-02-15", "2023-03-20", "2023-04-25"))
  )

  # after
  result <- d4h_filter(df, Date = list(after = as.Date("2023-02-01")))
  expect_true(all(result$Date >= as.Date("2023-02-01")))

  # before
  result <- d4h_filter(df, Date = list(before = as.Date("2023-03-01")))
  expect_true(all(result$Date <= as.Date("2023-03-01")))

  # during
  result <- d4h_filter(df, Date = list(during = as.Date(c("2023-02-01",
                                                          "2023-04-01"))))
  expect_true(all(result$Date >= as.Date("2023-02-01") &
                    result$Date <= as.Date("2023-04-01")))

  # successfull message
  expect_message(d4h_filter(df, Date = list(after = as.Date("2023-02-01"))),
                 "Successfully filtered the dataset.")

  # input is character
  expect_error(d4h_filter(df, Date = list(include = c("Bob", "Maria"))),
               "however you are trying to filter using")

  # input is numeric
  expect_error(d4h_filter(df, Date = list(between = c(2020, 2021))),
               "however you are trying to filter using")
})

test_that("d4h_filter() works correctly with character filters", {
  df <- data.frame(
    Name = c("Alice", "Bob", "Charlie", "David", "Emily"),
    City = c("New York", "London", "Paris", "Tokyo", "Sydney"),
    stringsAsFactors = FALSE
  )

  # include
  result <- d4h_filter(df, City = list(include = c("London", "Tokyo")))
  expect_true(all(result$City %in% c("London", "Tokyo")))

  # exclude
  result <- d4h_filter(df, City = list(exclude = c("London", "Tokyo")))
  expect_false(any(result$City %in% c("London", "Tokyo")))

  # match
  result <- d4h_filter(df, City = list(match = "yo"))
  expect_true(all(grepl("yo", result$City, ignore.case = TRUE)))

  # starts
  result <- d4h_filter(df, City = list(starts = "N"))
  expect_true(all(grepl("^N", result$City)))

  # ends
  result <- d4h_filter(df, City = list(ends = "s"))
  expect_true(all(grepl("s$", result$City)))

  # successfull message
  expect_message(d4h_filter(df, City = list(include = c("London", "Tokyo"))),
                 "Successfully filtered the dataset.")

  # input is Date
  expect_error(d4h_filter(df, City = list(include = c(as.Date("2020-01-01",
                                                              "2021-01-01")))),
               "however you are trying to filter using")

  # input is numeric
  expect_error(d4h_filter(df, City = list(between = c(2020, 2021))),
               "however you are trying to filter using")


  # wrong filter criterium
  expect_error(d4h_filter(df, City = list(during = c("London", "Paris"))),
               " is not valid. Since column ")
})

test_that("d4h_filter() handles mixed filters across multiple columns", {
  df <- data.frame(
    Name = c("Alice", "Bob", "Charlie", "David", "Emily"),
    Age = c(25, 30, 22, 28, 35),
    Date = as.Date(c("2023-01-15", "2023-02-20", "2023-03-05",
                     "2023-04-10", "2023-05-18")),
    stringsAsFactors = FALSE
  )

  result <- d4h_filter(
    df,
    Age = list(over = 25),
    Date = list(between = as.Date(c("2023-02-01", "2023-04-15")))
  )

  expect_true(all(result$Age >= 25))
  expect_true(all(result$Date >= as.Date("2023-02-01") &
                    result$Date <= as.Date("2023-04-15")))
})

### END
