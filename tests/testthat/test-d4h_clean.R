test_that("d4h_clean() fails with the initial checks", {
  df <- data.frame(a = 1, b = 2)

  # fails when data is not a data.frame
  expect_error(d4h_clean(1:5), "`data` must be a data.frame")

  # fails when both cols_to_remove and cols_to_include are provided
  expect_message(d4h_clean(df, cols_to_remove = "a", cols_to_include = "b"),
                 "either 'cols_to_remove' OR 'cols_to_include'")

  # fails when cols_to_include or cols_to_remove are not character vectors
  expect_message(d4h_clean(df, cols_to_include = 123),
                 "must be NULL or a character vector")
  expect_message(d4h_clean(df, cols_to_remove = 123),
                 "must be NULL or a character vector")

  # fails when threshold_remove is out of range or non-numeric
  expect_message(d4h_clean(df, threshold_remove = "high"),
                 "must be NULL or a single number")
  expect_message(d4h_clean(df, threshold_remove = 120),
                 "must be NULL or a single number")

  # fails when remove_rows is out of bounds
  expect_message(d4h_clean(df, remove_rows_missing = 120),
                 "'remove_rows_missing' must be NULL, a single string",
                 fixed = TRUE)
  expect_message(d4h_clean(df, remove_rows_missing = "high"),
                 "Could not find column 'high' in dataset")

  # fails when rename_columns input invalid
  expect_message(d4h_clean(df, rename_columns = 123),
                 "`rename_columns` must be NULL")

  # fails when rename_categories input invalid
  expect_message(d4h_clean(df, rename_categories = "wrong"),
                 "`rename_categories` must be NULL or a list")

  # fails when week_to_date not length > 2
  expect_message(d4h_clean(df, week_to_date = c("year", "week", "day")),
                 "`week_to_date` must be NULL or a character vector")

  # fails when month_to_date not length > 2
  expect_message(d4h_clean(df, month_to_date = c("year", "month", "day")),
                 "`month_to_date` must be NULL or a character vector")

  # fails when week_start invalid
  expect_error(d4h_clean(df, week_start = "WEEK42"),
               "'week_start' must be either 'Sunday', 'Monday', 'Tuesday'")

  # fails with week_to_date
  expect_message(d4h_clean(df, week_to_date = c("a")),
                 "high number of missing values",
                 fixed = TRUE)
  expect_message(d4h_clean(df, week_to_date = 20),
                 "`week_to_date` must be NULL or a character vector",
                 fixed = TRUE)

  # fails with month_to_date
  expect_message(d4h_clean(df, month_to_date = c("a")),
                 "high number of missing values",
                 fixed = TRUE)
  expect_message(d4h_clean(df, month_to_date = 20),
                 "`month_to_date` must be NULL or a character vector",
                 fixed = TRUE)

  # fails with date_to_weekdate
  expect_message(d4h_clean(df, date_to_weekdate = c("a", "b")),
                 "`date_to_weekdate` must be NULL or a single string",
                 fixed = TRUE)
  expect_message(d4h_clean(df, date_to_weekdate = 20),
                 "`date_to_weekdate` must be NULL or a single string",
                 fixed = TRUE)

  # fails with date_to_weeknumber
  expect_message(d4h_clean(df, date_to_weeknumber = c("a", "b")),
                 "`date_to_weeknumber` must be NULL or a single string",
                 fixed = TRUE)
  expect_message(d4h_clean(df, date_to_weeknumber = 20),
                 "`date_to_weeknumber` must be NULL or a single string",
                 fixed = TRUE)

  # fails with week_to_monthdate
  expect_message(d4h_clean(df, date_to_monthdate = c("a", "b")),
                 "`date_to_monthdate` must be NULL or a single string",
                 fixed = TRUE)
  expect_message(d4h_clean(df, date_to_monthdate = 20),
                 "`date_to_monthdate` must be NULL or a single string",
                 fixed = TRUE)

  # fails with date_to_monthnumber
  expect_message(d4h_clean(df, date_to_monthnumber = c("a", "b")),
                 "`date_to_monthnumber` must be NULL or a single string",
                 fixed = TRUE)
  expect_message(d4h_clean(df, date_to_monthnumber = 20),
                 "`date_to_monthnumber` must be NULL or a single string",
                 fixed = TRUE)

  # fails with date_to_yearnumber
  expect_message(d4h_clean(df, date_to_yearnumber = c("a", "b")),
                 "`date_to_yearnumber` must be NULL or a single string",
                 fixed = TRUE)
  expect_message(d4h_clean(df, date_to_yearnumber = 20),
                 "`date_to_yearnumber` must be NULL or a single string",
                 fixed = TRUE)
})

test_that("d4h_clean() works with cols_to_include", {
  df <- data.frame(a = 1, b = 2, c = 3)
  result <- d4h_clean(df, cols_to_include = c("a", "b"))
  expect_named(result, c("a", "b"))
})

test_that("d4h_clean() works with cols_to_remove", {
  df <- data.frame(a = 1, b = 2, c = 3)
  result <- d4h_clean(df, cols_to_remove = c("b"))
  expect_named(result, c("a", "c"))

  d4h_clean(df, cols_to_remove = c("a", "b"))
})

test_that("d4h_clean() removes columns above missing threshold", {
  df <- data.frame(
    a = c(1, 2, 3),
    b = c(NA, NA, NA),
    c = c(4, 5, 6)
  )
  result <- d4h_clean(df, threshold_remove = 50)
  expect_named(result, c("a", "c"))
})

test_that("d4h_clean() renames columns correctly", {
  df <- data.frame(Age = 1, Name = "Bob", `Full name` = "Bob Miller")
  result_lower <- d4h_clean(df, rename_columns = "lower")
  expect_true(all(names(result_lower) == c("age", "name", "full.name")))

  result_upper <- d4h_clean(df, rename_columns = "upper")
  expect_true(all(names(result_upper) == c("AGE", "NAME", "FULL.NAME")))

  result_spaces <- d4h_clean(df, rename_columns = "no_spaces")
  expect_true(all(names(result_spaces) == c("Age", "Name", "Full.name")))

  rename_vec <- c(Age = "age_years",
                  Name = "patient_name",
                  `Full.name` = "full_name")
  result_custom <- d4h_clean(df, rename_columns = rename_vec)
  expect_true(all(names(result_custom) == c("age_years",
                                            "patient_name",
                                            "full_name")))
})

test_that("d4h_clean() renames categories correctly", {
  df <- data.frame(status = c("yes", "no", "Yes", "Negative"))
  rename_cats <- list(status = c("Yes" = "Positive", "no" = "negative"))
  result <- d4h_clean(df, rename_categories = rename_cats)
  expect_identical(result$status,
                   c("Positive", "negative", "Positive", "Negative"))
})

test_that("d4h_clean() handles week_to_date with one YYYY-MM column", {
  df <- data.frame(epiweek = c("2023-01", "2023-02"),
                   date = c("2023-01-01", "2023-01-08"))
  res1 <- d4h_clean(df, week_to_date = "epiweek")
  expect_true("epiweek_weekdate" %in% names(res1))
  expect_message(d4h_clean(df, week_to_date = date),
                 "Transforming from epiweek to date has failed")
})

test_that("d4h_clean() handles week_to_date with two columns", {
  df <- data.frame(year = c(2023, 2023),
                   week = c(1, 2),
                   date = c("2023-01-01", "2023-01-08"))

  result <- d4h_clean(df, week_to_date = c("year", "week"))
  expect_true("year_week_weekdate" %in% names(result))
  expect_message(d4h_clean(df, week_to_date = c("year", "date", "week")),
                 "Transforming from epiweek to date has failed")
})

test_that("d4h_clean() handles month_to_date with one YYYY-MM column", {
  df <- data.frame(month = c("2023-01", "2023-02"),
                   date = c("2023-01-01", "2023-01-08"))
  res1 <- d4h_clean(df, month_to_date = "month")
  expect_true("month_monthdate" %in% names(res1))
  expect_message(d4h_clean(df, month_to_date = date),
                 "Transforming from month to date has failed")
})

test_that("d4h_clean() handles month_to_date with two columns", {
  df <- data.frame(year = c(2023, 2023),
                   month = c(1, 2),
                   date = c("2023-01-01", "2023-01-08"))

  result <- d4h_clean(df, month_to_date = c("year", "month"))
  expect_true("year_month_monthdate" %in% names(result))
  expect_message(d4h_clean(df, month_to_date = c("year", "date", "month")),
                 "Transforming from month to date has failed")
})

test_that("d4h_clean() handles renamed columns correctly (passing new names)", {
  df <- data.frame(epiweek = c("2023-01", "2023-02"),
                   month = c("2023-01", "2023-02"),
                   date = c("2023-01-01", "2023-01-08"),
                   patient = c("Mario", "Maria"),
                   phone_number = c("123-456-7890", "987-654-3210"))

  msgs <- capture_messages(
    d4h_clean(
      df,
      rename_columns = c("epiweek" = "epiyw",
                         "month" = "mmm",
                         "date" = "dt",
                         "patient" = "name"),
      remove_rows_missing = "epiyw",
      rename_categories = list("name" = c("Mario" = "mario")),
      date_to_weekdate = "dt",
      date_to_weeknumber = "dt",
      week_to_date = "epiyw",
      month_to_date = "mmm",
      date_to_monthdate = "dt",
      date_to_monthnumber = "dt",
      date_to_yearnumber = "dt",
      cols_to_include = c("dt", "mmm", "name", "epiyw")
    )
  )

  expect_true(any(grepl("rows with missing values completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("categories completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("date to weekdate completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("date to weeknumber completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("week to date completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("month to date completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("date to monthdate completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("date to monthnumber completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("date to yearnumber completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Including columns completed successfully",
                        msgs, fixed = TRUE)))
})

test_that("d4h_clean() handles renamed columns correctly (passing old names)", {
  df <- data.frame(epiweek = c("2023-01", "2023-02"),
                   month = c("2023-01", "2023-02"),
                   date = c("2023-01-01", "2023-01-08"),
                   patient = c("Mario", "Maria"),
                   phone_number = c("123-456-7890", "987-654-3210"))

  msgs <- capture_messages(
    d4h_clean(
      df,
      rename_columns = c("epiweek" = "epiyw",
                         "month" = "mmm",
                         "date" = "dt",
                         "patient" = "name"),
      remove_rows_missing = "epiweek",
      rename_categories = list("patient" = c("Mario" = "mario")),
      date_to_weekdate = "date",
      date_to_weeknumber = "date",
      week_to_date = "epiweek",
      month_to_date = "month",
      date_to_monthdate = "date",
      date_to_monthnumber = "date",
      date_to_yearnumber = "date",
      cols_to_include = c("epiweek", "month", "date", "patient")
    )
  )

  expect_true(any(grepl("Removing rows with missing values completed successfu",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Renaming categories completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Transforming date to weekdate completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Transforming date to weeknumber completed successfull",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Transforming week to date completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Transforming month to date completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Transforming date to monthdate completed successfully",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Transforming date to monthnumber completed successful",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Transforming date to yearnumber completed successfull",
                        msgs, fixed = TRUE)))
  expect_true(any(grepl("Including columns completed successfully",
                        msgs, fixed = TRUE)))
})

test_that("d4h_clean() creates _month, _year, _week columns", {
  df <- data.frame(date = as.Date("2023-01-15"))
  res1 <- d4h_clean(df, date_to_monthdate = "date")
  expect_true("date_monthdate" %in% names(res1))

  res2 <- d4h_clean(df, date_to_monthnumber = "date")
  expect_true("date_monthnumber" %in% names(res2))

  res3 <- d4h_clean(df, date_to_yearnumber = "date")
  expect_true("date_year" %in% names(res3))
})

test_that("week_to_date handles week_start correctly", {
  df <- data.frame(epiweek = c("2025-52", "2025-53", "2025-53", "2025-53",
                               "2025-53", "2025-53", "2025-53", "2025-53",
                               "2026-01", "2026-01", "2026-01", "2026-01",
                               "2026-01"))

  result <- d4h_clean(df, week_to_date = "epiweek", week_start = "Sunday")
  expect_identical(result$epiweek_weekdate,
                   as.Date(c("2025-12-21", "2025-12-28", "2025-12-28",
                             "2025-12-28", "2025-12-28", "2025-12-28",
                             "2025-12-28", "2025-12-28", "2026-01-04",
                             "2026-01-04", "2026-01-04", "2026-01-04",
                             "2026-01-04")))
  result2 <- d4h_clean(df, week_to_date = "epiweek", week_start = "Monday")
  expect_identical(result2$epiweek_weekdate,
                   as.Date(c("2025-12-22", "2025-12-29", "2025-12-29",
                             "2025-12-29", "2025-12-29", "2025-12-29",
                             "2025-12-29", "2025-12-29", "2025-12-29",
                             "2025-12-29", "2025-12-29", "2025-12-29",
                             "2025-12-29")))
})

test_that("date_to_weekdate handles week_start correctly", {
  df <- data.frame(date = seq.Date(from = as.Date("2025-12-27"),
                                   to = as.Date("2026-01-08"),
                                   by = "day"))

  result <- d4h_clean(df, date_to_weekdate = "date", week_start = "Sunday")
  expect_identical(result$date_weekdate,
                   as.Date(c("2025-12-21", "2025-12-28", "2025-12-28",
                             "2025-12-28", "2025-12-28", "2025-12-28",
                             "2025-12-28", "2025-12-28", "2026-01-04",
                             "2026-01-04", "2026-01-04", "2026-01-04",
                             "2026-01-04")))
  result2 <- d4h_clean(df, date_to_weekdate = "date", week_start = "Monday")
  expect_identical(result2$date_weekdate,
                   as.Date(c("2025-12-22", "2025-12-22", "2025-12-29",
                             "2025-12-29", "2025-12-29", "2025-12-29",
                             "2025-12-29", "2025-12-29", "2025-12-29",
                             "2026-01-05", "2026-01-05", "2026-01-05",
                             "2026-01-05")))

  result <- d4h_clean(df, date_to_weekdate = "date", week_start = "Sunday")
  d4h_clean(df, date_to_weeknumber = "date", week_start = "Monday")
})

test_that("date_to_weeknumber handles week_start correctly", {
  df <- data.frame(date = seq.Date(from = as.Date("2025-12-27"),
                                   to = as.Date("2026-01-08"),
                                   by = "day"))

  result <- d4h_clean(df, date_to_weeknumber = "date", week_start = "Sunday")
  expect_identical(result$date_epiyw, c("2025-52", "2025-53", "2025-53",
                                        "2025-53", "2025-53", "2025-53",
                                        "2025-53", "2025-53", "2026-01",
                                        "2026-01", "2026-01", "2026-01",
                                        "2026-01"))
  result2 <- d4h_clean(df, date_to_weeknumber = "date", week_start = "Monday")
  expect_identical(result2$date_epiyw, c("2025-52", "2025-52", "2026-01",
                                         "2026-01", "2026-01", "2026-01",
                                         "2026-01", "2026-01", "2026-01",
                                         "2026-02", "2026-02", "2026-02",
                                         "2026-02"))
})

test_that("d4h_clean() creates new columns with the correct names", {
  df <- data.frame(dt = as.Date("2023-01-10"))

  result <- d4h_clean(
    df,
    date_to_weeknumber = "dt",
    date_to_weekdate = "dt",
    date_to_monthdate = "dt",
    date_to_monthnumber = "dt",
    date_to_yearnumber = "dt"
  )
  expected_cols <- c(
    "dt_epiyw",
    "dt_weekdate",
    "dt_monthdate",
    "dt_monthnumber",
    "dt_year"
  )

  expect_true(all(expected_cols %in% names(result)))
})

test_that("d4h_clean() errors if unknown columns are passed", {
  df <- data.frame(x = 1)

  cases <- list(
    rename_columns       = "Renaming columns failed",
    remove_rows_missing  = "Removing rows with missing values failed",
    rename_categories    = "Rename categories failed",
    date_to_weekdate     = "Transforming date to weekdate failed",
    date_to_weeknumber   = "Transforming date to weeknumber failed",
    week_to_date         = "Transforming from epiweek to date has failed",
    month_to_date        = "Transforming from month to date has failed",
    date_to_monthdate    = "Transforming date to monthdate failed",
    date_to_monthnumber  = "Transforming date to monthnumber failed",
    date_to_yearnumber   = "Transforming date to yearnumber failed",
    cols_to_include      = "Including columns failed",
    cols_to_remove       = "Removing columns failed",
    threshold_remove     = "Rename categories failed"
  )

  for (arg in names(cases)) {
    expect_message(
      do.call(d4h_clean, c(list(data = df), setNames(list("unknown"), arg))),
      cases[[arg]],
      info = paste("Failed for argument:", arg)
    )
  }
})


test_that("d4h_clean() catches parameter typos", {
  df <- data.frame(dt = as.Date("2023-01-10"))

  expect_error(d4h_clean(data = dt, rename_caytegory = c("bla")),
               "Did you mean 'rename_categories'?")
  expect_error(d4h_clean(data = dt, week_to_dates = c("bla")),
               "Did you mean 'week_to_date'?")
  expect_error(d4h_clean(data = dt, col_to_include = c("bla")),
               "Did you mean 'cols_to_include'?")
  expect_error(d4h_clean(data = dt, Date_to_Monthnumber = c("bla")),
               "Did you mean 'date_to_monthnumber'?")
  expect_error(d4h_clean(data = dt, Columns_to_include = c("bla")),
               "Check if this is a typo.")
  expect_error(d4h_clean(data = dt, biasdjust = c("bla")),
               "Check if this is a typo.")
  expect_error(d4h_clean(data = dt, downscale = c("bla")),
               "Check if this is a typo.")
  expect_error(d4h_clean(data = dt, date_to_yeardate = c("bla")),
               "Check if this is a typo.")
})
