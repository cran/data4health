
test_that("d4h_aggregate() fails for invalid data input", {
  # data is not a dataframe
  expect_error(
    d4h_aggregate(data = 123, space_col = "space", time_col = "day"),
    "'data' must be a dataframe."
  )

  # data does not exist
  expect_error(
    d4h_aggregate(data = "nonexistent.csv", space_col = "space"),
    "Cannot find the file"
  )
})

test_that("d4h_aggregate() works with dataframe input", {
  data <- data.frame(
    space = c("A", "B", "B", "B"),
    day = c("2023-01-15", "2023-05-20", "2023-01-27", "2023-02-02"),
    month = c("2023-01-01", "2023-05-01", "2023-01-01", "2023-02-01"),
    gender = c("Male", "Female", "Female", "Female")
  )

  # simple aggregation
  result <- d4h_aggregate(data, space_col = "space", time_col = "month")
  expect_s3_class(result, "data.frame")
  expect_true(all(c("space", "month", "cases") %in% names(result)))
  expect_equal(sum(result$cases), nrow(data))

  expect_message(d4h_aggregate(data, space_col = "space", time_col = "month"),
                 "Aggregation completed successfully.")

  # aggregation with additional column
  result2 <- d4h_aggregate(data,
                           space_col = "space",
                           time_col = "month",
                           add_col = "gender")
  expect_true(all(c("space", "month", "gender", "cases") %in% names(result2)))
  expect_equal(sum(result2$cases), nrow(data))

  # test passing time column with all_spaces
  expect_message(d4h_aggregate(data, time_col = "month",
                               all_spaces = c("A", "B")),
                 "Argument 'all_spaces' will not be used")

  # test passing space column with all_times
  expect_message(d4h_aggregate(data, space_col = "space",
                               all_times = c("2023-01-01")),
                 "Argument 'all_times' will not be used")

  # test only all_spaces
  expect_error(d4h_aggregate(data, all_spaces = c("A", "B")),
               "Nothing to aggregate by. Please provide a 'time_col', 'space_")

  # test only all_times
  expect_error(d4h_aggregate(data, all_times = "month"),
               "Nothing to aggregate by. Please provide a 'time_col', 'space_")

  # test only temporal aggregation
  expect_message(d4h_aggregate(data, time_col = "month"),
                 "The aggregation will be done without any spatial resolution.")

  # test only spatial aggregation
  expect_message(d4h_aggregate(data, space_col = "space"),
                 "The aggregation will be done without any temporal resolution")

  # test only other aggregation
  expect_length(capture_messages(d4h_aggregate(data, add_col = "gender")), 3)

  expect_message(d4h_aggregate(data, add_col = "gender"),
                 "No 'time_col' was passed. The aggregation will be done with")
  expect_message(d4h_aggregate(data, add_col = "gender"),
                 "No 'space_col' was passed. The aggregation will be done with")
  expect_message(d4h_aggregate(data, add_col = "gender"),
                 "Aggregation completed successfully.")
})

test_that("d4h_aggregate() converts time_col to Date class if possible", {
  data <- data.frame(
    space = c("A", "A", "B"),
    day = c("2023-01-15", "2023-01-15", "2023-02-01"),
    month = c("January", "January", "February")
  )

  # function should convert to Date class
  result <- d4h_aggregate(data, space_col = "space", time_col = "day")
  expect_s3_class(result$day, "Date")

  # function should not convert to Date class
  result <- d4h_aggregate(data, space_col = "space", time_col = "month")
  expect_type(result$month, "character")
})

test_that("d4h_aggregate() handles missing columns properly", {
  data <- data.frame(a = 1:3, b = 2:4)
  expect_error(
    d4h_aggregate(data, space_col = "space", time_col = "time"),
    "is not present in the dataframe"
  )
})

test_that("d4h_aggregate() expands with all_spaces and all_times", {
  data <- data.frame(
    space = c("A", "B"),
    day = as.Date(c("2023-01-01", "2023-01-02")),
    gender = c("Male", "Female")
  )

  all_spaces <- c("A", "B", "C")
  all_times <- seq(as.Date("2023-01-01"), as.Date("2023-01-03"), by = "1 day")

  result <- d4h_aggregate(
    data,
    space_col = "space",
    time_col = "day",
    add_col = "gender",
    all_spaces = all_spaces,
    all_times = all_times
  )

  expect_true(all(all_spaces %in% result$space))
  expect_true(all(all_times %in% result$day))
  expect_false(anyNA(result$cases))
  expect_true(all(result$cases >= 0))
})

test_that("d4h_aggregate() with mutiple columns to aggregate by", {
  data <- data.frame(
    space = c("a", "b", "b"),
    SPACE1 = c("A", "B", "C"),
    SPACE2 = c("A", "B", "B"),
    day = as.Date(c("2023-01-01", "2023-02-01", "2023-02-01")),
    month1 = c("january", "february", "februury"),
    month2 = c("january", "february", "february"),
    gender = c("Male", "Female", "Male")
  )

  expect_message(d4h_aggregate(data,
                               time_col = "day",
                               space_col = c("space", "SPACE1")),
                 "two columns for space aggregation, however they do not match")
  expect_message(d4h_aggregate(data,
                               space_col = "space",
                               time_col = c("day", "month1")),
                 "two columns for time aggregation, however they do not match")

  result <- d4h_aggregate(data, space_col = c("space", "SPACE2"))
  expect_setequal(colnames(result)[colnames(result) %in% c("space", "SPACE2")],
                  c("space", "SPACE2"))

  result <- d4h_aggregate(data, time_col = c("day", "month2"))
  expect_setequal(colnames(result)[colnames(result) %in% c("day", "month2")],
                  c("day", "month2"))


})

test_that("d4h_aggregate() correctly loads usign d4h_load()", {
  data <- data.frame(
    space = c("A", "B", "B", "B"),
    day = c("2023-01-15", "2023-05-20", "2023-01-27", "2023-02-02")
  )

  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))

  write.csv(data, tmp, row.names = FALSE)

  result_dataframe <- d4h_aggregate(data, space_col = "space")
  result_filename  <- d4h_aggregate(tmp, space_col = "space")
  expect_identical(result_dataframe, result_filename)
})


test_that("d4h_aggregate() expands add_col to all space-time combinations", {
  data <- data.frame(
    space = c("A", "A", "B"),
    day   = as.Date(c("2023-01-01", "2023-01-01", "2023-01-01")),
    sex   = c("M", "F", "M")
  )
  # space A has both M and F; space B only has M
  result <- d4h_aggregate(
    data, space_col = "space", time_col = "day", add_col = "sex"
  )

  # space B should gain an F row with cases = 0
  b_female <- result[result$space == "B" & result$sex == "F", ]
  expect_equal(nrow(b_female), 1)
  expect_equal(b_female$cases, 0)

  # total cases are preserved
  expect_equal(sum(result$cases), nrow(data))

  # every sex category appears for every space
  expect_setequal(result$sex[result$space == "A"], c("M", "F"))
  expect_setequal(result$sex[result$space == "B"], c("M", "F"))
})

test_that("d4h_aggregate() expands multiple add_col to full combination grid", {
  data <- data.frame(
    space = c("A", "A", "A"),
    sex   = c("M", "F", "M"),
    age   = c("young", "young", "old")
  )
  result <- d4h_aggregate(data, space_col = "space", add_col = c("sex", "age"))

  f_old <- result[result$sex == "F" & result$age == "old", ]
  expect_equal(nrow(f_old), 1)
  expect_equal(f_old$cases, 0)

  # total cases are preserved
  expect_equal(sum(result$cases), nrow(data))
})

test_that("d4h_aggregate() catches parameter typos", {
  df <- data.frame(dt = as.Date("2023-01-10"))

  expect_error(d4h_aggregate(data = dt, time_cols = c("bla")),
               "Did you mean 'time_col'?")
  expect_error(d4h_aggregate(data = dt, add.col = c("bla")),
               "Did you mean 'add_col'?")
  expect_error(d4h_aggregate(data = dt, spece_col = c("bla")),
               "Did you mean 'space_col'?")
  expect_error(d4h_aggregate(data = dt, All_times = c("bla")),
               "Did you mean 'all_times'?")
  expect_error(d4h_aggregate(data = dt, Columns_to_include = c("bla")),
               "Check if this is a typo.")
  expect_error(d4h_aggregate(data = dt, biasdjust = c("bla")),
               "Check if this is a typo.")
  expect_error(d4h_aggregate(data = dt, downscale = c("bla")),
               "Check if this is a typo.")
  expect_error(d4h_aggregate(data = dt, area_col = c("bla")),
               "Check if this is a typo.")
})
