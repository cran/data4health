#' Clean the health data
#'
#' @description 'd4h_clean()' performs basic data
#' cleaning operations on health-related datasets. Among others,
#' it handles missing values, column renaming, date transformations,
#' and outlier detection.
#' @param data A data.frame containing your health data.
#' @param cols_to_include Columns to be included.
#' @param cols_to_remove Columns to be removed.
#' @param rename_columns Either "lower" to transform all column to lower case,
#' "upper" to transform all column names in upper case, "no_spaces" to replace
#' all spaces by underscores or a named character vector of current column names
#' and how to rename them.
#' @param remove_rows_missing Character vector of variables where empty or NA
#' entries should be deleted from the table.
#' @param threshold_remove Numerical from 0-100. Columns with a
#' higher percentage of missing values than this will be excluded.
#' @param rename_categories A named list where each name is a column
#'  and the value is a named vector containing the current and new name.
#' @param week_to_date `week_to_date` must be NULL or a character vector
#' specifying where epiweek information is stored. It can the name of a column
#' containing year and week combined, in 'YYYY-MM' format, or the names of two
#' columns, where the first contains the year and the second contains the week.
#' A new column with the original column name and the appendix "_weekdate"  will
#' be created. The start of the week can be set by using parameter "week_start".
#' Default is "Sunday".
#' @param month_to_date `month_to_date` must be NULL or a character vector
#' specifying where the month and year information is stored. It can the name of
#' a column containing year and month combined, in 'YYYY-MM' format, or the
#' names of two columns, where the first contains the year and the second
#' contains the month. A new column with the original column name and the
#' appendix "_monthdate"  will be created.
#' @param date_to_weekdate column name that contains the date to be transformed.
#' Returns the first day of the week in dateformat. A new column with the
#' original column name and the appendix "_weekdate"  will be created. The start
#' of the week can be set by using parameter "week_start". Default is "Sunday".
#' @param date_to_weeknumber column name that contains the date to be
#' transformed. Returns a column with the week number. A new column with the
#' original column name and the appendix "_epiyw" will be created. The start of
#' the week can be set by using parameter "week_start". Default is "Sunday".
#' @param week_start The day which indicates the start of the week.
#' Default is "Sunday".
#' @param date_to_monthdate Which column should be transformed to the date of
#' the first day of the month? A new column named with the original column name
#' and the appendix "_monthdate"  will be created.
#' @param date_to_monthnumber Which column should be transformed to the number
#' of the month (i.e. 1-12)? A new column named with the original column name
#' and the appendix "_monthnumber"  will be created.
#' @param date_to_yearnumber Which column should be transformed to year? A new
#' column named with the original column name and the appendix "_year"  will
#' be created".
#' @param ... Reserved for internal use. If you misspell an argument name, the
#' function will return a helpful error message suggesting the correct one.
#' @return A data.frame with the cleaned data.
#' @examples
#' # basic cleaning
#' head(example_dataset)
#'
#' # rename all columns to lower case
#' clean_lower <- d4h_clean(
#'   data = example_dataset,
#'   rename_columns = "lower"
#' )
#' colnames(example_dataset)
#' colnames(clean_lower)
#'
#' # remove selected columns
#' clean_removed <- d4h_clean(
#'   data = example_dataset,
#'   cols_to_remove = c("NOTES", "LOCALCOD")
#' )
#' colnames(example_dataset)
#' colnames(clean_removed)
#'
#' # remove rows with missing sex
#' clean_no_missing_sex <- d4h_clean(
#'   data = example_dataset,
#'   remove_rows_missing = "SEXO"
#' )
#' nrow(example_dataset)
#' nrow(clean_no_missing_sex)
#'
#' # remove variables with more than 50% missing values
#' clean_threshold <- d4h_clean(
#'   data = example_dataset,
#'   threshold_remove = 50
#' )
#' colnames(example_dataset)
#' colnames(clean_threshold)
#'
#' # transform DATE_INI to epidemiological week variables
#' clean_epiweek <- d4h_clean(
#'   data = example_dataset,
#'   date_to_weekdate = "DATE_INI",
#'   date_to_weeknumber = "DATE_INI"
#' )
#' colnames(clean_epiweek)
#' head(clean_epiweek[, c("DATE_INI_weekdate", "DATE_INI_epiyw")])
#'
#' # transform DATE_INI to month and year variables
#' clean_month_year <- d4h_clean(
#'   data = example_dataset,
#'   date_to_monthdate = "DATE_INI",
#'   date_to_monthnumber = "DATE_INI",
#'   date_to_yearnumber = "DATE_INI"
#' )
#' colnames(clean_month_year)
#' head(clean_month_year[, c("DATE_INI_monthdate",
#'                           "DATE_INI_monthnumber",
#'                           "DATE_INI_year")])
#' @importFrom GHRexplore date_to_epiyw
#' @importFrom GHRexplore epiyw_to_date
#' @importFrom lubridate floor_date
#' @export

d4h_clean <- function(data,
                      cols_to_remove = NULL,
                      cols_to_include = NULL,
                      threshold_remove = NULL,
                      remove_rows_missing = NULL,
                      rename_columns = NULL,
                      rename_categories = NULL,
                      week_to_date = NULL,
                      month_to_date = NULL,
                      date_to_weekdate = NULL,
                      date_to_weeknumber = NULL,
                      week_start = "Sunday",
                      date_to_monthdate = NULL,
                      date_to_monthnumber = NULL,
                      date_to_yearnumber = NULL,
                      ...) {

  # check that all arguments are written correctly
  dots <- list(...)
  .check_unused_args(d4h_clean, dots)

  # check that data is correct
  if (!is.data.frame(data)) {
    stop("\u274c `data` must be a data.frame.", call. = FALSE)
  }

  # check that week_start is correct
  wdays <- c("Sunday", "Monday", "Tuesday", "Wednesday",
             "Thursday", "Friday", "Saturday")
  if (!week_start %in% wdays) {
    stop("\u274c 'week_start' must be either 'Sunday', 'Monday', 'Tuesday',
         'Wednesday', 'Thursday', 'Friday', or 'Saturday').")
  }

  #check that only cols_to_remove or cols_to_include was provided
  if (!any(is.null(cols_to_remove), is.null(cols_to_include))) {
    cols_to_remove <- NULL
    message("\u26a0  You can provide either 'cols_to_remove' OR 'cols_to",
            "_include',\nbut not both. In this case, cols_to_remove will",
            " skipped.")
  }

  # check that rename_columns has correct input
  # rename columns
  tryCatch(
    {
      # check if user passed rename_columns, else skip to next step
      if (!is.null(rename_columns)) {
        # valid user input
        if (!(is_named_char(rename_columns) ||
              ## check if this line is necessary
              (is.character(rename_columns) && length(rename_columns) == 1 && 
              rename_columns %in% c("lower", "upper", "no_spaces")))) {
          stop("\u274c `rename_columns` must be NULL, a named character ",
               "vector,  or one of 'lower', 'upper' or 'no_spaces'.",
               call. = FALSE)
        }

        column_not_found <- c()
        
        # modify the column names
        if (length(rename_columns) == 1 && rename_columns == "lower") {
          colnames(data) <- tolower(colnames(data))
        } else if (length(rename_columns) == 1 && rename_columns == "upper") {
          colnames(data) <- toupper(colnames(data))
        } else if (length(rename_columns) == 1 && rename_columns == "no_spaces") {
          colnames(data) <- gsub(" ", "_", colnames(data), fixed = TRUE)
        } else {
          for (col in names(rename_columns)){
            if (col %in% colnames(data)) {
              colnames(data)[colnames(data) == col] <- rename_columns[[col]]
            } else {
              column_not_found <- append(column_not_found, col)
            }
          }
        }
        if (length(column_not_found) == length(rename_columns)) {
          message("\u274c  Renaming columns failed. ",
                  "None of the columns to rename were found in the data.")
        } else if (length(column_not_found) > 0) {
          message("\u26a0  The following columns were not found in the data: ",
                  paste(column_not_found, collapse = ", "), ".")
        } else {
          message("\u2705 Renaming columns completed successfully.")
        }
      }
      data
    },
    error = function(e) {
      message("\u274c  Renaming columns failed: ", e$message)
      data
    }
  )

  # cols_to_include
  tryCatch(
    {
      # check if user passed cols_to_include, else skip to next step
      if (!is.null(cols_to_include)) {

        # valid user input,  check cols_to_include
        if (!(is.character(cols_to_include) && !anyNA(cols_to_include))) {
          stop("`cols_to_include` must be NULL or a character vector of ",
               "column names.", call. = FALSE)
        }

        # add old and renamed column names
        cols_to_include <- vapply(
          cols_to_include,
          .resolve_col,
          character(1),
          data = data,
          rename_columns = rename_columns
        )

        existing <- intersect(cols_to_include, colnames(data))
        missing <- setdiff(cols_to_include, colnames(data))

        # check if passed columns are in the dataset
        if (length(existing) == 0) {
          stop("None of the passed columns are present in the data.")
        } else {
          data <- data[, names(data) %in% existing]
        }

        if (all(cols_to_include %in% colnames(data))) {
          message("\u2705 Including columns completed successfully. ",
                  "Only the following columns were kept from your dataset: ",
                  paste(cols_to_include, collapse = ", "), ". ")
        } else {
          message("\u26a0  Including columns completed partially: ",
                  "\n   Included: ", paste0(existing, collapse = ", "),
                  "\n   Not included: ", paste(missing, collapse = ", "), ".")
        }
      }
      data
    },
    error = function(e) {
      message("\u274c  Including columns failed: ", e$message)
      data
    }
  )

  # cols_to_remove
  tryCatch(
    {
      # check if user passed cols_to_remove, else skip to next step
      if (!is.null(cols_to_remove)) {

        # valid user input, check that cols_to_remove  has correct input
        if (!(is.character(cols_to_remove) && !anyNA(cols_to_remove))) {
          stop("\u274c`cols_to_remove` must be NULL or a character vector",
               " of column names.", call. = FALSE)
        }

        # add old and renamed column names
        cols_to_remove <- vapply(
          cols_to_remove,
          .resolve_col,
          character(1),
          data = data,
          rename_columns = rename_columns
        )

        # get exisitng and missing columns
        existing <- intersect(cols_to_remove, colnames(data))
        missing <- setdiff(cols_to_remove, colnames(data))

        # check if passed columns
        if (length(existing) == 0) {
          stop("\u274c None of the passed columns are present in the data.")
        } else {
          data <- data[, !names(data) %in% existing]
        }
        
        if (length(missing) == 0) {
          message("\u2705 Removing columns completed successfully: ",
                  "The following columns were removed from your dataset: ",
                    paste(cols_to_remove, collapse = ", "), ".")
        } else {
          message("\u26a0  Removing columns completed partially: ",
                  "\n   Removed: ", paste(existing, collapse = ", "), ".",
                  "\n   Not in the dataset: ", paste(missing, collapse = ", "),
                  ".")
        }
      }
      data
    },
    error = function(e) {
      message("\u274c  Removing columns failed: ", e$message)
      data
    }
  )

  # remove_rows_missing
  tryCatch(
    {
      # check if user passed remove_rows_missing, else skip to next step
      if (!is.null(remove_rows_missing)) {

        # valid user input
        if (!(is.character(remove_rows_missing))) {
          stop("\u274c'remove_rows_missing' must be NULL, a single string ",
               " containing the column name or a vector containign multiple ",
               "column names.", call. = FALSE)
        }

        # count the rows to be able to get the number of deleted rows
        rowcount1 <- nrow(data)

        # remove rows where selected column are empty or NA
        for (column in remove_rows_missing) {

          # check old column names and new column names
          rem_col <- .resolve_col(column, data, rename_columns)
          x <- data[[rem_col]]
          # exclude rows with NA or empty strings
          data <- data[!(is.na(x) | (is.character(x) & x == "")),, drop = FALSE]
        }

        message("\u2705 Removing rows with missing values completed ",
                "successfully.\n   Removed ", rowcount1 - nrow(data),
                " rows due to missing entries.")
      }
      data
    },
    error = function(e) {
      message("\u274c  Removing rows with missing values failed: ", e$message)
      data
    }
  )

  # rename_categories
  tryCatch(
    {
      # check if user passed rename_categories, else skip to next step
      if (!is.null(rename_categories)) {
        # valid user input, check that rename_categories has correct input
        if (!is.list(rename_categories)) {
          stop("`rename_categories` must be NULL or a list of named ",
               "character vectors./n", call. = FALSE)
        }

        # rename categories
        if (!is.null(rename_categories)) {
          for (col in names(rename_categories)) {
            # check old column names and new column names
            col <- .resolve_col(col, data, rename_columns)

            if (col %in% names(data)) {
              replacements <- rename_categories[[col]]
              data[[col]] <- as.character(data[[col]])
              for (pattern in names(replacements)) {
                data[[col]][tolower(data[[col]]) == tolower(pattern)] <- replacements[[pattern]]
              }
            } else {
              # warning(paste("Column", col, "not found in data."))
            }
          }
        }

        message("\u2705 Renaming categories completed successfully.")
      }
      data
    },
    error = function(e) {
      message("\u274c  Rename categories failed: ", e$message)
      data
    }
  )


  # week_to_date
  tryCatch(
    {
      # check if user passed week_to_date, else skip to next step
      if (!is.null(week_to_date)) {

        # valid user input, check that week_to_date has correct input
        # check that week_to_date has correct input
        if (!(is.character(week_to_date) && length(week_to_date) %in% c(1, 2))) {
          stop("`week_to_date` must be NULL or a character vector with of ",
               "length 1 with the name of the column containg the epiweek and",
               " year in  'YYYY-WW' format or a character vector of length 2, ",
               "where the first is the column containing the year, and the ",
               "second the column containing the week.",
               call. = FALSE)
        }

        if (length(week_to_date) == 2) {
          year_col <- .resolve_col(week_to_date[1], data, rename_columns)
          epiw_col <- .resolve_col(week_to_date[2], data, rename_columns)

          week_col <- paste0(year_col, "_", epiw_col)
          data[[week_col]] <- paste0(data[[year_col]], "-",
                                        sprintf("%02d", as.numeric(data[[epiw_col]])))
        } else {
          # check old column names and new column names
          week_col <- .resolve_col(week_to_date, data, rename_columns)
        }

        # check for any elements incorrect format,
        # since epiyw_to_date does not allow for it
        if (all(grepl("^\\d{4}-\\d{2}$", data[[week_col]]))) {
          data[[paste0(week_col, "_weekdate")]] <- as.Date(GHRexplore::epiyw_to_date(data[[week_col]],
                                                                weekday = week_start),
                                                                origin = "1970-01-01")
        } else {
          epiyw_safe <- as.character(data[[week_col]])
          epiyw_safe[!grepl("^\\d{4}-\\d{2}$", epiyw_safe)] <- "0000-01"
          data[[paste0(week_col, "_weekdate")]] <- GHRexplore::epiyw_to_date(epiyw_safe,
                                                              weekday = week_start)
          data[[paste0(week_col, "_weekdate")]][data[[paste0(week_col, "_weekdate")]] == "0-01-02"] <- NA    
        }

        # give warning signs if there are too many NAs in result column
        if (mean(is.na(data[[paste0(week_col, "_weekdate")]])) > 0.5) {
          message("\u26a0  Transforming week to date completed,  but ",
                  "the output contains a high number of missing values. This ",
                  "is likely caused by many NA in your original column or ",
                  "because the format is incorrect. please check, it needs to",
                  " be YYYY-MM")
        } else {
          message("\u2705 Transforming week to date completed successfully:  ",
                          "New column '", week_col, "_weekdate' was created.")
        }
      }
      data
    },
    error = function(e) {
      message("\u274c  Transforming from epiweek to date has failed: ",
              e$message)
      data
    }
  )

  # month_to_date
  tryCatch(
    {
      # check if user passed month_to_date, else skip to next step
      if (!is.null(month_to_date)) {

        # valid user input, check that month_to_date has correct input
        # check that month_to_date has correct input
        if (!(is.character(month_to_date) && length(month_to_date) %in% c(1, 2))) {
          stop("`month_to_date` must be NULL or a character vector with of ",
               "length 1 with the name of the column containg the month and",
               " year in  'YYYY-MM' format or a character vector of length 2, ",
               "where the first is the column containing the year, and the ",
               "second the column containing the month.",
               call. = FALSE)
        }

        if (length(month_to_date) == 2) {
          year_col <- .resolve_col(month_to_date[1], data, rename_columns)
          month_col <- .resolve_col(month_to_date[2], data, rename_columns)

          ym_col <- paste0(year_col, "_", month_col)
          data[[paste0(ym_col, "_monthdate")]] <- as.Date(paste0(data[[year_col]], 
                                                          "-", sprintf("%02d", as.numeric(data[[month_col]])),
                                                          "-01"), format = "%Y-%m-%d")
        } else {
          # check old column names and new column names
          ym_col <- .resolve_col(month_to_date, data, rename_columns)

          data[[paste0(ym_col, "_monthdate")]] <- as.Date(paste0(data[[ym_col]], 
                                                          "-01"), format = "%Y-%m-%d")
        }

        # give warning signs if there are too many NAs in result column
        if (mean(is.na(data[[paste0(ym_col, "_monthdate")]])) > 0.5) {
          message("\u26a0  Transforming month to date completed,  but ",
                  "the output contains a high number of missing values. This ",
                  "is likely caused by many NA in your original column or ",
                  "because the format is incorrect. please check, it needs ",
                  "to be YYYY-MM")
        } else {
          message("\u2705 Transforming month to date completed successfully:  ",
                          "New column '", ym_col, "_monthdate' was created.")
        }
      }
      data
    },
    error = function(e) {
      message("\u274c  Transforming from month to date has failed: ", e$message)
      data
    }
  )

  # date_to_weekdate
  tryCatch(
    {
      # check if user passed date_to_weekdate, else skip to next step
      if (!is.null(date_to_weekdate)) {
        # valid user input, check that date_to_week  has correct input
        if (!(is.character(date_to_weekdate) && length(date_to_weekdate) == 1)) {
          stop("\u274c`date_to_weekdate` must be NULL or a single string ",
               "(column name).", call. = FALSE)
        }

        # check old column names and new column names
        date_col <- .resolve_col(date_to_weekdate, data, rename_columns)

        # transform to Date class
        data[[date_col]] <- as.Date(data[[date_col]])

        # transform dates
        data[[paste0(date_col, "_weekdate")]] <- lubridate::floor_date(data[[date_col]],
                                                    unit = "week",
                                                    week_start = week_start)

        message("\u2705 Transforming date to weekdate completed successfully: ",
                "New column '", date_col, "_weekdate' was created.")
      }
      data
    },
    error = function(e) {
      message("\u274c  Transforming date to weekdate failed: ", e$message)
      data
    }
  )

  # date_to_weeknumber
  tryCatch(
    {
      # check if user passed date_to_weeknumber, else skip to next step
      if (!is.null(date_to_weeknumber)) {
        # valid user input,  that date_to_week  has correct input
        if (!(is.character(date_to_weeknumber) && length(date_to_weeknumber) == 1)) {
          stop("\u274c `date_to_weeknumber` must be NULL or a single string ",
               "(column name).", call. = FALSE)
        }

        # check old column names and new column names
        date_col <- .resolve_col(date_to_weeknumber, data, rename_columns)

        # transform to Date class
        data[[date_col]] <- as.Date(data[[date_col]])

        # transform date to weeknumber
        if (anyNA(data[[date_col]])) {
          epiyw_safe <- data[[date_col]]
          epiyw_safe[is.na(epiyw_safe)] <- -999
          data[[paste0(date_col, "_epiyw")]] <- GHRexplore::date_to_epiyw(epiyw_safe,
                                                              weekday = week_start)
          data[[paste0(date_col, "_epiyw")]][data[[paste0(date_col, "_epiyw")]] == "1967-14"] <- NA                                                 
        } else {
          data[[paste0(date_col, "_epiyw")]] <- GHRexplore::date_to_epiyw(data[[date_col]],
                                                              weekday = week_start)
        }

        # give warning signs if there are too many NAs in result column
        if (mean(is.na(data[[paste0(date_col, "_epiyw")]])) > 0.5) {
          message("\u26a0  Transforming date to weeknumber completed,  but ",
                  "the output contains a high number of missing values. This ",
                  "is likely caused by many NA in your original column or ",
                  "because the format is incorrect. please check, it needs to be YYYY_MM")
        } else {
          message("\u2705 Transforming date to weeknumber completed ",
                          "successfully: New column '", date_col, "_epiyw' was created.")
        }
      }
      data
    },
    error = function(e) {
      message("\u274c  Transforming date to weeknumber failed: ", e$message)
      data
    }
  )


  # date_to_monthdate
  tryCatch(
    {
      # check if user passed date_to_monthdate, else skip to next step
      if (!is.null(date_to_monthdate)) {

        # valid user input, check that date_to_monthdate  has correct input
        if (!(is.character(date_to_monthdate) && length(date_to_monthdate) == 1)) {
          stop("\u274c`date_to_monthdate` must be NULL or a single string (column name).", call. = FALSE)
        }

        # check old column names and new column names
        date_col <- .resolve_col(date_to_monthdate, data, rename_columns)

        # transform to Date class
        data[[date_col]] <- as.Date(data[[date_col]])

        data[[paste0(date_col, "_monthdate")]] <- as.Date(format(data[[date_col]], "%Y-%m-01"))

        message("\u2705 Transforming date to monthdate completed successfully: ",
                "New column '", date_col, "_monthdate' was created.")
      }
      data
    },
    error = function(e) {
      message("\u274c  Transforming date to monthdate failed: ", e$message)
      data
    }
  )

  # date_to_monthnumber
  tryCatch(
    {
      # check if user passed date_to_monthnumber, else skip to next step
      if (!is.null(date_to_monthnumber)) {

        # valid user input, check that date_to_monthnumber  has correct input
        if (!is.null(date_to_monthnumber) &&
            !(is.character(date_to_monthnumber) && length(date_to_monthnumber) == 1)) {
          stop("\u274c`date_to_monthnumber` must be NULL or a single string (column name).", call. = FALSE)
        }

        # transform date to monthnumber
        date_col <- .resolve_col(date_to_monthnumber, data, rename_columns)

        data[[date_col]] <- as.Date(data[[date_col]])

        data[[paste0(date_col, "_monthnumber")]] <- as.integer(format(data[[date_col]], "%m"))

        message("\u2705 Transforming date to monthnumber completed successfully: ",
                    "New column '", date_col, "_monthnumber' was created.")
      }
      data
    },
    error = function(e) {
      message("\u274c  Transforming date to monthnumber failed: ", e$message)
      data
    }
  )

  # date_to_yearnumber
  tryCatch(
    {
      # check if user passed date_to_yearnumber, else skip to next step
      if (!is.null(date_to_yearnumber)) {

        # valid user input, check that date_to_yearnumber  has correct input
        if (!is.null(date_to_yearnumber) &&
            !(is.character(date_to_yearnumber) && length(date_to_yearnumber) == 1)) {
          stop("\u274c `date_to_yearnumber` must be NULL or a single string (column name).", call. = FALSE)
        }

        # transform date to yearnumber
        date_col <- .resolve_col(date_to_yearnumber, data, rename_columns)

        data[[date_col]] <- as.Date(data[[date_col]])

        data[[paste0(date_col, "_year")]] <- as.integer(format(data[[date_col]], "%Y"))

        message("\u2705 Transforming date to yearnumber completed successfully: ",
                    "New column '", date_col, "_year' was created.")
      }
      data
    },
    error = function(e) {
      message("\u274c  Transforming date to yearnumber failed: ", e$message)
      data
    }
  )

  # threshold_remove
  tryCatch(
    {
      # check if user passed threshold_remove, else skip to next step
      if (!is.null(threshold_remove)) {

        # valid user input, check that threshold_remove has correct input
        if (!(is.numeric(threshold_remove) &&
              length(threshold_remove) == 1 &&
              threshold_remove >= 0 && threshold_remove <= 100)) {
          stop("\u274c`threshold_remove` must be NULL or a single number between 0 and 100.", call. = FALSE)
        }

        # remove columns with missing values
        total_missing <- colSums(is.na(data)) +
          colSums(data == "", na.rm = TRUE)# +
        # colSums(data == "\\N", na.rm = TRUE)
        
        total_missing_df <- data.frame(column = names(total_missing),
                                      missing = unname(total_missing),
                                      missing_pct = unname(total_missing) / nrow(data) * 100)

        # threshold_remove <- threshold_remove
        remove_missing <- total_missing_df$column[total_missing_df$missing_pct > threshold_remove]

        if (length(remove_missing) > 0) {
          data <- data[, setdiff(names(data), remove_missing)]
          message("\u2705 The following columns were removed from your dataset ",
                  " because they contain more missing data than the ",
                  " established threshold of ", threshold_remove, " : ",
                  paste(remove_missing, collapse = ", "))
        } else {
          message("\u2705 Removing columns based on missing values completed ",
                  "successfully: No columns were removed based on the ",
                  "established threshold of ", threshold_remove, ".")
        }
      }
      data
    },
    error = function(e) {
      message("\u274c  Rename categories failed: ", e$message)
      data
    }
  )

  data
}

### END
