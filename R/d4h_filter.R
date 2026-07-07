#' Filter the health data
#'
#' @description The 'data4health' package provides a function for filtering
#' dataframes. It allows users to filter data based on various conditions and
#' column types.
#' @param data The dataframe to be filtered.
#' @param ... Any columns that you want to be filtered. Each columns should
#' be passed with a list including the filter condition and the filter values.
#' Filter conditions depend on the column type:
#' - numeric = "over", "under", "between", "equal"
#' - Date = "after", "before", "during",
#' - character = "include", "exclude", “match”, “starts”, “ends”
#' @return A filtered dataframe.
#' @examples
#' ## View the first rows
#' head(example_dataset)
#'
#' # filter numeric variable (CODE_GEO greater than 100050)
#' filtered_numeric <- d4h_filter(
#'   example_dataset,
#'   CODE_GEO = list(over = 100050)
#' )
#'
#' # filter Date variable (cases after Jan 1, 2024)
#' filtered_date_after <- d4h_filter(
#'   example_dataset,
#'   DATE_INI = list(after = as.Date("2024-01-01"))
#' )
#'
#' # filter Date variable between two dates
#' filtered_date_between <- d4h_filter(
#'   example_dataset,
#'   DATE_INI = list(
#'     between = as.Date(c("2023-06-01", "2023-12-31"))
#'   )
#' )
#'
#' # filter character variable (include only Positive results)
#' filtered_positive <- d4h_filter(
#'   example_dataset,
#'   RESULT_LABORATORY = list(include = "Positive")
#' )
#'
#' # exclude specific geographic areas
#' filtered_exclude_geo <- d4h_filter(
#'   example_dataset,
#'   NAME_GEO = list(exclude = c("Agrabah", "Atlantica"))
#' )
#'
#' # combine multiple filters
#' filtered_combined <- d4h_filter(
#'   example_dataset,
#'   RESULT_LABORATORY = list(include = "Positive"),
#'   HOSPITALISED = list(include = "S"),
#'   DATE_INI = list(after = as.Date("2024-01-01"))
#' )
#' @export
#'

d4h_filter <- function(data, ...) {

  # get passed columns and conditions to filter
  params <- list(...)

  # check that data is correct
  if (!is.data.frame(data)) {
    stop("\u274c `data` must be a data.frame.", call. = FALSE)
  }

  # Check if any columns were passed to filter
  if (length(params) == 0) {
    stop("\u274c Provide at least one column to filter by.")
  }

  # check if all passed columns exist in the data
  if (!all(names(params) %in% colnames(data))) {
    stop("\u274c Your passed column(s) '",
         setdiff(names(params), colnames(data)),
         "' is not present in the dataframe.")
  }

  # accepted criteria for each column class
  criteria <- list(numeric = c("over", "under", "between"),
                   Date = c("after", "before", "during"),
                   character = c("include", "exclude", "match",
                                 "starts", "ends"))

  # Loop through the filter columns
  for (col in names(params)) {

    # get column class
    col_class <- if (inherits(data[[col]], "Date")) {
      "Date"
    } else if (is.numeric(data[[col]])) {
      "numeric"
    } else if (is.character(data[[col]])) {
      "character"
    } else {
      class(data[[col]])[1]
    }

    # get filter criterium
    filter_crit <- names(params[[col]])

    # get class of criteria values
    crit_class <- class(params[[col]][[filter_crit]])

    # check if the passed criteria values don't align with the column class
    if (!identical(col_class, crit_class)) {
      # return positive message if the conversion suceeded
      stop("\u274c Your column '", col, "' is ", col_class,
           " however you are trying to filter using '",
           crit_class, "'.")
    }

    # check if the filtercriterium does not align with the column class
    if (!filter_crit %in% criteria[[col_class]]) {

      new_crit <- names(Filter(function(x) filter_crit %in% x, criteria))

      if (length(new_crit) == 1 &&
            new_crit %in% c("numeric", "character", "Date")) {
        conversion_funs <- list(
          numeric = as.numeric,
          character = as.character,
          Date = as.Date
        )

        # convert column class, return error message if this fails
        tryCatch({
          data[[col]] <- conversion_funs[[new_crit]](data[[col]])
        }, error = function(e) {
          stop(
            "\u274c Your passed filter criterium '", filter_crit,
            "' is not valid. Since column '", col,
            "' is ", col_class, ", accepted criteria are: ",
            paste(criteria[[col_class]], collapse = ", "), "."
          )
        })

        # return positive message if the conversion suceeded
        message("\u26a0 Your column '", col, "' was converted to ",
                new_crit, " because you passed filtering parameter '",
                filter_crit,
                "'. This may lead to unexpected behaviour.")
      }
    }

    # filter columns
    filter_value <- params[[col]][[filter_crit]]
    if (filter_crit %in% c("after", "over")) {
      data <- data[data[[col]] >= filter_value, ]
    } else if (filter_crit %in% c("before", "under")) {
      data <- data[data[[col]] <= filter_value, ]
    } else if (filter_crit %in% c("between", "during")) {
      data <- data[data[[col]] >= min(filter_value) &
                     data[[col]] <= max(filter_value) , ]
    } else if (filter_crit %in% c("include")) {
      data <- data[data[[col]] %in% filter_value, ]
    } else if (filter_crit %in% c("exclude")) {
      data <- data[!data[[col]] %in% filter_value, ]
    } else if (filter_crit %in% c("match")) {
      data <- data[grepl(filter_value, data[[col]], ignore.case = TRUE), ]
    } else if (filter_crit %in% c("starts")) {
      data <- data[grepl(paste0("^", filter_value), data[[col]],
                         ignore.case = TRUE), ]
    } else if (filter_crit %in% c("ends")) {
      data <- data[grepl(paste0(filter_value, "$"), data[[col]],
                         ignore.case = TRUE), ]
    } else {
      stop("\u274c Something is wrong with your filter_crit '",
           filter_crit, "'.")
    }
  }
  message("\u2705 Successfully filtered the dataset.")
  data
}

### END
