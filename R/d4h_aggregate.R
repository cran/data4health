#' Aggregate the health data
#'
#' @description The 'd4h_aggregate()' function aggregates health data
#' by specified spatial and temporal columns. It can also include additional
#' columns for aggregation. The function supports filling in missing
#' combinations of spatial and temporal values, ensuring a complete dataset
#' for analysis.
#' @param data The dataframe to be aggregated. It can be a dataframe from the R
#' environment, or a filepath (accepted formats are csv, xls, xlsx, dbf,
#' and dbc).
#' @param space_col The name of the column, or a vector of column names, to use
#' for spatial aggregation. If two or more columns are passed (e.g. the region
#' name and the region code), they must be in 1-to-1 correspondence — each code
#' maps to exactly one region name. If they are inconsistent, only the first
#' column is used. When `all_spaces` is also provided, its values must match
#' the format of the first column in `space_col`.
#' @param time_col The name of the column, or a vector of column names, to use
#' for temporal aggregation. If two or more columns are passed (e.g. an epiweek
#' column and a date of the first day whithin said epiweek column), they must be
#' in 1-to-1 correspondence — each date maps to exactly one epiweek. If they are
#' inconsistent, only the first column is used. When `all_times` is also
#' provided, its values must match the format of the first column in `time_col`.
#' @param all_times A vector with all continuous dates. If all_times
#' is not passed, and there is a missing timestep in the raw data, it will also
#' be missing in the resultant dataset. Optional.
#' @param all_spaces A vector with all area codes/names. If all_spaces
#' is not passed, and there is a missing area in the raw data, it will also
#' be missing in the resultant dataset. Optional.
#' @param add_col Any other columns that should be aggregated.
#' @param ... Reserved for internal use. If you misspell an argument name, the
#' function will return a helpful error message suggesting the correct one.
#' @return An aggregated dataframe.
#' @examples
#' # aggregate number of cases by geographic area
#' agg_space <- d4h_aggregate(
#'   data = example_dataset,
#'   space_col = "NAME_GEO"
#' )
#'
#' # aggregate number of cases by date of symptom onset
#' agg_time <- d4h_aggregate(
#'   data = example_dataset,
#'   time_col = "DATE_INI"
#' )
#'
#' # aggregate by geographic area and date
#' agg_space_time <- d4h_aggregate(
#'   data = example_dataset,
#'   space_col = "NAME_GEO",
#'   time_col = "DATE_INI"
#' )
#'
#' # aggregate by space, time, and an additional column (e.g. sex)
#' agg_with_sex <- d4h_aggregate(
#'   data = example_dataset,
#'   space_col = "NAME_GEO",
#'   time_col = "DATE_INI",
#'   add_col = "SEXO"
#' )
#'
#' # ensure all areas are present in output (even if zero cases)
#' agg_complete_space <- d4h_aggregate(
#'   data = example_dataset,
#'   space_col = "NAME_GEO",
#'   all_spaces = c("Arendelle", "Monstropolis", "Radiator Springs",
#'                  "Atlantica", "Zootopia", "Agrabah", "Motunui")
#' )
#'
#' # ensure all dates in a sequence are present
#' all_dates <- seq(min(example_dataset$DATE_INI, na.rm = TRUE),
#'                  max(example_dataset$DATE_INI, na.rm = TRUE),
#'                  by = "day")
#'
#' agg_complete_time <- d4h_aggregate(
#'   data = example_dataset,
#'   time_col = "DATE_INI",
#'   all_times = all_dates
#' )
#' @export
#'

d4h_aggregate <- function(data,
                          space_col = NULL,
                          time_col = NULL,
                          all_spaces = NULL,
                          all_times = NULL,
                          add_col = NULL,
                          ...) {

  # check that all arguments are written correctly
  dots <- list(...)
  .check_unused_args(d4h_aggregate, dots)

  # print warning messages in case of missing parameters
  if (is.null(space_col) && is.null(time_col) && is.null(add_col)) {
    stop("\u274c Nothing to aggregate by. ",
         "Please provide a 'time_col', 'space_col' or 'add_col'.")
  }
  if (is.null(space_col)) {
    message("\u26a0 No 'space_col' was passed. ",
            "The aggregation will be done without any spatial resolution.")
    if (!is.null(all_spaces)) {
      all_spaces <- NULL
      message("\u26a0 Argument 'all_spaces' will not be used ",
              "since no 'space_col' was provided.")
    }
  }
  if (is.null(time_col)) {
    message("\u26a0 No 'time_col' was passed. ",
            "The aggregation will be done without any temporal resolution.")
    if (!is.null(all_times)) {
      all_times <- NULL
      message("\u26a0 Argument 'all_times' will not be used ",
              "since no 'time_col' was provided.")
    }
  }
  if (length(time_col) > 1) {
    time_cols_match <- unique(data[time_col])
    if (anyDuplicated(time_cols_match[[1]]) > 0) {
      time_col <- time_col[1]
      message("\u26a0 You passed two columns for time aggregation, ",
              "however they do not match. Only column '", time_col[1],
              "' will be used to aggregate.")
    }
  }
  if (length(space_col) > 1) {
    space_cols_match <- unique(data[space_col])
    if (anyDuplicated(space_cols_match[[1]]) > 0) {
      space_col <- space_col[1]
      message("\u26a0 You passed two columns for space aggregation, ",
              "however they do not match. Only column '", space_col[1],
              "' will be used to aggregate.")
    }
  }

  # load data, either as dataframe or from file
  if (is.data.frame(data)) {

    # initialise a new dataframe
    data <- data

  } else if (is.character(data)) {
    if (file.exists(data)) {
      data <- d4h_load(data)
    } else {
      stop("\u274c Cannot find the file '", data, "'.")
    }
  } else {
    stop("\u274c 'data' must be a dataframe or a file to be read.")
  }

  # get full list of columns to be agreggated
  cols <- c(time_col[1], space_col[1], add_col)

  # check if columns are in dataframe
  if (!all(cols %in% colnames(data))) {
    stop("\u274c Your passed column(s) '", setdiff(cols, colnames(data)),
         "' is not present in the dataframe.")
  }

  data$cases <- 1
  count_formula <- stats::as.formula(paste("cases ~",
                                           paste(cols, collapse = " + ")))
  agg_data <- stats::aggregate(count_formula, data = data, FUN = sum)

  # if a time column was passed convert it to date class
  if (!is.null(time_col)) {
    for (col in time_col) {
      agg_data[[col]] <- safe_to_date(agg_data[[col]])
    }
  }

  # expand grid to fill all combinations of time, space, and add_col categories
  if (!is.null(all_times) || !is.null(all_spaces) || !is.null(add_col)) {

    expand_list <- list()
    if (is.null(all_spaces) && !is.null(space_col)) {
      expand_list[[space_col[1]]] <- unique(agg_data[[space_col[1]]])
    } else if (!is.null(all_spaces)) {
      expand_list[[space_col[1]]] <- all_spaces
    }

    if (is.null(all_times) && !is.null(time_col)) {
      expand_list[[time_col[1]]] <- unique(agg_data[[time_col[1]]])
    } else if (!is.null(all_times)) {
      expand_list[[time_col[1]]] <- all_times
    }

    for (col in add_col) {
      expand_list[[col]] <- unique(agg_data[[col]])
    }

    full_grid <- expand.grid(expand_list, stringsAsFactors = FALSE)

    agg_data <- merge(full_grid, agg_data,
                      by = intersect(names(full_grid), names(agg_data)),
                      all.x = TRUE)

    agg_data$cases[is.na(agg_data$cases)] <- 0
  }

  # if multiple time o space columns were passed, merge them back together
  if (length(space_col) > 1) {
    agg_data <- merge(agg_data, space_cols_match,
                      by = space_col[1], all.x = TRUE)
  }
  if (length(time_col) > 1) {
    agg_data <- merge(agg_data, time_cols_match, by = time_col[1], all.x = TRUE)
  }

  # reorder column
  agg_data <- agg_data[c(time_col, space_col, add_col, "cases")]
  message("\u2705 Aggregation completed successfully.")

  agg_data
}

### END
