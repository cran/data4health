#' is_named_char
#'
#' @description This function checks if a given object is a named character
#' vector. It returns TRUE if the object is a character vector with
#' non-empty names, and FALSE otherwise.
#' @param x The object to be checked.
#' @keywords internal
#' @noRd
is_named_char <- function(x) {
  is.character(x) && !is.null(names(x)) && all(nzchar(names(x)))
}

#' safe_to_date
#' 
#' @description This function attempts to convert a character or factor vector
#' to Date class using a set of common date formats. If the conversion fails,
#' the original vector is returned unchanged.
#' @param x The vector to be converted.
#' @param formats A character vector of date formats to try for conversion.
#' @keywords internal
#' @noRd
safe_to_date <- function(x, formats = c("%Y-%m-%d", "%d/%m/%Y", "%m/%d/%Y", "%B %d %Y", "%B %Y")) {
  # Only handle character/factor
  if (!is.character(x) && !is.factor(x)) return(x)
  
  # Try each format until one produces something useful
  for (fmt in formats) {
    dt <- tryCatch(as.Date(x, format = fmt), error = function(e) NA)
    # If at least one value was converted, return it
    if (!all(is.na(dt))) return(dt)
  }
  
  # If all attempts fail, leave x unchanged
  x
}

#' .check_unused_args
#'
#' @description This function checks for unused arguments passed to a function.
#' If any unused arguments are found, it suggests the closest valid argument.
#' @param fun_name The name of the function to check against.
#' @param dots A list of arguments passed to the function.
#' @keywords internal
#' @noRd
.check_unused_args <- function(fun_name, dots) {

  if (length(dots) == 0) return()

  supplied_args <- names(dots)
  valid_args <- names(formals(fun_name))
  valid_args <- setdiff(valid_args, "...")

  for (arg in supplied_args) {

    suggestion <- agrep(arg, valid_args, value = TRUE, max.distance = 0.1)

    if (length(suggestion) > 0) {
      stop("\u274c Unknown argument '", arg, "'.\n",
           "Did you mean '", suggestion[1], "'?", call. = FALSE)
    } else {
      stop("\u274c Unknown argument '", arg, "'. Check if this is a typo.",
           call. = FALSE)
    }
  }
}

#' .resolve_col
#'
#' @description Resolves a column name to the one actually present in the
#' dataframe. Accepts both the original column name and any renamed version
#' supplied via `rename_columns`. Throws an error if the column cannot be
#' found under either name.
#' @param col The column name to resolve.
#' @param data The dataframe in which to look for the column.
#' @param rename_columns An optional named vector mapping original column names
#' to new names. If provided, the function will check this mapping for the
#' column name.
#' @keywords internal
#' @noRd
.resolve_col <- function(col, data, rename_columns = NULL) {
  if (col %in% colnames(data)) {
    return(col)
  }

  if (!is.null(rename_columns) && col %in% names(rename_columns)) {
    return(rename_columns[[col]])
  }

  stop("Could not find column '", col, "' in dataset.", call. = FALSE)
}

#' Read dbc files
#'
#' @description This function decompresses dbc files to dbf and then load
#' the dbf files usign the forign package. This code was extracted from
#' (https://github.com/danicat/read.dbc), which in turn uses blast
#' (https://github.com/madler/zlib/tree/master/contrib/blast) and a DBC to DBF
#' command-line decompression tool (https://github.com/eaglebh/blast-dbf).
#' @param input_file Complete path to the dbc file.
#' @return A data.frame with the loaded data
#' @examples
#' \dontrun{
#' data <- read_dbc(input_file)
#' head(data)  # View first few rows
#' }
#' 
#' @references
#' \code{blast} source code in C: \url{https://github.com/madler/zlib/tree/master/contrib/blast}
#' \code{blast-dbf}, DBC to DBF command-line decompression tool: \url{https://github.com/eaglebh/blast-dbf}
#'
#' @importFrom  foreign read.dbf
#' @noRd

.read_dbc <- function(input_file) {

  # internal checks that input is correct
  if (!file.exists(input_file)) {
    stop("Input file does not exist.")
  } else if (tools::file_ext(input_file) != "dbc") {
    stop("Input file is not a dbc.")
  }

  # create temp file for blast output
  output_file <- tempfile(fileext = ".dbf")

  # Decompress the dbc file using the blast library wrapper.
  ret_code <- 0
  error_str <- paste(rep(" ", 256), collapse = "") # buffer for error string

  .C("dbc2dbf",
     input = as.character(path.expand(input_file)),
     output = as.character(path.expand(output_file)),
      ret_code = as.integer(ret_code),
      error_str = as.character(error_str),
     PACKAGE = "data4health")

  # if temporary file was populated correctly, read and return the dbf
  if (file.exists(output_file)) {

    # use read.dbf from foreing package to read the uncompressed file
    df <- foreign::read.dbf(output_file, as.is = TRUE)

    # delete temp file
    file.remove(output_file)

    # return data frame
    return(df)
  } else {
    stop("File was not decompressed correctly.")
  }
}

#' .get_pattern
#'
#' @description This function creates a structural fingerprint for a given
#' string, which can be used to classify the string into different patterns
#' (e.g., integer, decimal, plain_word, code).
#' @param x The string for which to create a fingerprint.
#' @return A character vector indicating the pattern of each element in x.
#' @keywords internal
#' @noRd
.get_pattern <- function(x) {
  x <- trimws(as.character(x))
  
  # Treat underscores and dots as word separators (common in column names)
  x <- gsub("[_\\.]", "", x)
  
  # Create structural fingerprint: replace char types, collapse runs
  fingerprint <- x |>
    gsub("[A-Za-z]", "A", x = _) |>  # letters -> A
    gsub("[0-9]",    "N", x = _) |>  # digits  -> N
    gsub("[^AN]",    "S", x = _) |>  # symbols -> S
    gsub("(.)\\1+", "\\1", x = _)    # collapse runs: AAAN -> AN

  result <- rep("other", length(fingerprint))

  result[grepl("^N$", fingerprint)] <- "integer"
  result[grepl("^N\\.N$", fingerprint)] <- "decimal"
  result[grepl("^A$", fingerprint)] <- "plain_word"
  result[
    grepl("[AN]", fingerprint) &
    grepl("[AN].*[AN]", fingerprint)
  ] <- "code"
  result
}

#' .detect_header
#'
#' @description This function attempts to detect whether the first row of a
#' dataframe is a header or actual data. It compares the pattern of the first
#' row to the patterns of the subsequent rows to make this determination.
#' @param df The dataframe to check.
#' @return TRUE if the first row is likely a header, FALSE otherwise.
#' @keywords internal
#' @importFrom  utils head
#' @noRd
.detect_header <- function(df) {
  first_row <- .unmake.names(colnames(df))

  patterns <- apply(head(df, 10), 2, .get_pattern)

  dominant_patterns <- apply(patterns, 2, function(x) {
    names(which.max(table(x)))
  })
  
  # Get pattern of first row per column
  first_patterns <- .get_pattern(first_row)
  
  # Header likely if first row patterns differ from dominant data patterns
  mismatches <- first_patterns != dominant_patterns
  mean(mismatches) > 0.3
}

#' .unmake.names
#'
#' @description This function reverses the effects of make.names() in R. It
#' removes leading "X" characters added to names starting with digits or
#' symbols, and replaces "NA." with NA for names that were made valid.
#' @param x A character vector of names to be cleaned.
#' @return A character vector with cleaned names.
#' @keywords internal
#' @noRd
.unmake.names <- function(x) {
  x |>
    gsub("^X", "",   x = _) |>   # leading X added to names starting with digit/symbol
    gsub("NA.", NA, x = _)       # dots replacing invalid characters (spaces, etc.)
}