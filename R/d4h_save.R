#' Save files in desired data type
#'
#' @description The 'd4h_save()' function saves dataframes to your local
#' disk. It supports various file formats, including 'csv', 'rds',
#' 'xlsx', 'json', 'dbc' and 'dbf'.
#' @param data data.frame that will be saved.
#' @param name The name of the output file. If no argument
#' is passed, it will received the name "data4health_"
#' followed by the date and time.
#' @param format Possible options are: "csv", "dbf",
#' "rds", "xlsx", "csv2". Default is csv.
#' @return None.
#' @examples
#' \dontrun{
#' # save as 'csv' (default)
#' d4h_save(
#'   data = example_dataset,
#'   name = "dengue_export",
#'   format = "csv"
#' )
#'
#' # save as 'rds'
#' d4h_save(
#'   data = example_dataset,
#'   name = "dengue_export",
#'   format = "rds"
#' )
#'
#' # save as 'xlsx' file
#' d4h_save(
#'   data = example_dataset,
#'   name = "dengue_export",
#'   format = "xlsx"
#' )
#'
#' # save as 'dbf'
#' d4h_save(
#'   data = example_dataset,
#'   name = "dengue_export",
#'   format = "dbf"
#' )
#'
#' # save as 'csv2' (semicolon separator)
#' d4h_save(
#'   data = example_dataset,
#'   name = "dengue_export",
#'   format = "csv2"
#' )
#' }
#' @importFrom  foreign write.dbf
#' @importFrom  utils write.csv
#' @importFrom  utils write.csv2
#' @importFrom  foreign write.dbf
#' @importFrom  writexl write_xlsx
#' @importFrom  jsonlite write_json
#' @export


d4h_save <- function(data, name = NULL, format = "csv") {

  # checks
  if (!is.data.frame(data)) {
    stop("\u274c 'data' needs to be a data.frame.")
  }
  if (!format %in% c("csv", "csv2", "dbf", "rds", "xlsx", "json")) {
    stop("\u274c Your passed format '", format,
         "' is not in the available. It needs to be 'csv', 'csv2', ",
         "'dbf','rds', 'xlsx', or 'json'.")
  }
  if (is.null(name)) {
    name <- paste0(getwd(), "/data4health_",
                   format(Sys.time(), "%Y%m%d_%H%M%S"))
  }

  # create filname
  ext <- tools::file_ext(name)
  if (ext == format) {
    filename <- name
  } else if (ext == "") {
    filename <- paste0(name, ".", format)
  } else if (ext != format) {
    message("\u26a0 Filename included an extension. ",
            "File will be saved as ", ext)
    format <- ext
    filename <- name
  }

  # save file
  if (format == "csv") {
    write.csv(data, filename, row.names = FALSE)
  } else if (format == "csv2") {
    write.csv2(data, filename, row.names = FALSE)
  } else if (format == "dbf") {
    foreign::write.dbf(data, filename)
  } else if (format == "rds") {
    saveRDS(data, filename)
  } else if (format == "xlsx") {
    writexl::write_xlsx(data, filename)
  } else if (format == "json") {
    jsonlite::write_json(data, filename, pretty = TRUE)
  }

  if (file.exists(filename)) {
    message("\u2705 Creating file '", filename, "'  completed successfully.")
  } else {
    message("\u274c There seems to be an error, the file was not created.")
  }
}

### END
