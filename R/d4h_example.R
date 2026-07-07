#' Get path to data4health example datasets
#'
#' @description The 'data4health' package includes some example files in
#' its `inst/extdata` directory. This function to access them. Use it
#' without parameter to retrieve a list of all examples files, and then
#' again to retrieve the path to your specific file.
#'
#' @param path Name of file. If `NULL`, the example files will be listed.
#' @export
#' @examples
#' d4h_example()
#' d4h_example("example_dataset.xlsx")
#' @return If `path` is `NULL`, a character vector of available example file
#' names. If `path` is provided, the full file path to that example file.

d4h_example <- function(path = NULL) {
  if (is.null(path)) {
    dir(system.file("extdata", package = "data4health"))
  } else {
    system.file("extdata", path, package = "data4health", mustWork = TRUE)
  }
}
