#' Load the health data
#'
#' @description The 'd4h_load()' function loads files into the R environment.
#' It supports various file formats, including 'csv', 'rds', 'xls', 'xlsx',
#' 'json', 'dbc' and 'dbf'. Multiple files can be passed as long as there
#' is column name consistency across multiple files.
#' @param input_file Complete path to the input file.
#' @param sheet The name(s) of the 'xlsx'/ 'xls' sheet(s) to be loaded.
#' Optional.
#' @param header The user can indicate whether the file has
#' a header or not. If not, a header will be introduced with generic
#' column names (column_1, column_2, etc). If this parameter is not
#' passed the function will try to detect automatically. Optional.
#' @return A data.frame with the loaded data.
#' @examples
#' # load single files of different formats
#' # json
#' json_path <- d4h_example("example_dataset.json")
#' head(d4h_load(json_path))
#'
#' # csv
#' csv_path <- d4h_example("example_dataset.csv")
#' head(d4h_load(csv_path))
#'
#' # load multiple files with the same columns
#' rds2023_path <- d4h_example("example_dataset_2023.rds")
#' rds2024_path <- d4h_example("example_dataset_2024.rds")
#' head(d4h_load(rds2023_path))
#' head(d4h_load(rds2024_path))
#'
#' # you can see that the two datasets have the same columns
#' # thus they can be loaded together
#' rds <- d4h_load(c(rds2023_path, rds2024_path))
#' head(rds)
#' nrow(rds) # the number of rows is the sum of the two datasets
#'
#' # load an 'xlsx' file and specify the sheet to be loaded
#' xlsx_path <- d4h_example("example_dataset.xlsx")
#' d4h_load(xlsx_path)
#' # the function will automatically detect if there are multiple sheets and
#' # load the first one, if you want a different one you can specify it with
#' # the sheet argument
#' head(d4h_load(xlsx_path, sheet = "year2024"))
#'
#' @importFrom  utils read.csv
#' @importFrom  utils read.csv2
#' @importFrom  stats setNames
#' @importFrom  readxl read_excel
#' @importFrom  readxl excel_sheets
#' @importFrom  foreign read.dbf
#' @importFrom  jsonlite fromJSON
#' @export

d4h_load <- function(input_file, sheet = NULL, header = NULL) {

  data <- data.frame()
  count <- 1
  sheet_count <- 1
  out_list <- list()
  new_columns_names <- NULL

  # if there are multiple sheet passed, then add more input_files,
  # so that each sheet is loaded separately and then combined at the end
  if (length(sheet) > 0) {
    # get all Excel filesfrom input_file
    excel_file <- input_file[grepl("\\.(xlsx|xls)$",
                                   input_file,
                                   ignore.case = TRUE)]

    if (length(excel_file) > 1) {
      stop("\u274c When passing the 'sheet' argument, ",
           "only one Excel file can be provided.")
    } else if (length(excel_file) == 0) {
      stop("\u274c When passing the 'sheet' argument, ",
           "an Excel file must be provided.")
    } else {
      # repeat the Excel file, so the for loop below is triggered for each sheet
      input_file <- c(input_file, rep(excel_file, length(sheet) - 1))
    }
  }

  for (file in input_file) {
    # check if file exist
    if (!file.exists(file)) {
      stop("\u274c The file '", file, "' does not exist.")
    }

    # check the file has an extension
    ext <- tools::file_ext(file)
    if (ext == "") {
      stop("\u274c The provided file has no recognizable extension.")
    }

    # load file
    if (ext == "csv") {
      first_line <- readLines(file, n = 1)

      if (grepl(";", first_line, fixed = TRUE)) {
        new <- utils::read.csv2(file)
      } else {
        new <- utils::read.csv(file)
      }
    } else if (ext %in% c("rds", "Rds", "RDS")) {
      new <- readRDS(file)
    } else  if (ext %in% c("xlsx", "xls")) {
      sheets <- readxl::excel_sheets(file)

      # if user does not specify sheetname, pass the first one
      if (is.null(sheet)) {
        if (length(sheets) > 1) {
          message("\u26a0 The Excel file contains the following sheets: ",
                  paste(sheets, collapse = ", "),
                  ". Since no sheet was specified, the first one was loaded.")
        }
        current_sheet <- sheets[1]
      } else {
        if (!any(sheet %in% sheets)) {
          stop("\u274c The passed sheet '", sheet,
               "' is not a valid sheet in the file.\n",
               "Available sheets are: ", paste0(sheets, collapse = ", "), ".")
        }
        current_sheet <- sheet[sheet_count]
      }

      new <- suppressWarnings(readxl::read_excel(file, sheet = current_sheet))
      sheet_count <- sheet_count + 1
    } else if (ext == "dbf") {
      new <- foreign::read.dbf(file, as.is = TRUE)
    } else  if (ext == "dbc") {
      new <- .read_dbc(file)
    } else if (ext == "json") {
      new <- jsonlite::fromJSON(file)
    } else {
      stop("\u274c Extension ", ext, " is not yet supported.")
    }

    # check whether the file has a header

    if (is.null(header)) {
      if (.detect_header(new)) {
        has_header <- TRUE
      } else {
        message("\u26a0 It looks like your file '", file,
                "' is missing a header.\n  If your data has a header, you",
                " should specify with setting the header parameter to TRUE.")
        has_header <- FALSE
      }
    } else if (isTRUE(header)) {
      has_header <- TRUE
    } else if (isFALSE(header)) {
      has_header <- FALSE
    } else {
      stop("\u274c The 'header' parameter must be either TRUE, FALSE or NULL.")
    }


    if (isFALSE(has_header)) {
      message("\u26a0 A header will be  introduced. Make sure to give it ",
              "meaningful columnnames using the rename_columns parameters ",
              "of d4h_clean().")
      row_one <- stats::setNames(as.data.frame(t(.unmake.names(colnames(new)))),
                                 colnames(new))
      new <- rbind(row_one, new)
      colnames(new) <- paste0("Column_", seq_len(ncol(new)))
    }
    # check whether this is the first and/or only file
    if (count == 1) {
      out_list[[count]] <- new
      cols_prev <- colnames(new)
      # if multiple files were passed check that the columns names match
    } else {
      cols_new <- colnames(new)

      if (setequal(cols_new, cols_prev)) {
        out_list[[count]] <- new
        # if different but one of them was set automatically, rename and bind
      }  else if (all(grepl("^Column_\\d+$", cols_new))) {
        colnames(new) <- cols_prev
        out_list[[count]] <- new
        message("\u26a0 One of the files that was merged did not ",
                "have a header. Only proceed if you are sure that ",
                "the columns align")
      } else if (all(grepl("^Column_\\d+$", cols_prev))) {
        new_columns_names <- cols_new
        colnames(new) <- cols_prev

        out_list[[count]] <- new
        message("\u26a0 One of the files that was merged did not ",
                "have a header. Only proceed if you are sure that ",
                "the columns align")
      } else {
        # find 'different' columns
        extra_in_columns <- setdiff(cols_prev, cols_new)
        extra_in_new <- setdiff(cols_new, cols_prev)

        stop("\u274c Column names of '", file, "' do not match.\n",
             "Expected: ", paste(extra_in_columns, collapse = ", "),
             "\n Given: ", paste(extra_in_new, collapse = "; "), ".")
      }
    }
    count <- count + 1
  }
  data <- do.call(rbind, out_list)
  if (!is.null(new_columns_names)) {
    colnames(data) <- new_columns_names
  }

  message("\u2705 Successfully loaded ", count - 1, " file(s).")
  data
}

### END
