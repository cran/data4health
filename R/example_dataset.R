#' Simulated dengue surveillance dataset
#'
#' A simulated dataset of 500 dengue notification records including
#' demographic, geographic, clinical, and laboratory information.
#'
#' @format A data frame with 500 rows and 11 variables:
#' \describe{
#'   \item{NAME_GEO}{Character. Name of the geographic area. May be missing.}
#'   \item{CODE_GEO}{Integer. Numeric geographic code.}
#'   \item{LOCALCOD}{Character. Local health unit code (e.g., "LOC-1").}
#'   \item{DATE_BRTHD}{Date. Patient's date of birth.}
#'   \item{DATE_INI}{Date. Date of symptom onset.}
#'   \item{SEXO}{Character. Sex ("M", "F"). May be missing.}
#'   \item{DENGUE_TYPE}{Character. Dengue classification code ("1", "2", "3"). May be missing.}
#'   \item{HOSPITALISED}{Character. Hospitalisation status ("S" = Yes, "N" = No). May be missing.}
#'   \item{RESULT_LABORATORY}{Character. Laboratory result ("Positive", "Negative", "Pending"). May be missing.}
#'   \item{NOTES}{Character. Epidemiological notes (e.g., "Imported case"). May be missing.}
#'   \item{SEROTYPE}{Character. Dengue virus serotype ("1"–"4"). Frequently missing.}
#' }
#'
#' @details
#' The dataset was simulated for demonstration and testing purposes.
#' Missing values were introduced to resemble real-world surveillance data.
#' Generated using random sampling with `set.seed(42)`. See
#' `data-raw/example_dataset.R` for full reproducible code.
#'
#' @source Simulated data generated within the package.
#'
#' @keywords datasets
#' @name example_dataset
#' @docType data
NULL