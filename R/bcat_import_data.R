#' Import data
#'
#' Utility to import multiple data sets from a directory into a named list.
#'
#' @param location Character. Directory from which to import data.
#' @param extension Character. File extension to match (without ".").
#' @param import_function Function used to read each file (e.g., \code{readr::read_csv}).
#' @param recursive Logical. Search subdirectories? Default is \code{TRUE}.
#'
#' @return A named list of data frames. Names are derived from filenames (without extension).
#'   Use \code{list2env(result, envir = .GlobalEnv)} to assign each to the global environment.
#'
#' @author Saannidhya Rawat
#' @family utilities
#' @export
#' @importFrom stats setNames
#'
#' @examples
#' \dontrun{
#' # Import all CSV files from a directory
#' datasets <- bcat_import_data("data/", "csv", readr::read_csv)
#'
#' # Access individual datasets
#' datasets$my_file
#'
#' # Optionally assign all to global environment
#' list2env(datasets, envir = .GlobalEnv)
#' }
bcat_import_data <- function(location, extension, import_function, recursive = TRUE) {

  # Find matching files
  files <- list.files(location,
                      pattern = paste0("\\.", extension, "$"),
                      recursive = recursive,
                      full.names = TRUE)

  if (length(files) == 0L) {
    warning("No files with extension '", extension, "' found in '", location, "'.",
            call. = FALSE)
    return(list())
  }

  # Derive clean names (filename without extension or path)
  dataset_names <- tools::file_path_sans_ext(basename(files))

  # Check uniqueness
  if (anyDuplicated(dataset_names)) {
    stop("File names are not unique. All files must have unique names, ",
         "even if in separate subfolders. Duplicated: ",
         paste(dataset_names[duplicated(dataset_names)], collapse = ", "),
         call. = FALSE)
  }

  # Import all files
  datasets <- lapply(files, import_function)
  stats::setNames(datasets, dataset_names)
}
