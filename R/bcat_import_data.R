#' Import data
#'
#' Utility to import multiple data sets from a directory.
#'
#' @param location character. location from which to import data.
#' @param extension character. file extension of data to import (without ".").
#' @param import_function function used to import data
#' @param recursive logical. whether or not to recursively search location
#' subdirectories for data to import. default is \code{TRUE}.
#'
#' @author Saani Rawat
#'
#' @export
#' @importFrom stats setNames
#'
bcat_import_data <- function(location, extension, import_function, recursive = TRUE) {

  # get data set names, including in subdirectories if recursive = TRUE
  dataset_names <- stringr::str_remove(list.files(location,
                                                  pattern = extension,
                                                  recursive = recursive),
                                       paste0(".", extension))

  # remove anything before "/" for data in subdirectories
  dataset_names <- gsub(".*/","",dataset_names)

  # check that filenames is unique
  if(length(dataset_names) != length(unique(dataset_names))){

    usethis::ui_stop("Files names are not unique!
                     All files must have unique names,
                     even if in separate subfolders of the directory")

  }

  # import data
  datasets <-
    purrr::map(list.files(location,
                          pattern = extension,
                          recursive = recursive,
                          full.names = TRUE),
               import_function)

  stats::setNames(datasets, dataset_names)

}
