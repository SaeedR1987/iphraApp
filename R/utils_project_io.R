# Project File I/O ####
#
# Thin wrappers over `phrshiny::phr_save_project_file()` /
# `phrshiny::phr_load_project_file()` that supply the iphraApp file extension
# and version (`.FILE_EXT`, `.FILE_VERSION`, defined in R/app_constants.R).

#' @title Save the Current Project to a `.iphra` File
#' @param path Destination file path; `.iphra` is appended when missing.
#' @param session Shiny session object.
#' @return Invisibly returns the (possibly extension-adjusted) file path.
#' @export
iphra_save_project_file <- function(path,
                                    session = shiny::getDefaultReactiveDomain()) {
  phrshiny::phr_save_project_file(
    path, session = session, file_ext = .FILE_EXT, file_version = .FILE_VERSION
  )
}

#' @title Restore Session State from a `.iphra` File
#' @param path Path to a `.iphra` file.
#' @param session Shiny session object.
#' @return Invisibly returns the loaded snapshot list.
#' @export
iphra_load_project_file <- function(path,
                                    session = shiny::getDefaultReactiveDomain()) {
  phrshiny::phr_load_project_file(path, session = session)
}
