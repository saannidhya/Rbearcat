#' Update Rmd assets
#'
#' Use this function to update the "assets" folder in your R Markdown project directory
#' if these files are updated in future releases of the \code{Rctmd} package.
#'
#' @param location file path to the Rmd project
#' @param template template from which to grab new assets. as all bookdown templates
#' use the same assets, use "bookdown" for any bookdown project.
#' @param overwrite can set to \code{FALSE} to only copy new files and not overwrite existing
#' files in the directory.
#'
#' @author David A. Diaz
#'
#' @export
#'
util_update_assets <- function(location = getwd(),
                               template = c("bookdown",
                                            "ctmd_beamer",
                                            "ctmd_powerpoint",
                                            "ctmd_rmd",
                                            "ctmd_xaringan"),
                               overwrite = TRUE){

  # setup -------------------------------------------------------------------

  template <- match.arg(template)

  pckpath <- system.file(package = 'Rctmd')

  proj_assets <- file.path(location, "assets")

  if(template == "bookdown"){

    pck_assets <- file.path(pckpath, "bookdown", "assets")

  } else{

    pck_assets <- file.path(pckpath, "rmarkdown", "templates",
                            template, "skeleton", "assets")

  }

  # double-check ------------------------------------------------------------

  if(overwrite){

    if(usethis::ui_nope("You are about to overwrite all existing files
                        in {crayon::blue(proj_assets)} from the {crayon::blue(template)} template.
                        Are you sure you want to continue?")){

      usethis::ui_stop("Okay! Stopping copying of asset files")

    } else{

      usethis::ui_info("Okay! Continuing to copy asset files")

    }

  }

  # copy-assets -------------------------------------------------------------

  file.copy(from = pck_assets,
            to = location,
            recursive = TRUE,
            overwrite = overwrite)

}
