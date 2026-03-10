#' Color palette proposed by Okabe and Ito & UC
#'
#' Two color palettes taken from the article "Color Universal Design" by Okabe and Ito, \url{http://jfly.iam.u-tokyo.ac.jp/color/}.
#' The variant \code{palette_OkabeIto} contains a gray color, while \code{palette_OkabeIto_black} contains black instead.
#' \code{palette_OkabeIto_light} contains a lightened version of the \code{palette_OkabeIto} colors.
#' Note: To extract hex colors, convert palette using \code{as.vector}.
#' @family palettes
#' @export
#'
palette_OkabeIto <- c("orange"         = "#E69F00",
                      "sky blue"       = "#56B4E9",
                      "bluish green"   = "#009E73",
                      "yellow"         = "#F0E442",
                      "blue"           = "#0072B2",
                      "vermilion"      = "#D55E00",
                      "reddish purple" = "#CC79A7",
                      "dark gray"      = "#999999"
)

#' @rdname palette_OkabeIto
#' @export

palette_OkabeIto_black <- c("orange"         = "#E69F00",
                            "sky blue"       = "#56B4E9",
                            "bluish green"   = "#009E73",
                            "yellow"         = "#F0E442",
                            "blue"           = "#0072B2",
                            "vermilion"      = "#D55E00",
                            "reddish purple" = "#CC79A7",
                            "black"          = "#000000"
)

#' @rdname palette_OkabeIto
#' @export

palette_OkabeIto_light <- colorspace::lighten(palette_OkabeIto, 0.50)
names(palette_OkabeIto_light) <- names(palette_OkabeIto)

#' Truist Color Palette
#'
#' Color palette based on Truist corporate color scheme. Contains three main purple colors, sky blue, and two grays.
#' Note: To extract hex colors, convert palette using \code{as.vector}.
#' @family palettes
#' @rdname palette_truist
#' @export

palette_truist <- c("truist purple"     = "#2E1A47",
                    "truist dusk"       = "#7C6992",
                    "truist dawn"       = "#AFABC9",
                    "truist sky blue"   = "#B0E0E2",
                    "truist light gray" = "#D2D2D2",
                    "truist mid gray"   = "#A8A8A8",
                    "truist dark gray"  = "#787878"
)

#' UC Color Palette
#'
#' Color palette based on UC color scheme. Contains three main colors: Red, Black and White.
#' Note: To extract hex colors, convert palette using \code{as.vector}.
#' @family palettes
#' @rdname palette_UC
#' @export

palette_UC <- c("black"             = "#000000",
                "white"             = "#ffffff",
                "Vivid red"         = "#E00122",
                "Vivid cyan"        = "#01e0bf",
                "Vivid blue"        = "#0192e0",
                "Vivid lime green"  = "#01e04f",
                "dark gray"         = "#787878"
)
