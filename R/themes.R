
#' Various UC themes for use with ggplot charts
#'
#' These functions allow you to add UC themes to your ggplot graphics.
#'
#' The main theme is \code{theme_UC}, while \code{theme_UC_hgrid} and \code{theme_UC_vgrid} are used for barplots.
#'
#' \code{theme_UC_hgrid} only shows horizontal gridlines, while \code{theme_UC_vgrid} only shows vertical gridlines.
#' These two themes also remove the outer plot border. \code{theme_UC_nogrid} removes all gridlines.
#'
#' @param border If \code{FALSE}, removes outer border from plot.
#' @param legend_position legend position. "bottom" or "right"
#' @param legend_hide If \code{TRUE}, hides legend in final plot.
#' @param ... Additional arguments passed into \code{theme_UC}
#' @author Saani Rawat
#' @family themes
#' @export
#' @examples
#'
#' library(ggplot2)
#'
#' p <- ggplot(data = iris,
#'             mapping = aes(x = Petal.Width, y = Petal.Length, color = Species)) +
#'  geom_jitter(size = 1.5) +
#'  labs(x = "Petal Width",
#'       y = "Petal Length",
#'       title = "Iris Example",
#'       subtitle = "Width vs Length by Species",
#'       caption = "Note: This is a caption") +
#'  facet_wrap(~Species)
#'
#' p + theme_UC()
#' p + theme_UC_hgrid()
#' p + theme_UC_vgrid()

theme_UC <- function(border = TRUE,
                       legend_position = c("bottom", "right"),
                       legend_hide = FALSE) {

  legend_position <- match.arg(legend_position)

  UC_theme <-

    ggplot2::theme(

      # Title formatting
      plot.title = ggplot2::element_text(size=14,
                                         face="bold",
                                         color="#222222"),

      # Subtitle formatting
      plot.subtitle = ggplot2::element_text(size=12,
                                            margin=ggplot2::margin(5,0,5,0)),

      # Legend formatting
      legend.position = legend_position,
      legend.text.align = 0,
      legend.key.size = ggplot2::unit(0.5, "cm"),
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size=10,
                                          color="#222222"),

      # Axis formatting
      axis.title.x = ggplot2::element_text(size=10,
                                           color="#222222"),
      axis.title.y = ggplot2::element_text(size=10,
                                           color="#222222"),

      axis.text = ggplot2::element_text(size=10,
                                        color="#222222"),
      axis.text.x = ggplot2::element_text(margin=ggplot2::margin(5, b = 10)),
      axis.ticks = ggplot2::element_blank(),

      # Gridline formatting
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color="#cbcbcb"),
      panel.grid.major.x = ggplot2::element_line(color="#cbcbcb"),
      panel.border = ggplot2::element_rect(fill = NA,
                                           colour = palette_UC["dark gray"]),

      # Background formatting
      panel.background = ggplot2::element_blank(),

      # Strip background for facet-wrapped plots
      strip.background = ggplot2::element_rect(fill="#B0E0E2", color = palette_UC["dark gray"]),
      strip.text = ggplot2::element_text(size  = 10,  hjust = 0)
    )

  if(border){

    UC_theme <- UC_theme

  } else{


    UC_theme <- UC_theme %+replace%
      ggplot2::theme(

        # no borders
        panel.border = ggplot2::element_blank(),
        strip.background = ggplot2::element_rect(fill="#B0E0E2"),

      )

  }

  if(legend_hide){

    UC_theme <- UC_theme %+replace%
      ggplot2::theme(

        # hide legend
        legend.position = "none"

      )

  }

  UC_theme

}


#' @rdname theme_UC
#' @importFrom ggplot2 `%+replace%`
#' @export

theme_UC_hgrid <- function(border = FALSE, ...) {
  theme_UC(border, ...) %+replace%
    ggplot2::theme (
      # no vertical grid lines
      panel.grid.major.x = ggplot2::element_blank(),
      # no borders
      panel.border = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill="#B0E0E2"),
    )
}

#' @rdname theme_UC
#' @importFrom ggplot2 `%+replace%`
#' @export

theme_UC_vgrid <- function(border = FALSE, ...) {
  theme_UC(border, ...) %+replace%
    ggplot2::theme (
      # no horizontal grid lines
      panel.grid.major.y = ggplot2::element_blank()
    )
}

#' @rdname theme_UC
#' @importFrom ggplot2 `%+replace%`
#' @export

theme_UC_nogrid <- function(border = FALSE, ...) {
  theme_UC(border, ...) %+replace%
    ggplot2::theme (
      # no grid lines at all
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank()
    )
}

#' @title UC default geoms
#' @description Apply UC default colors to ggplot2 geoms. Note: only applies during session.
#' @author David A. Diaz
#' @export

set_UC_geoms <- function(){

  ggplot2::update_geom_defaults("line", list(color = palette_OkabeIto["orange"],
                                             size = 1))

  ggplot2::update_geom_defaults("point", list(color = palette_OkabeIto["sky blue"],
                                              size = 1.5))

  ggplot2::update_geom_defaults("smooth", list(fill = palette_OkabeIto_light["orange"],
                                               color = palette_OkabeIto["orange"],
                                               size = 1))

  ggplot2::update_geom_defaults("vline", list(linetype = "dashed",
                                               color = palette_UC["dark gray"],
                                               size = 0.75))

  ggplot2::update_geom_defaults("hline", list(linetype = "dashed",
                                              color = palette_UC["dark gray"],
                                              size = 0.75))

  ggplot2::update_geom_defaults("abline", list(linetype = "dashed",
                                              color = palette_UC["dark gray"],
                                              size = 0.75))

  ggplot2::update_geom_defaults("bar", list(color = "black",
                                            fill = palette_OkabeIto["sky blue"]))

  ggplot2::update_geom_defaults("col", list(color = "black",
                                            fill = palette_OkabeIto["sky blue"]))

  ggplot2::update_geom_defaults("ribbon", list(fill = palette_OkabeIto_light["dark gray"],
                                               color = palette_OkabeIto_light["dark gray"],
                                               alpha = 0.40))

  ggplot2::update_geom_defaults("errorbar", list(color = palette_OkabeIto["orange"],
                                                 size = 0.75))

}

