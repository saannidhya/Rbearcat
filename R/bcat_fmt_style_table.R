#' UC table formatting
#'
#' Format tables for output to final documentation.
#'
#' @param df data frame
#' @param header A character input for the table header
#' @param footer A character input for the table footer
#' @param caption A character input for the table caption
#' @param header_bg_color background fill color for header. only applicable for HTML and Word output.
#' @param header_txt_color text color for header. only applicable for HTML and Word output.
#' @param striped turn zebra stripes on/off.
#' @param full_width A \code{TRUE} or \code{FALSE} variable controlling whether HTML table should have full width.
#' @param scale_down If \code{TRUE}, will scale LaTeX tables up or down to fit page.
#' @param font_size Font size for table
#' @param longtable Set to \code{TRUE} if PDF table spans multiple pages
#' @param threeparttable T/F value for whether to use LaTeX package threeparttable for footnotes.
#' Threeparttable will force the width of caption and footnotes be the width of the original table.
#' It's useful when you have long paragraph of footnotes.
#' @param col_names A character vector of column names to be used in the table.
#' @param align Column alignment: a character vector consisting of 'l' (left),
#' 'c' (center) and/or 'r' (right). By default or if align = NULL,
#' numeric columns are right-aligned, and other columns are left-aligned.
#' Set to \code{NULL} to remove header row.
#' @param doc_type Manually set the document type during interactive use.
#' Can be useful to preview different outputs types or debugging prior to rendering.
#' @param ... Passes arguments to \code{knitr::kable}
#' @author Saani Rawat
#' @export
#'
#' @examples
#' bcat_fmt_style_table(iris[1:10,])
#'

bcat_fmt_style_table <- function(df,
                                 caption = NULL,
                                 footer = NULL,
                                 header = NULL,
                                 header_bg_color = palette_UC[["Vivid red"]],
                                 header_txt_color = "white",
                                 align,
                                 font_size = 12,
                                 striped = TRUE,
                                 full_width = FALSE,
                                 scale_down = FALSE,
                                 longtable = FALSE,
                                 col_names = NA,
                                 threeparttable = FALSE,
                                 doc_type = c(knitr::opts_knit$get('rmarkdown.pandoc.to'),
                                              "html",
                                              "pdf",
                                              "docx",
                                              "pptx"),
                                 ...){

  doc_type <- match.arg(doc_type)

  # set header if provided
  if(!is.null(header)){

    # number of columns
    n <- ncol(df)

    # set header name
    head <- header

    # create vector with colspan
    myHeader <- c(head = n)

    # set vector names
    names(myHeader) <- c(head)
  }

  # default bootstrap options
  bootstrap_opts <- c("hover", "condensed")

  if (striped){
    bootstrap_opts <- c(bootstrap_opts, "striped")
  }

  # formatting for html tables or interactive use
  if (knitr::is_html_output() | doc_type == "html" | is.null(doc_type)){

    knitr::kable(df,
                 format = "html",
                 caption = caption,
                 align = align,
                 col.names = col_names,
                 ...) %>%
      kableExtra::kable_styling(full_width = full_width,
                                font_size = font_size,
                                bootstrap_options = bootstrap_opts
      ) %>%
      # header options
      purrr::when(is.null(col_names) & is.null(header) ~ .,
                  !is.null(col_names) & is.null(header) ~
                    kableExtra::row_spec(.,
                                         0,
                                         bold = TRUE,
                                         background = header_bg_color,
                                         color = header_txt_color),
                  ~ kableExtra::add_header_above(.,
                                                 header = myHeader,
                                                 background = header_bg_color,
                                                 color = header_txt_color)
      ) %>%
      # footnote options
      purrr::when(!is.null(footer)
                  ~ kableExtra::footnote(.,
                                         footer,
                                         footnote_as_chunk = TRUE),
                  ~ .)

    # formatting for pdf tables
  } else if (knitr::is_latex_output() | doc_type == "pdf"){

    latex_opts <- c("HOLD_position", "repeat_header")

    if(scale_down){

      latex_opts <- c(latex_opts, "scale_down")
    }

    if(striped) {

      latex_opts <- c(latex_opts, "striped")

    }

    knitr::kable(df,
                 format = "latex",
                 align = align,
                 caption = caption,
                 booktabs = TRUE,
                 longtable = longtable,
                 col.names = col_names,
                 ...) %>%
      kableExtra::kable_styling(latex_options = latex_opts,
                                font_size = font_size) %>%
      # header options
      purrr::when(is.null(col_names) & is.null(header) ~ .,
                  !is.null(col_names) & is.null(header) ~ .,
                  ~ kableExtra::add_header_above(., header = myHeader)
      ) %>%
      # footnote options
      purrr::when(!is.null(footer)
                  ~ kableExtra::footnote(.,
                                         footer,
                                         footnote_as_chunk = TRUE,
                                         threeparttable = threeparttable),
                  ~ .)

    # formatting for word tables
  } else if(doc_type %in% c("docx", "pptx")){

    flextable::flextable(df) %>%
      flextable::color(color = header_txt_color, part = "header") %>%
      flextable::bg(bg = header_bg_color, part = "header") %>%
      flextable::font(fontname = "Times New Roman") %>%
      flextable::fontsize(size = font_size) %>%
      flextable::bold(part = "header") %>%
      flextable::border_remove() %>%
      flextable::hline_top(part = "header") %>%
      flextable::hline(part="all",
                       border = officer::fp_border(color="#d9d9d9")) %>%
      flextable::autofit() %>%
      # zebra striping options
      purrr::when(striped == TRUE
                  ~ flextable::theme_zebra(.,
                                           odd_header = header_bg_color,
                                           odd_body = "#F2F2F2",
                                           even_header = header_bg_color),
                  ~ .)

  }

}
