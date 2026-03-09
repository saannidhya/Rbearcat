quiet <- "--quiet" %in% commandArgs(FALSE)
formats <- commandArgs(TRUE)

# render-book -------------------------------------------------------------

# default formats if necessary
if (length(formats) == 0) {

  formats <- c('Rctmd::ctmd_pdf_book', 'Rctmd::ctmd_gitbook')

}

# render the book to all formats unless they are specified via command-line args
for (fmt in formats) {
  cmd <- sprintf("bookdown::render_book('index.Rmd', '%s', quiet = %s)", fmt, quiet, encoding = 'UTF-8')
  res <- bookdown:::Rscript(c('-e', shQuote(cmd)))
  if (res != 0) stop('Failed to compile the book to ', fmt)
}
