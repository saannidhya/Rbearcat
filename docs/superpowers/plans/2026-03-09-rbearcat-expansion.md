# Rbearcat Expansion Implementation Plan

> **For agentic workers:** REQUIRED: Use superpowers:subagent-driven-development (if subagents available) or superpowers:executing-plans to implement this plan. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Expand Rbearcat with UC-branded regression tables, summary tables, diagnostic dashboards, new plot types, Quarto templates, and improve existing code quality.

**Architecture:** New functions wrap established packages (`modelsummary`, `broom`, `patchwork`, `lmtest`) and apply UC branding on top. Internal helpers handle validation and format detection. All plots build on existing `theme_UC` infrastructure. Existing code gets input validation, refactored internals, and improved documentation.

**Tech Stack:** R, ggplot2, modelsummary, broom, patchwork, lmtest, kableExtra, flextable, data.table, testthat

**Spec:** `docs/superpowers/specs/2026-03-09-rbearcat-expansion-design.md`

---

## Chunk 1: Foundation — Test Infrastructure, Internal Helpers, Cleanup

### Task 1.1: Set Up testthat Infrastructure

**Files:**
- Create: `tests/testthat.R`
- Create: `tests/testthat/test-validate.R`
- Modify: `DESCRIPTION` (add testthat to Suggests if not present)

- [ ] **Step 1: Create testthat scaffold**

Create `tests/testthat.R`:
```r
library(testthat)
library(Rbearcat)

test_check("Rbearcat")
```

- [ ] **Step 2: Create placeholder test file**

Create `tests/testthat/test-validate.R`:
```r
test_that(".validate_df rejects non-data-frame input", {
  expect_error(.validate_df("not a df"), "must be a data frame")
})

test_that(".validate_df rejects empty data frame", {
  expect_error(.validate_df(data.frame()), "has 0 rows")
})

test_that(".validate_df checks column existence", {
  df <- data.frame(a = 1, b = 2)
  expect_error(.validate_df(df, "a", "c"), "not found")
  expect_silent(.validate_df(df, "a", "b"))
})
```

- [ ] **Step 3: Verify tests fail (no implementation yet)**

Run: `Rscript -e "testthat::test_dir('tests/testthat')"`
Expected: FAIL — `.validate_df` not found

- [ ] **Step 4: Commit**

```bash
git add tests/testthat.R tests/testthat/test-validate.R
git commit -m "test: add testthat scaffold and validation tests"
```

### Task 1.2: Create Internal Validation Helpers

**Files:**
- Create: `R/utils-validate.R`

- [ ] **Step 1: Implement `.validate_df()`**

Create `R/utils-validate.R`:
```r
#' Validate data frame input
#'
#' Internal helper to validate that input is a non-empty data frame
#' and that specified columns exist.
#'
#' @param df Input to validate
#' @param ... Column names (as strings) to check for existence
#' @return Invisible TRUE if valid; throws informative error otherwise
#' @noRd
.validate_df <- function(df, ...) {
  df_name <- deparse(substitute(df))

  if (!is.data.frame(df)) {
    stop("`", df_name, "` must be a data frame, tibble, or data.table. ",
         "Got: ", class(df)[1], call. = FALSE)
  }

  if (nrow(df) == 0L) {
    stop("`", df_name, "` has 0 rows.", call. = FALSE)
  }

  cols <- c(...)
  if (length(cols) > 0L) {
    missing_cols <- setdiff(cols, colnames(df))
    if (length(missing_cols) > 0L) {
      stop("Column(s) not found in `", df_name, "`: ",
           paste(missing_cols, collapse = ", "), ". ",
           "Available columns: ", paste(colnames(df), collapse = ", "),
           call. = FALSE)
    }
  }

  invisible(TRUE)
}

#' Validate model input
#'
#' Internal helper to check that a model object has expected methods.
#'
#' @param model A fitted model object
#' @param require_methods Character vector of methods to check
#' @return Invisible TRUE if valid
#' @noRd
.validate_model <- function(model, require_methods = c("coef", "residuals")) {
  for (method in require_methods) {
    if (!any(vapply(class(model), function(cls) {
      existsMethod(method, cls) || exists(paste0(method, ".", cls), mode = "function")
    }, logical(1))) && !exists(method, mode = "function")) {
      # Fallback: just try calling it
      tryCatch(
        match.fun(method)(model),
        error = function(e) {
          stop("Model of class `", paste(class(model), collapse = "/"),
               "` does not support `", method, "()`.", call. = FALSE)
        }
      )
    }
  }
  invisible(TRUE)
}

#' Detect output document type
#'
#' Internal helper to detect whether we are rendering to HTML, PDF, Word, or PPTX.
#' Used by table functions to choose kableExtra vs flextable output.
#'
#' @return Character: one of "html", "latex", "docx", "pptx"
#' @noRd
.detect_doc_type <- function() {
  pandoc_to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  if (!is.null(pandoc_to)) {
    if (pandoc_to %in% c("html", "html4", "html5")) return("html")
    if (pandoc_to %in% c("latex", "beamer")) return("latex")
    if (pandoc_to == "docx") return("docx")
    if (pandoc_to == "pptx") return("pptx")
    return(pandoc_to)
  }
  if (knitr::is_latex_output()) return("latex")
  if (knitr::is_html_output()) return("html")
  "html"
}
```

- [ ] **Step 2: Run validation tests**

Run: `Rscript -e "testthat::test_dir('tests/testthat')"`
Expected: PASS (3 tests)

- [ ] **Step 3: Commit**

```bash
git add R/utils-validate.R
git commit -m "feat: add internal validation helpers (.validate_df, .validate_model, .detect_doc_type)"
```

### Task 1.3: Remove hello.R

**Files:**
- Delete: `R/hello.R`

- [ ] **Step 1: Delete hello.R**

```bash
git rm R/hello.R
```

- [ ] **Step 2: Commit**

```bash
git commit -m "chore: remove hello.R skeleton file"
```

### Task 1.4: Refactor bcat_import_data() — Return Named List

**Files:**
- Modify: `R/bcat_import_data.R`
- Create: `tests/testthat/test-import-data.R`

- [ ] **Step 1: Write test for new return behavior**

Create `tests/testthat/test-import-data.R`:
```r
test_that("bcat_import_data returns a named list", {
  # Create temp directory with test CSV files
  tmp <- tempdir()
  test_dir <- file.path(tmp, "bcat_test_import")
  dir.create(test_dir, showWarnings = FALSE)
  write.csv(iris[1:5, ], file.path(test_dir, "iris_sample.csv"), row.names = FALSE)
  write.csv(mtcars[1:5, ], file.path(test_dir, "mtcars_sample.csv"), row.names = FALSE)

  result <- bcat_import_data(test_dir, "csv", readr::read_csv)
  expect_true(is.list(result))
  expect_named(result, c("iris_sample", "mtcars_sample"), ignore.order = TRUE)
  expect_true(is.data.frame(result[["iris_sample"]]))

  # cleanup
  unlink(test_dir, recursive = TRUE)
})

test_that("bcat_import_data errors on duplicate filenames", {
  tmp <- tempdir()
  test_dir <- file.path(tmp, "bcat_test_dup")
  sub1 <- file.path(test_dir, "sub1")
  sub2 <- file.path(test_dir, "sub2")
  dir.create(sub1, recursive = TRUE, showWarnings = FALSE)
  dir.create(sub2, recursive = TRUE, showWarnings = FALSE)
  write.csv(iris[1:3, ], file.path(sub1, "data.csv"), row.names = FALSE)
  write.csv(iris[4:6, ], file.path(sub2, "data.csv"), row.names = FALSE)

  expect_error(bcat_import_data(test_dir, "csv", readr::read_csv), "unique")

  unlink(test_dir, recursive = TRUE)
})
```

- [ ] **Step 2: Refactor bcat_import_data.R**

Replace the function body in `R/bcat_import_data.R`. Key change: remove `assign()` side effects (already returning a named list — actually the current code already returns a named list via `setNames`. Good — just need to clean up the code style and add `@examples`):

```r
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
```

- [ ] **Step 3: Run tests**

Run: `Rscript -e "testthat::test_dir('tests/testthat')"`
Expected: PASS

- [ ] **Step 4: Commit**

```bash
git add R/bcat_import_data.R tests/testthat/test-import-data.R
git commit -m "refactor: clean up bcat_import_data, add docs and tests"
```

### Task 1.5: Refactor bcat_fmt_style_table() — Extract Format Helpers

**Files:**
- Modify: `R/bcat_fmt_style_table.R`
- Create: `tests/testthat/test-style-table.R`

- [ ] **Step 1: Write tests for table formatting**

Create `tests/testthat/test-style-table.R`:
```r
test_that("bcat_fmt_style_table produces HTML output", {
  result <- bcat_fmt_style_table(iris[1:5, ], doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_fmt_style_table produces Word/PPTX output", {
  result <- bcat_fmt_style_table(iris[1:5, ], doc_type = "docx")
  expect_true(inherits(result, "flextable"))
})
```

- [ ] **Step 2: Refactor into dispatcher + internal helpers**

Replace `R/bcat_fmt_style_table.R` with dispatcher pattern. The main function calls `.detect_doc_type()` (from utils-validate.R) and dispatches to:
- `.style_table_html(df, caption, footer, header, header_bg_color, header_txt_color, align, font_size, striped, full_width, col_names, ...)`
- `.style_table_latex(df, caption, footer, header, align, font_size, striped, scale_down, longtable, col_names, threeparttable, ...)`
- `.style_table_word(df, header_bg_color, header_txt_color, font_size, striped)`

The main function signature remains identical — no breaking changes. Each internal helper is 20-40 lines instead of one 175-line function.

```r
#' UC table formatting
#'
#' Format tables for output to final documentation. Automatically detects
#' output format (HTML, PDF, Word, PPTX) and applies UC styling.
#'
#' @param df Data frame to format.
#' @param caption Character. Table caption.
#' @param footer Character. Table footnote.
#' @param header Character. Spanning header text above all columns.
#' @param header_bg_color Background fill color for header. Default is UC Vivid Red.
#' @param header_txt_color Text color for header. Default is white.
#' @param align Character vector of column alignments: 'l' (left), 'c' (center), 'r' (right).
#' @param font_size Numeric. Font size for table. Default is 12.
#' @param striped Logical. Enable zebra striping? Default is TRUE.
#' @param full_width Logical. Should HTML table be full width? Default is FALSE.
#' @param scale_down Logical. Scale LaTeX table to fit page? Default is FALSE.
#' @param longtable Logical. Use longtable for multi-page PDF tables? Default is FALSE.
#' @param col_names Character vector of column names. Set to NULL to remove header row.
#' @param threeparttable Logical. Use LaTeX threeparttable for footnotes? Default is FALSE.
#' @param doc_type Manually set document type. Auto-detected if not specified.
#' @param ... Additional arguments passed to \code{knitr::kable}.
#' @return A formatted table object (kableExtra for HTML/PDF, flextable for Word/PPTX).
#' @author Saannidhya Rawat
#' @family tables
#' @export
#'
#' @examples
#' bcat_fmt_style_table(iris[1:10, ])
#' bcat_fmt_style_table(iris[1:5, ], caption = "Iris Sample", striped = TRUE)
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
                                 ...) {

  doc_type <- match.arg(doc_type)

  # Build spanning header if provided
  myHeader <- NULL
  if (!is.null(header)) {
    myHeader <- stats::setNames(ncol(df), header)
  }

  if (doc_type %in% c("html") || knitr::is_html_output()) {
    .style_table_html(df, caption, footer, myHeader, col_names,
                      header_bg_color, header_txt_color,
                      align, font_size, striped, full_width, ...)
  } else if (doc_type %in% c("pdf") || knitr::is_latex_output()) {
    .style_table_latex(df, caption, footer, myHeader, col_names,
                       align, font_size, striped, scale_down,
                       longtable, threeparttable, ...)
  } else if (doc_type %in% c("docx", "pptx")) {
    .style_table_word(df, header_bg_color, header_txt_color,
                      font_size, striped)
  }
}

# -- Internal helpers --

#' @noRd
.style_table_html <- function(df, caption, footer, myHeader, col_names,
                               header_bg_color, header_txt_color,
                               align, font_size, striped, full_width, ...) {
  bootstrap_opts <- c("hover", "condensed")
  if (striped) bootstrap_opts <- c(bootstrap_opts, "striped")

  tbl <- knitr::kable(df, format = "html", caption = caption,
                       align = align, col.names = col_names, ...) %>%
    kableExtra::kable_styling(full_width = full_width,
                              font_size = font_size,
                              bootstrap_options = bootstrap_opts)

  # Apply header styling
  if (!is.null(col_names) && is.null(myHeader)) {
    tbl <- kableExtra::row_spec(tbl, 0, bold = TRUE,
                                background = header_bg_color,
                                color = header_txt_color)
  } else if (!is.null(myHeader)) {
    tbl <- kableExtra::add_header_above(tbl, header = myHeader,
                                        background = header_bg_color,
                                        color = header_txt_color)
  }

  # Apply footnote
  if (!is.null(footer)) {
    tbl <- kableExtra::footnote(tbl, footer, footnote_as_chunk = TRUE)
  }

  tbl
}

#' @noRd
.style_table_latex <- function(df, caption, footer, myHeader, col_names,
                                align, font_size, striped, scale_down,
                                longtable, threeparttable, ...) {
  latex_opts <- c("HOLD_position", "repeat_header")
  if (scale_down) latex_opts <- c(latex_opts, "scale_down")
  if (striped) latex_opts <- c(latex_opts, "striped")

  tbl <- knitr::kable(df, format = "latex", align = align, caption = caption,
                       booktabs = TRUE, longtable = longtable,
                       col.names = col_names, ...) %>%
    kableExtra::kable_styling(latex_options = latex_opts, font_size = font_size)

  if (!is.null(myHeader) && !(is.null(col_names) && is.null(myHeader))) {
    tbl <- kableExtra::add_header_above(tbl, header = myHeader)
  }

  if (!is.null(footer)) {
    tbl <- kableExtra::footnote(tbl, footer, footnote_as_chunk = TRUE,
                                threeparttable = threeparttable)
  }

  tbl
}

#' @noRd
.style_table_word <- function(df, header_bg_color, header_txt_color,
                               font_size, striped) {
  tbl <- flextable::flextable(df) %>%
    flextable::color(color = header_txt_color, part = "header") %>%
    flextable::bg(bg = header_bg_color, part = "header") %>%
    flextable::font(fontname = "Times New Roman") %>%
    flextable::fontsize(size = font_size) %>%
    flextable::bold(part = "header") %>%
    flextable::border_remove() %>%
    flextable::hline_top(part = "header") %>%
    flextable::hline(part = "all",
                     border = officer::fp_border(color = "#d9d9d9")) %>%
    flextable::autofit()

  if (striped) {
    tbl <- flextable::theme_zebra(tbl,
                                  odd_header = header_bg_color,
                                  odd_body = "#F2F2F2",
                                  even_header = header_bg_color)
  }

  tbl
}
```

- [ ] **Step 3: Run tests**

Run: `Rscript -e "testthat::test_dir('tests/testthat')"`
Expected: PASS

- [ ] **Step 4: Commit**

```bash
git add R/bcat_fmt_style_table.R tests/testthat/test-style-table.R
git commit -m "refactor: extract bcat_fmt_style_table into dispatcher + internal helpers"
```

### Task 1.6: Update DESCRIPTION — Add New Dependencies

**Files:**
- Modify: `DESCRIPTION`

- [ ] **Step 1: Add new Imports and Suggests**

Add to `Imports:` section (after existing entries):
```
    modelsummary,
    broom,
    patchwork,
    lmtest,
    data.table,
    tools
```

Add to `Suggests:` section:
```
    fixest,
    plm,
    ivreg,
    forecast,
    xts,
    zoo,
    car
```

Also update `RoxygenNote:` to `7.3.2` (current roxygen2 version).

- [ ] **Step 2: Verify DESCRIPTION is valid**

Run: `Rscript -e "desc <- read.dcf('DESCRIPTION'); cat('OK\n')"`
Expected: OK

- [ ] **Step 3: Commit**

```bash
git add DESCRIPTION
git commit -m "chore: add modelsummary, broom, patchwork, lmtest, data.table to DESCRIPTION"
```

---

## Chunk 2: New Table Functions

### Task 2.1: bcat_reg_table() — UC-Branded Regression Tables

**Files:**
- Create: `R/bcat_reg_table.R`
- Create: `tests/testthat/test-reg-table.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-reg-table.R`:
```r
test_that("bcat_reg_table works with single lm model", {
  model <- lm(mpg ~ wt + hp, data = mtcars)
  result <- bcat_reg_table(model, doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_reg_table works with list of models", {
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  result <- bcat_reg_table(list("(1)" = m1, "(2)" = m2), doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_reg_table respects stars = FALSE", {
  model <- lm(mpg ~ wt, data = mtcars)
  result <- bcat_reg_table(model, stars = FALSE, doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_reg_table works with docx output", {
  model <- lm(mpg ~ wt, data = mtcars)
  result <- bcat_reg_table(model, doc_type = "docx")
  expect_true(inherits(result, "flextable"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-reg-table.R')"`
Expected: FAIL — `bcat_reg_table` not found

- [ ] **Step 3: Implement bcat_reg_table**

Create `R/bcat_reg_table.R`:
```r
#' UC-branded regression table
#'
#' Produce publication-quality regression tables with UC styling.
#' Wraps \code{modelsummary::modelsummary()} with UC defaults for
#' formatting, colors, and statistical conventions.
#'
#' @param models A model object, or a list of model objects. Supports \code{lm},
#'   \code{glm}, \code{fixest::feols}, \code{plm}, \code{ivreg}, and any model
#'   supported by \code{broom::tidy()}.
#' @param stars Named numeric vector for significance stars. Set to \code{FALSE}
#'   to suppress stars. Default: \code{c("*" = 0.1, "**" = 0.05, "***" = 0.01)}.
#' @param se_type Character. Standard error type passed to \code{modelsummary}'s
#'   \code{vcov} argument. Options: \code{"default"}, \code{"HC1"}, \code{"HC3"},
#'   \code{"stata"}, or a function/named list. Default is \code{"default"}.
#' @param coef_rename Named character vector to rename coefficients.
#'   E.g., \code{c("wt" = "Weight", "hp" = "Horsepower")}.
#'   If \code{NULL} (default), coefficients are auto-cleaned from snake_case to Title Case.
#' @param gof_map Character vector of goodness-of-fit statistics to include.
#'   Default: \code{c("nobs", "r.squared", "adj.r.squared", "statistic")}.
#' @param caption Character. Table caption.
#' @param footer Character. Table footnote (added below the table).
#' @param font_size Numeric. Font size. Default is 12.
#' @param header_bg_color Background color for header. Default is UC Vivid Red.
#' @param header_txt_color Text color for header. Default is white.
#' @param striped Logical. Zebra striping? Default is TRUE.
#' @param doc_type Character. Force output format: \code{"html"}, \code{"pdf"},
#'   \code{"docx"}, \code{"pptx"}. Auto-detected if not specified.
#' @param ... Additional arguments passed to \code{modelsummary::modelsummary()}.
#' @return A formatted table object (kableExtra for HTML/PDF, flextable for Word/PPTX).
#' @author Saannidhya Rawat
#' @family tables
#' @export
#'
#' @examples
#' # Single model
#' m1 <- lm(mpg ~ wt + hp, data = mtcars)
#' bcat_reg_table(m1)
#'
#' # Compare models side-by-side
#' m2 <- lm(mpg ~ wt + hp + cyl, data = mtcars)
#' bcat_reg_table(list("Base" = m1, "Extended" = m2))
#'
#' # Custom standard errors and renamed coefficients
#' bcat_reg_table(m1,
#'                se_type = "HC1",
#'                coef_rename = c("wt" = "Weight (1000 lbs)",
#'                                "hp" = "Horsepower"))
bcat_reg_table <- function(models,
                           stars = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
                           se_type = "default",
                           coef_rename = NULL,
                           gof_map = c("nobs", "r.squared", "adj.r.squared",
                                       "statistic"),
                           caption = NULL,
                           footer = NULL,
                           font_size = 12,
                           header_bg_color = palette_UC[["Vivid red"]],
                           header_txt_color = "white",
                           striped = TRUE,
                           doc_type = NULL,
                           ...) {

  # Wrap single model in list
  if (!is.list(models) || inherits(models, "lm") || inherits(models, "glm") ||
      inherits(models, "summary.lm")) {
    models <- list(models)
  }

  # Determine output format
  if (is.null(doc_type)) {
    doc_type <- .detect_doc_type()
  }

  output_format <- if (doc_type %in% c("html")) {
    "kableExtra"
  } else if (doc_type %in% c("latex", "pdf")) {
    "kableExtra"
  } else {
    "flextable"
  }

  # Auto-clean coefficient names if no rename provided
  if (is.null(coef_rename)) {
    coef_rename <- .auto_clean_coef_names
  }

  # Set vcov
  vcov_arg <- if (identical(se_type, "default")) NULL else se_type

  # Build table via modelsummary
  tbl <- modelsummary::modelsummary(
    models,
    output = output_format,
    stars = stars,
    vcov = vcov_arg,
    coef_rename = coef_rename,
    gof_map = gof_map,
    title = caption,
    ...
  )

  # Apply UC styling
  if (output_format == "kableExtra") {
    tbl <- tbl %>%
      kableExtra::kable_styling(font_size = font_size,
                                bootstrap_options = c("hover", "condensed",
                                                      if (striped) "striped")) %>%
      kableExtra::row_spec(0, bold = TRUE,
                           background = header_bg_color,
                           color = header_txt_color)

    if (!is.null(footer)) {
      tbl <- kableExtra::footnote(tbl, general = footer,
                                  footnote_as_chunk = TRUE)
    }
  } else {
    # flextable styling
    tbl <- tbl %>%
      flextable::color(color = header_txt_color, part = "header") %>%
      flextable::bg(bg = header_bg_color, part = "header") %>%
      flextable::fontsize(size = font_size) %>%
      flextable::bold(part = "header") %>%
      flextable::autofit()

    if (striped) {
      tbl <- flextable::theme_zebra(tbl,
                                    odd_header = header_bg_color,
                                    odd_body = "#F2F2F2",
                                    even_header = header_bg_color)
    }
  }

  tbl
}

#' Auto-clean coefficient names from snake_case/code to Title Case
#' @noRd
.auto_clean_coef_names <- function(x) {
  # Replace underscores and dots with spaces
  x <- gsub("[_.]", " ", x)
  # Title case
  x <- tools::toTitleCase(x)
  x
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-reg-table.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_reg_table.R tests/testthat/test-reg-table.R
git commit -m "feat: add bcat_reg_table for UC-branded regression tables"
```

### Task 2.2: bcat_sum_table() — Descriptive Statistics Table

**Files:**
- Create: `R/bcat_sum_table.R`
- Create: `tests/testthat/test-sum-table.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-sum-table.R`:
```r
test_that("bcat_sum_table works with numeric data", {
  result <- bcat_sum_table(mtcars[, c("mpg", "wt", "hp")], doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_sum_table works with by grouping", {
  result <- bcat_sum_table(mtcars[, c("mpg", "wt", "cyl")],
                           by = "cyl", doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_sum_table handles mixed types", {
  df <- data.frame(x = 1:10, y = letters[1:10], stringsAsFactors = FALSE)
  result <- bcat_sum_table(df, doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-sum-table.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_sum_table**

Create `R/bcat_sum_table.R`:
```r
#' UC-branded summary statistics table
#'
#' Produce a descriptive statistics table with UC styling.
#' Displays mean, SD, min, median, max, N, and percent missing
#' for numeric columns. Factor/character columns get frequency counts.
#'
#' @param df A data frame, tibble, or data.table.
#' @param by Character. Column name for grouped summaries. Default is NULL.
#' @param stats Character vector of statistics to compute. Supported:
#'   \code{"mean"}, \code{"sd"}, \code{"min"}, \code{"median"}, \code{"max"},
#'   \code{"n"}, \code{"pct_missing"}. Default includes all.
#' @param digits Integer. Number of decimal places. Default is 2.
#' @param caption Character. Table caption.
#' @param footer Character. Table footnote.
#' @param font_size Numeric. Font size. Default is 12.
#' @param header_bg_color Background color for header. Default is UC Vivid Red.
#' @param header_txt_color Text color for header. Default is white.
#' @param striped Logical. Zebra striping? Default is TRUE.
#' @param doc_type Character. Force output format. Auto-detected if NULL.
#' @param ... Additional arguments passed to table formatting.
#' @return A formatted table object.
#' @author Saannidhya Rawat
#' @family tables
#' @export
#'
#' @examples
#' bcat_sum_table(mtcars[, c("mpg", "wt", "hp")])
#' bcat_sum_table(mtcars[, c("mpg", "wt", "cyl")], by = "cyl")
bcat_sum_table <- function(df,
                           by = NULL,
                           stats = c("mean", "sd", "min", "median", "max",
                                     "n", "pct_missing"),
                           digits = 2,
                           caption = NULL,
                           footer = NULL,
                           font_size = 12,
                           header_bg_color = palette_UC[["Vivid red"]],
                           header_txt_color = "white",
                           striped = TRUE,
                           doc_type = NULL,
                           ...) {

  .validate_df(df)
  if (!is.null(by)) .validate_df(df, by)

  # Convert to data.table for fast computation
  dt <- data.table::as.data.table(df)

  # Identify numeric columns (exclude grouping variable)
  num_cols <- setdiff(
    names(dt)[vapply(dt, is.numeric, logical(1))],
    by
  )

  if (length(num_cols) == 0L) {
    stop("No numeric columns found in `df`.", call. = FALSE)
  }

  # Define stat functions
  stat_fns <- list(
    mean = function(x) mean(x, na.rm = TRUE),
    sd = function(x) stats::sd(x, na.rm = TRUE),
    min = function(x) min(x, na.rm = TRUE),
    median = function(x) stats::median(x, na.rm = TRUE),
    max = function(x) max(x, na.rm = TRUE),
    n = function(x) sum(!is.na(x)),
    pct_missing = function(x) round(100 * mean(is.na(x)), 1)
  )

  # Filter to requested stats
  stat_fns <- stat_fns[intersect(stats, names(stat_fns))]

  # Compute summaries
  .compute_stats <- function(sub_dt) {
    result_list <- lapply(num_cols, function(col) {
      vals <- sub_dt[[col]]
      row <- vapply(stat_fns, function(fn) fn(vals), numeric(1))
      row
    })
    result <- do.call(rbind, result_list)
    result <- as.data.frame(result)
    result <- cbind(Variable = num_cols, result)
    result
  }

  if (is.null(by)) {
    summary_df <- .compute_stats(dt)
  } else {
    groups <- unique(dt[[by]])
    summary_list <- lapply(groups, function(g) {
      sub <- dt[dt[[by]] == g, ]
      s <- .compute_stats(sub)
      s[[by]] <- g
      s
    })
    summary_df <- do.call(rbind, summary_list)
    # Move grouping column to front
    summary_df <- summary_df[, c(by, setdiff(names(summary_df), by))]
  }

  # Round numeric columns
  num_result_cols <- setdiff(names(summary_df), c("Variable", by))
  for (col in num_result_cols) {
    summary_df[[col]] <- round(summary_df[[col]], digits)
  }

  # Clean column names for display
  display_names <- names(summary_df)
  display_names <- gsub("pct_missing", "% Missing", display_names)
  display_names <- tools::toTitleCase(display_names)

  # Format as UC table
  bcat_fmt_style_table(summary_df,
                       caption = caption,
                       footer = footer,
                       font_size = font_size,
                       header_bg_color = header_bg_color,
                       header_txt_color = header_txt_color,
                       striped = striped,
                       col_names = display_names,
                       doc_type = doc_type %||% knitr::opts_knit$get('rmarkdown.pandoc.to') %||% "html",
                       ...)
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-sum-table.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_sum_table.R tests/testthat/test-sum-table.R
git commit -m "feat: add bcat_sum_table for UC-branded descriptive statistics"
```

### Task 2.3: bcat_cor_table() — Correlation Matrix

**Files:**
- Create: `R/bcat_cor_table.R`
- Create: `tests/testthat/test-cor-table.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-cor-table.R`:
```r
test_that("bcat_cor_table produces lower triangle by default", {
  result <- bcat_cor_table(mtcars[, c("mpg", "wt", "hp")], doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_cor_table supports full matrix", {
  result <- bcat_cor_table(mtcars[, c("mpg", "wt")],
                           full_matrix = TRUE, doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})

test_that("bcat_cor_table supports different methods", {
  result <- bcat_cor_table(mtcars[, c("mpg", "wt")],
                           method = "spearman", doc_type = "html")
  expect_true(inherits(result, "knitr_kable"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-cor-table.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_cor_table**

Create `R/bcat_cor_table.R`:
```r
#' UC-branded correlation matrix
#'
#' Produce a formatted correlation matrix with significance stars and UC styling.
#' By default shows only the lower triangle.
#'
#' @param df A data frame of numeric columns.
#' @param method Character. Correlation method: \code{"pearson"} (default),
#'   \code{"spearman"}, or \code{"kendall"}.
#' @param full_matrix Logical. Show full matrix? Default is FALSE (lower triangle only).
#' @param digits Integer. Decimal places for correlations. Default is 2.
#' @param stars Logical. Show significance stars? Default is TRUE.
#' @param p_threshold Numeric vector of p-value thresholds for stars.
#'   Default: \code{c(0.01, 0.05, 0.1)}.
#' @param caption Character. Table caption.
#' @param font_size Numeric. Font size. Default is 12.
#' @param header_bg_color Background color for header.
#' @param header_txt_color Text color for header.
#' @param striped Logical. Zebra striping?
#' @param doc_type Character. Force output format. Auto-detected if NULL.
#' @param ... Additional arguments passed to table formatting.
#' @return A formatted table object.
#' @author Saannidhya Rawat
#' @family tables
#' @export
#'
#' @examples
#' bcat_cor_table(mtcars[, c("mpg", "wt", "hp", "disp")])
#' bcat_cor_table(mtcars[, c("mpg", "wt", "hp")], method = "spearman")
bcat_cor_table <- function(df,
                           method = c("pearson", "spearman", "kendall"),
                           full_matrix = FALSE,
                           digits = 2,
                           stars = TRUE,
                           p_threshold = c(0.01, 0.05, 0.1),
                           caption = NULL,
                           font_size = 12,
                           header_bg_color = palette_UC[["Vivid red"]],
                           header_txt_color = "white",
                           striped = TRUE,
                           doc_type = NULL,
                           ...) {

  .validate_df(df)
  method <- match.arg(method)

  # Keep only numeric columns
  num_df <- df[, vapply(df, is.numeric, logical(1)), drop = FALSE]
  if (ncol(num_df) < 2L) {
    stop("Need at least 2 numeric columns for correlation matrix.", call. = FALSE)
  }

  n <- ncol(num_df)
  cor_mat <- stats::cor(num_df, method = method, use = "pairwise.complete.obs")

  # Compute p-values
  p_mat <- matrix(NA_real_, n, n)
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i != j) {
        test <- stats::cor.test(num_df[[i]], num_df[[j]], method = method)
        p_mat[i, j] <- test$p.value
      }
    }
  }

  # Format correlation values with optional stars
  fmt_mat <- matrix("", n, n)
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i == j) {
        fmt_mat[i, j] <- "1"
      } else {
        val <- formatC(cor_mat[i, j], digits = digits, format = "f")
        if (stars && !is.na(p_mat[i, j])) {
          p <- p_mat[i, j]
          star_str <- if (p < p_threshold[1]) "***"
                      else if (p < p_threshold[2]) "**"
                      else if (p < p_threshold[3]) "*"
                      else ""
          val <- paste0(val, star_str)
        }
        fmt_mat[i, j] <- val
      }
    }
  }

  # Lower triangle only
  if (!full_matrix) {
    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (j > i) fmt_mat[i, j] <- ""
      }
    }
  }

  # Build data frame for display
  result_df <- as.data.frame(fmt_mat, stringsAsFactors = FALSE)
  names(result_df) <- names(num_df)
  result_df <- cbind(Variable = names(num_df), result_df)

  # Build footer with star legend
  star_footer <- if (stars) {
    paste0("* p<", p_threshold[3],
           "  ** p<", p_threshold[2],
           "  *** p<", p_threshold[1])
  } else {
    NULL
  }

  combined_footer <- paste(c(caption, star_footer), collapse = ". ")
  if (nchar(combined_footer) == 0L) combined_footer <- NULL

  bcat_fmt_style_table(result_df,
                       caption = caption,
                       footer = star_footer,
                       font_size = font_size,
                       header_bg_color = header_bg_color,
                       header_txt_color = header_txt_color,
                       striped = striped,
                       doc_type = doc_type %||% knitr::opts_knit$get('rmarkdown.pandoc.to') %||% "html",
                       ...)
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-cor-table.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_cor_table.R tests/testthat/test-cor-table.R
git commit -m "feat: add bcat_cor_table for UC-branded correlation matrices"
```

---

## Chunk 3: New Plot Functions — Histogram, Box Plot, Coefficient Plot

### Task 3.1: bcat_plt_hist() — Histogram

**Files:**
- Create: `R/bcat_plt_hist.R`
- Create: `tests/testthat/test-plt-hist.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-plt-hist.R`:
```r
test_that("bcat_plt_hist returns ggplot", {
  p <- bcat_plt_hist(mtcars, x = mpg)
  expect_true(inherits(p, "ggplot"))
})

test_that("bcat_plt_hist works with density overlay", {
  p <- bcat_plt_hist(mtcars, x = mpg, density = TRUE)
  expect_true(inherits(p, "ggplot"))
})

test_that("bcat_plt_hist works with faceting", {
  p <- bcat_plt_hist(mtcars, x = mpg, facet = ggplot2::vars(cyl))
  expect_true(inherits(p, "ggplot"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-hist.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_plt_hist**

Create `R/bcat_plt_hist.R`:
```r
#' Histogram utility
#'
#' Create a histogram using ggplot2 graphics with UC styling. Includes optional
#' density curve overlay and mean reference line.
#'
#' @param df The data to be displayed.
#' @param x Variable to map to the x-axis.
#' @param bins Number of bins. If NULL (default), uses ggplot2's automatic selection.
#' @param fill Fill color for bars. Default is Okabe-Ito sky blue.
#' @param facet Facetting variable(s). Wrap in \code{vars()}.
#' @param density Logical. Overlay density curve? Default is FALSE.
#' @param mean_line Logical. Draw dashed vertical line at mean? Default is TRUE.
#' @param rug Logical. Add rug plot at bottom? Default is FALSE.
#' @param x_lab Label for x-axis.
#' @param y_lab Label for y-axis.
#' @param title Plot title.
#' @param subtitle Plot subtitle.
#' @param caption Plot caption.
#' @param legend_position Legend position: \code{"bottom"} or \code{"right"}.
#' @param legend_hide Logical. Hide legend?
#' @param x_scale \code{scale_x_} function.
#' @param y_scale \code{scale_y_} function.
#' @param facet_scale Facet scales: \code{"fixed"}, \code{"free"}, \code{"free_x"}, \code{"free_y"}.
#' @param nrow Number of facet rows.
#' @param ncol Number of facet columns.
#' @param x_refline Vector of x-values for vertical reference lines.
#' @param y_refline Vector of y-values for horizontal reference lines.
#' @return A ggplot object.
#' @author Saannidhya Rawat
#' @family plots
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Basic histogram
#' bcat_plt_hist(mtcars, x = mpg)
#'
#' # With density curve and mean line
#' bcat_plt_hist(mtcars, x = mpg, density = TRUE, mean_line = TRUE)
#'
#' # Faceted by cylinders
#' bcat_plt_hist(mtcars, x = mpg, facet = vars(cyl), facet_scale = "free_x")
bcat_plt_hist <- function(df,
                          x,
                          bins = NULL,
                          fill = palette_OkabeIto[["sky blue"]],
                          facet = NULL,
                          density = FALSE,
                          mean_line = TRUE,
                          rug = FALSE,
                          x_lab = ggplot2::waiver(),
                          y_lab = ggplot2::waiver(),
                          title = ggplot2::waiver(),
                          subtitle = ggplot2::waiver(),
                          caption = ggplot2::waiver(),
                          legend_position = "bottom",
                          legend_hide = FALSE,
                          x_scale = NULL,
                          y_scale = NULL,
                          facet_scale = c("fixed", "free_y", "free_x", "free"),
                          nrow = NULL,
                          ncol = NULL,
                          x_refline = NULL,
                          y_refline = NULL) {

  facet_scale <- match.arg(facet_scale)

  # Base plot
  p <- ggplot2::ggplot(data = df, mapping = ggplot2::aes(x = {{ x }}))

  # Histogram layer
  hist_args <- list(fill = fill, color = "white", alpha = 0.85)
  if (!is.null(bins)) hist_args$bins <- bins

  if (density) {
    hist_args$mapping <- ggplot2::aes(y = ggplot2::after_stat(density))
  }

  p <- p + do.call(ggplot2::geom_histogram, hist_args)

  # Density curve
  if (density) {
    p <- p + ggplot2::geom_density(color = palette_UC[["Vivid red"]],
                                   linewidth = 1)
  }

  # Mean line
  if (mean_line) {
    p <- p + ggplot2::geom_vline(
      ggplot2::aes(xintercept = mean({{ x }}, na.rm = TRUE)),
      linetype = "dashed",
      color = palette_UC[["dark gray"]],
      linewidth = 0.75
    )
  }

  # Rug
  if (rug) {
    p <- p + ggplot2::geom_rug(alpha = 0.3)
  }

  # Scales
  p <- p + x_scale + y_scale

  # Facets
  if (!is.null(facet)) {
    p <- p + ggplot2::facet_wrap(facets = facet, nrow = nrow, ncol = ncol,
                                 scales = facet_scale)
  }

  # Labels
  p <- p + ggplot2::labs(x = x_lab, y = y_lab, title = title,
                         subtitle = subtitle, caption = caption)

  # Reference lines
  if (!is.null(x_refline)) {
    p <- p + ggplot2::geom_vline(xintercept = x_refline)
  }
  if (!is.null(y_refline)) {
    p <- p + ggplot2::geom_hline(yintercept = y_refline)
  }

  # Theme
  p + theme_UC_hgrid(legend_position = legend_position,
                     legend_hide = legend_hide)
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-hist.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_plt_hist.R tests/testthat/test-plt-hist.R
git commit -m "feat: add bcat_plt_hist for UC-themed histograms"
```

### Task 3.2: bcat_plt_box() — Box Plot / Violin Plot

**Files:**
- Create: `R/bcat_plt_box.R`
- Create: `tests/testthat/test-plt-box.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-plt-box.R`:
```r
test_that("bcat_plt_box returns ggplot", {
  p <- bcat_plt_box(mtcars, x = factor(cyl), y = mpg)
  expect_true(inherits(p, "ggplot"))
})

test_that("bcat_plt_box works as violin plot", {
  p <- bcat_plt_box(mtcars, x = factor(cyl), y = mpg, violin = TRUE)
  expect_true(inherits(p, "ggplot"))
})

test_that("bcat_plt_box works with coord_flip", {
  p <- bcat_plt_box(mtcars, x = factor(cyl), y = mpg, coord_flip = TRUE)
  expect_true(inherits(p, "ggplot"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-box.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_plt_box**

Create `R/bcat_plt_box.R`:
```r
#' Box plot / violin plot utility
#'
#' Create a box plot or violin plot with UC styling. Includes optional
#' jittered point overlay and outlier highlighting.
#'
#' @param df The data to be displayed.
#' @param x Categorical variable for the x-axis.
#' @param y Numeric variable for the y-axis.
#' @param fill Variable to map to fill aesthetic. If NULL, uses x for coloring.
#' @param facet Facetting variable(s). Wrap in \code{vars()}.
#' @param violin Logical. Use violin plot instead of box plot? Default is FALSE.
#' @param jitter Logical. Overlay jittered points? Default is TRUE.
#' @param jitter_width Jitter width. Default is 0.2.
#' @param notch Logical. Add notches to box plot? Default is FALSE.
#' @param order Logical. Reorder x by median of y? Default is FALSE.
#' @param coord_flip Logical. Flip coordinates? Default is FALSE.
#' @param alpha Point transparency. Default is 0.3.
#' @param x_lab Label for x-axis.
#' @param y_lab Label for y-axis.
#' @param title Plot title.
#' @param subtitle Plot subtitle.
#' @param caption Plot caption.
#' @param legend_lab Legend title.
#' @param legend_position Legend position.
#' @param legend_hide Logical. Hide legend?
#' @param x_scale \code{scale_x_} function.
#' @param y_scale \code{scale_y_} function.
#' @param fill_scale \code{scale_fill_} function.
#' @param facet_scale Facet scales.
#' @param nrow Number of facet rows.
#' @param ncol Number of facet columns.
#' @param x_refline Vertical reference lines.
#' @param y_refline Horizontal reference lines.
#' @return A ggplot object.
#' @author Saannidhya Rawat
#' @family plots
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Basic box plot
#' bcat_plt_box(mtcars, x = factor(cyl), y = mpg)
#'
#' # Violin plot with jittered points
#' bcat_plt_box(mtcars, x = factor(cyl), y = mpg, violin = TRUE)
#'
#' # Ordered and flipped
#' bcat_plt_box(mtcars, x = factor(cyl), y = mpg, order = TRUE, coord_flip = TRUE)
bcat_plt_box <- function(df,
                         x,
                         y,
                         fill = NULL,
                         facet = NULL,
                         violin = FALSE,
                         jitter = TRUE,
                         jitter_width = 0.2,
                         notch = FALSE,
                         order = FALSE,
                         coord_flip = FALSE,
                         alpha = 0.3,
                         x_lab = ggplot2::waiver(),
                         y_lab = ggplot2::waiver(),
                         title = ggplot2::waiver(),
                         subtitle = ggplot2::waiver(),
                         caption = ggplot2::waiver(),
                         legend_lab = ggplot2::waiver(),
                         legend_position = "bottom",
                         legend_hide = FALSE,
                         x_scale = NULL,
                         y_scale = NULL,
                         fill_scale = scale_fill_OkabeIto(),
                         facet_scale = c("fixed", "free_y", "free_x", "free"),
                         nrow = NULL,
                         ncol = NULL,
                         x_refline = NULL,
                         y_refline = NULL) {

  facet_scale <- match.arg(facet_scale)

  # Build x aesthetic with optional reordering
  if (order) {
    if (coord_flip) {
      x_mapping <- ggplot2::aes(x = forcats::fct_reorder({{ x }}, {{ y }},
                                                          stats::median))
    } else {
      x_mapping <- ggplot2::aes(x = forcats::fct_reorder({{ x }}, {{ y }},
                                                          function(v) -stats::median(v)))
    }
  } else {
    x_mapping <- ggplot2::aes(x = {{ x }})
  }

  # Base plot
  p <- ggplot2::ggplot(data = df,
                       mapping = ggplot2::aes(y = {{ y }},
                                              fill = {{ fill }})) +
    x_mapping

  # Use fill = x if no fill provided
  fill_quo <- rlang::enquo(fill)
  if (rlang::quo_is_null(fill_quo)) {
    p <- ggplot2::ggplot(data = df,
                         mapping = ggplot2::aes(y = {{ y }},
                                                fill = {{ x }}))
    if (order) {
      if (coord_flip) {
        p <- p + ggplot2::aes(x = forcats::fct_reorder({{ x }}, {{ y }},
                                                        stats::median))
      } else {
        p <- p + ggplot2::aes(x = forcats::fct_reorder({{ x }}, {{ y }},
                                                        function(v) -stats::median(v)))
      }
    } else {
      p <- p + ggplot2::aes(x = {{ x }})
    }
  }

  # Box or violin layer
  if (violin) {
    p <- p + ggplot2::geom_violin(alpha = 0.7, color = "gray40")
  } else {
    p <- p + ggplot2::geom_boxplot(notch = notch, alpha = 0.7,
                                   outlier.shape = 21,
                                   outlier.fill = palette_UC[["Vivid red"]],
                                   outlier.color = palette_UC[["Vivid red"]])
  }

  # Jittered points
  if (jitter) {
    p <- p + ggplot2::geom_jitter(width = jitter_width, alpha = alpha,
                                  size = 1, color = "gray30")
  }

  # Scales
  p <- p + x_scale + y_scale + fill_scale

  # Facets
  if (!is.null(facet)) {
    p <- p + ggplot2::facet_wrap(facets = facet, nrow = nrow, ncol = ncol,
                                 scales = facet_scale)
  }

  # Labels
  p <- p + ggplot2::labs(x = x_lab, y = y_lab, title = title,
                         subtitle = subtitle, caption = caption,
                         fill = legend_lab)

  # Reference lines
  if (!is.null(x_refline)) {
    p <- p + ggplot2::geom_vline(xintercept = x_refline)
  }
  if (!is.null(y_refline)) {
    p <- p + ggplot2::geom_hline(yintercept = y_refline)
  }

  # Theme and coord
  if (coord_flip) {
    p + theme_UC_vgrid(legend_position = legend_position,
                       legend_hide = legend_hide) +
      ggplot2::coord_flip()
  } else {
    p + theme_UC_hgrid(legend_position = legend_position,
                       legend_hide = legend_hide)
  }
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-box.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_plt_box.R tests/testthat/test-plt-box.R
git commit -m "feat: add bcat_plt_box for UC-themed box/violin plots"
```

### Task 3.3: bcat_plt_coef() — Coefficient Plot

**Files:**
- Create: `R/bcat_plt_coef.R`
- Create: `tests/testthat/test-plt-coef.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-plt-coef.R`:
```r
test_that("bcat_plt_coef works with single model", {
  m <- lm(mpg ~ wt + hp + cyl, data = mtcars)
  p <- bcat_plt_coef(m)
  expect_true(inherits(p, "ggplot"))
})

test_that("bcat_plt_coef works with multiple models", {
  m1 <- lm(mpg ~ wt + hp, data = mtcars)
  m2 <- lm(mpg ~ wt + hp + cyl, data = mtcars)
  p <- bcat_plt_coef(list("Base" = m1, "Extended" = m2))
  expect_true(inherits(p, "ggplot"))
})

test_that("bcat_plt_coef respects intercept = TRUE", {
  m <- lm(mpg ~ wt, data = mtcars)
  p <- bcat_plt_coef(m, intercept = TRUE)
  expect_true(inherits(p, "ggplot"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-coef.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_plt_coef**

Create `R/bcat_plt_coef.R`:
```r
#' Coefficient plot (forest plot)
#'
#' Visualize regression coefficients and confidence intervals for one or more
#' models. Uses \code{broom::tidy()} to extract estimates.
#'
#' @param models A model object or a named list of model objects.
#' @param conf_level Numeric. Confidence level for intervals. Default is 0.95.
#' @param intercept Logical. Include intercept? Default is FALSE.
#' @param coef_rename Named character vector to rename coefficients.
#'   If NULL (default), auto-cleans names from snake_case to Title Case.
#' @param highlight Character vector of term names to highlight in UC Vivid Red.
#' @param dodge_width Numeric. Dodge width for multi-model comparison. Default is 0.4.
#' @param x_lab Label for x-axis (coefficient values).
#' @param y_lab Label for y-axis (term names).
#' @param title Plot title.
#' @param subtitle Plot subtitle.
#' @param caption Plot caption.
#' @param legend_lab Legend title.
#' @param legend_position Legend position.
#' @param legend_hide Logical. Hide legend?
#' @param color_scale \code{scale_color_} function.
#' @return A ggplot object.
#' @author Saannidhya Rawat
#' @family plots
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Single model
#' m <- lm(mpg ~ wt + hp + cyl, data = mtcars)
#' bcat_plt_coef(m)
#'
#' # Compare models
#' m1 <- lm(mpg ~ wt + hp, data = mtcars)
#' m2 <- lm(mpg ~ wt + hp + cyl + disp, data = mtcars)
#' bcat_plt_coef(list("Base" = m1, "Full" = m2))
bcat_plt_coef <- function(models,
                          conf_level = 0.95,
                          intercept = FALSE,
                          coef_rename = NULL,
                          highlight = NULL,
                          dodge_width = 0.4,
                          x_lab = "Estimate",
                          y_lab = ggplot2::waiver(),
                          title = ggplot2::waiver(),
                          subtitle = ggplot2::waiver(),
                          caption = ggplot2::waiver(),
                          legend_lab = "Model",
                          legend_position = "bottom",
                          legend_hide = FALSE,
                          color_scale = scale_colour_OkabeIto()) {

  # Wrap single model in named list
  if (!is.list(models) || inherits(models, "lm") || inherits(models, "glm")) {
    models <- list("Model" = models)
    if (length(models) == 1L) legend_hide <- TRUE
  }
  if (is.null(names(models))) {
    names(models) <- paste("Model", seq_along(models))
  }

  # Tidy all models
  tidy_list <- lapply(names(models), function(nm) {
    td <- broom::tidy(models[[nm]], conf.int = TRUE, conf.level = conf_level)
    td$model <- nm
    td
  })
  tidy_df <- do.call(rbind, tidy_list)

  # Filter intercept

  if (!intercept) {
    tidy_df <- tidy_df[tidy_df$term != "(Intercept)", ]
  }

  # Rename coefficients
  if (is.null(coef_rename)) {
    tidy_df$term <- gsub("[_.]", " ", tidy_df$term)
    tidy_df$term <- tools::toTitleCase(tidy_df$term)
  } else {
    idx <- match(tidy_df$term, names(coef_rename))
    matched <- !is.na(idx)
    tidy_df$term[matched] <- coef_rename[idx[matched]]
  }

  # Build plot
  multi_model <- length(unique(tidy_df$model)) > 1L
  pos <- if (multi_model) {
    ggplot2::position_dodge(width = dodge_width)
  } else {
    ggplot2::position_identity()
  }

  p <- ggplot2::ggplot(tidy_df,
                       ggplot2::aes(x = estimate,
                                    y = stats::reorder(term, estimate),
                                    xmin = conf.low,
                                    xmax = conf.high,
                                    color = if (multi_model) model else NULL))

  p <- p +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed",
                        color = palette_UC[["dark gray"]], linewidth = 0.5) +
    ggplot2::geom_pointrange(position = pos, linewidth = 0.6, size = 0.4) +
    color_scale

  # Highlight specific terms
  if (!is.null(highlight)) {
    hl_df <- tidy_df[tidy_df$term %in% highlight, ]
    if (nrow(hl_df) > 0L) {
      p <- p + ggplot2::geom_pointrange(
        data = hl_df,
        ggplot2::aes(x = estimate, y = stats::reorder(term, estimate),
                     xmin = conf.low, xmax = conf.high),
        color = palette_UC[["Vivid red"]],
        position = pos, linewidth = 0.8, size = 0.5,
        inherit.aes = FALSE
      )
    }
  }

  # Labels
  p <- p + ggplot2::labs(x = x_lab, y = y_lab, title = title,
                         subtitle = subtitle, caption = caption,
                         color = legend_lab)

  # Theme
  p + theme_UC_vgrid(legend_position = legend_position,
                     legend_hide = legend_hide)
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-coef.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_plt_coef.R tests/testthat/test-plt-coef.R
git commit -m "feat: add bcat_plt_coef for UC-themed coefficient/forest plots"
```

---

## Chunk 4: Diagnostic Dashboard and Time Series Plot

### Task 4.1: bcat_plt_diag() — Regression Diagnostic Dashboard

**Files:**
- Create: `R/bcat_plt_diag.R`
- Create: `tests/testthat/test-plt-diag.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-plt-diag.R`:
```r
test_that("bcat_plt_diag returns patchwork object", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  p <- bcat_plt_diag(m)
  expect_true(inherits(p, "patchwork"))
})

test_that("bcat_plt_diag works with which parameter", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  p <- bcat_plt_diag(m, which = c(1, 2))
  expect_true(inherits(p, "patchwork") || inherits(p, "ggplot"))
})

test_that("bcat_plt_diag works with glm", {
  m <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  p <- bcat_plt_diag(m)
  expect_true(inherits(p, "patchwork"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-diag.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_plt_diag**

Create `R/bcat_plt_diag.R`:
```r
#' Regression diagnostic dashboard
#'
#' Produce a multi-panel diagnostic plot for a fitted model with UC styling.
#' Optionally prints assumption test results (Breusch-Pagan, Shapiro-Wilk,
#' Durbin-Watson) to the console.
#'
#' @param model A fitted model object (e.g., \code{lm}, \code{glm}).
#' @param which Integer vector specifying which panels to include:
#'   1 = Residuals vs Fitted, 2 = Q-Q Plot, 3 = Scale-Location,
#'   4 = Residuals vs Leverage. Default: \code{c(1, 2, 3, 4)}.
#' @param labels Logical. Label influential observations? Default is TRUE.
#' @param n_labels Integer. Number of extreme observations to label. Default is 3.
#' @param tests Logical. Print assumption test results to console? Default is TRUE.
#' @param nrow Number of panel rows. Default is 2.
#' @param ncol Number of panel columns. Default is 2.
#' @return A patchwork object combining the diagnostic panels.
#' @author Saannidhya Rawat
#' @family plots
#' @export
#'
#' @examples
#' m <- lm(mpg ~ wt + hp + cyl, data = mtcars)
#' bcat_plt_diag(m)
#'
#' # Only residuals vs fitted and Q-Q plot
#' bcat_plt_diag(m, which = c(1, 2))
bcat_plt_diag <- function(model,
                          which = c(1, 2, 3, 4),
                          labels = TRUE,
                          n_labels = 3,
                          tests = TRUE,
                          nrow = NULL,
                          ncol = NULL) {

  # Extract diagnostic data
  diag_df <- data.frame(
    fitted = stats::fitted(model),
    resid = stats::residuals(model),
    std_resid = stats::rstandard(model),
    sqrt_std_resid = sqrt(abs(stats::rstandard(model))),
    leverage = stats::hatvalues(model),
    cooks = stats::cooks.distance(model),
    obs = seq_len(length(stats::residuals(model)))
  )

  # Label extreme observations
  if (labels) {
    top_idx <- order(abs(diag_df$std_resid), decreasing = TRUE)[seq_len(min(n_labels, nrow(diag_df)))]
    diag_df$label <- ""
    diag_df$label[top_idx] <- as.character(diag_df$obs[top_idx])
  }

  panels <- list()

  # Panel 1: Residuals vs Fitted
  if (1 %in% which) {
    p1 <- ggplot2::ggplot(diag_df, ggplot2::aes(x = fitted, y = resid)) +
      ggplot2::geom_point(alpha = 0.6, color = palette_OkabeIto[["sky blue"]]) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                          color = palette_UC[["dark gray"]]) +
      ggplot2::geom_smooth(method = "loess", se = FALSE,
                           color = palette_UC[["Vivid red"]], linewidth = 0.7,
                           formula = y ~ x) +
      ggplot2::labs(x = "Fitted Values", y = "Residuals",
                    title = "Residuals vs Fitted") +
      theme_UC_nogrid()
    if (labels) {
      p1 <- p1 + ggplot2::geom_text(ggplot2::aes(label = label),
                                     hjust = -0.2, size = 3, color = "gray30")
    }
    panels <- c(panels, list(p1))
  }

  # Panel 2: Q-Q Plot
  if (2 %in% which) {
    p2 <- ggplot2::ggplot(diag_df, ggplot2::aes(sample = std_resid)) +
      ggplot2::stat_qq(alpha = 0.6, color = palette_OkabeIto[["sky blue"]]) +
      ggplot2::stat_qq_line(color = palette_UC[["Vivid red"]], linewidth = 0.7) +
      ggplot2::labs(x = "Theoretical Quantiles", y = "Std. Residuals",
                    title = "Normal Q-Q") +
      theme_UC_nogrid()
    panels <- c(panels, list(p2))
  }

  # Panel 3: Scale-Location
  if (3 %in% which) {
    p3 <- ggplot2::ggplot(diag_df, ggplot2::aes(x = fitted, y = sqrt_std_resid)) +
      ggplot2::geom_point(alpha = 0.6, color = palette_OkabeIto[["sky blue"]]) +
      ggplot2::geom_smooth(method = "loess", se = FALSE,
                           color = palette_UC[["Vivid red"]], linewidth = 0.7,
                           formula = y ~ x) +
      ggplot2::labs(x = "Fitted Values", y = expression(sqrt("|Std. Residuals|")),
                    title = "Scale-Location") +
      theme_UC_nogrid()
    panels <- c(panels, list(p3))
  }

  # Panel 4: Residuals vs Leverage
  if (4 %in% which) {
    p4 <- ggplot2::ggplot(diag_df, ggplot2::aes(x = leverage, y = std_resid)) +
      ggplot2::geom_point(alpha = 0.6, color = palette_OkabeIto[["sky blue"]]) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                          color = palette_UC[["dark gray"]]) +
      ggplot2::geom_smooth(method = "loess", se = FALSE,
                           color = palette_UC[["Vivid red"]], linewidth = 0.7,
                           formula = y ~ x) +
      ggplot2::labs(x = "Leverage", y = "Std. Residuals",
                    title = "Residuals vs Leverage") +
      theme_UC_nogrid()
    if (labels) {
      p4 <- p4 + ggplot2::geom_text(ggplot2::aes(label = label),
                                     hjust = -0.2, size = 3, color = "gray30")
    }
    panels <- c(panels, list(p4))
  }

  # Combine panels
  combined <- patchwork::wrap_plots(panels, nrow = nrow, ncol = ncol)

  # Print diagnostic tests
  if (tests) {
    .print_diag_tests(model)
  }

  combined
}

#' Print diagnostic test results to console
#' @noRd
.print_diag_tests <- function(model) {
  cat("\n--- Diagnostic Tests ---\n\n")

  # Breusch-Pagan (heteroskedasticity)
  tryCatch({
    bp <- lmtest::bptest(model)
    pass <- bp$p.value > 0.05
    cat(sprintf("Breusch-Pagan (heteroskedasticity): stat=%.3f, p=%.4f  [%s]\n",
                bp$statistic, bp$p.value,
                if (pass) "PASS - no evidence of heteroskedasticity"
                else "WARN - possible heteroskedasticity"))
  }, error = function(e) cat("Breusch-Pagan: not applicable\n"))

  # Shapiro-Wilk (normality of residuals)
  resid <- stats::residuals(model)
  n <- length(resid)
  if (n >= 3L && n <= 5000L) {
    sw <- stats::shapiro.test(resid)
    pass <- sw$p.value > 0.05
    cat(sprintf("Shapiro-Wilk (normality):           stat=%.3f, p=%.4f  [%s]\n",
                sw$statistic, sw$p.value,
                if (pass) "PASS - residuals appear normal"
                else "WARN - residuals may not be normal"))
  }

  # Durbin-Watson (autocorrelation)
  tryCatch({
    dw <- lmtest::dwtest(model)
    pass <- dw$p.value > 0.05
    cat(sprintf("Durbin-Watson (autocorrelation):     stat=%.3f, p=%.4f  [%s]\n",
                dw$statistic, dw$p.value,
                if (pass) "PASS - no evidence of autocorrelation"
                else "WARN - possible autocorrelation"))
  }, error = function(e) cat("Durbin-Watson: not applicable\n"))

  cat("\n")
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-diag.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_plt_diag.R tests/testthat/test-plt-diag.R
git commit -m "feat: add bcat_plt_diag for UC-themed regression diagnostic dashboard"
```

### Task 4.2: bcat_plt_ts() — Time Series Visualization

**Files:**
- Create: `R/bcat_plt_ts.R`
- Create: `tests/testthat/test-plt-ts.R`

- [ ] **Step 1: Write failing tests**

Create `tests/testthat/test-plt-ts.R`:
```r
test_that("bcat_plt_ts returns ggplot with data frame input", {
  p <- bcat_plt_ts(ggplot2::economics, x = date, y = unemploy)
  expect_true(inherits(p, "ggplot"))
})

test_that("bcat_plt_ts works with decompose", {
  p <- bcat_plt_ts(ggplot2::economics, x = date, y = unemploy, decompose = TRUE)
  expect_true(inherits(p, "patchwork") || inherits(p, "ggplot"))
})

test_that("bcat_plt_ts works with recession_bars", {
  rec <- data.frame(
    start = as.Date(c("2001-03-01", "2007-12-01")),
    end = as.Date(c("2001-11-01", "2009-06-01"))
  )
  p <- bcat_plt_ts(ggplot2::economics, x = date, y = unemploy, recession_bars = rec)
  expect_true(inherits(p, "ggplot"))
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-ts.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_plt_ts**

Create `R/bcat_plt_ts.R`:
```r
#' Time series plot utility
#'
#' Create a time series visualization with UC styling. Supports decomposition
#' into trend/seasonal/remainder, recession shading, and highlight periods.
#'
#' @param df A data frame with date and value columns, or a \code{ts}/\code{xts}/\code{zoo} object.
#' @param x Date column (for data frame input).
#' @param y Value column (for data frame input).
#' @param color Variable for color aesthetic.
#' @param decompose Logical. Show 4-panel decomposition? Default is FALSE.
#'   Requires regularly-spaced time series data.
#' @param acf Logical. Show ACF/PACF side-by-side? Default is FALSE.
#' @param recession_bars Data frame with \code{start} and \code{end} date columns
#'   for shaded recession periods. Default is NULL.
#' @param x_lab Label for x-axis.
#' @param y_lab Label for y-axis.
#' @param title Plot title.
#' @param subtitle Plot subtitle.
#' @param caption Plot caption.
#' @param legend_lab Legend title.
#' @param legend_position Legend position.
#' @param legend_hide Logical. Hide legend?
#' @param x_scale \code{scale_x_} function.
#' @param y_scale \code{scale_y_} function.
#' @param color_scale \code{scale_color_} function.
#' @param layer_points Logical. Show points on line? Default is FALSE.
#' @param x_highlight_min Date(s) at which to start highlight region(s).
#' @param x_highlight_max Date(s) at which to end highlight region(s).
#' @param y_refline Horizontal reference line(s).
#' @return A ggplot or patchwork object.
#' @author Saannidhya Rawat
#' @family plots
#' @export
#'
#' @examples
#' library(ggplot2)
#' library(scales)
#'
#' # Basic time series
#' bcat_plt_ts(economics, x = date, y = unemploy,
#'             y_scale = scale_y_continuous(labels = comma_format()))
#'
#' # With recession bars
#' rec <- data.frame(start = as.Date(c("2001-03-01", "2007-12-01")),
#'                   end = as.Date(c("2001-11-01", "2009-06-01")))
#' bcat_plt_ts(economics, x = date, y = unemploy, recession_bars = rec)
bcat_plt_ts <- function(df,
                        x = NULL,
                        y = NULL,
                        color = NULL,
                        decompose = FALSE,
                        acf = FALSE,
                        recession_bars = NULL,
                        x_lab = ggplot2::waiver(),
                        y_lab = ggplot2::waiver(),
                        title = ggplot2::waiver(),
                        subtitle = ggplot2::waiver(),
                        caption = ggplot2::waiver(),
                        legend_lab = ggplot2::waiver(),
                        legend_position = "bottom",
                        legend_hide = FALSE,
                        x_scale = NULL,
                        y_scale = NULL,
                        color_scale = scale_colour_OkabeIto(),
                        layer_points = FALSE,
                        x_highlight_min = NULL,
                        x_highlight_max = NULL,
                        y_refline = NULL) {

  # Handle decomposition
  if (decompose) {
    return(.plt_ts_decompose(df, x = {{ x }}, y = {{ y }}))
  }

  # Handle ACF/PACF
  if (acf) {
    return(.plt_ts_acf(df, x = {{ x }}, y = {{ y }}))
  }

  # Base time series line plot
  p <- ggplot2::ggplot(data = df,
                       mapping = ggplot2::aes(x = {{ x }},
                                              y = {{ y }},
                                              color = {{ color }}))

  # Recession bars (draw before line so line appears on top)
  if (!is.null(recession_bars)) {
    p <- p + ggplot2::geom_rect(
      data = recession_bars,
      ggplot2::aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
      fill = palette_OkabeIto_light[["dark gray"]],
      alpha = 0.4, inherit.aes = FALSE
    )
  }

  # Highlight regions
  if (!is.null(x_highlight_min) && !is.null(x_highlight_max)) {
    p <- p + ggplot2::annotate("rect",
                               xmin = x_highlight_min,
                               xmax = x_highlight_max,
                               ymin = -Inf, ymax = Inf,
                               alpha = 0.40,
                               fill = palette_OkabeIto_light[8])
  }

  # Line layer
  p <- p + ggplot2::geom_line()

  # Points
  if (layer_points) {
    p <- p + ggplot2::geom_point(size = 1.5, alpha = 0.7)
  }

  # Scales
  p <- p + x_scale + y_scale + color_scale

  # Reference lines
  if (!is.null(y_refline)) {
    p <- p + ggplot2::geom_hline(yintercept = y_refline)
  }

  # Labels
  p <- p + ggplot2::labs(x = x_lab, y = y_lab, title = title,
                         subtitle = subtitle, caption = caption,
                         color = legend_lab)

  # Theme
  p + theme_UC(legend_position = legend_position,
               legend_hide = legend_hide)
}

#' Decomposition panel for time series
#' @noRd
.plt_ts_decompose <- function(df, x, y) {
  # Extract values and create ts object
  y_vals <- dplyr::pull(df, {{ y }})
  x_vals <- dplyr::pull(df, {{ x }})

  # Estimate frequency from dates
  n <- length(x_vals)
  date_range <- as.numeric(difftime(max(x_vals), min(x_vals), units = "days"))
  freq <- round(n / (date_range / 365.25))
  if (freq < 2) freq <- 12  # fallback to monthly

  ts_obj <- stats::ts(y_vals, frequency = freq)
  decomp <- stats::stl(ts_obj, s.window = "periodic")

  # Build data frame
  decomp_df <- data.frame(
    date = x_vals,
    observed = y_vals,
    trend = as.numeric(decomp$time.series[, "trend"]),
    seasonal = as.numeric(decomp$time.series[, "seasonal"]),
    remainder = as.numeric(decomp$time.series[, "remainder"])
  )

  .make_decomp_panel <- function(data, date_col, val_col, panel_title) {
    ggplot2::ggplot(data, ggplot2::aes(x = .data[[date_col]], y = .data[[val_col]])) +
      ggplot2::geom_line(color = palette_OkabeIto[["orange"]]) +
      ggplot2::labs(x = NULL, y = panel_title) +
      theme_UC_hgrid()
  }

  p1 <- .make_decomp_panel(decomp_df, "date", "observed", "Observed")
  p2 <- .make_decomp_panel(decomp_df, "date", "trend", "Trend")
  p3 <- .make_decomp_panel(decomp_df, "date", "seasonal", "Seasonal")
  p4 <- .make_decomp_panel(decomp_df, "date", "remainder", "Remainder")

  patchwork::wrap_plots(p1, p2, p3, p4, ncol = 1)
}

#' ACF/PACF panel for time series
#' @noRd
.plt_ts_acf <- function(df, x, y) {
  y_vals <- dplyr::pull(df, {{ y }})

  acf_data <- stats::acf(y_vals, plot = FALSE)
  pacf_data <- stats::pacf(y_vals, plot = FALSE)

  acf_df <- data.frame(lag = as.numeric(acf_data$lag[-1]),
                        acf = as.numeric(acf_data$acf[-1]))
  pacf_df <- data.frame(lag = as.numeric(pacf_data$lag),
                         pacf = as.numeric(pacf_data$acf))

  ci <- stats::qnorm(0.975) / sqrt(length(y_vals))

  p_acf <- ggplot2::ggplot(acf_df, ggplot2::aes(x = lag, y = acf)) +
    ggplot2::geom_hline(yintercept = 0, color = "gray40") +
    ggplot2::geom_hline(yintercept = c(-ci, ci), linetype = "dashed",
                        color = palette_UC[["Vivid red"]]) +
    ggplot2::geom_segment(ggplot2::aes(xend = lag, yend = 0),
                          color = palette_OkabeIto[["sky blue"]], linewidth = 0.8) +
    ggplot2::labs(x = "Lag", y = "ACF", title = "Autocorrelation") +
    theme_UC_hgrid()

  p_pacf <- ggplot2::ggplot(pacf_df, ggplot2::aes(x = lag, y = pacf)) +
    ggplot2::geom_hline(yintercept = 0, color = "gray40") +
    ggplot2::geom_hline(yintercept = c(-ci, ci), linetype = "dashed",
                        color = palette_UC[["Vivid red"]]) +
    ggplot2::geom_segment(ggplot2::aes(xend = lag, yend = 0),
                          color = palette_OkabeIto[["sky blue"]], linewidth = 0.8) +
    ggplot2::labs(x = "Lag", y = "PACF", title = "Partial Autocorrelation") +
    theme_UC_hgrid()

  patchwork::wrap_plots(p_acf, p_pacf, ncol = 2)
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-plt-ts.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_plt_ts.R tests/testthat/test-plt-ts.R
git commit -m "feat: add bcat_plt_ts for UC-themed time series visualization"
```

---

## Chunk 5: Existing Code Improvements

### Task 5.1: Add Input Validation to Existing Plot Functions

**Files:**
- Modify: `R/bcat_plt_bar.R`
- Modify: `R/bcat_plt_line.R`
- Modify: `R/bcat_plt_point.R`
- Modify: `R/bcat_plt_area.R`

- [ ] **Step 1: Add `.validate_df(df)` as first line in each function**

For each of the four files, add this as the first line inside the function body (before the `# prelims` comment):

```r
  .validate_df(df)
```

This catches non-data-frame inputs and empty data frames with clear error messages.

- [ ] **Step 2: Verify package loads without errors**

Run: `Rscript -e "devtools::load_all(); cat('OK\n')"`
Expected: OK

- [ ] **Step 3: Commit**

```bash
git add R/bcat_plt_bar.R R/bcat_plt_line.R R/bcat_plt_point.R R/bcat_plt_area.R
git commit -m "feat: add input validation to all existing plot functions"
```

### Task 5.2: Add @family Tags and Improve Documentation

**Files:**
- Modify: `R/bcat_plt_bar.R` (add `@family plots`)
- Modify: `R/bcat_plt_line.R` (add `@family plots`)
- Modify: `R/bcat_plt_point.R` (add `@family plots`)
- Modify: `R/bcat_plt_area.R` (add `@family plots`)
- Modify: `R/bcat_fmts.R` (add `@family formatting`)
- Modify: `R/bcat_fmt_style_table.R` (already has `@family tables` from refactor)
- Modify: `R/bcat_setup_rmd.R` (add `@family utilities`, add `@examples`)
- Modify: `R/bcat_source_rmd.R` (add `@family utilities`)
- Modify: `R/bcat_extract_metadata.R` (add `@family utilities`, fix `@examples` referencing `Rctmd`)
- Modify: `R/bcat_import_data.R` (already has `@family utilities` from refactor)
- Modify: `R/themes.R` (add `@family themes`)
- Modify: `R/color_palettes.R` (add `@family palettes`)
- Modify: `R/color_scales.R` (add `@family palettes`)
- Modify: `R/axis_scales.R` (add `@family utilities`)

- [ ] **Step 1: Add `@family` tags to each file**

For each file, add the `@family` tag in the roxygen block just before `@export`:
- All `bcat_plt_*` files: `#' @family plots`
- All `bcat_fmt_*` files: `#' @family formatting`
- `themes.R`: `#' @family themes`
- Color files: `#' @family palettes`
- Utility files: `#' @family utilities`

- [ ] **Step 2: Fix bcat_extract_metadata examples**

In `R/bcat_extract_metadata.R`, change:
- `library(Rctmd)` → `library(Rbearcat)`
- `util_fmt_dollar` → `bcat_fmt_dollar`

- [ ] **Step 3: Add @examples to bcat_setup_rmd**

Add to `R/bcat_setup_rmd.R` roxygen:
```r
#' @examples
#' \dontrun{
#' # Call in your Rmd setup chunk:
#' bcat_setup_rmd()
#' }
```

- [ ] **Step 4: Regenerate documentation**

Run: `Rscript -e "devtools::document()"`
Expected: Generates updated .Rd files in `man/`

- [ ] **Step 5: Commit**

```bash
git add R/ man/
git commit -m "docs: add @family tags, fix examples, improve roxygen across all functions"
```

### Task 5.3: Update NAMESPACE with New Exports

**Files:**
- Modify: `NAMESPACE` (via roxygen2)

- [ ] **Step 1: Run devtools::document() to regenerate NAMESPACE**

Run: `Rscript -e "devtools::document()"`

This will add exports for all new functions:
- `bcat_reg_table`, `bcat_sum_table`, `bcat_cor_table`
- `bcat_plt_hist`, `bcat_plt_box`, `bcat_plt_coef`, `bcat_plt_diag`, `bcat_plt_ts`

- [ ] **Step 2: Verify NAMESPACE has new exports**

Run: `grep "bcat_reg_table\|bcat_sum_table\|bcat_cor_table\|bcat_plt_hist\|bcat_plt_box\|bcat_plt_coef\|bcat_plt_diag\|bcat_plt_ts" NAMESPACE`
Expected: 8 export lines

- [ ] **Step 3: Commit**

```bash
git add NAMESPACE man/
git commit -m "chore: regenerate NAMESPACE and man pages for new exports"
```

---

## Chunk 6: Quarto Templates

### Task 6.1: Create Quarto Template Files

**Files:**
- Create: `inst/quarto/templates/bcat_html/template.qmd`
- Create: `inst/quarto/templates/bcat_html/_extensions/bcat/style.css`
- Create: `inst/quarto/templates/bcat_pdf/template.qmd`
- Create: `inst/quarto/templates/bcat_pdf/_extensions/bcat/preamble.tex`
- Create: `inst/quarto/templates/bcat_revealjs/template.qmd`
- Create: `inst/quarto/templates/bcat_revealjs/_extensions/bcat/theme.scss`

- [ ] **Step 1: Create directory structure**

```bash
mkdir -p inst/quarto/templates/bcat_html/_extensions/bcat
mkdir -p inst/quarto/templates/bcat_pdf/_extensions/bcat
mkdir -p inst/quarto/templates/bcat_revealjs/_extensions/bcat
```

- [ ] **Step 2: Create HTML Quarto template**

Create `inst/quarto/templates/bcat_html/template.qmd`:
```yaml
---
title: "Title"
author: "Author"
date: today
format:
  html:
    theme: lumen
    css: _extensions/bcat/style.css
    toc: true
    toc-depth: 2
    number-sections: false
    highlight-style: tango
    smooth-scroll: true
---

```{r}
#| label: setup
#| include: false
library(Rbearcat)
bcat_setup_rmd()
set_UC_geoms()
```

## Section 1

Your content here.
```

Create `inst/quarto/templates/bcat_html/_extensions/bcat/style.css` — copy from existing `inst/rmarkdown/templates/bcat_rmd/assets/css/style.css` (reuse existing UC CSS).

- [ ] **Step 3: Create PDF Quarto template**

Create `inst/quarto/templates/bcat_pdf/template.qmd`:
```yaml
---
title: "Title"
author: "Author"
date: today
format:
  pdf:
    include-in-header: _extensions/bcat/preamble.tex
    latex-engine: xelatex
    highlight-style: tango
    number-sections: false
---

```{r}
#| label: setup
#| include: false
library(Rbearcat)
bcat_setup_rmd()
set_UC_geoms()
```

## Section 1

Your content here.
```

Create `inst/quarto/templates/bcat_pdf/_extensions/bcat/preamble.tex` — copy from existing `inst/rmarkdown/templates/bcat_rmd/assets/latex/preamble.tex`.

- [ ] **Step 4: Create reveal.js Quarto template**

Create `inst/quarto/templates/bcat_revealjs/template.qmd`:
```yaml
---
title: "Presentation Title"
author: "Author"
date: today
format:
  revealjs:
    theme: [default, _extensions/bcat/theme.scss]
    slide-number: true
    transition: fade
    highlight-style: tango
---

```{r}
#| label: setup
#| include: false
library(Rbearcat)
bcat_setup_rmd()
set_UC_geoms()
```

## Slide 1

Your content here.
```

Create `inst/quarto/templates/bcat_revealjs/_extensions/bcat/theme.scss`:
```scss
/*-- scss:defaults --*/
$body-bg: #ffffff;
$body-color: #222222;
$link-color: #E00122;
$presentation-heading-color: #E00122;
$presentation-heading-font: 'Helvetica Neue', Helvetica, Arial, sans-serif;
$code-block-bg: #f5f5f5;

/*-- scss:rules --*/
.reveal .slide-number {
  color: #E00122;
}
.reveal .progress span {
  background: #E00122;
}
```

- [ ] **Step 5: Commit**

```bash
git add inst/quarto/
git commit -m "feat: add UC-branded Quarto templates (HTML, PDF, reveal.js)"
```

### Task 6.2: Create bcat_new_quarto() Helper Function

**Files:**
- Create: `R/bcat_new_quarto.R`
- Create: `tests/testthat/test-new-quarto.R`

- [ ] **Step 1: Write failing test**

Create `tests/testthat/test-new-quarto.R`:
```r
test_that("bcat_new_quarto copies html template", {
  tmp <- tempdir()
  target <- file.path(tmp, "test_quarto_html")
  dir.create(target, showWarnings = FALSE)
  bcat_new_quarto("html", path = target)
  expect_true(file.exists(file.path(target, "template.qmd")))
  unlink(target, recursive = TRUE)
})

test_that("bcat_new_quarto rejects invalid type", {
  expect_error(bcat_new_quarto("invalid_type"), "should be one of")
})
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-new-quarto.R')"`
Expected: FAIL

- [ ] **Step 3: Implement bcat_new_quarto**

Create `R/bcat_new_quarto.R`:
```r
#' Create a UC-branded Quarto document
#'
#' Copies a UC Quarto template into the specified directory, ready to edit and render.
#'
#' @param type Character. Template type: \code{"html"}, \code{"pdf"}, or \code{"revealjs"}.
#' @param path Character. Directory to copy the template into. Default is current
#'   working directory.
#' @param overwrite Logical. Overwrite existing files? Default is FALSE.
#' @return Invisible path to the created template file.
#' @author Saannidhya Rawat
#' @family utilities
#' @export
#'
#' @examples
#' \dontrun{
#' # Create a UC HTML document in current directory
#' bcat_new_quarto("html")
#'
#' # Create a UC presentation
#' bcat_new_quarto("revealjs", path = "slides/")
#' }
bcat_new_quarto <- function(type = c("html", "pdf", "revealjs"),
                            path = getwd(),
                            overwrite = FALSE) {

  type <- match.arg(type)

  template_dir <- system.file("quarto", "templates",
                              paste0("bcat_", type),
                              package = "Rbearcat")

  if (!nzchar(template_dir)) {
    stop("Template '", type, "' not found in package.", call. = FALSE)
  }

  # Ensure target directory exists
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE)
  }

  # Copy all template files
  files <- list.files(template_dir, recursive = TRUE, all.files = TRUE)
  for (f in files) {
    src <- file.path(template_dir, f)
    dest <- file.path(path, f)
    dest_dir <- dirname(dest)
    if (!dir.exists(dest_dir)) dir.create(dest_dir, recursive = TRUE)

    if (file.exists(dest) && !overwrite) {
      message("Skipping existing file: ", f, " (use overwrite = TRUE to replace)")
      next
    }
    file.copy(src, dest, overwrite = overwrite)
  }

  message("UC Quarto template ('", type, "') created in: ", path)
  invisible(file.path(path, "template.qmd"))
}
```

- [ ] **Step 4: Run tests**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-new-quarto.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/bcat_new_quarto.R tests/testthat/test-new-quarto.R
git commit -m "feat: add bcat_new_quarto helper for Quarto template creation"
```

---

## Chunk 7: Final Integration and Verification

### Task 7.1: Run Full Test Suite

- [ ] **Step 1: Run all tests**

Run: `Rscript -e "devtools::test()"`
Expected: All tests PASS

- [ ] **Step 2: Fix any failures, re-run until all pass**

### Task 7.2: Run R CMD check

- [ ] **Step 1: Run package check**

Run: `Rscript -e "devtools::check()"`
Expected: 0 errors, 0 warnings (notes are acceptable)

- [ ] **Step 2: Fix any errors or warnings, re-run**

### Task 7.3: Regenerate Documentation

- [ ] **Step 1: Final document generation**

Run: `Rscript -e "devtools::document()"`

- [ ] **Step 2: Commit all generated files**

```bash
git add NAMESPACE man/ DESCRIPTION
git commit -m "chore: final NAMESPACE and documentation update for v0.2.0"
```

### Task 7.4: Bump Version

**Files:**
- Modify: `DESCRIPTION`

- [ ] **Step 1: Update version to 0.2.0**

In DESCRIPTION, change:
```
Version: 0.1.0
```
to:
```
Version: 0.2.0
```

- [ ] **Step 2: Commit**

```bash
git add DESCRIPTION
git commit -m "chore: bump version to 0.2.0"
```
