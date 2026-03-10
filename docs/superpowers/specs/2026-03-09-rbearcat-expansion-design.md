# Rbearcat Expansion Design — Results Presentation Layer

**Date:** 2026-03-09
**Package:** Rbearcat v0.1.0
**Author:** Saannidhya Rawat (rawatsa@mail.uc.edu)

## Context

Rbearcat is a UC-branded R package for econometrics and data science students. It currently provides UC-themed ggplot2 themes, color palettes, four plot wrappers (bar, line, point, area), formatting functions, table styling, and R Markdown / Bookdown / presentation templates.

The package targets economics/business students at all levels (intro through advanced grad) doing regression, time series, causal inference, and general data science work.

## Goal

Expand Rbearcat's "results presentation layer" — the gap between running a model and producing a UC-branded deliverable. Students should call one function and get clean, publication-ready output in the UC style.

## Design Principles

- **Accept anything, brand it UC.** All functions accept standard R objects: `data.frame`, `tibble`, `data.table`, and model objects from any package that follows R generics (`lm`, `glm`, `fixest`, `plm`, `ivreg`, etc.).
- **Opinionated defaults with escape hatches.** The default output is the "UC way." Power users can override colors, statistics, layout, etc.
- **Built on the ecosystem.** Wrap `modelsummary`, `ggplot2`, `broom`, `kableExtra`, `flextable` — don't reinvent them.
- **Fast and clean source code.** Use `data.table` for internal computation, `vapply` over `sapply`, vectorized operations, no unnecessary data copies, no deep nesting. Early-return input validation.
- **Compatible with tidyverse, data.table, and beyond.** Never force type conversions on the user.

## New Functions

### Tables (3)

#### `bcat_reg_table(models, ...)`
UC-branded regression tables. The flagship function.

- **Input:** One or more fitted model objects as a list. Works with anything `modelsummary` supports via `broom`.
- **Engine:** Wraps `modelsummary::modelsummary()`. Applies UC formatting on top.
- **Output:** `kableExtra` (HTML/PDF) or `flextable` (Word/PPTX), auto-detected from document type.
- **Defaults:**
  - Stars: `* p<0.1, ** p<0.05, *** p<0.01`
  - Standard errors in parentheses below coefficients
  - Goodness-of-fit: N, R-squared, Adjusted R-squared, F-stat
  - UC red header, white text, optional zebra striping
  - Snake_case coefficient names auto-converted to Title Case
- **Key parameters:** `se_type`, `stars`, `coef_rename`, `gof_map`, `caption`, `footer`, `font_size`.

#### `bcat_sum_table(df, ...)`
Descriptive statistics table.

- **Input:** Data frame / tibble / data.table. Optional `by` grouping variable.
- **Engine:** Wraps `modelsummary::datasummary()` or computes via `data.table`.
- **Defaults:** Mean, SD, Min, Median, Max, N, % Missing for numeric columns. Frequency counts for factors.
- **Key parameters:** `stats`, `by`, `digits`, same formatting options as `bcat_reg_table`.

#### `bcat_cor_table(df, ...)`
Correlation matrix, UC-styled.

- **Input:** Data frame of numeric columns.
- **Defaults:** Lower triangle only, significance stars, UC-themed coloring.
- **Key parameters:** `method` (pearson/spearman/kendall), `full_matrix`, `p_threshold`.

### Plots (5)

#### `bcat_plt_coef(models, ...)`
Coefficient / forest plot.

- **Input:** One or more fitted model objects. Extracts via `broom::tidy()`.
- **Defaults:** Horizontal dot-and-whisker, 95% CI, intercept excluded, UC palette, `theme_UC_hgrid`, zero reference line.
- **Key parameters:** `conf_level`, `intercept`, `coef_rename`, `highlight`, `dodge_width`.

#### `bcat_plt_diag(model, ...)`
Diagnostic dashboard — one call, four panels.

- **Input:** A single fitted model object.
- **Defaults:** 2x2 grid via `patchwork`: Residuals vs Fitted, Q-Q, Scale-Location, Residuals vs Leverage. All UC-themed. Problematic observations labeled.
- **Console side effect:** Prints Breusch-Pagan, Shapiro-Wilk, Durbin-Watson test results with plain-English pass/fail.
- **Key parameters:** `which` (select panels), `labels`, `nrow`/`ncol`.

#### `bcat_plt_ts(df, x, y, ...)`
Time series visualization.

- **Input:** Data frame with date + value columns, or `ts`/`xts`/`zoo` object.
- **Defaults:** Line plot with UC theme.
- **Key parameters:** `decompose` (4-panel decomposition), `acf` (ACF/PACF), `forecast` (overlay forecast object), `recession_bars`, `highlight_min`/`highlight_max`.

#### `bcat_plt_hist(df, x, ...)`
Histogram.

- **Input:** Data frame + column.
- **Defaults:** UC sky blue fill, auto bins, density curve in UC red, `theme_UC_hgrid`, mean dashed line.
- **Key parameters:** `bins`, `fill`, `by`, `density`, `mean_line`, `rug`.

#### `bcat_plt_box(df, x, y, ...)`
Box plot / violin plot.

- **Input:** Data frame, categorical x, numeric y.
- **Defaults:** UC palette fill, jittered points at low alpha, `theme_UC_hgrid`, outliers highlighted.
- **Key parameters:** `violin`, `jitter`, `notch`, `facet`, `coord_flip`.

### Quarto Templates (3 templates + 1 helper)

#### Templates
- `bcat_quarto_html` — HTML document with UC styling
- `bcat_quarto_pdf` — PDF with UC LaTeX preamble
- `bcat_quarto_revealjs` — reveal.js presentation with UC theme

Templates live in `inst/quarto/templates/` as `.qmd` skeletons + `_extensions/` with UC SCSS/CSS and LaTeX partials.

#### `bcat_new_quarto(type = c("html", "pdf", "revealjs"))`
Helper that copies the chosen template into the student's working directory.

## Existing Code Improvements

### Input Validation
- Shared `.validate_df(df, ...)` internal helper checking class, non-empty, column existence.
- Applied as first line in every `bcat_plt_*` and `bcat_fmt_*` function.
- Produces clear error messages: "Column 'gdp' not found in data frame. Available columns: year, country, pop"

### Refactor `bcat_fmt_style_table()`
- Extract format-specific logic into `.style_table_html()`, `.style_table_pdf()`, `.style_table_word()`, `.style_table_pptx()`.
- Main function becomes a thin dispatcher.

### Standardize Plot API
- Consistent parameter naming and order across all `bcat_plt_*` functions.
- Add `order` parameter where reordering makes sense (box, bar).

### Refactor `bcat_import_data()`
- Return a named list instead of using `assign()` side effects.
- Users can `list2env()` if they want the old behavior.

### Documentation
- `@examples` on every exported function.
- Descriptive `@param` text (not generic "x: input").
- `@family` tags to group related functions in help index.

### Cleanup
- Remove `hello.R`.

## New Dependencies

### Imports (add to DESCRIPTION)
- `modelsummary` — regression and summary tables
- `broom` — tidy model output
- `patchwork` — multi-panel plot composition
- `lmtest` — Breusch-Pagan, Durbin-Watson diagnostic tests
- `data.table` — fast internal computation

### Suggests (add to DESCRIPTION)
- `fixest`, `plm`, `ivreg` — model-specific support
- `forecast`, `xts`, `zoo` — time series extras
- `car` — additional diagnostic tests

## Output Format Compatibility

All table and plot functions work across:
- **PDF** — homework, thesis, journal papers
- **HTML** — dashboards, Quarto sites, portfolios
- **Word/PPTX** — class presentations, group projects
- **Beamer / reveal.js** — slide decks

Auto-detection via `knitr::is_html_output()` / `knitr::is_latex_output()` and the existing `doc_type` pattern in `bcat_fmt_style_table()`.
