
# 01-overview-tables ------------------------------------------------------

## @knitr mod-owners

Rctmd::util_fmt_style_table(tables$model_owners,
                            caption = "Model Owners") %>%
  kableExtra::column_spec(c(1,3), width = "8em") %>%
  kableExtra::column_spec(2, width = "12.5em")

## @knitr mod-devs

Rctmd::util_fmt_style_table(tables$model_developers,
                            caption = "Model Developers") %>%
  kableExtra::column_spec(c(1,3), width = "8em") %>%
  kableExtra::column_spec(2, width = "12.5em")

## @knitr mod-users

Rctmd::util_fmt_style_table(tables$model_users,
                            caption = "Model Users") %>%
  kableExtra::column_spec(c(1,3), width = "8em") %>%
  kableExtra::column_spec(2, width = "12.5em")

## @knitr dev-timeline

Rctmd::util_fmt_style_table(tables$dev_timeline,
                            caption = "Development Timeline") %>%
  kableExtra::column_spec(1, width = "15em") %>%
  kableExtra::column_spec(2, width = "8em") %>%
  kableExtra::column_spec(3, width = "5em")

## @knitr proj-deliverables

Rctmd::util_fmt_style_table(tables$project_deliverables,
                            caption = "Project Deliverables") %>%
  kableExtra::column_spec(2, width = "20em")
