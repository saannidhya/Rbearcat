## @knitr doc-version-control

Rctmd::util_fmt_style_table(tables$doc_version_control,
                            caption = "Document Change Log",
                            align = c(rep("l", 3), rep("r",2 ))) %>% 
  kableExtra::column_spec(1:5, width = "8em") %>%                    
  kableExtra::column_spec(2:5, width = "5em") 

## @knitr roles

Rctmd::util_fmt_style_table(tables$roles,
                            caption = "Roles and Responsibilities") %>%
  kableExtra::column_spec(c(2,3), width = "8em") %>%
  kableExtra::column_spec(1, width = "12.5em")

## @knitr data-sources

Rctmd::util_fmt_style_table(tables$data_sources,
                            caption = "Data Sources") %>%
  kableExtra::column_spec(1, width = "15em") %>%
  kableExtra::column_spec(2, width = "20em")

## @knitr assumptions

if(assumptions){
  
  Rctmd::util_fmt_style_table(tables$assumptions,
                              caption = "EUC Assumptions") %>%
    kableExtra::column_spec(1, width = "8em") %>% 
    kableExtra::column_spec(2, width = "12em") %>% 
    kableExtra::column_spec(3, width = "15em")
  
}

## @knitr dependencies

if(dependencies){
  
  Rctmd::util_fmt_style_table(tables$dependencies,
                              caption = "Upstream and Downstream Dependencies") %>%
    kableExtra::column_spec(1:3, width = "6em") %>%
    kableExtra::column_spec(4, width = "15em")
  
}

## @knitr overrides

if(overrides){
  
  Rctmd::util_fmt_style_table(tables$overrides,
                              caption = "Overrides") %>%
    kableExtra::column_spec(1, width = "10em") %>%
    kableExtra::column_spec(2, width = "20em")
  
}

## @knitr controls

Rctmd::util_fmt_style_table(tables$controls,
                            caption = "Controls",
                            align = c("c", "l", "l")) %>%
  kableExtra::column_spec(1, width = "2em") %>%
  kableExtra::column_spec(2, width = "8em") %>%
  kableExtra::column_spec(3, width = "25em")
