
## @knitr mod-version-control

Rctmd::util_fmt_style_table(tables$mod_version_control,
                            caption = "Model Change Log",
                            align = c(rep("l", 4), rep("r", 3))) %>%
  kableExtra::column_spec(1, width = "8em") %>% 
  kableExtra::column_spec(2:5, width = "5em")
  
## @knitr doc-version-control

Rctmd::util_fmt_style_table(tables$doc_version_control,
                            caption = "Document Change Log",
                            align = c(rep("l", 3), rep("r",2 ))) %>% 
  kableExtra::column_spec(1:5, width = "8em") %>%                    
  kableExtra::column_spec(2:5, width = "5em") 

