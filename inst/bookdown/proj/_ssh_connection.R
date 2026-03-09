
# data-to-copy ------------------------------------------------------------

data_locs <- c("")

Rctmd::util_scp_download(from = data_locs,
                         to = here::here("data"),
                         # keep connection to use below
                         disconnect = FALSE)

# images-to-copy ----------------------------------------------------------

image_locs <- c("")

Rctmd::util_scp_download(from = image_locs,
                         to = here::here("images"),
                         # connection already established above
                         connect = FALSE)
