# Start from this directory: Rscript -e 'shiny::runApp(".", host="127.0.0.1", port=3838)'
required <- c("shiny", "ggplot2", "data.table")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install required packages first: ", paste(missing, collapse = ", "))
suppressPackageStartupMessages({
  library(shiny)
  library(ggplot2)
  library(data.table)
})
source("R/core.R", local = TRUE)
source("R/ui.R", local = TRUE)
source("R/server.R", local = TRUE)
source("config.R", local = TRUE)
bundle <- load_portal_data()
stopifnot(is.list(portal_config), identical(portal_config$version_note, RELEASE))
shiny::shinyApp(ui = portal_ui(bundle, portal_config),
               server = make_portal_server(bundle, portal_config),
               options = list(launch.browser = FALSE))
