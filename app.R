# this is app that we run and will release
# it calls code from our new R package that contains all functionality
library(shiny)
if (!requireNamespace("cdphcalvdrs")) {
  remotes::install_local()
}
pkgload::load_all()
# library(cdphcalvdrs)
options(scipen = 100)
cdphcalvdrs::install_calibri()

ui <- cdphcalvdrs::ui()

# the following lines will load necessary pre-processed data files for display
all_data <- cdphcalvdrs::load_all_data()

server <- cdphcalvdrs::server(all_data)

shinyApp(ui = ui, server = server)
