# put tarball in renv folder
# upload to rsconnect
library(devtools)
library(rsconnect)
# https://mpn.metworx.com/packages/renv/0.12.2/articles/local-sources.html
build(path = "renv/local")
deployApp(appName = "calvdrs_r_shiny_dash_2")
