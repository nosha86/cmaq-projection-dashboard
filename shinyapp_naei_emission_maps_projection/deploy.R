#!/usr/bin/env Rscript
# Run from this app directory. Requires a locally configured rsconnect account.
library(rsconnect)
account <- Sys.getenv("SHINYAPPS_ACCOUNT")
if(!nzchar(account)) {
  a <- rsconnect::accounts(server="shinyapps.io")
  if(nrow(a)!=1L) stop("Set SHINYAPPS_ACCOUNT to the configured deployment account.")
  account <- a$name[1]
}
app_name <- "naei_emission_maps_projection"
files <- "app.R"
if(!dir.exists("processed_data"))stop("No prepared data. Run preparation on HX1 first.")
files <- c(files,"app_helpers.R","naei_reference.R",list.files("processed_data",recursive=TRUE,full.names=TRUE))
if(Sys.getenv("CMAQ_NAEI_DEPLOY_PREVIEWS_ONLY")=="1") {
  files <- files[!grepl("_original[.]tif$",files)]
  message("Preview-only deployment: native rasters and exact point queries are not included.")
}
if(length(files)<=3L) stop("processed_data is empty.")
bytes <- sum(file.info(files)$size,na.rm=TRUE)
cat(sprintf("Deploying %s to %s: %.2f MiB of input files\n",app_name,account,bytes/1024^2))
# Explicit file list excludes deployment credentials, config, raw inputs and Git history.
rsconnect::deployApp(appDir=".",appFiles=files,appName=app_name,account=account,
  server="shinyapps.io",launch.browser=FALSE,forceUpdate=TRUE,
  metadata=list(primary_doc="app.R",content_category="shiny"))
