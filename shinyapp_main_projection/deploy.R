#!/usr/bin/env Rscript
# Run from this app directory. Requires a locally configured rsconnect account.
library(rsconnect)
account <- Sys.getenv("SHINYAPPS_ACCOUNT")
if(!nzchar(account)) {
  a <- rsconnect::accounts(server="shinyapps.io")
  if(nrow(a)!=1L) stop("Set SHINYAPPS_ACCOUNT to the configured deployment account.")
  account <- a$name[1]
}
app_name <- "cmaq_projection_dashboard"
files <- "app.R"
bytes <- sum(file.info(files)$size,na.rm=TRUE)
cat(sprintf("Deploying %s to %s: %.2f MiB of input files\n",app_name,account,bytes/1024^2))
# Explicit file list excludes deployment credentials, config, raw inputs and Git history.
rsconnect::deployApp(appDir=".",appFiles=files,appName=app_name,account=account,
  server="shinyapps.io",launch.browser=FALSE,forceUpdate=TRUE,
  metadata=list(primary_doc="app.R",content_category="shiny"))
