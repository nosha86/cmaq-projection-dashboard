# Run on HX1 only. Credentials are held by rsconnect, never in this repository.
library(rsconnect)
name <- Sys.getenv("SHINYAPPS_ACCOUNT")
token <- Sys.getenv("SHINYAPPS_TOKEN")
secret <- Sys.getenv("SHINYAPPS_SECRET")
if(!all(nzchar(c(name,token,secret))))stop("Set SHINYAPPS_ACCOUNT, SHINYAPPS_TOKEN and SHINYAPPS_SECRET in your local shell.")
rsconnect::setAccountInfo(name=name,token=token,secret=secret)
print(rsconnect::accounts())
