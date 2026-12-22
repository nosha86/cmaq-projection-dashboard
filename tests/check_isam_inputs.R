#!/usr/bin/env Rscript
# Read-only diagnostic using the real source and already prepared GeoTIFFs.
# Usage: Rscript tests/check_isam_inputs.R [pollutant] [domain] [year]
script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
source(file.path(root,"s03.prepare","common.R"))
source(file.path(root,"s03.prepare","cmaq_isam_audit.R"))
cfg <- load_projection_config(root)
args <- commandArgs(trailingOnly=TRUE)
if(length(args)>3L) stop("Usage: Rscript tests/check_isam_inputs.R [pollutant] [domain] [year]")
q <- qc_new()
sources <- scan_cmaq_sources(cfg,q)
if(length(args)) sources <- Filter(function(x) x$info$p==tolower(args[1]),sources)
if(length(args)>=2L) sources <- Filter(function(x) x$info$domain==tolower(args[2]),sources)
if(length(args)>=3L) sources <- Filter(function(x) x$info$year==as.integer(args[3]),sources)
dir <- file.path(cfg$output_root,"shinyapp_cmaq_maps_projection","processed_data")
index_path <- file.path(dir,"index.csv")
idx <- if(file.exists(index_path)) as.data.frame(data.table::fread(index_path,na.strings="")) else NULL
audit <- audit_isam(sources,idx,if(is.null(idx))NULL else dir)
if(!nrow(audit)) stop("No matching ISAM TIFFs. Check projection_isam in config.R and the supplied filters.")
if(is.null(idx)) cat("No prepared index found; auditing original sources only.\n")
cat("\nSource raster audit (native values; no reprojection):\n")
print(audit[,c("domain","pollutant_tag","year","sector","source_file","source_min","source_mean","source_max","source_nonzero")],
      row.names=FALSE,digits=10)
cat("\nPixel-level source/prepared verification:\n")
print(audit[,c("key","source_duplicate_with","matches_total","prepared_file","prepared_check","blocked","status")],
      row.names=FALSE,right=FALSE)
cat("\n",sum(audit$blocked)," of ",nrow(audit)," ISAM layers failed verification.\n",sep="")
if(any(audit$blocked)) {
  cat("Duplicate nonzero SOURCE values require correction upstream; mismatched PREPARED values require re-preparation.\n")
  quit(status=2L)
}
