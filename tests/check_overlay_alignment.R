#!/usr/bin/env Rscript
# Check Leaflet's emitted bounds with real prepared TIFFs, not generated data.
script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
source(file.path(root,"shared","app_helpers.R"))
paths <- commandArgs(trailingOnly=TRUE)
if(!length(paths)) {
  dir <- file.path(root,"shinyapp_cmaq_maps_projection","processed_data")
  idx <- read.csv(file.path(dir,"index.csv"),stringsAsFactors=FALSE)
  d <- idx[idx$type=="TOTAL",,drop=FALSE]
  d <- d[order(d$year),,drop=FALSE]
  d <- d[!duplicated(d$domain),,drop=FALSE]
  paths <- file.path(dir,d$file)
}
if(!length(paths)) stop("No total layers found. Pass one or more real GeoTIFF paths.")
cat("Leaflet:",as.character(packageVersion("leaflet")),"; terra:",as.character(packageVersion("terra")),"\n")
for(p in paths) {
  if(!file.exists(p)) stop("Raster not found: ",p)
  r <- terra::rast(p)
  if(terra::nlyr(r)!=1L || !nzchar(terra::crs(r))) stop("Expected one raster band with a defined CRS: ",p)
  w <- web_mercator_raster(r)
  expected <- as.numeric(as.vector(terra::ext(w)))
  old <- terra::project(terra::as.points(terra::ext(r),crs=terra::crs(r)),"EPSG:3857")
  old_extent <- as.numeric(as.vector(terra::ext(old)))
  # The same rendering function as the dashboard, with a constant colour
  # to avoid changing or interpreting any concentrations during the check.
  m <- add_aligned_raster(leaflet::leaflet(),r,
    colors=function(v) ifelse(is.finite(v),"#0070b0","#00000000"),opacity=1)
  calls <- Filter(function(x) identical(x$method,"addRasterImage"),m$x$calls)
  if(length(calls)!=1L) stop("Cannot identify Leaflet's raster image call.")
  ll <- do.call(rbind,lapply(calls[[1]]$args[[2]],as.numeric))
  if(!identical(dim(ll),c(2L,2L))||any(!is.finite(ll))) stop("Invalid Leaflet image bounds.")
  # Image bounds are two [latitude, longitude] pairs. Convert back to the
  # map's projected metres, then compare against the exact warped extent.
  v <- terra::vect(data.frame(lon=ll[,2],lat=ll[,1]),geom=c("lon","lat"),crs="EPSG:4326")
  actual <- as.numeric(as.vector(terra::ext(terra::project(v,"EPSG:3857"))))
  delta <- max(abs(actual-expected))
  cat("\n",basename(p),"\n",sep="")
  cat("Old native-corner bounds discrepancy (m):",format(max(abs(old_extent-expected)),digits=8),"\n")
  cat("Corrected Leaflet bounds discrepancy (m):",format(delta,digits=8),"\n")
  if(!is.finite(delta)||delta>0.1) stop("Leaflet image bounds do not match the projected raster extent.")
}
cat("\nAll tested overlays match their warped raster bounds.\n")
