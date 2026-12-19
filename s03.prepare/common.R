# Shared preparation helpers. All input paths are configured in config.R.
suppressPackageStartupMessages({
  library(terra)
  library(jsonlite)
  library(data.table)
  library(RColorBrewer)
})
options(stringsAsFactors = FALSE)
`%||%` <- function(a,b) if (is.null(a) || length(a)==0L) b else a

load_projection_config <- function(root) {
  config_path <- Sys.getenv("CMAQ_PROJ_CONFIG", file.path(root, "config.R"))
  e <- new.env(parent=baseenv())
  e$dashboard_root <- root
  sys.source(config_path, envir=e)
  x <- e$projection_config
  stopifnot(is.list(x), length(x$years)>0, length(x$domains)>0,
            is.finite(x$percentage_baseline_min), x$percentage_baseline_min >= 0,
            x$max_preview_cells >= 100)
  x$years <- sort(unique(as.integer(x$years)))
  x$baseline_year <- as.integer(x$baseline_year)
  x$output_root <- Sys.getenv("CMAQ_PROJ_OUTPUT_ROOT", root)
  x
}
year_path <- function(path,y) gsub("{year}", as.character(y), path, fixed=TRUE)
# Preserve codes used in the original compliance app.
air_config <- data.frame(
 pollutant_tag=c("no2","no","pm25","pm10","o3","so2","nox","co","as","bap","benz","cd","ni","pb"),
 pollutant=c("NO2","NO","PM2.5","PM10","O3","SO2","NOx","CO","As","B[a]P","Benzene","Cd","Ni","Pb"),
 unit=c(rep("µg/m³",8),"ng/m³","ng/m³","µg/m³","ng/m³","ng/m³","ng/m³"),
 palette=c("Reds","Greens","YlOrRd","Oranges","Blues","Purples","RdPu","Greys","Greens","YlOrBr","PiYG","YlGnBu","BuGn","Reds")
)
air_breaks <- list(no2=c(0,10,20,40,60,80,100,Inf),no=c(0,10,20,40,60,80,100,Inf),
                  pm25=c(0,5,10,15,20,25,30,Inf),pm10=c(0,10,20,30,40,50,60,Inf),
                  o3=c(0,20,40,60,80,100,120,Inf),so2=c(0,5,10,20,40,60,Inf),
                  nox=c(0,20,40,60,80,100,Inf),co=c(0,.5,1,2,3,4,Inf),
                  as=c(0,1,2,5,10,Inf),bap=c(0,.1,.5,1,2,Inf),benz=c(0,1,2,5,10,Inf),
                  cd=c(0,1,2,5,10,Inf),ni=c(0,5,10,20,50,Inf),pb=c(0,10,20,50,100,Inf))
naei_species <- data.frame(
 pollutant_tag=c("nox","voc","pm10","pm25","co","so2","nh3","as","bap","bz","cd","ni","pb"),
 pollutant=c("NOx","VOC","PM10","PM2.5","CO","SO2","NH3","As","B[a]P","Benzene","Cd","Ni","Pb"),
 unit=c(rep("tonne",7),rep("kg",6)),
 palette=c("YlOrRd","Greens","Oranges","Reds","Greys","Purples","Blues","YlGnBu","YlOrBr","PiYG","BuGn","GnBu","Reds")
)
sector_codes <- c(sprintf("a%02d",1:11),"a8oth","aairgl","aairot","aairsp","aairto","aairtot",
  "abrk","acold","acon","adom","adomot","adomss","adomwo","aindoth","aindwo","acom","amjr",
  "amnr","aoffi","aoffo","aqrry","arail","ardab","aship","atyr","aresp")
sector_names <- c(paste("SNAP",1:10),"Other sources (SNAP 11)","SNAP 8: Other","Aircraft: ground level",
  "Aircraft: other","Aircraft support vehicles","Aircraft: take off & landing","Aircraft: total",
  "Road transport brake wear","Road transport cold starts","Construction","Domestic combustion","Domestic other",
  "Domestic solid smokeless fuel","Domestic wood","Industry other, not wood","Industry wood","Commercial",
  "Hot exhaust emissions from major roads","Hot exhaust emissions from minor roads","Industrial off-road machinery",
  "Other off-road machinery","Quarrying","Rail","Road transport road abrasion","Shipping","Road transport tyre wear",
  "Road transport resuspension")
stopifnot(length(sector_codes)==length(sector_names))
sector_desc <- setNames(sector_names, sector_codes)
sa_desc <- c(BCO="Boundary conditions",PNT="Point sources",S7="SNAP 7: road transport",
             SEA="Sea salt",OTH="Other sources")
lookup <- function(tags, tbl, field) {
  out <- tbl[[field]][match(tags, tbl$pollutant_tag)]
  missing <- is.na(out)
  if (field=="pollutant") out[missing] <- toupper(tags[missing])
  if (field=="unit") out[missing] <- "source units"
  if (field=="palette") out[missing] <- "YlOrRd"
  out
}
sector_label <- function(x, desc=sector_desc) {
  v <- unname(desc[x]); v[is.na(v)] <- x[is.na(v)]; v
}
point_species_tag <- function(x) {
  z <- toupper(trimws(as.character(x)))
  z <- gsub("[ .-]", "_", z)
  aliases <- c(ARSENIC="as",AS="as",LEAD="pb",PB="pb",BENZ="bz",BENZENE="bz",BZ="bz",
               BENAPY="bap",BAP="bap",B_A_P="bap",BA_P="bap",CADMIUM="cd",CD="cd",
               NICKEL="ni",NI="ni",VOC="voc",NMVOC="voc",CO="co",NH3="nh3",AMMONIA="nh3",
               SO2="so2",SULPHUR_DIOXIDE="so2",SULFUR_DIOXIDE="so2",
               PM10="pm10",PM2_5="pm25",PM25="pm25",NOX="nox",NO_X="nox")
  out <- unname(aliases[z])
  out[is.na(out) & !is.na(z)] <- tolower(z[is.na(out) & !is.na(z)])
  out
}
qc_new <- function() {
  e <- new.env(parent=emptyenv())
  e$rows <- list()
  e
}
qc_add <- function(qc,severity,kind,year,path,message) {
  cat(sprintf("[%s] %s %s %s: %s\n",toupper(severity),kind,year,basename(path),message))
  qc$rows[[length(qc$rows)+1L]] <- data.frame(severity=severity,dataset=kind,year=as.character(year),
     file=basename(path),message=as.character(message))
}
qc_table <- function(qc) {
  if (!length(qc$rows)) return(data.frame(severity=character(),dataset=character(),year=character(),file=character(),message=character()))
  data.table::rbindlist(qc$rows,fill=TRUE)
}
write_csv <- function(x,p) data.table::fwrite(x,p,na="")
write_index <- function(x,dir) {
  x <- as.data.frame(x)
  data.table::fwrite(x,file.path(dir,"index.csv"),na="")
  jsonlite::write_json(x,file.path(dir,"index.json"), dataframe="rows", pretty=TRUE, auto_unbox=TRUE, na="null")
}
# Publish complete prepared data as one directory. If preparation fails, preserve old data.
with_stage <- function(cfg, app_name, work) {
  parent <- file.path(cfg$output_root,app_name)
  dir.create(parent,recursive=TRUE,showWarnings=FALSE)
  out <- file.path(parent,"processed_data")
  stage <- tempfile(".processed_build_",tmpdir=parent)
  dir.create(stage)
  on.exit(unlink(stage,recursive=TRUE),add=TRUE)
  qc <- qc_new()
  work(stage,qc)
  q <- qc_table(qc)
  write_csv(q,file.path(stage,"quality.csv"))
  if (isTRUE(cfg$strict) && any(q$severity=="error")) stop("Strict QC failed: prior data retained.")
  backup <- tempfile(".processed_old_",tmpdir=parent)
  if (dir.exists(out) && !file.rename(out,backup)) stop("Cannot move previous processed_data.")
  if (!file.rename(stage,out)) {
    if (dir.exists(backup)) file.rename(backup,out)
    stop("Failed to publish prepared data.")
  }
  if (dir.exists(backup)) unlink(backup,recursive=TRUE)
  cat("Prepared:",out,"\n")
}
finite_stats <- function(r) {
  x <- terra::values(r,mat=FALSE)
  x <- x[is.finite(x)]
  if (!length(x)) return(list(n_valid=0L,n_cells=terra::ncell(r),minimum=NA_real_,maximum=NA_real_,
                             mean=NA_real_,p95=NA_real_,q98_abs=NA_real_,total=NA_real_))
  list(n_valid=length(x),n_cells=terra::ncell(r),minimum=min(x),maximum=max(x),mean=mean(x),
       p95=as.numeric(quantile(x,.95,names=FALSE)),q98_abs=as.numeric(quantile(abs(x),.98,names=FALSE)),total=sum(x))
}
open_raster <- function(p) {
  r <- terra::rast(p)
  if (terra::nlyr(r)!=1L || is.na(terra::crs(r)) || !nzchar(terra::crs(r))) stop("Expected a single-band raster with a defined CRS.")
  r
}
same_grid <- function(a,b) {
  isTRUE(terra::compareGeom(a,b,lyrs=FALSE,crs=TRUE,ext=TRUE,rowcol=TRUE,res=TRUE,stopOnError=FALSE)) &&
    all(abs(as.vector(terra::ext(a))-as.vector(terra::ext(b)))<=1e-7) &&
    all(abs(terra::res(a)-terra::res(b))<=1e-7)
}
native_write <- function(r,p) {
  terra::writeRaster(r,p,overwrite=TRUE,datatype="FLT8S",
    gdal=c("COMPRESS=DEFLATE","PREDICTOR=3","TILED=YES","BIGTIFF=IF_SAFER"))
}
map_bounds <- function(r) {
  b <- terra::project(terra::as.polygons(terra::ext(r),crs=terra::crs(r)),"EPSG:4326")
  as.numeric(as.vector(terra::ext(b)))
}
# Original values are retained in native GeoTIFFs. Display copies are not used in calculations.
preview_write <- function(r,p,max_cells) {
  f <- max(1L,ceiling(sqrt(terra::ncell(r)/max_cells)))
  small <- if(f>1L) terra::aggregate(r,fact=f,fun=mean,na.rm=TRUE) else r
  # Produce the image's final Web Mercator grid directly from the native
  # data. No intermediate longitude/latitude raster or second warp in Shiny.
  mercator <- terra::project(small,"EPSG:3857",method="near")
  terra::writeRaster(mercator,p,overwrite=TRUE,datatype="FLT4S",
    gdal=c("COMPRESS=DEFLATE","PREDICTOR=3","TILED=YES","BIGTIFF=IF_SAFER"))
}
write_layer <- function(r,stage,kind,year,domain,pollutant,sector,config_tbl,source,extra=list(),preview=FALSE,max_cells=250000L) {
  st <- finite_stats(r)
  if(st$n_valid==0) stop("No valid raster cells.")
  key <- paste(kind,domain,pollutant,ifelse(nzchar(sector),sector,"all"),year,sep="_")
  key <- gsub("[^a-zA-Z0-9_-]","_",key)
  file <- paste0(key,"_original.tif")
  native_write(r,file.path(stage,file))
  display <- file
  if (preview) {
    display <- paste0(key,"_mercator.tif")
    preview_write(r,file.path(stage,display),max_cells)
  }
  bounds <- map_bounds(r)
  item <- c(list(key=key,type=kind,year=as.integer(year),domain=domain,
     pollutant_tag=pollutant,pollutant=lookup(pollutant,config_tbl,"pollutant"),
     sector=sector,unit=if(kind=="DIFF_PCT") "%" else lookup(pollutant,config_tbl,"unit"),
     palette=lookup(pollutant,config_tbl,"palette"),file=file,display_file=display,
     source_file=basename(source),xmin=bounds[1],xmax=bounds[2],ymin=bounds[3],ymax=bounds[4]),st,extra)
  jsonlite::write_json(item,file.path(stage,paste0(key,"_meta.json")),auto_unbox=TRUE,pretty=TRUE,na="null")
  as.data.frame(item,stringsAsFactors=FALSE)
}
bind_rows <- function(x) if(length(x)) data.table::rbindlist(x,fill=TRUE) else data.table::data.table()
