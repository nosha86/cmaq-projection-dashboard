#!/usr/bin/env Rscript
script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
source(file.path(root,"s03.prepare","common.R"))
cfg <- load_projection_config(root)

parse_map <- function(path, kind, expected_year) {
  rx <- if(kind=="TOTAL") "^defra_([[:alnum:]]+)_cmaq_(uk10|uk2)_([0-9]{4})\\.tif$" else
    "^defra_([[:alnum:]]+)_([[:alnum:]]+)_sa_(uk10|uk2)_([0-9]{4})\\.tif$"
  m <- regmatches(basename(path),regexec(rx,basename(path),ignore.case=TRUE))[[1]]
  if (!length(m)) return(NULL)
  out <- if(kind=="TOTAL") list(p=tolower(m[2]),sector="",domain=tolower(m[3]),year=as.integer(m[4])) else
    list(p=tolower(m[2]),sector=toupper(m[3]),domain=tolower(m[4]),year=as.integer(m[5]))
  if(out$year!=expected_year || !out$domain %in% cfg$domains) return(NULL)
  out
}
with_stage(cfg,"shinyapp_cmaq_maps_projection",function(stage,qc) {
  rows <- list(); sources <- list()
  scan <- function(dir,kind,year) {
    if(!dir.exists(dir)) {qc_add(qc,"info",kind,year,dir,"Directory not available yet."); return(invisible(NULL))}
    files <- list.files(dir,pattern="\\.tif$",full.names=TRUE,ignore.case=TRUE)
    n <- 0L
    for(p in files) {
      inf <- parse_map(p,kind,year); if(is.null(inf)) next
      key <- paste(kind,inf$domain,inf$p,inf$sector,inf$year,sep="|")
      if(!is.null(sources[[key]])) {qc_add(qc,"error",kind,year,p,"Duplicate map key; first retained."); next}
      sources[[key]] <<- list(path=p,kind=kind,info=inf); n<-n+1L
    }
    if(!n) qc_add(qc,"info",kind,year,dir,"No matching maps yet.")
  }
  scan(cfg$baseline_total,"TOTAL",cfg$baseline_year)
  for(y in cfg$years) {
    scan(year_path(cfg$projection_total,y),"TOTAL",y)
    scan(year_path(cfg$projection_isam,y),"SA",y)
  }
  for(key in names(sources)) {
    x <- sources[[key]]; p <- x$path; inf <- x$info; kind <- x$kind
    cat("Processing",basename(p),"\n")
    r <- tryCatch(open_raster(p),error=function(e){qc_add(qc,"error",kind,inf$year,p,conditionMessage(e));NULL})
    if(is.null(r)) next
    item <- tryCatch(write_layer(r,stage,kind,inf$year,inf$domain,inf$p,inf$sector,air_config,p,
                                 extra=list(sector_description=if(kind=="SA") sector_label(inf$sector,sa_desc) else "Total")),
          error=function(e){qc_add(qc,"error",kind,inf$year,p,conditionMessage(e));NULL})
    if(!is.null(item)) rows[[length(rows)+1L]] <- item
    if(kind!="TOTAL" || inf$year==cfg$baseline_year) next
    bkey <- paste("TOTAL",inf$domain,inf$p,"",cfg$baseline_year,sep="|")
    bpath <- sources[[bkey]]$path
    if(is.null(bpath)) {qc_add(qc,"warning","DIFFERENCE",inf$year,p,"Matching baseline absent."); next}
    tryCatch({
      base <- open_raster(bpath)
      if(!same_grid(r,base)) stop("Baseline and projection grids differ; no resampling applied.")
      av <- terra::values(r,mat=FALSE); bv <- terra::values(base,mat=FALSE)
      overlap <- is.finite(av)&is.finite(bv)
      if(!any(overlap)) stop("No common finite cells.")
      extra <- list(baseline_year=cfg$baseline_year,n_overlap=sum(overlap),
                    baseline_overlap_mean=mean(bv[overlap]),projection_overlap_mean=mean(av[overlap]),
                    percentage_baseline_min=cfg$percentage_baseline_min,
                    sector_description="Total")
      difference <- terra::ifel(is.finite(r)&is.finite(base),r-base,NA)
      rows[[length(rows)+1L]] <- write_layer(difference,stage,"DIFF_ABS",inf$year,inf$domain,inf$p,"",
                                            air_config,p,extra=extra)
      if(any(overlap & bv>cfg$percentage_baseline_min)) {
        percent <- terra::ifel(is.finite(r)&is.finite(base)&base>cfg$percentage_baseline_min,100*(r-base)/base,NA)
        rows[[length(rows)+1L]] <- write_layer(percent,stage,"DIFF_PCT",inf$year,inf$domain,inf$p,"",
                                              air_config,p,extra=extra)
      } else qc_add(qc,"warning","DIFF_PCT",inf$year,p,"All baseline values are zero, below threshold or missing.")
    },error=function(e) qc_add(qc,"error","DIFFERENCE",inf$year,p,conditionMessage(e)))
  }
  index <- bind_rows(rows)
  if(!nrow(index)) stop("No concentration maps prepared. Check source paths.")
  write_index(index,stage)
  write_csv(index,file.path(stage,"summary_totals.csv"))
  write_csv(data.frame(year=c(cfg$baseline_year,cfg$years),role=c("baseline",rep("projection",length(cfg$years)))),
            file.path(stage,"years.csv"))
  jsonlite::write_json(list(baseline_year=cfg$baseline_year,projection_years=cfg$years,domains=cfg$domains,
    percentage_baseline_min=cfg$percentage_baseline_min),file.path(stage,"metadata.json"),auto_unbox=TRUE,pretty=TRUE)
})
