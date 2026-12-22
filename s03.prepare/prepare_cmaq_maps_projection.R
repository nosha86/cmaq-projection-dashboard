#!/usr/bin/env Rscript
script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
source(file.path(root,"s03.prepare","common.R"))
cfg <- load_projection_config(root)

source(file.path(root,"s03.prepare","cmaq_isam_audit.R"))

with_stage(cfg,"shinyapp_cmaq_maps_projection",function(stage,qc) {
  rows <- list()
  sources <- scan_cmaq_sources(cfg,qc)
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
  # Verify every ISAM source and its prepared copy before any output is published.
  audit <- audit_isam(sources,index,stage)
  index$isam_status <- ifelse(index$type=="SA","ISAM audit required","Not applicable")
  index$isam_blocked <- index$type=="SA"
  for(i in seq_len(nrow(audit))) {
    a <- audit[i,,drop=FALSE]
    matches <- which(index$key==a$key)
    if(length(matches)) {
      index$isam_status[matches] <- a$status
      index$isam_blocked[matches] <- a$blocked
    }
    if(isTRUE(a$blocked)) qc_add(qc,"error","ISAM_AUDIT",a$year,a$source_file,a$status)
    else if(isTRUE(a$matches_total)) qc_add(qc,"warning","ISAM_AUDIT",a$year,a$source_file,a$status)
  }
  write_csv(audit,file.path(stage,"isam_audit.csv"))
  write_index(index,stage)
  validated_summary <- data.table::copy(index)
  blocked_rows <- which(validated_summary$isam_blocked)
  if(length(blocked_rows)) for(col in intersect(c("mean","minimum","p95","maximum","total","q98_abs","n_valid","n_cells"),names(validated_summary)))
    data.table::set(validated_summary,i=blocked_rows,j=col,value=NA)
  write_csv(validated_summary,file.path(stage,"summary_totals.csv"))
  write_csv(data.frame(year=c(cfg$baseline_year,cfg$years),role=c("baseline",rep("projection",length(cfg$years)))),
            file.path(stage,"years.csv"))
  jsonlite::write_json(list(baseline_year=cfg$baseline_year,projection_years=cfg$years,domains=cfg$domains,
    percentage_baseline_min=cfg$percentage_baseline_min),file.path(stage,"metadata.json"),auto_unbox=TRUE,pretty=TRUE)
})
