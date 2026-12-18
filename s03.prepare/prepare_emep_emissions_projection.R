#!/usr/bin/env Rscript
script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
source(file.path(root,"s03.prepare","common.R"))
cfg <- load_projection_config(root)
with_stage(cfg,"shinyapp_emep_emissions_projection",function(stage,qc) {
  rows <- list(); locations <- list(); meta <- list()
  for(y in cfg$years) {
    p <- year_path(cfg$emep_input,y)
    if(!file.exists(p)) {qc_add(qc,"info","EMEP",y,p,"File not available yet.");next}
    cat("Reading",p,"\n")
    tryCatch({
      # fread's whitespace autodetection can mistake irregular spaces for fields;
      # the existing compliance input is whitespace-separated, one row per record.
      d <- withCallingHandlers(data.table::fread(p,header=FALSE,sep="auto",quote="",fill=FALSE,showProgress=FALSE),warning=function(w)stop(conditionMessage(w)))
      if(ncol(d)!=6L) stop("Expected 6 columns: pollutant sector country lon lat emissions.")
      setnames(d,cfg$emep_columns)
      d[, `:=`(pollutant=toupper(trimws(as.character(pollutant))),sector=trimws(as.character(sector)),
          country=toupper(trimws(as.character(country))),lon=as.numeric(lon),lat=as.numeric(lat),
          emission_tonne=as.numeric(emission_tonne))]
      bad <- !is.finite(d$lon)|!is.finite(d$lat)|!is.finite(d$emission_tonne)|
        abs(d$lon)>180|abs(d$lat)>90|is.na(d$pollutant)|!nzchar(d$pollutant)|
        is.na(d$sector)|!nzchar(d$sector)|is.na(d$country)|!nzchar(d$country)
      if(any(bad)) stop(sprintf("%d malformed record(s); year omitted to avoid partial totals.",sum(bad)))
      if(!nrow(d)) stop("Empty EMEP input.")
      d[,year:=as.integer(y)]
      locations[[length(locations)+1L]] <- unique(d[,.(country,lon,lat)])
      a <- d[,.(emission_tonne=sum(emission_tonne),n_records=.N),by=.(year,pollutant,sector,country)]
      # Do not double-count an explicitly supplied aggregate sector.
      is_total <- toupper(a$sector) %in% toupper(cfg$emep_total_codes)
      individual <- a[!is_total]
      totals <- individual[,.(emission_tonne=sum(emission_tonne),n_records=sum(n_records)),
                           by=.(year,pollutant,country)]
      totals[,sector:="ALL_SECTORS"]
      provided <- a[is_total]
      if(nrow(provided)) {
        qc_add(qc,"warning","EMEP",y,p,"Explicit aggregate code found; individual sector sums used where present. No aggregate added to constituent sectors.")
        existing <- unique(totals[,.(year,pollutant,country)])
        fallback <- provided[!existing,on=.(year,pollutant,country)]
        if(nrow(fallback)) {
          if(anyDuplicated(fallback[,.(year,pollutant,country)])) stop("Multiple aggregate sectors without constituent data.")
          fallback[,sector:="ALL_SECTORS"]
          totals <- rbind(totals,fallback,use.names=TRUE)
        }
      }
      rows[[length(rows)+1L]] <- rbind(individual,totals,use.names=TRUE)
      meta[[length(meta)+1L]] <- data.frame(year=y,records=nrow(d),unit="tonne",input_file=basename(p))
      rm(d)
    },error=function(e)qc_add(qc,"error","EMEP",y,p,conditionMessage(e)))
  }
  totals <- bind_rows(rows)
  if(!nrow(totals)) stop("No EMEP data prepared. Check source paths and format.")
  # Stable country marker location from unique grid cells across years.
  cp <- unique(bind_rows(locations))[,.(lon=mean(lon),lat=mean(lat)),by=country]
  totals[,unit:="tonne"]
  write_csv(totals,file.path(stage,"map_totals.csv"))
  write_csv(totals[sector!="ALL_SECTORS"],file.path(stage,"country_sector_totals.csv"))
  write_csv(totals[sector=="ALL_SECTORS"],file.path(stage,"country_pollutant_totals.csv"))
  write_csv(cp,file.path(stage,"country_points.csv"))
  write_csv(totals,file.path(stage,"summary_table.csv"))
  write_csv(bind_rows(meta),file.path(stage,"metadata.csv"))
  write_csv(data.frame(year=cfg$years),file.path(stage,"years.csv"))
})
