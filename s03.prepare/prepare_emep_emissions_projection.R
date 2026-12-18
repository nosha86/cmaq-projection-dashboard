#!/usr/bin/env Rscript
script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
source(file.path(root,"s03.prepare","common.R"))
cfg <- load_projection_config(root)
baseline <- as.integer(cfg$baseline_year)
emep_years <- sort(unique(c(baseline,cfg$years)))
if(is.null(cfg$emep_baseline_input)) stop("Set emep_baseline_input in your local config, or use the updated config.R.")
baseline_file <- year_path(cfg$emep_baseline_input,baseline)
if(!file.exists(baseline_file))stop("Required EMEP reference file missing: ",baseline_file)
with_stage(cfg,"shinyapp_emep_emissions_projection",function(stage,qc) {
  rows <- list(); locations <- list(); meta <- list()
  for(y in emep_years) {
    p <- if(y==baseline)baseline_file else year_path(cfg$emep_input,y)
    if(!file.exists(p)) {qc_add(qc,"info","EMEP",y,p,"File not available yet.");next}
    cat("Reading",p,"\n")
    tryCatch({
      # The existing compliance input is headerless and whitespace-separated.
      # If fast whitespace autodetection fails, use a strict whitespace reader.
      d <- tryCatch({
        x <- withCallingHandlers(data.table::fread(p,header=FALSE,sep="auto",quote="",fill=FALSE,showProgress=FALSE),warning=function(w)stop(conditionMessage(w)))
        if(ncol(x)!=6L)stop("Expected six columns.")
        x
      },error=function(e){
        cat("Falling back to strict whitespace reader:",conditionMessage(e),"\n")
        data.table::as.data.table(read.table(p,header=FALSE,sep="",quote="",comment.char="",
          fill=FALSE,colClasses=c("character","character","character","numeric","numeric","numeric")))
      })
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
      locations[[length(locations)+1L]] <- unique(d[,.(country,lon,lat)])
      rows[[length(rows)+1L]] <- rbind(individual,totals,use.names=TRUE)
      meta[[length(meta)+1L]] <- data.frame(year=y,records=nrow(d),unit="tonne",input_file=basename(p))
      rm(d)
    },error=function(e)qc_add(qc,"error","EMEP",y,p,conditionMessage(e)))
  }
  totals <- bind_rows(rows)
  if(!nrow(totals)) stop("No EMEP data prepared. Check source paths and format.")
  if(!baseline%in%totals$year)stop("Required EMEP baseline could not be prepared. Previous prepared dataset retained.")
  # Match country and GNFR codes exactly after the existing whitespace/case cleaning.
  # Warn about differences in coverage; never guess aliases or turn absent records into zero.
  base <- totals[year==baseline]
  for(y in setdiff(emep_years,baseline)) {
    z <- totals[year==y]
    if(!nrow(z))next
    for(k in c("country","pollutant","sector")){
      missing <- setdiff(unique(base[[k]]),unique(z[[k]]))
      added <- setdiff(unique(z[[k]]),unique(base[[k]]))
      if(length(missing)||length(added))qc_add(qc,"warning","EMEP",y,year_path(cfg$emep_input,y),
        sprintf("%s codes differ from %s; reference-only: %s; projection-only: %s. Comparisons require matching codes.",
          k,baseline,if(length(missing))paste(head(sort(missing),20),collapse=", ") else "none",
          if(length(added))paste(head(sort(added),20),collapse=", ") else "none"))
    }
  }
  # Stable country marker location from unique grid cells across years.
  cp <- unique(bind_rows(locations))[,.(lon=mean(lon),lat=mean(lat)),by=country]
  totals[,unit:="tonne"]
  write_csv(totals,file.path(stage,"map_totals.csv"))
  write_csv(totals[sector!="ALL_SECTORS"],file.path(stage,"country_sector_totals.csv"))
  write_csv(totals[sector=="ALL_SECTORS"],file.path(stage,"country_pollutant_totals.csv"))
  write_csv(cp,file.path(stage,"country_points.csv"))
  write_csv(totals,file.path(stage,"summary_table.csv"))
  write_csv(bind_rows(meta),file.path(stage,"metadata.csv"))
  write_csv(data.frame(year=emep_years,role=ifelse(emep_years==baseline,"baseline","projection")),file.path(stage,"years.csv"))
})
