#!/usr/bin/env Rscript
script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
source(file.path(root,"s03.prepare","common.R"))
cfg <- load_projection_config(root)
baseline_year <- as.integer(cfg$baseline_year)
area_years <- sort(unique(c(baseline_year,cfg$years)))
if(is.null(cfg$naei_baseline_area))stop("Set naei_baseline_area in your local config, or use updated config.R.")
base_dir <- year_path(cfg$naei_baseline_area,baseline_year)
if(!dir.exists(base_dir))stop("Required NAEI area reference directory missing: ",base_dir)

parse_area <- function(path,year) {
  m <- regmatches(basename(path),regexec("^(.+)_([[:alnum:].]+)_([0-9]{4})\\.tif$",
                  basename(path),ignore.case=TRUE))[[1]]
  if(!length(m) || as.integer(m[4])!=year) return(NULL)
  p <- tolower(m[3]); if(p=="benz") p<-"bz"
  if(p=="pm2.5") p<-"pm25"
  list(p=p,sector=tolower(m[2]),year=year)
}
with_stage(cfg,"shinyapp_naei_emission_maps_projection",function(stage,qc) {
  rows <- list(); country_rows <- list(); seen <- character(); baseline_layers <- list()
  country <- NULL; zone_cache <- new.env(parent=emptyenv())
  if(file.exists(cfg$uk_country_shp)) {
    country <- tryCatch({
      v <- terra::vect(cfg$uk_country_shp)
      if(!cfg$country_field %in% names(v)) stop("Country name field missing.")
      v$zone_id <- match(as.character(as.data.frame(v)[[cfg$country_field]]),unique(as.character(as.data.frame(v)[[cfg$country_field]])))
      v
    },error=function(e){qc_add(qc,"warning","NAEI_COUNTRY","",cfg$uk_country_shp,conditionMessage(e));NULL})
  } else qc_add(qc,"info","NAEI_COUNTRY","",cfg$uk_country_shp,"Country polygons unavailable; country summaries skipped.")
  country_sum <- function(r,inf) {
    if(is.null(country)) return(NULL)
    key <- paste(terra::crs(r),paste(as.vector(terra::ext(r)),collapse=","),terra::nrow(r),terra::ncol(r),sep="|")
    if(!exists(key,envir=zone_cache,inherits=FALSE)) {
      v <- terra::project(country,terra::crs(r))
      zone <- terra::rasterize(v,r,field="zone_id",touches=FALSE)
      assign(key,zone,envir=zone_cache)
    }
    zone <- get(key,envir=zone_cache,inherits=FALSE)
    z <- terra::zonal(r,zone,fun="sum",na.rm=TRUE)
    cn <- unique(as.character(as.data.frame(country)[[cfg$country_field]]))
    data.frame(year=inf$year,pollutant_tag=inf$p,aq_group=inf$sector,
          sector_description=sector_label(inf$sector),unit=lookup(inf$p,naei_species,"unit"),
          country=cn[as.integer(z[[1]])],emission=z[[2]])
  }
  for(y in area_years) {
    dir <- if(y==baseline_year)base_dir else year_path(cfg$naei_area,y)
    if(!dir.exists(dir)) {qc_add(qc,"info","NAEI_AREA",y,dir,"Directory not available yet.");next}
    files <- list.files(dir,pattern="\\.tif$",full.names=TRUE,ignore.case=TRUE)
    if(!length(files)) qc_add(qc,"info","NAEI_AREA",y,dir,"No GeoTIFFs yet.")
    for(p in files) {
      inf <- parse_area(p,y); if(is.null(inf)) next
      k <- paste(y,inf$p,inf$sector,sep="|")
      if(k %in% seen) {qc_add(qc,"error","NAEI_AREA",y,p,"Duplicate area layer; first retained.");next}
      seen <- c(seen,k)
      cat("Area:",basename(p),"\n")
      tryCatch({
        r <- open_raster(p)
        group <- if(inf$sector %in% sprintf("a%02d",1:11)) "main" else "subsector"
        layer_key <- paste(inf$p,inf$sector,sep="|")
        base_path <- baseline_layers[[layer_key]]
        grid_matches <- if(y==baseline_year)TRUE else if(is.null(base_path))NA else
          tryCatch(same_grid(r,terra::rast(base_path)),error=function(e)FALSE)
        if(isFALSE(grid_matches))qc_add(qc,"warning","NAEI_AREA",y,p,"Native grid differs from reference; cell-to-cell change unavailable.")
        item <- write_layer(r,stage,"AREA",y,"naei",inf$p,inf$sector,naei_species,p,
                extra=list(aq_group=inf$sector,group_type=group,sector_description=sector_label(inf$sector),grid_match_reference=grid_matches),
                preview=TRUE,max_cells=cfg$max_preview_cells)
        rows[[length(rows)+1L]] <- item
        if(y==baseline_year)baseline_layers[[layer_key]]<-file.path(stage,item$file[1])
        tryCatch({
          cs <- country_sum(r,inf)
          if(!is.null(cs) && nrow(cs)) country_rows[[length(country_rows)+1L]] <- cs
        },error=function(e)qc_add(qc,"warning","NAEI_COUNTRY",y,p,conditionMessage(e)))
      },error=function(e)qc_add(qc,"error","NAEI_AREA",y,p,conditionMessage(e)))
    }
  }
  idx <- bind_rows(rows)
  if(!nrow(idx)) {
    idx <- data.table(key=character(),type=character(),year=integer(),domain=character(),pollutant_tag=character(),
          pollutant=character(),sector=character(),unit=character(),palette=character(),file=character(),
          display_file=character(),n_valid=integer(),minimum=numeric(),maximum=numeric(),mean=numeric(),
          p95=numeric(),q98_abs=numeric(),total=numeric(),group_type=character(),sector_description=character())
  }
  if(!nrow(idx)||!baseline_year%in%idx$year)
    stop("No finite NAEI area reference rasters prepared from ",base_dir,
         ". Expected sector_species_",baseline_year,".tif filenames. Previous data retained.")
  write_index(idx,stage)
  area_summary <- idx[,.(year,pollutant_tag,pollutant,aq_group=sector,group_type,sector_description,unit,area_emission=total)]
  main_summary <- area_summary[group_type=="main"]
  if(nrow(main_summary)) {
    all_main <- main_summary[,.(n_sectors=uniqueN(aq_group),area_emission=sum(area_emission)),
                              by=.(year,pollutant_tag,pollutant,unit)]
    all_main[n_sectors!=11L,area_emission:=NA_real_]
  } else all_main <- data.table(year=integer(),pollutant_tag=character(),pollutant=character(),unit=character(),n_sectors=integer(),area_emission=numeric())
  write_csv(all_main,file.path(stage,"all_main_totals.csv"))
  write_csv(area_summary,file.path(stage,"summary_totals.csv"))
  country_tab <- bind_rows(country_rows)
  if(!nrow(country_tab)) country_tab <- data.table(year=integer(),pollutant_tag=character(),aq_group=character(),
     sector_description=character(),unit=character(),country=character(),emission=numeric())
  write_csv(country_tab,file.path(stage,"country_totals.csv"))
  # Descriptive year-to-year ratios of already projected rasters, not inputs to a second projection.
  if(nrow(area_summary)) {
    basey <- baseline_year
    baseline <- area_summary[year==basey,.(pollutant_tag,aq_group,unit,base_emission=area_emission)]
    ratios <- merge(area_summary,baseline,by=c("pollutant_tag","aq_group","unit"),all.x=TRUE)
    ratios[, `:=`(reference_year=basey,ratio_to_reference=ifelse(is.finite(base_emission)&base_emission>0,
          area_emission/base_emission,NA_real_),change_from_reference=area_emission-base_emission,
          percent_change_from_reference=ifelse(is.finite(base_emission)&base_emission>0,
          100*(area_emission-base_emission)/base_emission,NA_real_))]
  } else ratios <- data.table(year=integer(),pollutant_tag=character(),aq_group=character(),ratio_to_reference=numeric())
  write_csv(ratios,file.path(stage,"scaling_factors.csv"))

  # Point sources: read the already projected annual values, never multiply by factors again.
  points <- data.table(year=integer(),pollutant_tag=character(),aq_group=character(),lat=numeric(),lon=numeric(),
                       point_emission=numeric(),n_records=integer(),unit=character())
  point_totals <- data.table(year=integer(),pollutant_tag=character(),aq_group=character(),unit=character(),
               point_source_emission=numeric(),mapped_emission=numeric(),unmapped_emission=numeric(),
               n_records=integer(),n_mapped=integer())
  if(file.exists(cfg$naei_point)) {
    tryCatch({
      cols <- names(fread(cfg$naei_point,nrows=0,showProgress=FALSE))
      required <- c("short_poll_name","Easting","Northing","snapid")
      if(!all(required %in% cols)) stop("Missing point source metadata fields.")
      emissions <- grep("^EmsToUse_[0-9]{4}$",cols,value=TRUE)
      if(!length(emissions)) stop("Missing EmsToUse_YYYY fields.")
      d <- fread(cfg$naei_point,select=c(required,emissions),na.strings=c("NA",""),showProgress=FALSE)
      d[,pollutant_tag:=point_species_tag(short_poll_name)]
      sn <- suppressWarnings(as.integer(d$snapid))
      d[,aq_group:=ifelse(!is.na(sn)&sn>=1L&sn<=11L,sprintf("a%02d",sn),"Unassigned")]
      d[, `:=`(Easting=as.numeric(Easting),Northing=as.numeric(Northing),lat=NA_real_,lon=NA_real_)]
      valid_coord <- is.finite(d$Easting)&is.finite(d$Northing)
      if(any(valid_coord)) {
        v <- terra::vect(as.data.frame(d[valid_coord,.(Easting,Northing)]),geom=c("Easting","Northing"),crs=paste0("EPSG:",cfg$point_epsg))
        xy <- terra::crds(terra::project(v,"EPSG:4326"))
        d[valid_coord,`:=`(lon=xy[,1],lat=xy[,2])]
      }
      d[!is.finite(lat)|!is.finite(lon)|abs(lat)>90|abs(lon)>180,`:=`(lat=NA_real_,lon=NA_real_)]
      for(e in emissions) {
        y <- as.integer(sub("EmsToUse_","",e,fixed=TRUE))
        v <- d[,.(pollutant_tag,aq_group,lat,lon,point_emission=suppressWarnings(as.numeric(get(e))))]
        v <- v[!is.na(pollutant_tag)&nzchar(pollutant_tag)&is.finite(point_emission)]
        if(!nrow(v)) next
        v[, `:=`(year=y,unit=lookup(pollutant_tag,naei_species,"unit"),mapped=is.finite(lat)&is.finite(lon))]
        a <- copy(v); a[,aq_group:="ALL_POINT"]
        v <- rbind(v,a,use.names=TRUE)
        totals <- v[,.(point_source_emission=sum(point_emission),
          mapped_emission=sum(point_emission[mapped]),unmapped_emission=sum(point_emission[!mapped]),
          n_records=.N,n_mapped=sum(mapped)),by=.(year,pollutant_tag,aq_group,unit)]
        positions <- v[mapped==TRUE,.(point_emission=sum(point_emission),n_records=.N),
                       by=.(year,pollutant_tag,aq_group,lat,lon,unit)]
        point_totals <- rbind(point_totals,totals,use.names=TRUE)
        points <- rbind(points,positions,use.names=TRUE)
      }
      qc_add(qc,"info","NAEI_POINT","",cfg$naei_point,sprintf("%s source records; %s without usable coordinates.",nrow(d),sum(!is.finite(d$lat)|!is.finite(d$lon))))
    },error=function(e){
      qc_add(qc,"error","NAEI_POINT","",cfg$naei_point,conditionMessage(e))
      points <<- points[0]; point_totals <<- point_totals[0]
    })
  } else qc_add(qc,"info","NAEI_POINT","",cfg$naei_point,"Point emission file unavailable.")
  write_csv(points,file.path(stage,"point_sources.csv"))
  write_csv(point_totals,file.path(stage,"point_totals.csv"))

  factors <- data.table(year=integer(),Species=character(),SourceCode=character(),ActivityCode=character(),
      SourceName=character(),ActivityName=character(),SNAPSector=character(),NFRCode=character(),
      ProjectionNFRCode=character(),NFRMatchStatus=character(),factor=numeric(),factor_flag=character(),
      factor_species=character(),factor_status=character(),PointRowCount=numeric())
  if(file.exists(cfg$naei_point_factors)) {
    tryCatch({
      d <- fread(cfg$naei_point_factors,na.strings=c("NA",""),showProgress=FALSE)
      req <- c("Species","SourceCode","ActivityCode","SourceName","ActivityName","SNAPSector")
      if(!all(req%in%names(d))) stop("Missing required point-factor metadata.")
      col <- grep("^Factor_[0-9]{4}$",names(d),value=TRUE)
      if(!length(col)) stop("Missing Factor_YYYY columns.")
      fetch <- function(x) if(x%in%names(d)) as.character(d[[x]]) else rep(NA_character_,nrow(d))
      for(cn in col) {
        y <- as.integer(sub("Factor_","",cn,fixed=TRUE))
        x <- data.table(year=y,Species=fetch("Species"),SourceCode=fetch("SourceCode"),
          ActivityCode=fetch("ActivityCode"),SourceName=fetch("SourceName"),ActivityName=fetch("ActivityName"),
          SNAPSector=fetch("SNAPSector"),NFRCode=fetch("NFRCode"),ProjectionNFRCode=fetch("ProjectionNFRCode"),
          NFRMatchStatus=fetch("NFRMatchStatus"),factor=suppressWarnings(as.numeric(fetch(cn))),
          factor_flag=fetch(paste0("FactorFlag_",y)),factor_species=fetch(paste0("FactorSpecies_",y)),
          factor_status=fetch(paste0("FactorStatus_",y)),PointRowCount=suppressWarnings(as.numeric(fetch("PointRowCount"))))
        factors <- rbind(factors,x,use.names=TRUE)
      }
    },error=function(e)qc_add(qc,"error","NAEI_FACTORS","",cfg$naei_point_factors,conditionMessage(e)))
  } else qc_add(qc,"info","NAEI_FACTORS","",cfg$naei_point_factors,"Point factor file unavailable.")
  write_csv(factors,file.path(stage,"point_factors.csv"))
  all_years<-sort(unique(c(area_years,point_totals$year)))
  write_csv(data.frame(year=all_years,role=ifelse(all_years==baseline_year,"baseline","projection"),
                      area_year=all_years%in%area_years,point_year=all_years%in%unique(c(baseline_year,cfg$years,point_totals$year))),
            file.path(stage,"years.csv"))
  if(!nrow(idx)&&!nrow(point_totals)&&!nrow(factors)) stop("No NAEI data prepared.")
})
