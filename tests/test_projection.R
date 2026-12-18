#!/usr/bin/env Rscript
# Synthetic end-to-end preparation smoke test, no connection to real data.
library(terra)
library(data.table)
script<-sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root<-normalizePath(file.path(dirname(script),".."),mustWork=TRUE)
local({
  work<-tempfile("projection-fixture-");dir.create(work)
  on.exit(unlink(work,recursive=TRUE),add=TRUE)
  Sys.setenv(CMAQ_DEFRA_ROOT=work)
  e<-new.env();sys.source(file.path(root,"config.R"),envir=e);cfg<-e$projection_config
  cfg$strict<-FALSE
  cfg$uk_country_shp<-file.path(work,"none.shp")
  cfg$max_preview_cells<-100L
  config<-file.path(work,"fixture.R");writeLines(c("projection_config <-",capture.output(dput(cfg))),config)
  Sys.setenv(CMAQ_PROJ_CONFIG=config,CMAQ_PROJ_OUTPUT_ROOT=work)
  replace_year<-function(x,y)gsub("{year}",y,x,fixed=TRUE)
  create_raster<-function(dir,name,vals,xmin=-2,xmax=1) {
    dir.create(dir,recursive=TRUE,showWarnings=FALSE)
    r<-rast(nrows=2,ncols=3,xmin=xmin,xmax=xmax,ymin=50,ymax=52,crs="EPSG:4326")
    values(r)<-vals;writeRaster(r,file.path(dir,name),overwrite=TRUE)
  }
  run<-function(stem) {
    ret<-system2(file.path(R.home("bin"),"Rscript"),shQuote(file.path(root,"s03.prepare",paste0("prepare_",stem,"_projection.R"))))
    if(ret!=0L)stop("Preparation process failed: ",stem)
  }
  getdir<-function(stem)file.path(work,paste0("shinyapp_",stem,"_projection"),"processed_data")
  for(dom in cfg$domains) {
    create_raster(cfg$baseline_total,paste0("defra_no2_cmaq_",dom,"_2025.tif"),c(0,2,4,6,8,NA))
    create_raster(replace_year(cfg$projection_total,2030),paste0("defra_no2_cmaq_",dom,"_2030.tif"),c(1,3,2,6,12,1))
    create_raster(replace_year(cfg$projection_isam,2030),paste0("defra_no2_PNT_sa_",dom,"_2030.tif"),1:6)
  }
  # A misaligned 2035 grid must have a total but no difference.
  create_raster(replace_year(cfg$projection_total,2035),"defra_no2_cmaq_uk10_2035.tif",rep(3,6),xmin=-1,xmax=2)
  run("cmaq_maps")
  dir<-getdir("cmaq_maps");idx<-fread(file.path(dir,"index.csv"))
  stopifnot(all(c("uk10","uk2")%in%idx$domain),all(c("TOTAL","SA","DIFF_ABS","DIFF_PCT")%in%idx$type),
            !any(idx$year==2040),!any(idx$year==2035&grepl("^DIFF",idx$type)))
  f<-idx[year==2030&domain=="uk2"&type=="DIFF_ABS",file][1]
  stopifnot(isTRUE(all.equal(values(rast(file.path(dir,f)),mat=FALSE),c(1,1,-2,0,4,NA_real_))))
  f<-idx[year==2030&domain=="uk2"&type=="DIFF_PCT",file][1]
  stopifnot(isTRUE(all.equal(values(rast(file.path(dir,f)),mat=FALSE),c(NA_real_,50,-50,0,50,NA_real_))))
  create_raster(replace_year(cfg$projection_total,2040),"defra_no2_cmaq_uk2_2040.tif",c(0,1,2,3,4,NA))
  run("cmaq_maps")
  idx<-fread(file.path(dir,"index.csv"))
  stopifnot(any(idx$year==2040&idx$type=="DIFF_ABS"),any(idx$year==2030&idx$type=="SA"))

  # Optional isolated smoke test: reference and future files use the same columns.
  for(y in c(cfg$baseline_year,cfg$years)) {
    p<-replace_year(if(y==cfg$baseline_year)cfg$emep_baseline_input else cfg$emep_input,y);dir.create(dirname(p),recursive=TRUE,showWarnings=FALSE)
    writeLines(c("CO PublicPower AM 44.55 40.05 2.0", "CO RoadTransport AM 44.65 40.15 3.0",
                 "CO ALL_SECTORS AM 44.55 40.05 5.0","CO RoadTransport GB -0.05 51.55 4.0",
                 "CO RoadTransport AM 44.65 40.15 "),p)
  }
  run("emep_emissions")
  dir<-getdir("emep_emissions")
  z<-fread(file.path(dir,"map_totals.csv"));p<-fread(file.path(dir,"country_points.csv"))
  stopifnot(all(c(cfg$baseline_year,cfg$years)%in%z$year),all(z[sector=="ALL_SECTORS"&country=="AM",emission_tonne]==5),
            abs(p[country=="AM",lon]-44.6)<1e-9,abs(p[country=="AM",lat]-40.1)<1e-9)
  stopifnot(all(fread(file.path(dir,"metadata.csv"))$blank_emission_records==1L))
  # NAEI: area baseline and point reference, missing coordinates and factors.
  for(y in c(cfg$baseline_year,cfg$years)) {
    area_dir<-replace_year(if(y==cfg$baseline_year)cfg$naei_baseline_area else cfg$naei_area,y)
    create_raster(area_dir,paste0("a07_nox_",y,".tif"),c(1,2,3,4,5,NA))
    create_raster(area_dir,paste0("amjr_nox_",y,".tif"),rep(1,6))
  }
  dir.create(dirname(cfg$naei_point),recursive=TRUE,showWarnings=FALSE)
  fwrite(data.table(short_poll_name=c("NOX","NOX"),snapid=c(7,7),Easting=c(530000,NA),Northing=c(180000,NA),
    EmsToUse_2025=c(10,2),EmsToUse_2030=c(8,2),EmsToUse_2035=c(5,1),EmsToUse_2040=c(4,1)),cfg$naei_point)
  fwrite(data.table(Species="NOX",SourceCode="1",ActivityCode="2",SourceName="test",ActivityName="test",
    SNAPSector="7",Factor_2030=.8,Factor_2035=.5,Factor_2040=.4),cfg$naei_point_factors)
  run("naei_emission_maps")
  dir<-getdir("naei_emission_maps")
  a<-fread(file.path(dir,"summary_totals.csv"));p<-fread(file.path(dir,"point_totals.csv"))
  stopifnot(cfg$baseline_year%in%a$year,all(a[aq_group=="a07",area_emission]==15),all(a[aq_group=="amjr",area_emission]==6),
            p[aq_group=="ALL_POINT"&year==2025,point_source_emission]==12,
            p[aq_group=="ALL_POINT"&year==2030,unmapped_emission]==2,
            p[aq_group=="ALL_POINT"&year==2040,point_source_emission]==5)
  stopifnot(all(is.na(fread(file.path(dir,"all_main_totals.csv"))$area_emission)))
  stopifnot(nrow(fread(file.path(dir,"point_factors.csv")))==3)
  cat("All synthetic preparation checks passed.\n")
})
